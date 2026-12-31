%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc A move outlives the download session, the restored database and both
%% supervisors. Persist the destination decision before contacting the peer.
%% @end

%% Copyright 2026 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(backup_handover).
-export([prepare/2, safety/2, claimed/3, await_pause/1, freeze/2, snapshot/1, stage/4, restoring/1, ready/2, failed/2,
         can_cancel/1, decide/2, acknowledge/3, recover/1]).

hold(C) -> z_maintenance:hold(transfer, C).
replace(Old, New, C) -> z_maintenance:change(transfer, Old, New, C).

new(Role, Phase) ->
    #{role => Role, phase => Phase, since => erlang:system_time(second),
      mode => read_only, private => z_ids:id(24)}.

prepare(copy, _) -> ok;
prepare(_, C) -> pause(new(<<"destination">>, <<"claiming">>), C).

safety(copy, C) -> pause(new(<<"destination">>, <<"copy">>), C);
safety(_, _) -> ok.

pause(H, C) ->
    ok = replace(undefined, H, C),
    try
        await_pause(C)
    catch Class:Reason:Stack ->
        replace(H, undefined, C),
        erlang:raise(Class, Reason, Stack)
    end.

-spec await_pause(z:context()) -> ok.
await_pause(C) ->
    ok = z_maintenance:await_ready(300000, C),
    Site = z_context:site(C),
    %% Peer nodes serving the same site cannot be fenced by local state.
    lists:foreach(fun(Node) ->
        case rpc:call(Node, z_sites_manager, get_site_status, [Site], 5000) of
            {ok, stopped} -> ok;
            {ok, _} -> error(multiple_site_nodes);
            {badrpc, timeout} -> error(peer_timeout);
            _ -> ok
        end
    end, nodes()).

claimed(Host, Session, C) ->
    #{phase := <<"claiming">>} = H = hold(C),
    replace(H, H#{private => {Host, Session}, phase => <<"downloading">>}, C).

freeze(SessionHash, C) ->
    H = new(<<"source">>, <<"frozen">>),
    pause(H#{private => SessionHash}, C).

%% The session's download directory is removed by "finish", before the
%% restore. Keep a separate private, durable spool until the decision.
site(S) when is_atom(S) -> S;
site(C) -> z_context:site(C).

path(#{private := {_, Session}}, C) ->
    path(#{private => crypto:hash(sha256, Session)}, C);
path(#{private := Hash}, C) ->
    Name = <<(atom_to_binary(site(C)))/binary, "-", (z_url:hex_encode_lc(Hash))/binary, ".mail">>,
    filename:join([z_config:get(data_dir), "maintenance", Name]).

-spec snapshot(z:context()) -> {binary(), map()}.
snapshot(C) ->
    #{role := <<"source">>, phase := <<"frozen">>} = H = hold(C),
    File = path(H, C),
    try
        ok = z_email_queue_transfer:snapshot(File, site(C)),
        {ok, Hash} = z_crypto:hex_sha2_file(File),
        ok = replace(H, H#{mail => Hash}, C),
        {File, #{sha256 => Hash, size => filelib:file_size(File)}}
    catch Class:Reason:Stack ->
        file:delete(File),
        erlang:raise(Class, Reason, Stack)
    end.

-spec stage(binary(), binary(), binary(), z:context()) -> ok.
stage(Download, Hash, Source, C) ->
    #{phase := <<"downloading">>} = H = hold(C),
    File = path(H, C),
    try
        {ok, F} = file:open(File, [write, binary, exclusive]),
        try
            ok = file:change_mode(File, 8#600),
            {ok, _} = file:copy(Download, F),
            ok = file:sync(F)
        after
            ok = file:close(F)
        end,
        {ok, Hash} = z_crypto:hex_sha2_file(File),
        ok = z_email_queue_transfer:check(File, Source, site(C)),
        ok = replace(H, H#{mail => Hash, mail_source => Source}, C)
    catch Class:Reason:Stack ->
        file:delete(File),
        erlang:raise(Class, Reason, Stack)
    end.

verified(#{mail := Hash} = H, C) ->
    File = path(H, C),
    {ok, Hash} = z_crypto:hex_sha2_file(File),
    File.

cleanup(#{mail := _} = H, C) -> file:delete(path(H, C)), ok;
cleanup(_, _) -> ok.

restoring(C) ->
    #{phase := Phase} = H = hold(C),
    true = Phase =:= <<"downloading">> orelse Phase =:= <<"copy">>,
    replace(H, H#{mode => offline, phase => <<"restoring">>}, C).

ready(copy, C) ->
    #{phase := <<"restoring">>} = H = hold(C),
    replace(H, undefined, C);
ready(_, C) ->
    #{phase := <<"restoring">>} = H = hold(C),
    replace(H, H#{mode => read_only, phase => <<"ready">>}, C).

failed(Reason, C) ->
    case hold(C) of
        #{phase := P} = H when P =:= <<"claiming">>; P =:= <<"copy">> ->
            replace(H, undefined, C);
        #{phase := <<"restoring">>, private := Id} = H when is_binary(Id) ->
            replace(H, H#{phase => <<"copy_failed">>}, C);
        #{phase := <<"restoring">>, private := {_, _}} = H ->
            replace(H, H#{phase => <<"restore_failed">>}, C);
        #{phase := <<"downloading">>} = H when Reason =:= multiple_site_nodes ->
            %% The sender explicitly refused before producing a snapshot.
            replace(H, undefined, C);
        #{phase := <<"downloading">>} = H ->
            replace(H, H#{phase => <<"interrupted">>}, C);
        _ -> ok
    end.

%% A hard stop can leave the destination in the middle of a download or
%% restore. A Copy has no peer session and cannot be cancelled this way.
-spec can_cancel(Context) -> boolean() when Context :: z:context() | atom().
can_cancel(C) ->
    cancellable(hold(C), C).

cancellable(#{role := <<"destination">>, private := {_, _}, phase := Phase}, C) ->
    case Phase of
        <<"downloading">> -> not worker_active(C);
        <<"restoring">> -> not worker_active(C);
        _ -> lists:member(Phase, [<<"ready">>, <<"interrupted">>, <<"restore_failed">>, <<"cancelling">>])
    end;
cancellable(_, _) -> false.

%% Cancellation after a restore permanently quarantines the imported
%% database until an operator has recovered the original destination.
decide(Action, C) ->
    locked(fun() -> decide_locked(Action, C) end, C).

%% Serialize duplicate HTTP requests and concurrent CLI/Admin decisions.
locked(Fun, C) ->
    global:trans({{?MODULE, site(C)}, self()}, Fun, [node()]).

decide_locked(Action, C) ->
    case hold(C) of
        #{phase := <<"ready">>} = H when Action =:= complete ->
            %% Until we contact the source the operator can still cancel.
            %% Recheck conflicts and decodability after the site restart.
            try z_email_queue_transfer:check(verified(H, C), maps:get(mail_source, H, <<>>), site(C)) of
                ok -> commit(H, <<"completing">>, C)
            catch
                error:email_id_conflict -> {error, email_id_conflict};
                _:_ -> {error, handover_failed}
            end;
        #{phase := <<"completing">>} = H when Action =:= complete -> send_decision(H, C);
        #{phase := <<"cancelling">>} = H when Action =:= cancel -> send_decision(H, C);
        #{phase := <<"quarantined">>} when Action =:= cancel -> ok;
        undefined -> ok;
        H when Action =:= cancel ->
            case cancellable(H, C) of
                true -> commit(H, <<"cancelling">>, C);
                false -> {error, invalid_phase}
            end;
        _ -> {error, invalid_phase}
    end.

commit(H, Phase, C) ->
    Next = H#{phase => Phase, mode => offline},
    case replace(H, Next, C) of
        ok -> send_decision(Next, C);
        Error -> Error
    end.

send_decision(#{phase := Phase, private := {Host, Session}} = H, C) ->
    {Action, After} = case Phase of
        <<"completing">> -> {<<"move-complete">>, undefined};
        <<"cancelling">> -> {<<"move-cancel">>, (new(<<"destination">>, <<"quarantined">>))#{mode => offline}}
    end,
    try
        %% Check the durable copy again before relinquishing source ownership.
        File = case Phase of
            <<"completing">> -> verified(H, C);
            <<"cancelling">> -> undefined
        end,
        #{<<"status">> := <<"ok">>} = backup_transfer:json(Host, Session, Action),
        case File of
            undefined -> ok;
            _ -> ok = z_email_queue_transfer:install(File, site(C))
        end,
        ok = replace(H, After, C),
        cleanup(H, C)
    catch
        error:email_id_conflict -> {error, email_id_conflict};
        _:_ -> {error, handover_failed}
    end.

acknowledge(Action, Session, C) ->
    Hash = crypto:hash(sha256, Session),
    try locked(fun() -> acknowledge_locked(Action, Hash, C) end, C)
    catch _:_ -> denied end.

acknowledge_locked(Action, Hash, C) ->
    case hold(C) of
        #{role := <<"source">>, private := Hash, phase := <<"frozen">>, mail := _} = H
                when Action =:= <<"move-complete">> ->
            %% Record the irreversible decision before deleting any row.
            Next = H#{phase => <<"retiring">>},
            ok = replace(H, Next, C),
            retire(Next, C);
        #{role := <<"source">>, private := Hash, phase := <<"retiring">>} = H
                when Action =:= <<"move-complete">> ->
            retire(H, C);
        #{role := <<"source">>, private := Hash, phase := <<"frozen">>} = H
                when Action =:= <<"move-cancel">> ->
            ok = resume_source(H, C),
            ok = replace(H, undefined, C),
            cleanup(H, C),
            #{status => ok};
        #{role := <<"source">>, private := Hash, phase := <<"retired">>}
                when Action =:= <<"move-complete">> -> #{status => ok};
        undefined when Action =:= <<"move-cancel">> -> #{status => ok};
        _ -> denied
    end.

resume_source(#{role := <<"source">>, mail := _} = H, C) ->
    z_email_queue_transfer:resume(verified(H, C), site(C));
resume_source(_, _) -> ok.

retire(H, C) ->
    ok = z_email_queue_transfer:retire(verified(H, C), site(C)),
    ok = replace(H, maps:remove(mail, H#{phase => <<"retired">>}), C),
    cleanup(H, C),
    #{status => ok}.

worker_active(C) ->
    whereis(z_utils:name_for_site(backup_transfer, C)) =/= undefined.

%% Node operator only. Never exposed as an Admin postback or remote action.
recover(C) ->
    locked(fun() ->
        case hold(C) of
            #{phase := P} when P =:= <<"retiring">>; P =:= <<"completing">> ->
                {error, retry_completion};
            #{phase := <<"cancelling">>} -> {error, retry_cancellation};
            H ->
                case worker_active(C) orelse whereis(z_utils:name_for_site(backup_transfer_source, C)) =/= undefined of
                    true -> {error, transfer_in_progress};
                    false ->
                        ok = resume_source(H, C),
                        ok = replace(H, undefined, C),
                        cleanup(H, C)
                end
        end
    end, C).
