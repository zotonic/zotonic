%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Move pending delivery records between paused sites. The live queue
%% is shared by all sites on a node. Stream one record at a time so a large
%% retry backlog does not require holding all message bodies in memory.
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

-module(z_email_queue_transfer).
-include_lib("zotonic_core/include/zotonic.hrl").
-include("z_email_queue.hrl").
-export([snapshot/2, check/3, install/2, resume/2, retire/2]).

-spec snapshot(File, Site) -> ok when File :: file:filename_all(), Site :: atom().
snapshot(File, Site) ->
    true = z_maintenance:is_read_only(Site),
    ok = z_email_server:queue_barrier(),
    {ok, F} = file:open(File, [write, binary, raw, exclusive]),
    try
        ok = file:change_mode(File, 8#600),
        ok = file:write(F, <<"ZMAIL1">>),
        lists:foreach(fun(Id) ->
            case mnesia:dirty_read(email_queue, Id) of
                [#email_queue{sent = undefined, pickled_context = P} = Q] ->
                    case z_context:depickle_site(P) of
                        Site ->
                            Portable = portable(Q),
                            ok = validate(Portable),
                            Bin = term_to_binary(Portable),
                            ok = file:write(F, [<<(byte_size(Bin)):64>>, Bin]);
                        _ -> ok
                    end;
                _ -> ok
            end
        end, mnesia:dirty_all_keys(email_queue)),
        ok = file:write(F, <<0:64>>),
        ok = file:sync(F)
    after
        ok = file:close(F)
    end.

%% Never import a source filesystem path, monitor, or site atom. Resource
%% attachments remain ids in the restored site. Inline temporary uploads.
portable(#email_queue{email = #email{attachments = As} = Email, pickled_context = P} = Q) ->
    Q#email_queue{email = Email#email{attachments = [inline(A) || A <- As]},
                  pickled_context = setelement(2, P, undefined)}.

inline(Id) when is_integer(Id) -> Id;
inline(#upload{tmpfile = undefined, data = D} = U) when is_binary(D) ->
    U#upload{tmpmonitor = undefined};
inline(#upload{tmpfile = File} = U) ->
    true = z_email_server:is_tempfile(File),
    {ok, Data} = file:read_file(File),
    U#upload{data = Data, tmpfile = undefined, tmpmonitor = undefined}.

%% The spool may outlive temporary uploads. Compare every field and the
%% bytes of any surviving file. Only a missing local file can fall back to
%% the verified snapshot, never a changed file or a different message.
compare(#email_queue{email = #email{attachments = A}}, #email_queue{email = #email{attachments = B}})
        when length(A) =/= length(B) -> changed;
compare(#email_queue{email = #email{attachments = Local} = Email} = Old,
        #email_queue{email = #email{attachments = Saved}} = Q) ->
    Pairs = lists:zip(Local, Saved),
    As = [compare_upload(A, B) || {A, B} <- Pairs],
    Current = Old#email_queue{email = Email#email{attachments = As}},
    case portable(Current) =:= portable(Q) of
        true when As =:= Local -> same;
        true -> expired;
        false -> changed
    end.

compare_upload(#upload{tmpfile = Path} = U, #upload{data = Data}) when Path =/= undefined ->
    true = z_email_server:is_tempfile(Path),
    case file:read_file_info(Path) of
        {error, enoent} -> U#upload{data = Data, tmpfile = undefined, tmpmonitor = undefined};
        _ -> U
    end;
compare_upload(A, _) -> A.

%% Preflight before replacing the database. In a same-node transfer the
%% original row still owns its id until the source retires.
-spec check(file:filename_all(), binary(), atom()) -> ok.
check(File, Source, Site) ->
    each(File, Site, fun(#email_queue{id = Id} = Q) ->
        case mnesia:dirty_read(email_queue, Id) of
            [] -> ok;
            [#email_queue{pickled_context = P} = Old] ->
                Owner = z_context:depickle_site(P),
                case Owner =/= Site andalso atom_to_binary(Owner) =:= Source
                    andalso z_maintenance:is_read_only(Owner)
                    andalso compare(Old, Q) =/= changed of
                    true -> ok;
                    false -> error(email_id_conflict)
                end
        end
    end).

%% Replaying a partially completed handover is safe while both sites are
%% paused. Never overwrite another site's mail or reset a retry counter.
-spec install(file:filename_all(), atom()) -> ok.
install(File, Site) ->
    restore(File, Site, install).

%% A RAM-only source queue may have restarted while frozen. Keep the
%% original local upload when it still exists, and restore missing rows.
-spec resume(file:filename_all(), atom()) -> ok.
resume(File, Site) ->
    restore(File, Site, resume).

restore(File, Site, Mode) ->
    ok = each(File, Site, fun(#email_queue{id = Id} = Q) ->
        transaction(fun() ->
            case mnesia:read(email_queue, Id, write) of
                [] -> mnesia:write(Q);
                [Q] -> ok;
                [#email_queue{pickled_context = P, sent = undefined} = Old] when Mode =:= resume ->
                    case z_context:depickle_site(P) =:= Site andalso compare(Old, Q) of
                        same -> ok;
                        expired -> mnesia:write(Q);
                        _ -> mnesia:abort(email_id_conflict)
                    end;
                _ -> mnesia:abort(email_id_conflict)
            end
        end)
    end),
    sync_queue().

-spec retire(file:filename_all(), atom()) -> ok.
retire(File, Site) ->
    ok = each(File, Site, fun(#email_queue{id = Id} = Q) ->
        transaction(fun() ->
            case mnesia:read(email_queue, Id, write) of
                [] -> ok;
                [#email_queue{sent = undefined, pickled_context = P} = Old] ->
                    case z_context:depickle_site(P) =:= Site andalso compare(Old, Q) =/= changed of
                        true -> mnesia:delete({email_queue, Id});
                        false -> mnesia:abort(email_queue_changed)
                    end;
                _ -> mnesia:abort(email_queue_changed)
            end
        end)
    end),
    sync_queue().

sync_queue() ->
    case mnesia:table_info(email_queue, storage_type) of
        ram_copies -> ok;
        _ -> ok = mnesia:sync_log()
    end.

transaction(Fun) ->
    case mnesia:sync_transaction(Fun) of
        {atomic, ok} -> ok;
        {aborted, email_id_conflict} -> error(email_id_conflict);
        {aborted, _} -> error(email_queue_changed)
    end.

each(File, Site, Fun) ->
    true = z_maintenance:is_read_only(Site),
    {ok, F} = file:open(File, [read, binary, raw, read_ahead]),
    try
        {ok, <<"ZMAIL1">>} = file:read(F, 6),
        records(F, Site, Fun, #{})
    after
        file:close(F)
    end.

records(F, Site, Fun, Seen) ->
    case file:read(F, 8) of
        {ok, <<0:64>>} ->
            eof = file:read(F, 1),
            ok;
        {ok, <<N:64>>} when N =< 16#7fffffff ->
            {ok, Bin} = file:read(F, N),
            N = byte_size(Bin),
            #email_queue{id = Id} = Q = decode(Bin, Site),
            %% Reject duplicate ids during preflight. Copy the id so a
            %% sub-binary cannot retain the entire message body.
            maps:is_key(Id, Seen) andalso error(email_id_conflict),
            ok = Fun(Q),
            records(F, Site, Fun, Seen#{binary:copy(Id) => true})
    end.

decode(<<131, 104, _/binary>> = Bin, Site) ->
    %% Uncompressed small tuples only. Fail closed on incompatible records
    %% or unknown atoms. Never create atoms from remote input.
    {#email_queue{pickled_context = P} = Q, Used} = binary_to_term(Bin, [safe, used]),
    true = Used =:= byte_size(Bin),
    ok = validate(Q),
    Q#email_queue{pickled_context = setelement(2, P, Site)}.

validate(#email_queue{id = Id, retry = Retry, sent = undefined, pickled_context = P,
                      email = #email{attachments = As}} = Q) ->
    true = is_binary(Id) andalso is_integer(Retry) andalso Retry >= 0,
    true = plain(Q),
    true = timestamp(Q#email_queue.retry_on) andalso timestamp(Q#email_queue.created),
    valid_context(P) orelse error(invalid_mail_context),
    true = lists:all(fun
        (#upload{tmpfile = undefined, tmpmonitor = undefined, data = D}) -> is_binary(D);
        (I) -> is_integer(I)
    end, As),
    ok.

%% Match z_context:depickle/1, including both legacy formats. The site
%% field must be empty until this queue is bound to the local site.
valid_context({pickled_context, undefined, 2, State}) when is_map(State) ->
    is_boolean(maps:get(is_sudo, State, false)) andalso
        is_boolean(maps:get(is_read_only, State, false));
valid_context({pickled_context, undefined, _, _, _}) -> true;
valid_context({pickled_context, undefined, _, _, _, _}) -> true;
valid_context(_) -> false.

timestamp({A, B, C}) -> is_integer(A) andalso is_integer(B) andalso is_integer(C);
timestamp(_) -> false.

%% The safe decoder limits atoms but permits runtime terms such as funs.
plain(T) when is_tuple(T) -> plain(tuple_to_list(T));
plain(T) when is_map(T) -> plain(maps:to_list(T));
plain([H|T]) -> plain(H) andalso plain(T);
plain([]) -> true;
plain(T) -> is_binary(T) orelse is_atom(T) orelse is_number(T).
