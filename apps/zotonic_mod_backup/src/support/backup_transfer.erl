%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc One-off transfers between trusted installations. The fragment never becomes
%% part of a request URL. Only the canonical HTTPS origin is used for fetches.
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

-module(backup_transfer).
-export([unreadable_host/1, last_result/1, json/3, share/1, share/2, share/3, pull/4, pull/5, pull/6, source/1, cli/2, start/3, private_dir/1]).

-include_lib("zotonic_core/include/zotonic.hrl").

-spec share(z:context()) -> {ok, binary()} | {error, atom()}.
share(Context) -> share(copy, Context).

-type mode() :: copy | move | move_keep_storage.

-spec share(copy | move, z:context()) -> {ok, binary()} | {error, atom()}.
share(Mode, Context) -> share(Mode, [], Context).

-spec share(copy | move, [atom()], z:context()) -> {ok, binary()} | {error, atom()}.
share(Mode, Security, Context) when Mode =:= copy; Mode =:= move ->
    case allowed(Context) andalso backup_config:allow_backup_download(Context) of
        true -> call({share, Mode, Security}, Context);
        false -> {error, eacces}
    end.

%% Only an operator may authorize a host to supply SQL to the admin UI.
-spec pull(term(), term(), term(), z:context()) -> {ok, pid()} | {error, atom()}.
pull(Link, Host, Confirmation, Context) ->
    pull(Link, Host, Confirmation, copy, Context).

-spec pull(term(), term(), term(), mode(), z:context()) -> {ok, pid()} | {error, atom()}.
pull(Link, Host, Confirmation, Mode, Context) ->
    pull(Link, Host, Confirmation, Mode, [tls, dkim], Context).

-spec pull(term(), term(), term(), mode(), [atom()], z:context()) -> {ok, pid()} | {error, atom()}.
pull(Link, Host, Confirmation, Mode, Security, Context) ->
    Sources = m_site:get(backup_transfer_sources, Context),
    case source(Link) of
        {ok, Host} when is_list(Sources) ->
            case lists:member(Host, Sources) andalso allowed(Context)
                andalso Confirmation =:= atom_to_binary(z_context:site(Context))
            of
                true -> request_pull(Link, Mode, Security, Context);
                false -> {error, eacces}
            end;
        _ -> {error, untrusted_source}
    end.

allowed(Context) ->
    z_acl:is_admin_editable(Context) andalso z_acl:is_allowed(use, mod_backup, Context)
        andalso backup_config:allow_manual_backup(Context).

%% RPC is restricted to operators with access to the Erlang node.
-spec cli(atom(), term()) -> term().
cli(Site, Cmd) ->
    Context = z_acl:sudo(z_context:new(Site)),
    case Cmd of
        complete -> backup_handover:decide(complete, Context);
        cancel -> backup_handover:decide(cancel, Context);
        recover -> backup_handover:recover(Context);
        share -> share(Context);
        {share, Mode} -> share(Mode, Context);
        {share, Mode, Security} -> share(Mode, Security, Context);
        {preview, Link} -> preview(source(Link), Context);
        {preview, Link, Mode} ->
            case destination(Link, Mode, Context) of
                {ok, Host, _} -> preview({ok, Host}, Context);
                Error -> Error
            end;
        {pull, Link} -> cli(Site, {pull, Link, copy});
        {pull, Link, Mode} -> cli(Site, {pull, Link, Mode, [tls, dkim]});
        {pull, Link, Mode, Security} ->
            case request_pull(Link, Mode, Security, Context) of
                {ok, Pid} ->
                    Ref = monitor(process, Pid),
                    receive
                        {'DOWN', Ref, process, Pid, normal} ->
                            case persistent_term:get({?MODULE, Site}, undefined) of
                                {Pid, Summary} -> {ok, Summary};
                                _ -> {error, transfer_failed}
                            end;
                        {'DOWN', Ref, process, Pid, destination_filestore_required} ->
                            {error, {destination_filestore_required, unreadable_host(Context)}};
                        {'DOWN', Ref, process, Pid, Reason} when is_atom(Reason) -> {error, Reason};
                        {'DOWN', Ref, process, Pid, _} -> {error, transfer_failed}
                    end;
                Error -> Error
            end
    end.

preview({ok, Host}, Context) ->
    {ok, Host, z_context:hostname(Context), m_site:environment(Context)};
preview(Error, _) -> Error.

%% The restore restarts the site and clears its caches. Retain one small
%% summary per destination on this node, separate from restored settings.
-spec unreadable_host(z:context()) -> binary() | undefined.
unreadable_host(Context) ->
    persistent_term:get({?MODULE, unreadable, z_context:site(Context)}, undefined).

-spec last_result(z:context()) -> map() | undefined.
last_result(Context) ->
    {_, Summary} = persistent_term:get({?MODULE, z_context:site(Context)}, {undefined, undefined}),
    Summary.

%% Do not consume a one-use link or pause either site for a missing
%% destination setting. Keep database access outside the backup server.
request_pull(Link, Mode, Security, Context) ->
    case Mode =:= move_keep_storage andalso not backup_restore:has_named_storage(Context) of
        true -> {error, missing_named_storage};
        false -> call({pull, Link, Mode, Security}, Context)
    end.

call(Cmd, Context) ->
    Check = case Cmd of
        {share, move, Policy} -> backup_transfer_security:check_options(source, Policy, Context);
        {pull, _, Mode, Policy} when Mode =/= copy ->
            backup_transfer_security:check_options(destination, Policy, Context);
        _ -> ok
    end,
    case Check of
        ok -> gen_server:call(z_utils:name_for_site(mod_backup, Context), {transfer, Cmd});
        Error -> Error
    end.

-spec source(term()) -> {ok, binary()} | {error, invalid_link}.
source(Link) ->
    case parse_link(Link) of
        {ok, Host, _, _} -> {ok, Host};
        Error -> Error
    end.

parse_link(Link) when is_binary(Link), byte_size(Link) =< 350 ->
    case re:run(Link, <<"\\Ahttps://([a-z0-9][a-z0-9.-]*[a-z0-9])/backup/transfer#(move-)?([0-9a-f]{64})\\z">>,
                [{capture, [1,2,3], binary}]) of
        {match, [Host, <<>>, Token]} -> {ok, Host, copy, Token};
        {match, [Host, <<"move-">>, Token]} -> {ok, Host, move, Token};
        nomatch -> {error, invalid_link}
    end;
parse_link(_) -> {error, invalid_link}.

destination(Link, Mode, Context) ->
    Operation = case Mode of move_keep_storage -> move; _ -> Mode end,
    case parse_link(Link) of
        {ok, Host, Operation, Token} ->
            %% A move can retain the public hostname. DNS must still point
            %% to the old server. A local issuer also owns our backup slot.
            Local = case Operation of
                copy -> z_context:is_site_url(<<"https://", Host/binary, "/">>, Context);
                move -> whereis(z_utils:name_for_site(backup_transfer_source, Context)) =/= undefined
            end,
            case Local of
                true -> {error, same_site};
                false -> {ok, Host, Token}
            end;
        {ok, _, _, _} -> {error, mode_mismatch};
        Error -> Error
    end.

%% Called by mod_backup while reserving the site's backup slot.
-spec start(term(), binary(), z:context()) -> {ok, pid(), term()} | {error, atom()}.
start({share, Mode}, Name, Context) ->
    start({share, Mode, []}, Name, Context);
start({share, Mode, Security}, _, Context) ->
    Prefix = case Mode of copy -> <<>>; move -> <<"move-">> end,
    Token = z_url:hex_encode_lc(crypto:strong_rand_bytes(32)),
    Host = z_context:hostname(Context),
    Link = <<"https://", Host/binary, "/backup/transfer#", Prefix/binary, Token/binary>>,
    case source(Link) of
        {ok, Host} ->
            {ok, Pid} = backup_transfer_source:start_link(Token, Mode, Security, Context),
            {ok, Pid, Link};
        _ -> {error, invalid_hostname}
    end;
start({pull, Link, Mode}, Name, Context) ->
    start({pull, Link, Mode, [tls, dkim]}, Name, Context);
start({pull, Link, Mode, Security}, Name, Context) ->
    case destination(Link, Mode, Context) of
        {ok, Host, Token} ->
            Parent = self(),
            Pid = z_proc:spawn_link_md(fun() -> transfer(Host, Token, Name, Mode, Security, Parent, Context) end),
            {ok, Pid, Pid};
        Error -> Error
    end.

-spec private_dir(z:context()) -> {binary(), binary()}.
private_dir(Context) ->
    Dir = <<"transfer-", (z_ids:id(24))/binary>>,
    Path = filename:join(backup_create:dir(Context), Dir),
    ok = file:make_dir(Path),
    ok = file:change_mode(Path, 8#700),
    %% An untrappable exit skips both the transfer's after clause and
    %% gen_server:terminate/2. Keep the cleanup independent of the owner.
    Owner = self(),
    spawn(fun() ->
        Ref = monitor(process, Owner),
        receive
            {'DOWN', Ref, process, Owner, _} -> file:del_dir_r(Path)
        end
    end),
    {Dir, Path}.

transfer(Host, Token, Name, Mode, Security, Parent, Context) ->
    %% The worker outlives mod_backup during restart. Registration disappears
    %% on process death, unlike a persisted maintenance hold.
    true = register(z_utils:name_for_site(?MODULE, Context), self()),
    persistent_term:erase({?MODULE, unreadable, z_context:site(Context)}),
    try
        {_, Path} = private_dir(Context),
        Totals = try
            ok = backup_handover:prepare(Mode, Context),
            progress(downloading, Host, Context),
            Snapshot = download(Host, Token, Path, Mode, Security, Context),
            ok = backup_handover:safety(Mode, Context),
            progress(safety_backup, Host, Context),
            #{media := {Incoming, _, _}, security := {Keys, _}} = Snapshot,
            ok = jobs:run(mod_backup, fun() ->
                backup_create:safety_backup(Name, Incoming, Mode, Keys, Context)
            end),
            restore(Snapshot, Host, Mode, Context)
        after
            file:del_dir_r(Path)
        end,
        %% Restart stops mod_backup. Keep this worker alive for the CLI caller.
        unlink(Parent),
        ok = z_sites_manager:restart(z_context:site(Context)),
        ok = backup_handover:ready(Mode, Context),
        Summary = Totals#{finished => calendar:universal_time()},
        persistent_term:put({?MODULE, z_context:site(Context)}, {self(), Summary}),
        progress(completed, Host, Context)
    catch
        _:Reason ->
            try backup_handover:failed(Reason, Context) catch _:_ -> ok end,
            %% Never include an HTTP response, credentials or raw exception in the log.
            Failure = case Reason of
                invalid_security_files -> invalid_security_files;
                security_install_failed -> security_install_failed;
                media_changed -> media_changed;
                email_id_conflict -> email_id_conflict;
                multiple_site_nodes -> multiple_site_nodes;
                mode_mismatch -> mode_mismatch;
                {badmatch, {error, missing_named_storage}} -> missing_named_storage;
                {destination_filestore_required, StorageHost} ->
                    persistent_term:put({?MODULE, unreadable, z_context:site(Context)}, StorageHost),
                    destination_filestore_required;
                {badmatch, {error, schema_mismatch}} -> schema_mismatch;
                {badmatch, {error, post_restore_failed}} -> post_restore_failed;
                {badmatch, {error, timeout}} -> timeout;
                {badmatch, {error, eacces}} -> eacces;
                {badmatch, {error, enospc}} -> enospc;
                _ -> transfer_failed
            end,
            ?LOG_ERROR(#{text => <<"Site transfer failed">>, reason => Failure,
                         source => Host, site => z_context:site(Context)}),
            exit(Failure)
    end.

restore(#{database := Database, media := {Files, Reused, Stats}, security := {Keys, Groups},
          environment := Env, site := Site, locations := Locations}, Host, Mode, Context) ->
    ok = backup_transfer_media:verify_reused(Reused, Context),
    progress(restoring, Host, Context),
    %% Keep the notification record compatible with compiled site observers.
    RestoreContext = z_context:set([{backup_source_filestore_locations, Locations},
                                    {backup_source_site, Site}], Context),
    ok = backup_handover:restoring(Context),
    ok = z_maintenance:restore(fun() ->
        backup_restore:restore_transfer(Database, Files, Env, Mode, RestoreContext)
    end, Context),
    try
        ok = backup_transfer_security:install(Keys),
        case lists:member(ca, Groups) orelse lists:member(letsencrypt, Groups) of
            true -> ssl:clear_pem_cache();
            false -> ok
        end
    catch _:_ -> error(security_install_failed) end,
    Stats#{is_move => Mode =/= copy, security => Groups}.

progress(Status, Host, Context) ->
    ?LOG_NOTICE(#{text => <<"Site transfer">>, status => Status, source => Host, site => z_context:site(Context)}),
    z_mqtt:publish(<<"model/backup/event/backup">>, #{status => Status}, Context),
    ok.

download(Host, Token, Path, Mode, Security, Context) ->
    {Claim, Operation} = case Mode of
        copy -> {<<"claim-copy-v2">>, <<"copy">>};
        _ -> {<<"claim-move-v4">>, <<"move">>}
    end,
    #{<<"session">> := Session} = json(Host, Token, Claim),
    true = is_binary(Session) andalso byte_size(Session) =:= 64,
    match = re:run(Session, <<"\\A[0-9a-f]{64}\\z">>, [{capture, none}]),
    try
        case Mode of
            copy -> ok;
            _ -> ok = backup_handover:claimed(Host, Session, Context)
        end,
        Manifest = poll(Host, Session, 4800),
        #{<<"database">> := Db, <<"media">> := Media, <<"environment">> := Env} = Manifest,
        maps:get(<<"operation">>, Manifest) =:= Operation orelse error(mode_mismatch),
        SourceEnv = source_environment(Env),
        Database = fetch_file(Host, Session, <<"database">>, Db, filename:join(Path, <<"site.sql.gz">>)),
        Index = fetch_file(Host, Session, <<"media">>, Media, filename:join(Path, <<"media.index">>)),
        Fetch = fun(Action, Info, Tmp) -> fetch_file(Host, Session, Action, Info, Tmp) end,
        Keys = case Mode of
            copy -> {[], []};
            _ -> backup_transfer_security:download(Manifest, Security, Path, Fetch, Context)
        end,
        LocalMedia = backup_transfer_media:download(Index, Path, Fetch, Mode, Context),
        Locations = case maps:get(<<"filestore_locations">>, Manifest, undefined) of
            L when is_list(L) -> L;
            _ -> undefined
        end,
        SourceSite = maps:get(<<"site">>, Manifest, undefined),
        true = Mode =:= copy orelse (is_binary(SourceSite) andalso SourceSite =/= <<>>),
        case Mode of
            copy -> ok;
            _ ->
                #{<<"mail">> := #{<<"sha256">> := Hash} = Mail} = Manifest,
                File = fetch_file(Host, Session, <<"mail">>, Mail, filename:join(Path, <<"mail.queue">>)),
                ok = backup_handover:stage(File, Hash, SourceSite, Context)
        end,
        #{database => Database, media => LocalMedia, security => Keys, environment => SourceEnv,
          site => SourceSite, locations => Locations}
    after
        try json(Host, Session, <<"finish">>) catch _:_ -> ok end
    end.

%% Fail closed if a peer cannot identify the environment to the restore hook.
source_environment(<<"production">>) -> production;
source_environment(<<"acceptance">>) -> acceptance;
source_environment(<<"development">>) -> development;
source_environment(<<"education">>) -> education;
source_environment(<<"test">>) -> test.

poll(_, _, 0) -> error(timeout);
poll(Host, Session, N) ->
    case json(Host, Session, <<"status">>) of
        #{<<"status">> := <<"blocked">>, <<"reason">> := <<"multiple_site_nodes">>} -> error(multiple_site_nodes);
        #{<<"status">> := <<"pending">>} ->
            timer:sleep(2000),
            poll(Host, Session, N-1);
        Manifest -> Manifest
    end.

json(Host, Token, Action) ->
    Limit = case Action of <<"status">> -> 65536; _ -> 4096 end,
    {ok, {_, _, _, Body}} = fetch(Host, Token, Action, [{max_length, Limit}]),
    z_json:decode(Body).

fetch_file(Host, Token, Action, #{<<"size">> := Size, <<"sha256">> := Hash}, Path)
        when is_integer(Size), Size >= 0, is_binary(Hash), byte_size(Hash) =:= 64 ->
    {ok, Fd} = file:open(Path, [binary, write, exclusive]),
    try
        case Action of
            <<"security-", _/binary>> -> ok = file:change_mode(Path, 8#600);
            _ -> ok
        end,
        case {Size, Action} of
            {0, <<"media-", _/binary>>} -> ok;
            _ when Size > 0 ->
                {ok, _} = fetch(Host, Token, Action, [{device, Fd}, {max_length, Size}, {timeout, timer:hours(2)}])
        end
    after
        ok = file:close(Fd)
    end,
    Size = filelib:file_size(Path),
    {ok, Hash} = z_crypto:hex_sha2_file(Path),
    Path.

fetch(Host, Token, Action, Options) ->
    true = z_ip_address:is_public_name(Host),
    Url = <<"https://", Host/binary, "/backup/transfer/", Action/binary>>,
    z_url_fetch:fetch(Url, [
        {autoredirect, false}, {use_range, false}, {accept, <<"application/octet-stream">>},
        {headers, [{<<"x-zotonic-transfer">>, Token}]} | Options
    ]).
