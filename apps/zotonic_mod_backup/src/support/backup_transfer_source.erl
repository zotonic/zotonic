%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc A single-use capability for one site. Only the session obtained by the
%% first claimant can poll or download. No remote input is used as a path.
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

-module(backup_transfer_source).
-behaviour(gen_server).

-export([start_link/3, start_link/4, request/3]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-include_lib("zotonic_core/include/zotonic.hrl").

-spec start_link(binary(), copy | move, z:context()) -> gen_server:start_ret().
start_link(Token, Mode, Context) ->
    start_link(Token, Mode, [], Context).

-spec start_link(binary(), copy | move, [atom()], z:context()) -> gen_server:start_ret().
start_link(Token, Mode, Policy, Context) ->
    Name = z_utils:name_for_site(?MODULE, Context),
    gen_server:start_link({local, Name}, ?MODULE, {crypto:hash(sha256, Token), Mode, Policy, Context}, []).

-spec request(binary(), binary(), z:context()) -> term().
request(Action, Session, Context) when is_binary(Session), byte_size(Session) =:= 64,
        (Action =:= <<"move-complete">> orelse Action =:= <<"move-cancel">>) ->
    %% The receiver may have crashed without sending finish. Revoke its
    %% download access before resuming the source or retiring its queue.
    _ = request(<<"finish">>, Session, Context),
    backup_handover:acknowledge(Action, Session, Context);
request(Action, Token, Context) when is_binary(Token), byte_size(Token) =:= 64 ->
    Name = z_utils:name_for_site(?MODULE, Context),
    try gen_server:call(Name, {Action, crypto:hash(sha256, Token)})
    catch exit:_ -> denied
    end;
request(_, _, _) ->
    denied.

init({Hash, Mode, Policy, Context}) ->
    process_flag(trap_exit, true),
    Timer = erlang:start_timer(timer:minutes(10), self(), expire),
    {ok, #{link => Hash, mode => Mode, policy => Policy, context => Context, timer => Timer}}.

%% The issuer determines what may leave the source. Editing a link or
%% using a different claim endpoint must never upgrade a copy to a move.
handle_call({Action, Hash}, _From, #{link := Hash, mode := Mode, context := Context} = State)
        when Action =:= <<"claim-copy-v2">>, Mode =:= copy;
             Action =:= <<"claim-move-v4">>, Mode =:= move ->
    ?LOG_NOTICE(#{text => <<"Site transfer claimed">>, operation => Mode, site => z_context:site(Context)}),
    Session = z_url:hex_encode_lc(crypto:strong_rand_bytes(32)),
    {Dir, Path} = backup_transfer:private_dir(Context),
    %% Start only when the receiver proves it has the session. A lost
    %% claim response must never freeze a site with no way to cancel.
    {reply, #{session => Session}, (maps:remove(link, State))#{
        session => crypto:hash(sha256, Session), path => Path, dir => Dir, manifest => claimed
    }};
handle_call({<<"status">>, Hash}, _, #{session := Hash, manifest := claimed, mode := Mode,
                                      context := Context, path := Path, dir := Dir} = State) ->
    %% The source session owns the pause until finish, expiry or failure.
    %% A lost claim or unused link never reaches this point.
    Paused = case Mode =:= copy andalso not lists:member(allow_writes, maps:get(policy, State)) of
        true ->
            {ok, Ref} = z_maintenance:temporary_read_only(<<"Site copy">>, Context),
            State#{maintenance => Ref};
        false -> State
    end,
    Parent = self(),
    Worker = z_proc:spawn_link_md(fun() ->
        try
            case Paused of
                #{maintenance := _} -> backup_handover:await_pause(Context);
                #{mode := move} -> backup_handover:freeze(Hash, Context);
                _ -> ok
            end
        catch error:multiple_site_nodes ->
            Parent ! {blocked, multiple_site_nodes},
            exit(normal)
        end,
        Locations = backup_config:filestore_locations(Context),
        Snapshot = jobs:run(mod_backup, fun() ->
            backup_create:transfer_snapshot(<<Dir/binary, "/snapshot">>, Mode, Context)
        end),
        #{database := Database, media := Refs} = Snapshot,
        Index = <<Dir/binary, "/media.index">>,
        Media = backup_transfer_media:index(Refs, filename:join(Path, <<"media.index">>), Context),
        Files = #{database => describe(Database, Context), media => describe(Index, Context)},
        Manifest = case Mode of
            copy -> Files;
            move -> Files#{mail => backup_handover:snapshot(Context)}
        end,
        {Identity, Bundles} = case Mode of
            copy -> {#{}, #{}};
            move -> backup_transfer_security:offer(maps:get(policy, State), Path, Context)
        end,
        Parent ! {ready, maps:merge(Manifest, Bundles), Locations, Media, Identity}
    end),
    Timer = erlang:start_timer(timer:hours(4), self(), expire),
    {reply, #{status => pending}, Paused#{worker => Worker, timer => Timer, manifest => pending}};
handle_call({<<"finish">>, Hash}, _, #{session := Hash} = State) ->
    {stop, normal, #{status => done}, State};
handle_call({<<"status">>, Hash}, _, #{session := Hash, manifest := {blocked, Reason}} = State) ->
    {reply, #{status => blocked, reason => Reason}, State};
handle_call({<<"status">>, Hash}, _, #{session := Hash, manifest := pending} = State) ->
    {reply, #{status => pending}, State};
handle_call({<<"status">>, Hash}, _, #{session := Hash, manifest := Files} = State) ->
    Manifest = maps:map(fun(_, {_, Info}) -> Info; (_, undefined) -> null end, Files),
    Context = maps:get(context, State),
    {reply, Manifest#{
        operation => maps:get(mode, State),
        security => maps:get(identity, State),
        site => z_context:site(Context),
        environment => m_site:environment(Context),
        filestore_locations => maps:get(locations, State)
    }, State};
handle_call({Action, Hash}, _, #{session := Hash, manifest := Files} = State) when is_map(Files) ->
    Reply = case {Action, Files} of
        {<<"mail">>, #{mail := {Path, _}}} -> {file, Path};
        {<<"database">>, #{database := {Path, _}}} -> {file, Path};
        {<<"media">>, #{media := {Path, _}}} -> {file, Path};
        {<<"security-", _/binary>>, #{Action := {Path, _}}} -> {file, Path};
        _ -> backup_transfer_media:lookup(Action, maps:get(media, State))
    end,
    {reply, Reply, State};
handle_call(_, _, State) ->
    {reply, denied, State}.

describe(undefined, _) -> undefined;
describe(File, Context) ->
    Path = filename:join(backup_create:dir(Context), File),
    {ok, Hash} = z_crypto:hex_sha2_file(Path),
    {Path, #{size => filelib:file_size(Path), sha256 => Hash}}.

handle_cast(_, State) ->
    {noreply, State}.

handle_info({'DOWN', Ref, process, _, _}, #{maintenance := Ref} = State) ->
    {stop, maintenance_lost, State};
handle_info({timeout, Ref, expire}, #{timer := Ref} = State) ->
    {stop, normal, State};
handle_info({blocked, Reason}, #{maintenance := Ref, context := C} = State) ->
    %% A refused copy must not depend on the receiver sending finish.
    ok = z_maintenance:release_temporary(C),
    demonitor(Ref, [flush]),
    {noreply, maps:remove(maintenance, State#{manifest => {blocked, Reason}})};
handle_info({blocked, Reason}, State) ->
    {noreply, State#{manifest => {blocked, Reason}}};
handle_info({ready, Manifest, Locations, Media, Identity}, State) ->
    {noreply, State#{manifest => Manifest, locations => Locations, media => Media, identity => Identity}};
handle_info({'EXIT', Pid, normal}, #{worker := Pid} = State) ->
    {noreply, maps:remove(worker, State)};
handle_info({'EXIT', _, _}, State) ->
    {stop, snapshot_failed, State};
handle_info(_, State) ->
    {noreply, State}.

terminate(_, State) ->
    case maps:find(worker, State) of
        {ok, Pid} -> exit(Pid, shutdown);
        error -> ok
    end,
    case maps:find(path, State) of
        {ok, Path} -> file:del_dir_r(Path);
        error -> ok
    end.
