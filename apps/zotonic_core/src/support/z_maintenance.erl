%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Per-site admission barrier. State belongs to this installation, outside
%% the transferred schema and media. Only the owner releases its own hold.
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

-module(z_maintenance).
-behaviour(gen_server).
-include_lib("zotonic_core/include/zotonic.hrl").
-export([start_link/1, state/1, status/1, is_read_only/1, is_offline/1,
         enter/2, leave/2, temporary_read_only/2, release_temporary/1, await_ready/2,
         run/3, database/3, restore/2, delegate/2, delegate/3, callback/4,
         hold/2, change/4, cli/4]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, format_status/1]).

-type site_context() :: atom() | z:context().
-type mode() :: normal | draining | read_only | offline.
-type result() :: ok | {error, term()}.

-spec start_link(Site) -> gen_server:start_ret() when Site :: atom().
start_link(Site) ->
    gen_server:start_link({local, name(Site)}, ?MODULE, Site, []).

name(Site) -> z_utils:name_for_site(?MODULE, Site).
site(#context{site = Site}) -> Site;
site(Site) -> Site.

-spec state(Context) -> mode() when Context :: site_context().
state(C) -> persistent_term:get({?MODULE, site(C)}, normal).

-spec is_read_only(Context) -> boolean() when Context :: site_context().
is_read_only(C) -> state(C) =/= normal.

-spec is_offline(Context) -> boolean() when Context :: site_context().
is_offline(C) -> state(C) =:= offline.

%% @doc Public status never includes a peer's transfer capability.
-spec status(Context) -> map() when Context :: site_context().
status(C) -> call(status, C).

hold(Key, C) -> call({hold, Key}, C).

%% @doc Pause writes for the lifetime of the calling process. Only durable
%% holds are saved when an operator changes manual maintenance meanwhile.
%% The caller must stop its work if the maintenance server goes down.
-spec temporary_read_only(Reason, Context) -> {ok, reference()} | {error, busy} when
    Reason :: binary(), Context :: site_context().
temporary_read_only(Reason, C) ->
    case call({temporary, Reason}, C) of
        {ok, Pid} -> {ok, monitor(process, Pid)};
        Error -> Error
    end.

%% @doc End the caller's pause early, e.g. to report a refused operation.
-spec release_temporary(Context) -> ok when Context :: site_context().
release_temporary(C) ->
    call(release_temporary, C).

%% Compare-and-swap prevents a stale completion from releasing a newer move.
-spec change(Key, Old, New, Context) -> result() when
    Key :: manual | transfer, Old :: map() | undefined, New :: map() | undefined,
    Context :: site_context().
change(Key, Old, New, C) ->
    call({change, Key, Old, New}, C).

call(Request, C) ->
    gen_server:call(name(site(C)), Request, infinity).

-spec enter(Options, Context) -> result() when Options :: map(), Context :: site_context().
enter(#{mode := Mode} = Options, C) when Mode =:= read_only; Mode =:= offline ->
    change(manual, hold(manual, C), Options#{since => erlang:system_time(second)}, C).

-spec leave(manual, Context) -> result() when Context :: site_context().
leave(manual, C) ->
    change(manual, hold(manual, C), undefined, C).

cli(Site, Cmd, Reason, Timeout) ->
    case whereis(name(Site)) of
        undefined when Cmd =:= status ->
            case z_sites_manager:get_site_status(Site) of
                {ok, _} ->
                    try public_status(load(Site))
                    catch _:_ -> {error, invalid_maintenance_state} end;
                _ -> {error, unknown_site}
            end;
        undefined -> {error, site_not_running};
        _ ->
            Result = case Cmd of
                status -> ok;
                off -> leave(manual, Site);
                Mode ->
                    case enter(#{mode => Mode, reason => Reason}, Site) of
                        ok -> await_ready(Timeout, Site);
                        Error -> Error
                    end
            end,
            case Result of
                ok -> status(Site);
                E -> E
            end
    end.

%% @doc Timeout is in milliseconds. A timeout does not release a manual hold.
-spec await_ready(Timeout, Context) -> result() when
    Timeout :: non_neg_integer(), Context :: site_context().
await_ready(Timeout, C) ->
    wait(erlang:monotonic_time(millisecond) + Timeout, C).

wait(Deadline, C) ->
    case state(C) of
        normal -> {error, cancelled};
        draining ->
            case erlang:monotonic_time(millisecond) >= Deadline of
                true -> {error, timeout};
                false -> timer:sleep(100), wait(Deadline, C)
            end;
        _ -> ok
    end.

%% An admitted task retains access to its final database updates while
%% draining. Nested calls in the same process share the outer lease.
-spec run(Kind, Fun, Context) -> Value | {error, maintenance} when
    Kind :: atom(), Fun :: fun(() -> Value), Context :: site_context(), Value :: term().
run(Kind, Fun, C) ->
    Site = site(C),
    case get({?MODULE, Site}) of
        true -> Fun();
        _ ->
            case whereis(name(Site)) of
                undefined ->
                    case is_read_only(Site) of
                        true -> {error, maintenance};
                        false -> Fun()
                    end;
                Pid ->
                    case gen_server:call(Pid, {admit, Kind}, infinity) of
                        {ok, Ref} ->
                            try scoped(Fun, Site)
                            after gen_server:cast(Pid, {done, Ref}) end;
                        denied -> {error, maintenance}
                    end
            end
    end.

%% Extend an admitted operation until an asynchronous backend calls back.
%% The reference is local to this supervisor generation.
delegate(Kind, C) ->
    delegate(Kind, undefined, C).

%% Monitor single-process work so an untrappable exit cannot stall draining.
delegate(Kind, Worker, C) ->
    Site = site(C),
    case get({?MODULE, Site}) of
        true -> call({delegate, Kind, Worker}, C);
        _ -> undefined
    end.

callback(undefined, _, Fun, C) -> run(callback, Fun, C);
callback(Ref, Final, Fun, C) ->
    case call({valid, Ref}, C) of
        true ->
            try scoped(Fun, site(C)) of
                Result ->
                    case Final of true -> call({finish, Ref}, C); false -> ok end,
                    Result
            catch Class:Reason:Stack ->
                call({finish, Ref}, C),
                erlang:raise(Class, Reason, Stack)
            end;
        false -> {error, stale_operation}
    end.

scoped(Fun, Site) ->
    Key = {?MODULE, Site},
    Old = put(Key, true),
    try Fun()
    after
        case Old of
            undefined -> erase(Key);
            _ -> put(Key, Old)
        end
    end.

%% Only the schema restore worker needs write access while offline.
restore(Fun, C) ->
    offline = state(C),
    scoped(Fun, site(C)).

database(Fun, Read, C) ->
    case run(database, fun() -> {result, Fun()} end, C) of
        {result, Value} -> Value;
        {error, maintenance} ->
            case z_sites_manager:get_site_status(C) of
                {ok, starting} -> Fun();
                _ -> Read()
            end
    end.

init(Site) ->
    S = load(Site),
    persistent_term:put({?MODULE, Site}, effective(S)),
    {ok, S}.

load(Site) ->
    Path = filename:join([z_config:get(data_dir), "maintenance", atom_to_list(Site) ++ ".state"]),
    Holds = case file:read_file(Path) of
        {error, enoent} -> #{};
        {ok, Bin} -> decode(Bin)
    end,
    #{site => Site, path => Path, holds => Holds, active => #{}}.

%% Keep the complete on-disk atom vocabulary here so safe decoding works
%% before optional modules load on a cold VM. Never log the session secret.
decode(Bin) ->
    try
        {1, H} = binary_to_term(Bin, [safe]),
        H = maps:with([manual, transfer], H),
        maps:foreach(fun(_, #{mode := Mode} = Hold) ->
            true = Mode =:= read_only orelse Mode =:= offline,
            Hold = maps:with([mode, since, reason, user_id, role, phase, private, mail, mail_source], Hold)
        end, H),
        H
    catch _:_ -> error(invalid_maintenance_state)
    end.

format_status(Status) ->
    maps:without([state, message, reason], Status).

handle_call({delegate, Kind, Worker}, _, #{active := Active} = S) ->
    Ref = case Worker of
        undefined -> make_ref();
        Pid when is_pid(Pid) -> monitor(process, Pid)
    end,
    {reply, Ref, S#{active => Active#{Ref => Kind}}};
handle_call({valid, Ref}, _, #{active := Active} = S) ->
    {reply, maps:is_key(Ref, Active), S};
handle_call({finish, Ref}, _, S) ->
    demonitor(Ref, [flush]),
    {reply, ok, done(Ref, S)};
handle_call({admit, Kind}, {Pid,_}, #{holds := H, active := A} = S) when map_size(H) =:= 0 ->
    Ref = monitor(process, Pid),
    {reply, {ok, Ref}, S#{active => A#{Ref => Kind}}};
handle_call({admit, _}, _, S) ->
    {reply, denied, S};
handle_call({hold, Key}, _, #{holds := H} = S) ->
    {reply, maps:get(Key, H, undefined), S};
handle_call(status, _, S) ->
    {reply, public_status(S), S};
handle_call({temporary, _}, _, #{holds := #{temporary := _}} = S) ->
    {reply, {error, busy}, S};
handle_call({temporary, Reason}, {Owner, _}, #{holds := H} = S) ->
    Ref = monitor(process, Owner),
    Hold = #{mode => read_only, reason => Reason, since => erlang:system_time(second)},
    H1 = H#{temporary => Hold},
    Next = prepare(H, H1, S#{holds => H1, temporary => {Owner, Ref}}),
    {reply, {ok, self()}, update(S, Next)};
handle_call(release_temporary, {Owner, _}, #{temporary := {Owner, Ref}} = S) ->
    demonitor(Ref, [flush]),
    {reply, ok, drop_temporary(S)};
handle_call(release_temporary, _, S) ->
    {reply, ok, S};
handle_call({change, Key, Old, New}, _, #{holds := H, path := Path} = S) ->
    case maps:get(Key, H, undefined) of
        Old ->
            H1 = case New of
                undefined -> maps:remove(Key, H);
                _ -> H#{Key => New}
            end,
            case save(Path, maps:remove(temporary, H1)) of
                ok ->
                    Next = prepare(H, H1, S#{holds => H1}),
                    {reply, ok, update(S, Next)};
                Error -> {reply, Error, S}
            end;
        _ -> {reply, {error, stale_operation}, S}
    end.

handle_cast({done, Ref}, S) ->
    demonitor(Ref, [flush]),
    {noreply, done(Ref, S)}.

handle_info({prepared, Ref}, #{preparing := Ref} = S) ->
    {noreply, done(Ref, maps:remove(preparing, S))};
handle_info({'DOWN', Ref, process, Owner, _}, #{temporary := {Owner, Ref}} = S) ->
    {noreply, drop_temporary(S)};
handle_info({'DOWN', Ref, process, _, _}, S) ->
    {noreply, done(Ref, S)};
handle_info(_, S) -> {noreply, S}.

drop_temporary(#{holds := H} = S) ->
    H1 = maps:remove(temporary, H),
    Next = prepare(H, H1, maps:remove(temporary, S#{holds => H1})),
    update(S, Next).

%% Never call observers from inside the admission server. An observer can
%% query status or read the database. Failure keeps the barrier closed.
prepare(_, Empty, #{preparing := Ref, active := A} = S) when map_size(Empty) =:= 0 ->
    maps:remove(preparing, S#{active => maps:remove(Ref, A)});
prepare(Old, New, #{site := Site, active := A} = S) when map_size(Old) =:= 0, map_size(New) > 0 ->
    case whereis(z_sites_manager) of
        undefined -> S;
        _ ->
            Parent = self(),
            Ref = make_ref(),
            spawn(fun() ->
                C = z_context:new(Site),
                true = observers_ready(z_notifier:map(#maintenance_prepare{}, C)),
                poll_observers(Parent, Ref, C)
            end),
            S#{preparing => Ref, active => A#{Ref => module_preparation}}
    end;
prepare(_, _, S) -> S.

poll_observers(Parent, Ref, C) ->
    case is_process_alive(Parent) andalso gen_server:call(Parent, {valid, Ref}) of
        false -> ok;
        true ->
            case observers_ready(z_notifier:map(#maintenance_status{}, C)) of
                true -> Parent ! {prepared, Ref};
                false -> timer:sleep(500), poll_observers(Parent, Ref, C)
            end
    end.

observers_ready(Results) ->
    lists:all(fun(R) -> R =:= ok orelse R =:= undefined end, Results).

done(Ref, #{active := A} = S) ->
    update(S, S#{active => maps:remove(Ref, A)}).

effective(#{holds := H}) when map_size(H) =:= 0 -> normal;
effective(#{active := A}) when map_size(A) > 0 -> draining;
effective(#{holds := H}) ->
    case lists:any(fun(#{mode := Mode}) -> Mode =:= offline end, maps:values(H)) of
        true -> offline;
        false -> read_only
    end.

update(Old, #{site := Site} = S) ->
    Mode = effective(S),
    case effective(Old) of
        Mode -> ok;
        Previous ->
            persistent_term:put({?MODULE, Site}, Mode),
            ?LOG_NOTICE(#{text => <<"Site maintenance changed">>, site => Site, state => Mode}),
            spawn(fun() ->
                C = z_context:new(Site),
                z_notifier:notify(#maintenance_changed{previous = Previous, state = Mode}, C)
            end)
    end,
    S.

save(Path, Holds) ->
    Tmp = unicode:characters_to_list(Path) ++ ".tmp",
    try
        ok = filelib:ensure_dir(Path),
        ok = file:write_file(Tmp, <<>>),
        ok = file:change_mode(Tmp, 8#600),
        ok = file:write_file(Tmp, term_to_binary({1, Holds}), [sync]),
        file:rename(Tmp, Path)
    catch error:{badmatch, {error, Reason}} -> {error, Reason}
    end.

public_status(#{holds := H, active := A} = S) ->
    Ops = maps:fold(fun(_, K, Acc) -> maps:update_with(K, fun(N) -> N+1 end, 1, Acc) end, #{}, A),
    Public = maps:map(fun(_, V) -> maps:with([mode, reason, role, phase, since, user_id], V) end, H),
    #{state => effective(S), holds => Public, active_operations => Ops}.
