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
         run/3, database/3, restore/2, delegate/2, delegate/3, handoff/3, callback/4,
         hold/2, change/4, cli/4]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, format_status/1]).

-type site_context() :: atom() | z:context().
-type mode() :: normal | draining | read_only | offline.
-type result() :: ok | {error, term()}.

-spec start_link(Site) -> gen_server:start_ret() when Site :: atom().
start_link(Site) ->
    %% The site supervisor owns the table. Already admitted HTTP workers
    %% can outlive a restart of the maintenance server.
    Table = case persistent_term:get({?MODULE, admission, Site}, undefined) of
        {T, _} ->
            case ets:info(T, owner) of
                undefined -> new_table();
                _ -> T
            end;
        undefined -> new_table()
    end,
    gen_server:start_link({local, name(Site)}, ?MODULE, {Site, Table}, []).

new_table() ->
    ets:new(?MODULE, [set, public, {write_concurrency, auto}, {read_concurrency, true}]).

name(Site) -> z_utils:name_for_site(?MODULE, Site).
site(#context{site = Site}) -> Site;
site(Site) -> Site.

-spec state(SiteOrContext) -> mode() when SiteOrContext :: site_context().
state(SiteOrContext) -> persistent_term:get({?MODULE, site(SiteOrContext)}, normal).

-spec is_read_only(SiteOrContext) -> boolean() when SiteOrContext :: site_context().
is_read_only(SiteOrContext) -> state(SiteOrContext) =/= normal.

-spec is_offline(SiteOrContext) -> boolean() when SiteOrContext :: site_context().
is_offline(SiteOrContext) -> state(SiteOrContext) =:= offline.

%% @doc Public status never includes a peer's transfer capability.
-spec status(SiteOrContext) -> map() when SiteOrContext :: site_context().
status(SiteOrContext) -> call(status, SiteOrContext).

hold(Key, SiteOrContext) -> call({hold, Key}, SiteOrContext).

%% @doc Pause writes for the lifetime of the calling process. Only durable
%% holds are saved when an operator changes manual maintenance meanwhile.
%% The caller must stop its work if the maintenance server goes down.
-spec temporary_read_only(Reason, SiteOrContext) -> {ok, reference()} | {error, busy} when
    Reason :: binary(), SiteOrContext :: site_context().
temporary_read_only(Reason, SiteOrContext) ->
    case call({temporary, Reason}, SiteOrContext) of
        {ok, Pid} -> {ok, monitor(process, Pid)};
        Error -> Error
    end.

%% @doc End the caller's pause early, e.g. to report a refused operation.
-spec release_temporary(SiteOrContext) -> ok when SiteOrContext :: site_context().
release_temporary(SiteOrContext) ->
    call(release_temporary, SiteOrContext).

%% Compare-and-swap prevents a stale completion from releasing a newer move.
-spec change(Key, Old, New, SiteOrContext) -> result() when
    Key :: manual | transfer, Old :: map() | undefined, New :: map() | undefined,
    SiteOrContext :: site_context().
change(Key, Old, New, SiteOrContext) ->
    call({change, Key, Old, New}, SiteOrContext).

call(Request, SiteOrContext) ->
    gen_server:call(name(site(SiteOrContext)), Request, infinity).

-spec enter(Options, SiteOrContext) -> result() when Options :: map(), SiteOrContext :: site_context().
enter(#{mode := Mode} = Options, SiteOrContext) when Mode =:= read_only; Mode =:= offline ->
    change(manual, hold(manual, SiteOrContext), Options#{since => erlang:system_time(second)}, SiteOrContext).

-spec leave(manual, SiteOrContext) -> result() when SiteOrContext :: site_context().
leave(manual, SiteOrContext) ->
    change(manual, hold(manual, SiteOrContext), undefined, SiteOrContext).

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
-spec await_ready(Timeout, SiteOrContext) -> result() when
    Timeout :: non_neg_integer(), SiteOrContext :: site_context().
await_ready(Timeout, SiteOrContext) ->
    wait(erlang:monotonic_time(millisecond) + Timeout, SiteOrContext).

wait(Deadline, SiteOrContext) ->
    case state(SiteOrContext) of
        normal -> {error, cancelled};
        draining ->
            case erlang:monotonic_time(millisecond) >= Deadline of
                true -> {error, timeout};
                false -> timer:sleep(100), wait(Deadline, SiteOrContext)
            end;
        _ -> ok
    end.

%% An admitted task retains access to its final database updates while
%% draining. Nested calls in the same process share the outer lease.
-spec run(Kind, Fun, SiteOrContext) -> Value | {error, maintenance} when
    Kind :: atom(), Fun :: fun(() -> Value), SiteOrContext :: site_context(), Value :: term().
run(Kind, Fun, SiteOrContext) ->
    run(Kind, Fun, undefined, SiteOrContext).

%% Choose the database fallback on denial only. A successful operation
%% can itself return {error, maintenance} or any other term unchanged.
-spec database(Fun, Read, SiteOrContext) -> term() when
    Fun :: fun(() -> term()), Read :: fun(() -> term()), SiteOrContext :: site_context().
database(Fun, Read, SiteOrContext) ->
    run(database, Fun, Read, SiteOrContext).

run(Kind, Fun, Read, SiteOrContext) ->
    Key = {?MODULE, site(SiteOrContext)},
    case get(Key) of
        true -> Fun();
        _ ->
            case acquire(Kind, Key) of
                denied -> denied(Read, Fun, SiteOrContext);
                standalone -> Fun();
                Table ->
                    try scoped(Fun, Key)
                    after unregister_operation(Table) end
            end
    end.

denied(undefined, _, _) ->
    {error, maintenance};
denied(Read, Fun, SiteOrContext) ->
    case z_sites_manager:get_site_status(SiteOrContext) of
        {ok, starting} -> Fun();
        _ -> Read()
    end.

%% Keep rejected requests out of the table while draining. Reuse the
%% process dictionary key for both reads of the site's persistent mode.
acquire(Kind, {?MODULE, Site} = Key) ->
    case persistent_term:get(Key, normal) of
        normal ->
            case persistent_term:get({?MODULE, admission, Site}, undefined) of
                undefined -> standalone;
                {Table, Server} -> register_operation(Table, Server, Kind, Key)
            end;
        _ -> denied
    end.

%% Publish before rechecking the gate. Either the drain sees our row,
%% or we see the closed gate and remove the row before running Read.
register_operation(Table, Server, Kind, Key) ->
    case insert_operation(Table, Kind) of
        true ->
            case persistent_term:get(Key, normal) =:= normal andalso is_process_alive(Server) of
                true -> Table;
                false ->
                    unregister_operation(Table),
                    denied
            end;
        false -> denied
    end.

%% A site supervisor can disappear between reading its table identifier
%% and using it. Fail closed on entry and preserve the result on exit.
insert_operation(Table, Kind) ->
    try ets:insert(Table, {self(), Kind})
    catch error:badarg -> false end.

unregister_operation(Table) ->
    try ets:delete(Table, self())
    catch error:badarg -> ok end.

%% Extend an admitted operation until an asynchronous backend calls back.
%% Tickets belong to the site supervisor, just like synchronous admissions.
delegate(Kind, SiteOrContext) ->
    delegate(Kind, undefined, SiteOrContext).

%% Monitor single-process work so an untrappable exit cannot stall draining.
delegate(Kind, Worker, SiteOrContext) ->
    Site = site(SiteOrContext),
    case get({?MODULE, Site}) of
        true -> call({delegate, Kind, Worker}, SiteOrContext);
        _ -> undefined
    end.

%% The submitting process owns the ticket until the queue returns a PID.
%% A fast worker may already have completed its final callback.
-spec handoff(Ticket, Worker, SiteOrContext) -> ok when
    Ticket :: reference() | undefined, Worker :: pid(), SiteOrContext :: site_context().
handoff(undefined, _, _) -> ok;
handoff(Ref, Worker, SiteOrContext) when is_pid(Worker) ->
    call({handoff, Ref, Worker}, SiteOrContext).

callback(undefined, _, Fun, SiteOrContext) -> run(callback, Fun, SiteOrContext);
callback(Ref, Final, Fun, SiteOrContext) ->
    case call({valid, Ref}, SiteOrContext) of
        true ->
            try scoped(Fun, {?MODULE, site(SiteOrContext)}) of
                Result ->
                    case Final of true -> call({finish, Ref}, SiteOrContext); false -> ok end,
                    Result
            catch Class:Reason:Stack ->
                call({finish, Ref}, SiteOrContext),
                erlang:raise(Class, Reason, Stack)
            end;
        false -> {error, stale_operation}
    end.

scoped(Fun, Key) ->
    Old = put(Key, true),
    try Fun()
    after
        case Old of
            undefined -> erase(Key);
            _ -> put(Key, Old)
        end
    end.

%% Only the schema restore worker needs write access while offline.
restore(Fun, Context) ->
    offline = state(Context),
    scoped(Fun, {?MODULE, site(Context)}).

init({Site, Table}) ->
    Previous = state(Site),
    persistent_term:put({?MODULE, Site}, draining),
    S = restore_tickets((load(Site))#{table => Table, monitors => #{}}),
    %% A replacement server must repeat unfinished observer preparation.
    S1 = case Previous of
        draining -> prepare(#{}, maps:get(holds, S), S);
        _ -> start_drain(S)
    end,
    persistent_term:put({?MODULE, admission, Site}, {Table, self()}),
    persistent_term:put({?MODULE, Site}, effective(S1)),
    schedule_cleanup(),
    {ok, S1}.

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

%% Keep ticket identities stable when the server restarts. Monitor
%% references are local to the current server and are always rebuilt.
restore_tickets(#{table := Table} = S) ->
    lists:foldl(fun track_ticket/2, S, ets:match_object(Table, {'_', '_', '_'})).

track_ticket({Ref, Kind, Worker}, #{active := Active, monitors := Monitors} = S) ->
    S1 = S#{active => Active#{Ref => Kind}},
    case Worker of
        undefined -> S1;
        Pid when is_pid(Pid) ->
            Monitor = monitor(process, Pid, [{tag, {worker_down, Ref}}]),
            S1#{monitors => Monitors#{Ref => Monitor}}
    end.

finish_ticket(Ref, #{table := Table, monitors := Monitors} = S) ->
    ets:delete(Table, Ref),
    case maps:take(Ref, Monitors) of
        {Monitor, Rest} ->
            demonitor(Monitor, [flush]),
            done(Ref, S#{monitors => Rest});
        error -> done(Ref, S)
    end.

handle_call({delegate, Kind, Worker}, _, #{table := Table} = S) ->
    Ref = make_ref(),
    Ticket = {Ref, Kind, Worker},
    true = ets:insert(Table, Ticket),
    {reply, Ref, track_ticket(Ticket, S)};
handle_call({handoff, Ref, Worker}, {Owner, _}, #{table := Table, monitors := Monitors} = S) ->
    case ets:lookup(Table, Ref) of
        [{Ref, Kind, Owner}] ->
            Ticket = {Ref, Kind, Worker},
            true = ets:insert(Table, Ticket),
            demonitor(maps:get(Ref, Monitors), [flush]),
            {reply, ok, track_ticket(Ticket, S)};
        _ -> {reply, ok, S}
    end;
handle_call({valid, Ref}, _, #{active := Active} = S) ->
    {reply, maps:is_key(Ref, Active), S};
handle_call({finish, Ref}, _, S) ->
    {reply, ok, finish_ticket(Ref, S)};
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

handle_cast(_, S) ->
    {noreply, S}.

handle_info(cleanup, #{table := Table} = S) ->
    _ = registrations(Table),
    schedule_cleanup(),
    {noreply, S};
handle_info({timeout, Ref, drain}, #{drain := Ref} = S) ->
    {noreply, update(S, start_drain(maps:remove(drain, S)))};

handle_info({prepared, Ref}, #{preparing := Ref} = S) ->
    {noreply, done(Ref, maps:remove(preparing, S))};
handle_info({'DOWN', Ref, process, Owner, _}, #{temporary := {Owner, Ref}} = S) ->
    {noreply, drop_temporary(S)};
handle_info({{worker_down, Ref}, Monitor, process, _, _}, #{monitors := Monitors} = S) ->
    case maps:get(Ref, Monitors, undefined) of
        Monitor -> {noreply, finish_ticket(Ref, S)};
        _ -> {noreply, S}
    end;
handle_info(_, S) -> {noreply, S}.

drop_temporary(#{holds := H} = S) ->
    H1 = maps:remove(temporary, H),
    Next = prepare(H, H1, maps:remove(temporary, S#{holds => H1})),
    update(S, Next).

%% Never call observers from inside the admission server. An observer can
%% query status or read the database. Failure keeps the barrier closed.
prepare(_, Empty, #{active := A} = S) when map_size(Empty) =:= 0 ->
    case maps:find(drain, S) of
        {ok, Timer} -> erlang:cancel_timer(Timer);
        error -> ok
    end,
    A1 = maps:remove(maps:get(preparing, S, undefined), A),
    maps:without([drain, preparing], S#{active => A1});
prepare(Old, New, #{site := Site, active := A} = S) when map_size(Old) =:= 0, map_size(New) > 0 ->
    %% Close admission before looking at ETS, even when there are no
    %% module observers. Keep the gate closed across overlapping holds.
    persistent_term:put({?MODULE, Site}, draining),
    S1 = start_drain(S),
    case whereis(z_sites_manager) of
        undefined -> S1;
        _ ->
            Parent = self(),
            Ref = make_ref(),
            spawn(fun() ->
                Context = z_context:new(Site),
                true = observers_ready(z_notifier:map(#maintenance_prepare{}, Context)),
                poll_observers(Parent, Ref, Context)
            end),
            S1#{preparing => Ref, active => A#{Ref => module_preparation}}
    end;
prepare(_, _, S) -> S.

%% The common case needs no completion messages or monitors. Poll only
%% while draining. A process can finish its work without exiting.
start_drain(#{holds := H, table := Table} = S) ->
    case map_size(H) > 0 andalso registrations(Table) =/= [] of
        true -> S#{drain => erlang:start_timer(25, self(), drain)};
        false -> S
    end.

%% An untrappable exit skips the after clause. Also reap these rows on
%% normal sites that might go months without entering maintenance.
schedule_cleanup() ->
    erlang:send_after(timer:minutes(1), self(), cleanup).

registrations(Table) ->
    lists:filter(fun({Pid, _} = Row) ->
        case is_process_alive(Pid) of
            true -> true;
            false -> ets:delete_object(Table, Row), false
        end
    end, ets:match_object(Table, {'_', '_'})).

poll_observers(Parent, Ref, Context) ->
    case is_process_alive(Parent) andalso gen_server:call(Parent, {valid, Ref}) of
        false -> ok;
        true ->
            case observers_ready(z_notifier:map(#maintenance_status{}, Context)) of
                true -> Parent ! {prepared, Ref};
                false -> timer:sleep(500), poll_observers(Parent, Ref, Context)
            end
    end.

observers_ready(Results) ->
    lists:all(fun(R) -> R =:= ok orelse R =:= undefined end, Results).

done(Ref, #{active := A} = S) ->
    update(S, S#{active => maps:remove(Ref, A)}).

effective(#{holds := H}) when map_size(H) =:= 0 -> normal;
effective(#{drain := _}) -> draining;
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
                Context = z_context:new(Site),
                z_notifier:notify(#maintenance_changed{previous = Previous, state = Mode}, Context)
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
    Rows = case maps:find(table, S) of
        {ok, Table} -> registrations(Table);
        error -> []
    end,
    Ops = lists:foldl(fun({_, K}, Acc) ->
        maps:update_with(K, fun(N) -> N+1 end, 1, Acc)
    end, #{}, Rows ++ maps:to_list(A)),
    Public = maps:map(fun(_, V) -> maps:with([mode, reason, role, phase, since, user_id], V) end, H),
    #{state => effective(S), holds => Public, active_operations => Ops}.
