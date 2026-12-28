%% @hidden

-module(m_config_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([pool_get_connection/1, pool_return_connection/2, equery/4]).

set_default_value_sets_missing_value_test() ->
    Context = test_context(),
    Module = codex_m_config_tests,
    Key = default_value_missing,
    ok = m_config:delete(Module, Key, Context),
    try
        ?assertEqual(undefined, m_config:get_value(Module, Key, Context)),
        ok = m_config:set_default_value(Module, Key, <<"first">>, Context),
        ?assertEqual(<<"first">>, m_config:get_value(Module, Key, Context))
    after
        ok = m_config:delete(Module, Key, Context)
    end.

set_default_value_keeps_existing_value_test() ->
    Context = test_context(),
    Module = codex_m_config_tests,
    Key = default_value_existing,
    ok = m_config:delete(Module, Key, Context),
    try
        ok = m_config:set_value(Module, Key, <<"existing">>, Context),
        ok = m_config:set_default_value(Module, Key, <<"replacement">>, Context),
        ?assertEqual(<<"existing">>, m_config:get_value(Module, Key, Context))
    after
        ok = m_config:delete(Module, Key, Context)
    end.

set_default_prop_sets_missing_prop_test() ->
    Context = test_context(),
    Module = codex_m_config_tests,
    Key = default_prop_missing,
    Prop = list,
    ok = m_config:delete(Module, Key, Context),
    try
        ?assertEqual(undefined, m_config:get_prop(Module, Key, Prop, Context)),
        ok = m_config:set_default_prop(Module, Key, Prop, [ en, nl ], Context),
        ?assertEqual([ en, nl ], m_config:get_prop(Module, Key, Prop, Context))
    after
        ok = m_config:delete(Module, Key, Context)
    end.

set_default_prop_keeps_existing_prop_test() ->
    Context = test_context(),
    Module = codex_m_config_tests,
    Key = default_prop_existing,
    Prop = list,
    ok = m_config:delete(Module, Key, Context),
    try
        ok = m_config:set_prop(Module, Key, Prop, [ en ], Context),
        ok = m_config:set_default_prop(Module, Key, Prop, [ en, nl ], Context),
        ?assertEqual([ en ], m_config:get_prop(Module, Key, Prop, Context))
    after
        ok = m_config:delete(Module, Key, Context)
    end.

test_context() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    z_context:new(zotonic_site_testsandbox).

%% Both processes use the same cache and separate database connections.
transaction_visibility_test() ->
    with_cache(fun(C) ->
        lists:foreach(fun(Outcome) ->
            ok = m_config:set_value(?MODULE, visibility, <<"before">>, C),
            ok = m_config:set_value(?MODULE, removed, <<"present">>, C),
            ?assertEqual(<<"before">>, read(visibility, C)),
            ok = z_depcache:set(config_dependent, old, 60, [config], C),
            Result = z_db:transaction(fun(Tx) ->
                ok = m_config:set_value(?MODULE, visibility, <<"after">>, Tx),
                ok = z_db:transaction(fun(Nested) ->
                    ok = m_config:set_prop(?MODULE, visibility, list, [en], Nested),
                    ok = m_config:delete(?MODULE, removed, Nested)
                end, Tx),
                ?assertEqual(<<"after">>, read(visibility, Tx)),
                ?assertEqual([en], m_config:get_prop(?MODULE, visibility, list, Tx)),
                ?assertEqual(undefined, read(removed, Tx)),
                ?assertEqual(undefined, proplists:get_value(removed, m_config:get(?MODULE, Tx))),
                ?assertEqual(<<"after">>, snapshot_value(visibility, Tx)),
                ?assertEqual({ok, old}, z_depcache:get(config_dependent, C)),
                ?assertEqual({<<"before">>, <<"present">>}, outside_read(C)),
                Outcome
            end, C),
            ?assertEqual(Outcome, Result),
            case Outcome of
                {rollback, cancelled} ->
                    ?assertEqual({ok, old}, z_depcache:get(config_dependent, C)),
                    ?assertEqual(undefined, m_config:get_prop(?MODULE, visibility, list, C)),
                    ?assertEqual({<<"before">>, <<"present">>}, outside_read(C));
                ok ->
                    ?assertEqual(undefined, z_depcache:get(config_dependent, C)),
                    ?assertEqual([en], m_config:get_prop(?MODULE, visibility, list, C)),
                    ?assertEqual({<<"after">>, undefined}, outside_read(C))
            end
        end, [{rollback, cancelled}, ok])
    end).

outside_read(C) ->
    Parent = self(),
    Pid = spawn_link(fun() -> Parent ! {self(), read(visibility, C), read(removed, C)} end),
    receive {Pid, Value, Removed} -> {Value, Removed}
    after 2000 -> error(reader_timeout)
    end.

%% Count real SELECTs through a driver on just the reader context. Writes
%% use the original context and the same transaction connection.
transaction_cache_test() ->
    with_cache(fun(C) ->
        ok = m_config:set_value(?MODULE, visibility, <<"before">>, C),
        ok = m_config:set_value(?MODULE, delayed, <<"unchanged">>, C),
        ?assertEqual(<<"before">>, read(visibility, C)),
        Result = z_db:transaction(fun(Tx) ->
            Reader = Tx#context{db = {z_context:db_pool(Tx), ?MODULE}},
            ?assertEqual(<<"before">>, read(visibility, Reader)),
            ?assertEqual(<<"before">>, snapshot_value(visibility, Reader)),
            ?assert(is_list(m_config:get(?MODULE, Reader))),
            ?assertEqual(0, query_count()),
            ok = z_db:transaction(fun(Nested) ->
                m_config:set_value(?MODULE, visibility, <<"changed">>, Nested)
            end, Tx),
            ?assertEqual(<<"unchanged">>, read(delayed, Reader)),
            ?assertEqual(undefined, read(removed, Reader)),
            ?assertEqual(0, query_count()),
            ?assertEqual(<<"changed">>, read(visibility, Reader)),
            ?assertEqual(<<"changed">>, snapshot_value(visibility, Reader)),
            Row = proplists:get_value(visibility, m_config:get(?MODULE, Reader)),
            ?assertEqual(<<"changed">>, proplists:get_value(value, Row)),
            ?assertEqual(3, query_count()),
            ?assertEqual(<<"unchanged">>, read(delayed, m_config:uncached(Reader))),
            ?assertEqual(1, query_count()),
            %% A cold cache must stay cold until a committed reader refills it.
            ok = z_depcache:flush(config, C),
            ?assertEqual(<<"unchanged">>, read(delayed, Reader)),
            ?assertEqual(1, query_count()),
            ?assertEqual(undefined, z_depcache:get(config_generation, C)),
            ?assertEqual(<<"unchanged">>, read(delayed, C)),
            %% Bulk SQL invalidates every scope, even after further model writes.
            z_db:q("update config set value='bulk' where module=$1 and key='delayed'", [?MODULE], Tx),
            ok = z_db:flush_on_commit(config, Tx),
            ok = m_config:delete(?MODULE, visibility, Tx),
            ?assertEqual(<<"bulk">>, read(delayed, Reader)),
            ?assertEqual(undefined, read(visibility, Reader)),
            ?assertEqual(2, query_count()),
            {rollback, checked}
        end, C),
        ?assertEqual({rollback, checked}, Result),
        ?assertEqual(<<"unchanged">>, read(delayed, C))
    end).

query_count() ->
    receive config_query -> 1 + query_count() after 0 -> 0 end.

%% A failed read must neither cache an empty table nor persist a derived default.
failed_read_test() ->
    with_cache(fun(C) ->
        ok = m_config:set_value(?MODULE, delayed, <<"present">>, C),
        Reader = C#context{db = {z_context:db_pool(C), ?MODULE}},
        lists:foreach(fun(Failure) ->
            ok = z_depcache:flush(config, C),
            Failed = z_context:set(test_reader, Failure, Reader),
            ?assertEqual(undefined, derived_value(Failed)),
            ?assertEqual(<<"present">>, derived_value(C)),
            ?assertEqual(<<"present">>, read(delayed, C))
        end, [pool_full, query_error])
    end).

derived_value(C) ->
    m_config:memo(fun() -> read(delayed, C) end, test_derived, 60, C).

%% Check both a cold and a warm derived cache. Roll back all changes to the
%% sandbox languages and verify the result from a different process.
language_rollback_test() ->
    with_cache(fun(C) ->
        Before = z_language:acceptable_languages_map(C),
        Code = case maps:is_key(<<"nl">>, Before) of true -> en; false -> nl end,
        lists:foreach(fun(Warm) ->
            ok = z_depcache:flush(config, C),
            case Warm of
                true -> ?assertEqual(Before, z_language:acceptable_languages_map(C));
                false -> ok
            end,
            Result = z_db:transaction(fun(Tx) ->
                ok = z_language:set_language_config([{Code, true}, {fr, editable}], Tx),
                ?assertEqual([Code], z_language:enabled_languages(Tx)),
                ?assertEqual([Code, fr], z_language:editable_languages(Tx)),
                Map = z_language:acceptable_languages_map(Tx),
                ?assert(maps:is_key(atom_to_binary(Code), Map)),
                ?assertNotEqual(Before, Map),
                {rollback, checked}
            end, C),
            ?assertEqual({rollback, checked}, Result),
            Parent = self(),
            Pid = spawn_link(fun() -> Parent ! {self(), z_language:acceptable_languages_map(C)} end),
            receive {Pid, After} -> ?assertEqual(Before, After)
            after 2000 -> error(reader_timeout)
            end
        end, [false, true])
    end).

%% Stop a real cache miss between SELECT and publication. The old reader
%% can return the original snapshot, but must never overwrite the new one.
late_refill_test() ->
    with_cache(fun(C) ->
        ok = m_config:set_value(?MODULE, delayed, <<"old">>, C),
        Parent = self(),
        ReaderCtx = z_context:set(test_reader, Parent, C#context{db = {z_context:db_pool(C), ?MODULE}}),
        Pid = spawn_link(fun() -> Parent ! {self(), snapshot_value(delayed, ReaderCtx)} end),
        receive {Pid, selected} -> ok after 2000 -> error(query_timeout) end,
        try
            ok = m_config:set_value(?MODULE, delayed, <<"new">>, C),
            ?assertEqual(<<"new">>, read(delayed, C))
        after
            Pid ! resume
        end,
        receive {Pid, Old} -> ?assertEqual(<<"old">>, Old) after 2000 -> error(reader_timeout) end,
        ?assertEqual(<<"new">>, read(delayed, C)),
        ?assertEqual(<<"new">>, snapshot_value(delayed, C))
    end).

%% Instrument reads on the test connection. Release the pool slot before
%% waiting for the writer so the test does not depend on pool capacity.
pool_get_connection(C) ->
    case z_context:get(test_reader, C) of
        pool_full -> {error, full};
        query_error -> {ok, self()};
        _ -> z_db_pgsql:pool_get_connection(C)
    end.
equery(Pid, _, _, _) when Pid =:= self() ->
    error(transient_query_failure);
equery(Pid, Sql, Args, Timeout) ->
    self() ! config_query,
    z_db_pgsql:equery(Pid, Sql, Args, Timeout).
pool_return_connection(Pid, _) when Pid =:= self() -> ok;
pool_return_connection(Pid, C) ->
    ok = z_db_pgsql:pool_return_connection(Pid, C),
    z_context:get(test_reader, C) ! {self(), selected},
    receive resume -> ok after 3000 -> error(writer_timeout) end.

read(Key, C) ->
    m_config:get_value(?MODULE, Key, C).

snapshot_value(Key, C) ->
    Keys = proplists:get_value(?MODULE, m_config:all(C), []),
    proplists:get_value(value, proplists:get_value(Key, Keys, [])).

with_cache(Fun) ->
    Site = test_context(),
    {ok, Cache} = depcache:start_link([]),
    C = Site#context{depcache = Cache},
    try
        Fun(C)
    after
        gen_server:stop(Cache),
        lists:foreach(fun(Key) -> m_config:delete(?MODULE, Key, Site) end, [visibility, removed, delayed])
    end.
