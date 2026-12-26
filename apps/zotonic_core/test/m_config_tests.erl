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

%% Only the delayed reader uses this driver. Release the pool slot before
%% waiting for the writer so the test does not depend on pool capacity.
pool_get_connection(C) -> z_db_pgsql:pool_get_connection(C).
equery(Pid, Sql, Args, Timeout) -> z_db_pgsql:equery(Pid, Sql, Args, Timeout).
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
