%% @doc Local statistics count physical CAFS objects, not their logical references.
-module(m_filestore_stats_tests).
-include_lib("eunit/include/eunit.hrl").

local_files_test() ->
    Context = z_context:new(zotonic_site_testsandbox),
    Result = z_db:transaction(fun(Ctx) ->
        % Transaction-local tables keep the fixture independent of site contents.
        lists:foreach(fun(Sql) -> z_db:q(Sql, Ctx) end, [
            "create temporary table medium (filename text, size bigint, is_deletable_file boolean) on commit drop",
            "create temporary table filename_cafs (filename text, hash text) on commit drop",
            "create temporary table cafs (hash text, size bigint) on commit drop",
            "create temporary table filestore (path text, size bigint, is_local boolean,
                is_move_to_local boolean default false, is_deleted boolean default false) on commit drop",
            "create temporary table filestore_queue (id integer) on commit drop",
            "insert into medium values
                ('legacy', 10, true), ('remote', 20, true),
                ('shared-a', 30, true), ('shared-b', 30, true),
                ('remote-cafs', 40, true), ('external', 100, false), ('', 100, true)",
            "insert into cafs values (repeat('a',64), 30), (repeat('b',64), 40),
                (repeat('c',64), 50)",
            "insert into filename_cafs values ('shared-a', repeat('a',64)),
                ('shared-b', repeat('a',64)), ('remote-cafs', repeat('b',64))",
            "insert into filestore (path, size, is_local) values ('archive/remote', 20, false),
                ('archive/cafs/sha256/aa/aa/' || repeat('a',64), 30, true),
                ('archive/cafs/sha256/bb/bb/' || repeat('b',64), 40, false)"
        ]),
        Stats = m_filestore:stats(Ctx),
        % Legacy file + shared CAFS original + CAFS preview without a medium.
        ?assertEqual(3, maps:get(local, Stats)),
        ?assertEqual(90, maps:get(local_size, Stats)),
        ?assertEqual(5, maps:get(archived, Stats)),
        ?assertEqual(130, maps:get(archive_size, Stats)),
        ?assertEqual(3, maps:get(cloud, Stats)),
        ?assertEqual(90, maps:get(cloud_size, Stats)),
        z_db:q("update filestore set is_local = true", Ctx),
        LocalStats = m_filestore:stats(Ctx),
        ?assertEqual(5, maps:get(local, LocalStats)),
        ?assertEqual(150, maps:get(local_size, LocalStats)),
        {rollback, checked}
    end, Context),
    ?assertEqual({rollback, checked}, Result).
