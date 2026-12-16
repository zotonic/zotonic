%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test dashboard schema upgrades without replacing the test site tables.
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

-module(admin_dashboard_upgrade_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

upgrade_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Context = z_context:new(zotonic_site_testsandbox),
    Result = z_db:transaction(fun(C) ->
        [] = z_db:q("create schema dashboard_upgrade_test", C),
        _ = z_db:q1("select set_config('search_path',
            'dashboard_upgrade_test,' || current_setting('search_path'), true)", C),
        %% Version 3 already has admin notes and resources. Keep using those.
        #datamodel{} = mod_admin:manage_schema({upgrade, 4}, C),
        1 = z_db:q("insert into admin_pin(scope, rsc_id) values ('site', 1)", C),
        [#datamodel{} = mod_admin:manage_schema({upgrade, V}, C) || V <- [5, 6, 7]],
        ?assertEqual(1, z_db:q1("select rsc_id from dashboard_upgrade_test.admin_pin", C)),
        ?assertEqual(4, z_db:q1("select count(*) from pg_tables
            where schemaname = 'dashboard_upgrade_test' and tablename in
            ('admin_dashboard', 'admin_dashboard_default', 'admin_pin', 'admin_saved_search')", C)),
        throw({rollback, checked})
    end, Context),
    ?assertEqual({rollback, checked}, Result).
