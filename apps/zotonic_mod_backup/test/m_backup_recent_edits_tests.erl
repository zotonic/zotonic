%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test recent edits from the backup revision log.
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

-module(m_backup_recent_edits_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

recent_edits_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anon = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    ?assertEqual({error, eacces}, m_backup_revision:m_get([<<"recent_edits">>], undefined, Anon)),
    Admin = z_acl:logon(1, Anon),
    Result = z_db:transaction(fun(C) ->
        {ok, A} = m_rsc:insert(#{<<"category_id">> => text, <<"title">> => <<"First page">>}, C),
        {ok, B} = m_rsc:insert(#{<<"category_id">> => text, <<"title">> => <<"Second page">>}, C),
        {ok, Editor} = m_rsc:insert(#{<<"category_id">> => person}, C),
        1 = z_db:q("update rsc set modified = now() + interval '1 day' where id = $1", [B], C),
        %% Use explicit timestamps, as all writes in a transaction share now().
        5 = z_db:q("insert into backup_revision (user_id, rsc_id, type, created, data_type, data) values
            ($1, $2, 'P', '2024-01-01 UTC', 'erlang', $4),
            ($1, $3, 'P', '2024-01-02 UTC', 'erlang', $4),
            ($1, $2, 'P', '2024-01-03 UTC', 'erlang', $4),
            (1,  $3, 'P', '2024-01-04 UTC', 'erlang', $4),
            ($1, $3, 'D', '2024-01-05 UTC', 'erlang', $4)",
            [Editor, A, B, term_to_binary(#{})], C),
        User = C#context{user_id = Editor, acl = admin},
        {ok, {#{ids := Ids, dates := Dates}, []}} =
            m_backup_revision:m_get([<<"recent_edits">>], undefined, User),
        ?assertEqual([A, B], Ids),
        ?assertEqual({{2024,1,2},{0,0,0}}, maps:get(B, Dates)),
        Args = [{<<"qedited_by_me">>, <<"1">>}, {<<"qcat">>, <<"text">>}],
        #search_result{result = Pages} = z_search:search_pager({query, [
            {qargs, true}, {is_published, all}, {zsort, <<"-modified">>}
        ]}, 1, 5, z_context:set_q_all(Args, User)),
        ?assertEqual(Ids, Pages),
        Sorted = Args ++ [{<<"qsort">>, <<"-id">>}],
        #search_result{result = ById} = z_search:search_pager({query, [
            {qargs, true}, {is_published, all}, {zsort, <<"-modified">>}
        ]}, 1, 5, z_context:set_q_all(Sorted, User)),
        ?assertEqual([B, A], ById),
        {Out, _} = z_template:render_to_iolist("_admin_dashboard_recent_work.tpl", [], User),
        Html = iolist_to_binary(Out),
        ?assertNotEqual(nomatch, binary:match(Html, <<"qedited_by_me=1">>)),
        ?assertNotEqual(nomatch, binary:match(Html, <<"2 Jan 2024">>)),
        {Limited, _} = z_template:render_to_iolist("_admin_dashboard_recent_work.tpl",
            [{panel, #{pagelen => 1}}], User),
        ?assertEqual(1, length(binary:matches(iolist_to_binary(Limited), <<"data-href=">>))),
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

recent_revisions_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anon = z_context:new(zotonic_site_testsandbox),
    ?assertEqual({ok, {[], []}}, m_backup_revision:m_get([<<"recent">>, 1], undefined, Anon)),
    Admin = z_context:set_csp_nonce(z_acl:logon(1, Anon)),
    Result = z_db:transaction(fun(C) ->
        {ok, Id} = m_rsc:insert(#{<<"category_id">> => text}, C),
        6 = z_db:q("insert into backup_revision (user_id, rsc_id, type, created, data_type, data)
            select 1, $1, 'P', now(), 'erlang', $2 from generate_series(1, 6)",
            [Id, term_to_binary(#{})], C),
        {ok, {Latest, []}} = m_backup_revision:m_get([<<"recent">>, Id], undefined, C),
        {ok, {All, []}} = m_backup_revision:m_get([<<"list">>, Id], undefined, C),
        ?assert(length(All) >= 6),
        ?assertEqual(lists:sublist(All, 5), Latest),
        {Out, _} = z_template:render_to_iolist("_admin_edit_recent_revisions.tpl", [{id, Id}], C),
        ?assertEqual(5, length(binary:matches(iolist_to_binary(Out), <<"revision=">>))),
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).
