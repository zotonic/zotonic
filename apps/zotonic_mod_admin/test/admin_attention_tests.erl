%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test dashboard work lists, counts and permissions.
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

-module(admin_attention_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([contribute/3, allowed/2]).

attention_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anonymous = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    ?assertEqual({error, eacces}, m_admin_attention:m_get([<<"items">>], undefined, Anonymous)),
    Admin = z_acl:logon(1, Anonymous),
    Result = z_db:transaction(fun(C) ->
        Before = items(C),
        Tomorrow = z_datetime:next_day(calendar:universal_time()),
        Draft = page(#{<<"is_published">> => false}, C),
        Scheduled = page(#{<<"publication_start">> => Tomorrow}, C),
        Yesterday = z_datetime:prev_day(calendar:universal_time()),
        Expiring = page(#{<<"publication_start">> => Yesterday, <<"publication_end">> => Tomorrow}, C),
        page(#{<<"publication_start">> => z_datetime:prev_day(Yesterday), <<"publication_end">> => Yesterday}, C),
        1 = z_db:q("insert into mailinglist_run (page_id, mailinglist_id, status)
                    values ($1, $2, 'failed')", [Draft, Scheduled], C),
        1 = z_db:q("insert into medium (id, mime, preview_filename)
                    values ($1, 'video/mp4', 'lib/images/broken.png')", [Draft], C),
        After = items(C),
        ?assertEqual(matches(<<"status=failed">>, Before) + 1, matches(<<"status=failed">>, After)),
        ?assertEqual(matches(<<"qfailed_video=1">>, Before) + 1, matches(<<"qfailed_video=1">>, After)),
        check_hidden(Draft, Scheduled, C),
        lists:foreach(fun({Filter, Id}) ->
            ?assertEqual(count(Filter, Before) + 1, count(Filter, After)),
            {ok, #search_result{result = Ids}} = m_search:search(<<"query">>, #{
                <<"query_id">> => <<"admin_overview_query">>, <<"is_published">> => <<"all">>,
                <<"qargs">> => true, <<"pagelen">> => 1000
            }, z_context:set_q_all([{<<"qattention">>, Filter}], C)),
            ?assert(lists:member(Id, Ids)),
            ?assertEqual(count(Filter, After), length(Ids))
        end, [{<<"drafts">>, Draft}, {<<"scheduled">>, Scheduled}, {<<"expiring">>, Expiring}]),
        z_notifier:observe(admin_dashboard_attention, {?MODULE, contribute}, -100, C),
        try
            [#{count := 42, title := <<"Site task">>} | _] = items(C),
            {Html, _} = z_template:render_to_iolist("_admin_dashboard_attention.tpl", [], C),
            Panel = iolist_to_binary(Html),
            Labels = [<<"Problems">>, <<"Failed video conversions">>, <<"Failed mailings">>,
                      <<"To review">>, <<"Site task">>, <<"Unpublished pages I created">>,
                      <<"Publication schedule">>, <<"Pages expiring in the next 7 days">>,
                      <<"Scheduled publications">>],
            Positions = [binary:match(Panel, Label) || Label <- Labels],
            ?assertNot(lists:member(nomatch, Positions)),
            ?assertEqual(lists:sort(Positions), Positions),
            ?assertEqual(nomatch, binary:match(Panel, <<"Empty task">>))
        after
            z_notifier:detach(admin_dashboard_attention, C)
        end,
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

contribute(_, Acc, _) ->
    Item = #{sort => 1, title => <<"Site task">>, count => 42, dispatch => admin_overview_rsc, args => []},
    [Item#{title => <<"Empty task">>, count => 0}, Item | Acc].

items(C) ->
    {ok, {Items, []}} = m_admin_attention:m_get([<<"items">>], undefined, C),
    Items.

count(Filter, Items) ->
    matches(<<"qattention=", Filter/binary>>, Items).

matches(Part, Items) ->
    lists:sum([N || #{url := Url, count := N} <- Items, binary:match(Url, Part) =/= nomatch]).

check_hidden(Draft, UserId, C) ->
    ok = z_notifier:observe(acl_is_allowed, {?MODULE, allowed}, -100, C),
    try
        Reader = z_context:set(hidden_page, Draft, C#context{user_id = UserId, acl = undefined}),
        ?assertEqual(0, matches(<<"status=failed">>, items(Reader)))
    after
        z_notifier:detach(acl_is_allowed, C)
    end.

allowed(#acl_is_allowed{action = use, object = Mod}, _) when Mod =:= mod_admin; Mod =:= mod_mailinglist ->
    true;
allowed(#acl_is_allowed{action = view, object = Id}, C) -> Id =/= z_context:get(hidden_page, C);
allowed(#acl_is_allowed{action = update}, _) -> true;
allowed(_, _) -> undefined.

page(Props, C) ->
    {ok, Id} = m_rsc:insert(maps:merge(#{<<"category_id">> => text, <<"is_published">> => true}, Props), C),
    Id.
