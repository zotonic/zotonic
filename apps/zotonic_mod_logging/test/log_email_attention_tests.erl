%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test email delivery alerts for the admin dashboard.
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

-module(log_email_attention_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

delivery_alert_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anonymous = z_context:set_language(en, z_context:new(zotonic_site_testsandbox)),
    Admin = z_acl:logon(1, Anonymous),
    Result = z_db:transaction(fun(C) ->
        %% Use a transaction-local log so background deliveries cannot affect the rate.
        [] = z_db:q("create temporary table log_email (like log_email including defaults) on commit drop", C),
        log(<<"retry">>, 1, 4, C),
        log(<<"retry">>, 1, 4, C),
        log(<<"blocked">>, 6, 12, C),
        log(<<"received">>, 13, 30, C),
        ?assertEqual(0, m_log_email:delivery_alert(C)),
        log(<<"bounce">>, 5, 5, C),
        log(<<"sent">>, 31, 50, C),
        ?assertEqual(5, m_log_email:delivery_alert(C)),
        ?assertEqual(0, m_log_email:delivery_alert(C#context{user_id = undefined, acl = undefined})),
        {ok, {Items, []}} = m_admin_attention:m_get([<<"items">>], undefined, C),
        ?assertMatch([5], [N || #{url := Url, count := N, group := failed} <- Items,
                                 binary:match(Url, <<"status=delivery_issues">>) =/= nomatch]),
        ?assertEqual(5, length(issues(C))),
        log(<<"sent">>, 51, 51, C),
        ?assertEqual(0, m_log_email:delivery_alert(C)),
        log(<<"sent">>, 1, 1, C),
        ?assertEqual(4, length(issues(C))),
        log(<<"error">>, 52, 97, C),
        log(<<"relayed">>, 98, 1025, C),
        ?assertEqual(50, m_log_email:delivery_alert(C)),
        log(<<"sent">>, 1026, 1026, C),
        ?assertEqual(0, m_log_email:delivery_alert(C)),
        z_db:q("update log_email set created = now() - interval '2 hours'", C),
        ?assertEqual([], issues(C)),
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

log(Status, First, Last, C) ->
    z_db:q("insert into log_email (message_nr, mailer_status, envelop_to, envelop_from)
            select n::text, $1, 'recipient@example.test', 'sender@example.test'
            from generate_series($2::int, $3::int) n", [Status, First, Last], C).

issues(C) ->
    {ok, #search_result{result = Rows}} = m_search:search(<<"log_email">>,
        #{<<"status">> => <<"delivery_issues">>, <<"severity">> => 4}, C),
    Rows.
