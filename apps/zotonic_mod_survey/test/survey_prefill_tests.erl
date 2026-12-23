%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Tests for the pre-filled short answer questions.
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

-module(survey_prefill_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

field_test() ->
    F = fun(Props) -> filter_survey_prefill:field(Props) end,
    %% Without a choice: as before, by validation and name
    ?assertEqual(<<"name_first">>, F(#{ <<"name">> => <<"name_first">> })),
    ?assertEqual(<<"name_first">>, F(#{ <<"name">> => <<"name_first">>, <<"prefill">> => <<>> })),
    ?assertEqual(<<"email">>, F(#{ <<"name">> => <<"answer1">>, <<"validation">> => <<"email">> })),
    ?assertEqual(<<"phone">>, F(#{ <<"name">> => <<"answer1">>, <<"validation">> => <<"phone">> })),
    ?assertEqual(undefined, F(#{ <<"name">> => <<"answer1">> })),
    %% The choice of the editor wins
    ?assertEqual(<<"phone_mobile">>, F(#{ <<"name">> => <<"phone">>, <<"validation">> => <<"phone">>, <<"prefill">> => <<"phone_mobile">> })),
    ?assertEqual(<<"billing_city">>, F(#{ <<"name">> => <<"answer1">>, <<"prefill">> => <<"billing_city">> })),
    ?assertEqual(undefined, F(#{ <<"name">> => <<"email">>, <<"prefill">> => <<"none">> })),
    %% Only known fields
    ?assertEqual(undefined, F(#{ <<"name">> => <<"email">>, <<"prefill">> => <<"creator_id">> })).

options_test() ->
    {ok, Tpl} = file:read_file("apps/zotonic_mod_survey/priv/templates/blocks/_admin_survey_prefill_options.tpl"),
    {match, Ms} = re:run(Tpl, <<"\\[\"([a-z_0-9]+)\", _\"">>, [ global, {capture, all_but_first, binary} ]),
    ?assertEqual(lists:sort(filter_survey_prefill:fields()), lists:sort(lists:flatten(Ms))).

editing_respondent_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Admin) ->
        Block = #{<<"type">> => <<"survey_short_answer">>, <<"name">> => <<"email">>},
        {ok, Id} = m_rsc:insert(#{category_id => survey, blocks => [Block]}, Admin),
        User = fun(Editing, Args) ->
            #render{vars = Vars} = mod_survey:render_next_page(Id, 1, exact, [], [], Editing, Args, Admin),
            proplists:get_value(answer_user_id, Vars)
        end,
        Edit = {editing, 42, undefined},
        ?assertEqual(1, User(undefined, [])),
        ?assertEqual(undefined, User(Edit, [{answer_user_id, undefined}])),
        ?assertEqual(2, User(Edit, [{answer_user_id, 2}])),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).
