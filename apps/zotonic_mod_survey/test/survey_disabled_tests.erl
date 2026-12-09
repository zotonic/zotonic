%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Regression tests for disabled survey questions.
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

-module(survey_disabled_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_survey/include/survey.hrl").

visibility_and_results_editing_test() ->
    Active = question(<<"active">>),
    Disabled = (question(<<"old">>))#{<<"is_disabled">> => <<"1">>, <<"is_required">> => true},
    Break = #{<<"type">> => <<"survey_page_break">>},
    Questions = [Disabled, Active, Break],
    ?assertEqual([Active, Break], mod_survey:enabled_questions(Questions, undefined)),
    ?assertEqual(Questions, mod_survey:enabled_questions(Questions, {editing, 42, []})),
    {Found, []} = mod_survey:collect_answers(1, Questions,
        [{<<"old">>, <<"historical">>}, {<<"active">>, <<"current">>}], #context{}),
    ?assertEqual([{<<"old">>, <<"historical">>}], proplists:get_value(<<"old">>, Found)).

page_navigation_test() ->
    Disabled = (question(<<"old">>))#{<<"is_disabled">> => true},
    Active = question(<<"active">>),
    Break = #{<<"name">> => <<"break">>, <<"type">> => <<"survey_page_break">>},
    Button = #{<<"name">> => <<"go">>, <<"type">> => <<"survey_button">>, <<"target">> => <<"old">>},
    Questions = [Button, Break, Disabled, Active],
    {Page, 2} = mod_survey:go_button_target(<<"go">>, Questions, [], #context{}),
    ?assertEqual([Active], mod_survey:enabled_questions(Page, undefined)),
    ?assertEqual({[Disabled, Active], 2}, mod_survey:go_page(2, Questions, [], exact, #context{})),
    Feedback = Disabled#{<<"test_correct">> => <<"Correct!">>},
    NoBack = #{<<"type">> => <<"survey_page_options">>, <<"is_no_back">> => true},
    ?assertNot(mod_survey:page_has_feedback_view(1, [Feedback, NoBack])),
    ?assert(mod_survey:page_has_feedback_view(1, [Feedback#{<<"is_disabled">> => false}, NoBack])).

compound_input_test() ->
    Narrative = #{<<"name">> => <<"narrative">>, <<"type">> => <<"survey_narrative">>,
        <<"is_disabled">> => true, <<"narrative">> => <<"Age [age], color [color=red|green]">>},
    Matching = #{<<"name">> => <<"match">>, <<"type">> => <<"survey_matching">>,
        <<"is_disabled">> => true, <<"matching">> => <<"apple#Apple = red#Red">>},
    Prepared = filter_survey_prepare_matching:survey_prepare_matching(Matching, #context{}),
    [{Item, _}] = maps:get(<<"items">>, Prepared),
    Answers = [{<<"age">>, <<"40">>}, {<<"color">>, <<"red">>},
        {<<"match_", Item/binary>>, <<"red">>}, {<<"active">>, <<"keep">>}],
    ?assertEqual([{<<"active">>, <<"keep">>}],
        mod_survey:filter_disabled_answers([Narrative, Matching], Answers, #context{})).

submission_and_export_test() ->
    Disabled = (question(<<"old">>))#{<<"is_disabled">> => true, <<"is_required">> => true},
    Questions = [Disabled, question(<<"active">>)],
    Context = #context{site=survey_disabled_tests, user_id=1, language=[en]},
    Parent = self(),
    ok = meck:new([m_rsc, z_notifier, z_db], [passthrough, no_link]),
    try
        ok = meck:expect(m_rsc, p, fun(1, blocks, _) -> Questions end),
        ok = meck:expect(m_rsc, p_no_acl, fun(_, _, _) -> undefined end),
        ok = meck:expect(m_rsc, rid, fun(1, _) -> 1 end),
        ok = meck:expect(z_notifier, first, fun(#survey_submit{} = Msg, _) ->
            Parent ! Msg, {error, test_submission}
        end),
        ok = meck:expect(z_notifier, foldl, fun(_, Acc, _) -> Acc end),
        ?assertEqual({error, test_submission}, mod_survey:do_submit(1, Questions,
            [{<<"old">>, <<"forged">>}, {<<"active">>, <<"current">>}], Context)),
        receive
            #survey_submit{answers=Found, answers_raw=Raw, missing=Missing} ->
                ?assertEqual(undefined, proplists:get_value(<<"old">>, Found)),
                ?assertEqual([{<<"active">>, <<"current">>}], Raw),
                ?assertEqual([], Missing)
        after 1000 -> error(no_submission) end,
        Date = {{2026, 12, 9}, {12, 0, 0}},
        Row = [{id, 42}, {created, Date}, {answers, [
            {<<"old">>, [{block, <<"old">>}, {answer, <<"historical">>}]},
            {<<"active">>, [{block, <<"active">>}, {answer, <<"current">>}]}]}],
        ok = meck:expect(z_db, assoc_props, fun(_, [1], _) -> [Row] end),
        {Headers, _Prompts, [{42, Values}]} = m_survey:survey_results_prompts(1, true, false, Context),
        ?assert(lists:member(<<"old">>, Headers)),
        ?assertEqual([Date, <<"historical">>, <<"current">>], Values)
    after
        meck:unload([m_rsc, z_notifier, z_db])
    end.

question(Name) -> #{<<"name">> => Name, <<"type">> => <<"survey_short_answer">>}.
