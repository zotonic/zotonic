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

disabled_questions_max_points_test() ->
    Active = scored_question(<<"active">>),
    Disabled = Active#{<<"name">> => <<"old">>, <<"is_disabled">> => <<"1">>},
    ok = meck:new(m_rsc, [passthrough, no_link]),
    try
        ok = meck:expect(m_rsc, p, fun
            (1, <<"blocks">>, _) -> [Disabled, Active];
            (2, <<"blocks">>, _) -> [Disabled, Active#{<<"is_disabled">> => true}]
        end),
        ?assertEqual(1, survey_test_results:max_points(1, #context{})),
        ?assertEqual(0, survey_test_results:max_points(2, #context{})),
        ok = meck:expect(m_rsc, p_no_acl, fun
            (1, blocks, _) -> [Disabled, Active, Active#{<<"answers">> => []}];
            (1, survey_test_percentage, _) -> <<"75">>
        end),
        Correct = [{answer, [<<"yes">>]}],
        Answers = [
            {<<"old">>, [{block, <<"old">>}, {points, 1} | Correct]},
            {<<"active">>, [{block, <<"active">>} | Correct]}
        ],
        ?assertMatch(#{<<"points">> := 1, <<"max_points">> := 1, <<"pass_percentage">> := 75},
                     survey_test_results:submission(1, Answers, #context{}))
    after
        meck:unload(m_rsc)
    end.

scored_question(Name) ->
    #{
        <<"type">> => <<"survey_thurstone">>,
        <<"name">> => Name,
        <<"is_test">> => true,
        <<"answers">> => [#{<<"value">> => <<"yes">>, <<"is_correct">> => true, <<"points_int">> => 1}]
    }.

attainable_maximum_test() ->
    Question = scored_question(<<"q">>),
    Wrong = #{<<"value">> => <<"no">>, <<"is_correct">> => false, <<"points_int">> => 9},
    Block = Question#{<<"answers">> => [Wrong | maps:get(<<"answers">>, Question)]},
    ?assertEqual(1, survey_q_thurstone:test_max_points(Block)),
    ?assertEqual(0, survey_q_thurstone:test_max_points(Block#{<<"answers">> => [Wrong]})),
    %% Multiple choice also awards points for correctly omitted options.
    ?assertEqual(10, survey_q_thurstone:test_max_points(Block#{<<"input_type">> => <<"multi">>})).

score_snapshot_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Admin) ->
        Active = scored_question(<<"active">>),
        Old = scored_question(<<"old">>),
        {ok, Id} = m_rsc:insert(#{category_id => survey, survey_test_percentage => 75,
            blocks => [Active, Old]}, Admin),
        Answers = [{<<"active">>, [{block, <<"active">>}, {answer, [<<"yes">>]}]}],
        {ok, AnswerId} = m_survey:insert_survey_submission(Id, 1, undefined, Answers, Admin),
        {ok, Id} = m_rsc:update(Id, #{blocks => [Active], survey_test_percentage => 40}, Admin),
        Score = #{<<"max_points">> => 2, <<"pass_percentage">> => 75,
                  <<"percentage">> => 50, <<"is_passed">> => false},
        ?assertEqual(Score, proplists:get_value(score, m_survey:single_result(Id, AnswerId, Admin))),
        [Row] = m_survey:list_results(Id, Admin),
        ?assertEqual(Score, proplists:get_value(score, Row)),
        {ok, AnswerId} = m_survey:replace_survey_submission(Id, AnswerId, Answers, Admin),
        Updated = m_survey:single_result(Id, AnswerId, Admin),
        ?assertMatch(#{<<"max_points">> := 1, <<"pass_percentage">> := 40,
                       <<"percentage">> := 100, <<"is_passed">> := true},
                     proplists:get_value(score, Updated)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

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
        ok = meck:expect(m_rsc, p, fun(1, _, _) -> Questions end),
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
        ?assertEqual([Date, <<"historical">>, <<"current">>], Values),

        %% Legacy, snapshotted and ungraded submissions share the same columns.
        ok = meck:expect(m_rsc, p, fun
            (1, _, _) -> [scored_question(<<"active">>)]
        end),
        ok = meck:expect(m_rsc, p_no_acl, fun
            (1, survey_test_percentage, _) -> <<"75">>;
            (_, _, _) -> undefined
        end),
        Legacy = [{points, 1} | Row],
        Saved = [{max_points, 2}, {pass_percentage, 60} | Legacy],
        Ungraded = [{max_points, 1}, {pass_percentage, false} | Legacy],
        NoPoints = [{max_points, 0}, {pass_percentage, 75} | Legacy],
        ZeroPass = [{max_points, 2}, {pass_percentage, 0} | Legacy],
        ok = meck:expect(z_db, assoc_props, fun(_, [1], _) ->
            [Legacy, Saved, Ungraded, NoPoints, ZeroPass]
        end),
        {_, _, Data} = m_survey:survey_results_prompts(1, true, false, Context),
        ?assertEqual([
            [<<"+">>, <<"1">>, <<"100">>],
            [<<"-">>, <<"1">>, <<"50">>],
            [<<>>, <<>>, <<>>],
            [<<>>, <<>>, <<>>],
            [<<"+">>, <<"1">>, <<"50">>]
        ], [lists:sublist(V, 2, 3) || {_, V} <- Data]),
        ?assertEqual([0, 0, <<>>, <<>>, 0], [lists:last(V) || {_, V} <- Data])
    after
        meck:unload([m_rsc, z_notifier, z_db])
    end.


respondent_edit_preserves_disabled_answer_test() ->
    respondent_edit_preserves_disabled_answer(false),
    respondent_edit_preserves_disabled_answer(true).

respondent_edit_preserves_disabled_answer(IsEditor) ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Admin) ->
        Questions = [question(<<"old">>), question(<<"active">>)],
        {ok, SurveyId} = m_rsc:insert(#{category_id => survey,
            is_published => true, blocks => Questions}, Admin),
        {ok, PersonId} = m_rsc:insert(#{category_id => person}, Admin),
        UserId = case IsEditor of true -> 1; false -> PersonId end,
        Respondent = z_acl:logon(UserId, Admin),
        ?assertEqual(IsEditor, z_acl:rsc_editable(SurveyId, Respondent)),
        ok = mod_survey:do_submit(SurveyId, Questions,
            [{<<"old">>, <<"historical">>}, {<<"active">>, <<"original">>}], Respondent),
        Original = m_survey:single_result(SurveyId, UserId, undefined, Admin),
        AnswerId = proplists:get_value(id, Original),
        DisabledQuestions = [(question(<<"old">>))#{<<"is_disabled">> => true}, question(<<"active">>)],
        {ok, SurveyId} = m_rsc:update(SurveyId, #{blocks => DisabledQuestions}, Admin),
        %% The respondent's normal resubmission path replaces their existing row.
        ok = mod_survey:do_submit(SurveyId, DisabledQuestions,
            [{<<"active">>, <<"changed">>}, {<<"old">>, <<"forged">>}], Respondent),
        {Headers, [{AnswerId, Values}]} = m_survey:survey_results(SurveyId, true, Admin),
        Export = lists:zip(Headers, Values),
        ?assertEqual(<<"historical">>, proplists:get_value(<<"old">>, Export)),
        ?assertEqual(<<"changed">>, proplists:get_value(<<"active">>, Export)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).


protected_compound_answers_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Admin) ->
        Questions = [
            (question(<<"old">>))#{<<"is_disabled">> => <<"1">>},
            (question(<<"internal">>))#{<<"is_editor_only">> => true},
            question(<<"active">>)
        ],
        {ok, SurveyId} = m_rsc:insert(#{category_id => survey,
            is_published => true, blocks => Questions}, Admin),
        {ok, UserId} = m_rsc:insert(#{category_id => person}, Admin),
        Respondent = z_acl:logon(UserId, Admin),
        Stored = [
            {<<"child">>, [{block, <<"old">>}, {answer, <<"historical">>}]},
            {<<"internal">>, [{block, <<"internal">>}, {answer, <<"private">>}]}
        ],
        {ok, AnswerId} = m_survey:insert_survey_submission(SurveyId, UserId, undefined, Stored, Admin),
        Submitted = [
            %% Changing the submitted block cannot overwrite an existing protected name.
            {<<"child">>, [{block, <<"active">>}, {answer, <<"forged">>}]},
            {<<"extra">>, [{block, <<"old">>}, {answer, <<"forged">>}]},
            {<<"internal">>, [{block, <<"internal">>}, {answer, <<"forged">>}]},
            {<<"active">>, [{block, <<"active">>}, {answer, <<"changed">>}]}
        ],
        {ok, AnswerId} = m_survey:replace_survey_submission(SurveyId, AnswerId, Submitted, Respondent),
        Row = m_survey:single_result(SurveyId, AnswerId, Admin),
        Expected = [lists:last(Submitted) | Stored],
        ?assertEqual(lists:sort(Expected), lists:sort(proplists:get_value(answers, Row))),
        %% Editors retain the ability to correct disabled answers in the result editor.
        Corrected = [{<<"child">>, [{block, <<"old">>}, {answer, <<"corrected">>}]}],
        {ok, AnswerId} = m_survey:replace_survey_submission(SurveyId, AnswerId, Corrected, Admin),
        Edited = m_survey:single_result(SurveyId, AnswerId, Admin),
        ?assertEqual(Corrected, proplists:get_value(answers, Edited)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

question(Name) -> #{<<"name">> => Name, <<"type">> => <<"survey_short_answer">>}.

recalculate_and_undo_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Admin) ->
        Active = scored_question(<<"active">>),
        Old = scored_question(<<"old">>),
        {ok, Id} = m_rsc:insert(#{category_id => survey, survey_test_percentage => 75,
            blocks => [Active, Old]}, Admin),
        Answers = [{Name, [{block, Name}, {answer, [<<"yes">>]}]} || Name <- [<<"old">>, <<"active">>]],
        {ok, A} = m_survey:insert_survey_submission(Id, 1, undefined, Answers, Admin),
        {ok, B} = z_db:insert(survey_answers, #{survey_id => Id, points => 1,
            answers => [hd(Answers)]}, Admin),
        Read = fun(AnswerId) -> m_survey:single_result(Id, AnswerId, Admin) end,
        Before = Read(A),
        Legacy = Read(B),
        {ok, Id} = m_rsc:update(Id, #{blocks => [Active]}, Admin),
        {ok, #{token := Stale}} = survey_regrade:preview(Id, recalculate, Admin),
        {ok, Id} = m_rsc:update(Id, #{survey_test_percentage => 80}, Admin),
        Parent = self(),
        Progress = fun(Done, Total) -> Parent ! {progress, Done, Total} end,
        ?assertEqual({error, stale}, survey_regrade:confirm(Id, recalculate, Stale, Progress, Admin)),
        receive {progress, _, _} -> error(stale_progress) after 0 -> ok end,
        {ok, #{token := Token, total := 2, lower := 1, failed := 1}} =
            survey_regrade:preview(Id, recalculate, Admin),
        ?assertEqual(Before, Read(A)),
        ?assertNot(survey_regrade:has_revision(Id, Admin)),
        Anonymous = z_acl:logoff(Admin),
        ?assertEqual({error, eacces}, survey_regrade:preview(Id, recalculate, Anonymous)),
        ?assertEqual({error, eacces}, survey_regrade:confirm(Id, recalculate, Token, Anonymous)),
        {ok, #{changed := 2, total := 2}} = survey_regrade:confirm(Id, recalculate, Token, Progress, Admin),
        receive {progress, 1, 2} -> ok after 0 -> error(no_progress) end,
        receive {progress, _, _} -> error(premature_completion) after 0 -> ok end,
        ?assert(survey_regrade:has_revision(Id, Admin)),
        ?assertEqual({error, stale}, survey_regrade:confirm(Id, recalculate, Token, Admin)),
        After = Read(A),
        ?assertEqual(1, proplists:get_value(points, After)),
        ?assertEqual(80, proplists:get_value(pass_percentage, After)),
        ?assertEqual(0, proplists:get_value(points, Read(B))),
        ?assertEqual(proplists:get_value(submitted, Before), proplists:get_value(submitted, After)),
        ?assertEqual(hd(Answers), hd(proplists:get_value(answers, After))),
        {ok, #{token := Undo, passed := 1}} = survey_regrade:preview(Id, undo, Admin),
        {ok, #{changed := 2, total := 2}} = survey_regrade:confirm(Id, undo, Undo, Progress, Admin),
        receive {progress, 1, 2} -> ok after 0 -> error(no_undo_progress) end,
        ?assertNot(survey_regrade:has_revision(Id, Admin)),
        ?assertEqual(Before, Read(A)),
        ?assertEqual(proplists:delete(score, Legacy), proplists:delete(score, Read(B))),
        %% A changed answer key and point value must replace prior annotations.
        Revised = Active#{<<"answers">> => [
            #{<<"value">> => <<"no">>, <<"is_correct">> => true, <<"points_int">> => 3}
        ]},
        {ok, Id} = m_rsc:update(Id, #{blocks => [Revised]}, Admin),
        {ok, #{token := Again}} = survey_regrade:preview(Id, recalculate, Admin),
        ok = survey_regrade:confirm(Id, recalculate, Again, Admin),
        Regraded = Read(A),
        ?assertEqual(3, proplists:get_value(max_points, Regraded)),
        ?assertEqual(0, proplists:get_value(points, Regraded)),
        ActiveAnswer = proplists:get_value(<<"active">>, proplists:get_value(answers, Regraded)),
        ?assertEqual([0], proplists:get_all_values(points, ActiveAnswer)),
        %% Even resubmitting identical answers is a new grading decision.
        {ok, A} = m_survey:replace_survey_submission(Id, A, Answers, Admin),
        ?assertEqual({error, edited}, survey_regrade:preview(Id, undo, Admin)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).

undo_only_changed_results_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Admin) ->
        {ok, Id} = m_rsc:insert(#{category_id => survey, survey_test_percentage => 75,
            blocks => [scored_question(<<"q">>)]}, Admin),
        Answers = [{<<"q">>, [{block, <<"q">>}, {answer, [<<"yes">>]}]}],
        {ok, A} = m_survey:insert_survey_submission(Id, 1, undefined, Answers, Admin),
        {ok, Id} = m_rsc:update(Id, #{survey_test_percentage => 80}, Admin),
        {ok, B} = z_db:insert(survey_answers, #{survey_id => Id, points => 0,
            max_points => 1, pass_percentage => 80, answers => []}, Admin),
        {ok, #{token := Token, changed := 1, total := 2}} = survey_regrade:preview(Id, recalculate, Admin),
        ok = survey_regrade:confirm(Id, recalculate, Token, Admin),
        %% B already had the right settings and can be edited independently.
        {ok, B} = m_survey:replace_survey_submission(Id, B, Answers, Admin),
        {ok, #{token := Undo, total := 1}} = survey_regrade:preview(Id, undo, Admin),
        ok = survey_regrade:confirm(Id, undo, Undo, Admin),
        ?assertEqual(75, proplists:get_value(pass_percentage, m_survey:single_result(Id, A, Admin))),
        ?assertEqual(80, proplists:get_value(pass_percentage, m_survey:single_result(Id, B, Admin))),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).
