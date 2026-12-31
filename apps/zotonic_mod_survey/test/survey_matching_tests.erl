%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Tests for the scoring of matching questions.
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

-module(survey_matching_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

block() ->
    #{
        <<"type">> => <<"survey_matching">>,
        <<"name">> => <<"m">>,
        <<"is_test">> => true,
        <<"matching">> => <<"Banana = yellow\nStrawberry = red\nLemon = yellow\nKiwi = green">>
    }.

result(Block, Values) ->
    survey_q_matching:test_result(Block, given(Values), #context{}).

given(Values) ->
    [ {<<"m_", (integer_to_binary(N))/binary>>, V} || {N, V} <- Values ].

all_correct() ->
    [ {1, <<"1">>}, {2, <<"2">>}, {3, <<"3">>}, {4, <<"4">>} ].

two_correct() ->
    [ {1, <<"1">>}, {2, <<"2">>}, {3, <<"4">>}, {4, <<"3">>} ].

needed_test() ->
    ?assertMatch(#{ <<"is_correct">> := true, <<"needed">> := 4 }, result(block(), all_correct())),
    ?assertMatch(#{ <<"is_correct">> := false, <<"matches">> := 2 }, result(block(), two_correct())),
    Needed = fun(N) -> (block())#{ <<"test_matches_needed">> => N } end,
    ?assertMatch(#{ <<"is_correct">> := true }, result(Needed(<<"2">>), two_correct())),
    ?assertMatch(#{ <<"is_correct">> := false }, result(Needed(<<"3">>), two_correct())),
    %% More than there are, or not a valid number: all matches are needed.
    [
        ?assertMatch(#{ <<"needed">> := 4 }, result(Needed(N), two_correct()))
        || N <- [ <<"9">>, <<>>, <<"0">>, <<"-1">>, <<"x">>, undefined ]
    ].

same_text_test() ->
    %% Banana with the yellow of Lemon, and the other way around.
    Values = [ {1, <<"3">>}, {2, <<"2">>}, {3, <<"1">>}, {4, <<"4">>} ],
    ?assertMatch(#{ <<"is_correct">> := true, <<"matches">> := 4 }, result(block(), Values)).

unanswered_test() ->
    ?assertMatch(#{ <<"is_correct">> := false, <<"is_answered">> := false }, result(block(), [])),
    ?assertMatch(#{ <<"is_correct">> := false, <<"total">> := 0 },
                 result((block())#{ <<"matching">> => <<>> }, [])).

max_points_test() ->
    PerMatch = (block())#{ <<"test_points_mode">> => <<"match">> },
    ?assertEqual(1, survey_q_matching:test_max_points(block())),
    ?assertEqual(4, survey_q_matching:test_max_points(PerMatch)),
    Trans = #trans{ tr = [ {en, <<"a = b\n\nc = d\ne">>}, {nl, <<"a = b">>} ] },
    ?assertEqual(2, survey_q_matching:test_max_points(PerMatch#{ <<"matching">> => Trans })),
    ?assertEqual(0, survey_q_matching:test_max_points((block())#{ <<"matching">> => <<>> })).

submission_test() ->
    PerMatch = (block())#{ <<"test_points_mode">> => <<"match">>, <<"test_matches_needed">> => <<"2">> },
    ?assertMatch(#{ <<"points">> := 1, <<"max_points">> := 1 }, submit(block(), all_correct())),
    ?assertMatch(#{ <<"points">> := 0, <<"max_points">> := 1 }, submit(block(), two_correct())),
    ?assertMatch(#{ <<"points">> := 2, <<"max_points">> := 4 }, submit(PerMatch, two_correct())),
    ?assertMatch(#{ <<"points">> := 0, <<"max_points">> := 0 },
                 submit((block())#{ <<"is_test">> => false }, all_correct())),
    %% Scoring again gives the same result.
    #{ <<"answers">> := Scored } = First = submit(block(), all_correct()),
    Rules = survey_test_results:rules([ block() ], 50),
    ?assertEqual(First, survey_test_results:submission(Rules, Scored, #context{})).

submit(Block, Values) ->
    Rules = survey_test_results:rules([ Block ], 50),
    Answers = [ {Name, [ {block, <<"m">>}, {answer, V} ]} || {Name, V} <- given(Values) ],
    survey_test_results:submission(Rules, Answers, #context{}).

partial_answer_test() ->
    Given = given([ {1, <<"1">>}, {2, <<>>}, {3, <<"3">>}, {4, <<"nope">>} ]),
    ?assertEqual({ok, given([ {1, <<"1">>}, {3, <<"3">>} ])},
                 survey_q_matching:answer(1, block(), Given, #context{})),
    ?assertEqual({error, missing},
                 survey_q_matching:answer(1, (block())#{ <<"is_required">> => true }, Given, #context{})),
    ?assertEqual({error, missing},
                 survey_q_matching:answer(1, (block())#{ <<"is_test">> => false }, Given, #context{})),
    ?assertEqual({error, missing}, survey_q_matching:answer(1, block(), [], #context{})).

random_order_test() ->
    %% The stored value stays with its own line.
    Props = filter_survey_prepare_matching:survey_prepare_matching(
        (block())#{ <<"is_random">> => true }, #context{}),
    ?assertEqual([ {<<"1">>, <<"Banana">>}, {<<"2">>, <<"Strawberry">>},
                   {<<"3">>, <<"Lemon">>}, {<<"4">>, <<"Kiwi">>} ],
                 lists:sort(maps:get(<<"items">>, Props))),
    ?assertEqual([ {<<"1">>, <<"yellow">>}, {<<"2">>, <<"red">>},
                   {<<"3">>, <<"yellow">>}, {<<"4">>, <<"green">>} ],
                 lists:sort(maps:get(<<"options">>, Props))).

filter_test() ->
    Answers = [ {Name, [ {block, <<"m">>}, {answer, V} ]} || {Name, V} <- given(two_correct()) ],
    #{ <<"items">> := [ I1, _, I3, _ ] } =
        filter_survey_matching_result:survey_matching_result(Answers, block(), #context{}),
    ?assertMatch(#{ <<"text">> := <<"Banana">>, <<"answer">> := <<"yellow">>, <<"is_correct">> := true }, I1),
    ?assertMatch(#{ <<"answer">> := <<"green">>, <<"is_correct">> := false }, I3).

menu_options_test() ->
    %% Identical options are shown once; the first one is used.
    Props = filter_survey_prepare_matching:survey_prepare_matching(block(), #context{}),
    ?assertEqual([ {<<"1">>, <<"yellow">>}, {<<"2">>, <<"red">>}, {<<"4">>, <<"green">>} ],
                 lists:sort(maps:get(<<"menu_options">>, Props))),
    ?assertEqual([ {<<"1">>, <<"1">>}, {<<"2">>, <<"2">>}, {<<"3">>, <<"1">>}, {<<"4">>, <<"4">>} ],
                 maps:get(<<"correct_options">>, Props)).

chart_test() ->
    %% Answers with an identical text are counted together.
    Answers = [ {<<"m_1">>, [ {<<"1">>, 2}, {<<"3">>, 1}, {<<"2">>, 1} ]} ],
    #{ <<"charts">> := [ Chart | _ ] } =
        survey_q_matching:prep_chart((block())#{ <<"name">> => <<"m">> }, Answers, #context{}),
    ?assertEqual([ {<<"1">>, 3}, {<<"2">>, 1}, {<<"4">>, 0} ],
                 lists:sort(maps:get(<<"values">>, Chart))).

regrade_language_test() ->
    C = z_acl:logon(1, z_context:new(zotonic_site_testsandbox)),
    Result = z_db:transaction(fun(Admin) ->
        %% Both options are identical in English, distinct in Dutch.
        Block = (block())#{<<"matching">> => #trans{tr = [
            {en, <<"Sky = blue\nSea = blue">>},
            {nl, <<"Lucht = lichtblauw\nZee = donkerblauw">>}
        ]}},
        {ok, Id} = m_rsc:insert(#{category_id => survey, survey_test_percentage => 100,
            blocks => [Block]}, Admin),
        Answers = [{Name, [{block, <<"m">>}, {answer, <<"1">>}]} || Name <- [<<"m_1">>, <<"m_2">>]],
        Insert = fun(Lang) ->
            {ok, A} = z_db:insert(survey_answers, #{survey_id => Id, language => Lang,
                answers => Answers, points => 0}, Admin),
            A
        end,
        En = Insert(<<"en">>),
        Nl = Insert(<<"nl">>),
        {ok, #{token := Token}} = survey_regrade:preview(Id, recalculate, Admin#context{language = [en]}),
        ok = survey_regrade:confirm(Id, recalculate, Token, Admin#context{language = [nl]}),
        Points = fun(A) -> proplists:get_value(points, m_survey:single_result(Id, A, Admin)) end,
        ?assertEqual(1, Points(En)),
        ?assertEqual(0, Points(Nl)),
        {rollback, tested}
    end, C),
    ?assertEqual({rollback, tested}, Result).
