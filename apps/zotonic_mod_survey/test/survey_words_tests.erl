%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Tests for the scoring of short and long answer questions.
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

-module(survey_words_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

block() ->
    #{
        <<"type">> => <<"survey_short_answer">>,
        <<"name">> => <<"q">>,
        <<"is_test">> => true,
        <<"test_matches_needed">> => <<"2">>,
        <<"test_answers">> => [
            #{ <<"points_int">> => 2, <<"words">> => #trans{ tr = [ {en, <<"Amsterdam, A&#39;dam">>}, {nl, <<"Mokum">>} ] } },
            #{ <<"points_int">> => undefined, <<"words">> => <<"river Amstel,Amstel">> },
            #{ <<"points_int">> => 3, <<"words">> => <<"the IJ">> },
            #{ <<"points_int">> => 9, <<"words">> => <<" , ">> }
        ]
    }.

match_test() ->
    Yes = [
        {<<"sun">>, <<"The SUN, of course">>}, {<<"École"/utf8>>, <<"une école."/utf8>>},
        {<<"short phrase">>, <<"a short\n  phrase!">>}, {<<"A'dam">>, <<"a’dam"/utf8>>},
        {<<"C++">>, <<"I like c++">>}, {<<"5">>, <<"it is 5.">>}, {<<"3.5">>, <<"3.5 meters">>},
        {<<"水"/utf8>>, <<"水"/utf8>>}
    ],
    No = [
        {<<"sun">>, <<"Sunday">>}, {<<"sun">>, <<"">>}, {<<"5">>, <<"15">>}, {<<"5">>, <<"-5">>},
        {<<"5">>, <<"3.5">>}, {<<"5">>, <<"5.1">>}, {<<"3.5">>, <<"3x5">>}, {<<"col">>, <<"école"/utf8>>}
    ],
    [ ?assert(survey_test_words:is_match(P, T), {P, T}) || {P, T} <- Yes ],
    [ ?assertNot(survey_test_words:is_match(P, T), {P, T}) || {P, T} <- No ].

result_test() ->
    R = fun(A) ->
        #{ <<"points">> := P, <<"matches">> := M, <<"is_correct">> := C } = survey_test_words:test_result(block(), A),
        {P, M, C}
    end,
    ?assertEqual({3, 2, true}, R(<<"Amsterdam, on the Amstel">>)),
    ?assertEqual({2, 1, false}, R(<<"a'dam or Amsterdam">>)),
    ?assertEqual({2, 1, false}, R(<<"mokum">>)),
    ?assertEqual({6, 3, true}, R(<<"Mokum: Amstel and the IJ">>)),
    ?assertEqual({0, 0, false}, R(<<"Rotterdam">>)),
    ?assertEqual({0, 0, false}, R(undefined)).

needed_test() ->
    Needed = fun(N) ->
        #{ <<"needed">> := R } = survey_test_words:test_result((block())#{ <<"test_matches_needed">> => N }, <<"a">>),
        R
    end,
    ?assertEqual([1, 1, 1, 1, 2, 3, 3], [ Needed(N) || N <- [ undefined, <<>>, <<"x">>, <<"1">>, 2, <<"10">>, <<"all">> ] ]),
    One = maps:remove(<<"test_matches_needed">>, block()),
    ?assertMatch(#{ <<"is_correct">> := true }, survey_test_words:test_result(One, <<"Mokum">>)),
    ?assertMatch(#{ <<"is_correct">> := false }, survey_test_words:test_result(One, <<"Rotterdam">>)).

max_points_test() ->
    ?assertEqual(6, survey_test_words:test_max_points(block())),
    ?assertEqual(0, survey_test_words:test_max_points(#{})),
    ?assertMatch(#{ <<"is_correct">> := false }, survey_test_words:test_result(#{}, <<"a">>)).

submission_test() ->
    Rules = survey_test_results:rules([ block() ], 50),
    #{ <<"points">> := 3, <<"max_points">> := 6, <<"answers">> := [ {_, A} ] } =
        survey_test_results:submission(Rules, [ {<<"q">>, [ {block, <<"q">>}, {answer, <<"Amsterdam Amstel">>} ]} ], #context{}),
    ?assertEqual(3, proplists:get_value(points, A)),
    ?assertEqual([ <<"Amsterdam Amstel">>, 3 ], survey_test_words:prep_answer_score(block(), [ {<<"q">>, A} ])).
