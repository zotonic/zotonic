%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Regression tests for page and button jump destinations.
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

-module(survey_jump_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

%% Page and button jumps must use the same starting point and page numbering.
destinations_test() ->
    lists:foreach(
        fun({Target, Page}) ->
            Questions = questions(Target),
            Result = both(Questions),
            ?assertMatch({[#{<<"name">> := Target} | _], Page}, Result)
        end,
        [{<<"first">>, 1}, {<<"middle">>, 2}, {<<"last">>, 3}]),
    ?assertEqual(stop, both(questions(<<"stop">>))),
    ?assertEqual(submit, both(questions(<<"submit">>))),
    ?assertEqual({error, {not_found, <<"missing">>}}, both(questions(<<"missing">>))).

first_match_test() ->
    Questions = [q(<<"same">>), jump(<<"break1">>, <<>>),
        q(<<"middle">>), button(<<"same">>), jump(<<"break2">>, <<"same">>), q(<<"same">>)],
    ?assertMatch({[#{<<"name">> := <<"same">>} | _], 1}, both(Questions)).

chained_jump_test() ->
    Questions = [q(<<"first">>), jump(<<"break1">>, <<"last">>),
        q(<<"middle">>), button(<<"break1">>), jump(<<"break2">>, <<"break1">>), q(<<"last">>)],
    ?assertEqual({[q(<<"last">>)], 3}, both(Questions)).

cycle_test() ->
    Questions = [q(<<"first">>), jump(<<"break1">>, <<"break2">>),
        q(<<"middle">>), button(<<"break1">>), jump(<<"break2">>, <<"break1">>), q(<<"last">>)],
    ?assertEqual({error, {jump_cycle, <<"break1">>}}, both(Questions)),
    Self = [q(<<"first">>), jump(<<"break1">>, <<>>),
        q(<<"middle">>), button(<<"break2">>), jump(<<"break2">>, <<"break2">>)],
    ?assertEqual({error, {jump_cycle, <<"break2">>}}, both(Self)).

fallthrough_test() ->
    Questions = questions(<<>>),
    ?assertEqual({[q(<<"last">>)], 3}, mod_survey:go_page(3, Questions, [], forward, #context{})),
    ?assertEqual(submit, mod_survey:go_page(4, Questions, [], forward, #context{})).

conditional_order_test() ->
    Rule = (jump(<<"break2">>, <<"first">>))#{
        <<"condition1">> => <<"answer == 'yes'">>,
        <<"condition2">> => <<>>,
        <<"target2">> => <<"last">>
    },
    Questions = [q(<<"first">>), jump(<<"break1">>, <<>>), q(<<"middle">>), Rule, q(<<"last">>)],
    ?assertMatch({[#{<<"name">> := <<"first">>} | _], 1},
        mod_survey:go_page(3, Questions, [{<<"answer">>, <<"yes">>}], forward, #context{})),
    ?assertEqual({[q(<<"last">>)], 3},
        mod_survey:go_page(3, Questions, [{<<"answer">>, <<"no">>}], forward, #context{})).

both(Questions) ->
    PageResult = mod_survey:go_page(3, Questions, [], forward, #context{}),
    ?assertEqual(PageResult, mod_survey:go_button_target(<<"go">>, Questions, [], #context{})),
    PageResult.

questions(Target) ->
    [q(<<"first">>), jump(<<"break1">>, <<>>), q(<<"middle">>),
        button(Target), jump(<<"break2">>, Target), q(<<"last">>)].

q(Name) -> #{<<"name">> => Name, <<"type">> => <<"survey_short_answer">>}.
button(Target) -> #{<<"name">> => <<"go">>, <<"type">> => <<"survey_button">>, <<"target">> => Target}.
jump(Name, Target) -> #{<<"name">> => Name, <<"type">> => <<"survey_page_break">>, <<"target1">> => Target}.
