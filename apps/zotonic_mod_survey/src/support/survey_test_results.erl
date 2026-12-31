%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2022-2025 Marc Worrell
%% @doc Calculate the total test score for a survey.
%% @end

%% Copyright 2022-2025 Marc Worrell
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

-module(survey_test_results).

-export([
    calc_test_results/3,
    submission/3,
    rules/2,
    score/3,
    pass_percentage/2,
    max_points/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

-spec max_points(integer(), #context{}) -> integer().
max_points(Id, Context) ->
    max_points(enabled_blocks(m_rsc:p(Id, <<"blocks">>, Context))).

enabled_blocks(Blocks) when is_list(Blocks) ->
    mod_survey:enabled_questions(Blocks, undefined);
enabled_blocks(_) ->
    [].

max_points(Blocks) ->
    Total = lists:sum([ max_points_block(B) || B <- Blocks ]),
    true = is_integer(Total),
    Total.

-spec max_points_block(Block) -> integer() when
    Block :: map().
max_points_block(#{ <<"is_test">> := true } = Block) ->
    Module = mod_survey:module_name(maps:get(<<"type">>, Block, undefined)),
    case code:ensure_loaded(Module) =:= {module, Module}
        andalso erlang:function_exported(Module, test_max_points, 1)
    of
        true -> Module:test_max_points(Block);
        false -> 0
    end;
max_points_block(_Block) ->
    0.

%% @doc Store an explicit false for an unset threshold. Zero is a valid pass mark.
-spec pass_percentage(SurveyId, Context) -> integer() | false when
    SurveyId :: m_rsc:resource_id(),
    Context :: z:context().
pass_percentage(SurveyId, Context) ->
    percentage(m_rsc:p_no_acl(SurveyId, survey_test_percentage, Context)).

percentage(Value) ->
    try z_convert:to_integer(Value) of
        N when is_integer(N), N >= 0, N =< 100 -> N;
        _ -> false
    catch
        error:badarg -> false
    end.

%% @doc Score and snapshot the same set of questions on insert and replacement.
-spec submission(SurveyId, Answers, Context) -> map() when
    SurveyId :: m_rsc:resource_id() | map(),
    Answers :: list(),
    Context :: z:context().
submission(#{blocks := Blocks, max_points := Max, pass_percentage := Pass}, Answers, Context) ->
    {Points, Scored} = count_points(Answers, Blocks, Context),
    #{
        <<"answers">> => Scored,
        <<"points">> => Points,
        <<"max_points">> => Max,
        <<"pass_percentage">> => Pass
    };
submission(SurveyId, Answers, Context) ->
    Rules = rules(m_rsc:p_no_acl(SurveyId, blocks, Context),
                  m_rsc:p_no_acl(SurveyId, survey_test_percentage, Context)),
    submission(Rules, Answers, Context).

%% @doc Prepare the scoring rules once for a whole batch of submissions.
-spec rules(Blocks, Percentage) -> map() when
    Blocks :: [map()] | undefined,
    Percentage :: integer() | binary() | undefined.
rules(Blocks, Percentage) ->
    Enabled = enabled_blocks(Blocks),
    #{blocks => Enabled, max_points => max_points(Enabled), pass_percentage => percentage(Percentage)}.

%% @doc Use exact integer comparisons for pass/fail, rounding only for display.
-spec score(Points, Max, Pass) -> map() | undefined when
    Points :: integer(), Max :: integer(), Pass :: integer() | false.
score(Points, Max, Pass) when is_integer(Max), Max > 0, is_integer(Pass) ->
    #{
        <<"max_points">> => Max,
        <<"pass_percentage">> => Pass,
        <<"percentage">> => round(Points * 100 / Max),
        <<"is_passed">> => Points * 100 >= Max * Pass
    };
score(_, _, _) ->
    undefined.

%% @doc Calculate the total and per-answer points.
-spec calc_test_results(m_rsc:resource_id(), list(), z:context()) -> {integer(), list()}.
calc_test_results(SurveyId, Answers, Context) ->
    Blocks = enabled_blocks(m_rsc:p_no_acl(SurveyId, blocks, Context)),
    count_points(Answers, Blocks, Context).

count_points(Answers, Blocks, Context) ->
    Matching = matching_points(Answers, Blocks, Context),
    count_points(Answers, Blocks, Matching, 0, [], Context).

%% @doc The items of a matching question are stored as separate answers, but are
%% scored together.
matching_points(Answers, Blocks, Context) ->
    lists:foldl(
        fun
            (#{ <<"type">> := <<"survey_matching">>, <<"name">> := BlockName } = Block, Acc) ->
                case z_convert:to_bool(maps:get(<<"is_test">>, Block, false)) of
                    true ->
                        Given = [
                            {Name, proplists:get_value(answer, A)}
                            || {Name, A} <- Answers,
                               proplists:get_value(block, A) =:= BlockName
                        ],
                        maps:merge(Acc, survey_q_matching:test_points(Block, Given, Context));
                    false ->
                        Acc
                end;
            (_Block, Acc) ->
                Acc
        end,
        #{},
        Blocks).

count_points([], _Blocks, _Matching, PtAcc, AsAcc, _Context) ->
    {PtAcc, lists:reverse(AsAcc)};
count_points([{Name,A0}|As], Blocks, Matching, PtAcc, AsAcc, Context) ->
    %% Carried-forward answers may still contain annotations from an earlier score.
    A = proplists:delete(points, proplists:delete(answer_points, A0)),
    Block = find_block(proplists:get_value(block, A), Blocks),
    case proplists:get_value(fixed_points, A) of
        N when is_integer(N), map_size(Block) > 0 ->
            count_points(As, Blocks, Matching, PtAcc+N, [{Name,A}|AsAcc], Context);
        _ ->
            case z_convert:to_bool(maps:get(<<"is_test">>, Block, false)) of
                true ->
                    % Check if given answer is correct
                    Type = maps:get(<<"type">>, Block),
                    {PtQ, AP} = case Type of
                        <<"survey_matching">> ->
                            Points = maps:get(Name, Matching, 0),
                            {Points, [ {points, Points} | A ]};
                        _ ->
                            question_points(Type, A, Block, Context)
                    end,
                    count_points(As, Blocks, Matching, PtAcc+PtQ, [{Name,AP}|AsAcc], Context);
                false ->
                    count_points(As, Blocks, Matching, PtAcc, [{Name,A}|AsAcc], Context)
            end
    end.

-spec question_points(binary(), proplists:proplist(), map(), z:context()) -> {integer(), proplists:proplist()}.
question_points(<<"survey_thurstone">>, A, #{ <<"is_test">> := true } = Block, Context) ->
    Props = filter_survey_prepare_thurstone:survey_prepare_thurstone(Block, false, Context),
    QuestionOptions = maps:get(<<"answers">>, Props, []),
    Answered = make_list(proplists:get_value(answer, A)),
    IsNeg = z_convert:to_bool(maps:get(<<"is_test_neg">>, Props, false)),
    InputType = maps:get(<<"input_type">>, Props, <<>>),
    AnswerPoints = points(InputType, IsNeg, QuestionOptions, Answered),
    SummedPoints = erlang:max(0, sum(AnswerPoints)),
    A1 = [
        {points, SummedPoints},
        {answer_points, AnswerPoints}
        | A
    ],
    {SummedPoints, A1};
question_points(Type, A, Block, _Context)
    when Type =:= <<"survey_short_answer">>; Type =:= <<"survey_long_answer">> ->
    #{ <<"points">> := Points } = survey_test_words:test_result(Block, proplists:get_value(answer, A)),
    {Points, [ {points, Points} | A ]};
question_points(_Type, A, _Block, _Context) ->
    {0, A}.


points(<<"multi">>, IsNeg, QuestionOptions, Answered) ->
    lists:map(
        fun(Q) ->
            Value = maps:get(<<"value">>, Q, undefined),
            IsCorrect = maps:get(<<"is_correct">>, Q, false),
            Points = survey_q_thurstone:answer_points(Q),
            case lists:member(Value, Answered) of
                true when IsCorrect -> {Value, Points};
                true when IsNeg -> {Value, -Points};
                true -> {Value, 0};
                false when IsCorrect, IsNeg -> {Value, -Points};
                false when IsCorrect -> {Value, 0};
                false -> {Value, Points}
            end
        end,
        QuestionOptions);
points(_InputType, _IsNeg, QuestionOptions, Answered) ->
    lists:map(
        fun(Q) ->
            Value = maps:get(<<"value">>, Q, undefined),
            IsCorrect = maps:get(<<"is_correct">>, Q, false),
            Points = survey_q_thurstone:answer_points(Q),
            case lists:member(Value, Answered) of
                true when IsCorrect -> {Value, Points};
                true -> {Value, 0};
                false -> {Value, 0}
            end
        end,
        QuestionOptions).

sum([]) -> 0;
sum(L) -> lists:sum([Pt || {_,Pt} <- L]).

make_list(undefined) -> [];
make_list(B) when is_binary(B) -> [B];
make_list(L) when is_list(L) -> L.

find_block(_Name, []) ->
    #{};
find_block(Name, [B|Bs]) ->
    case maps:get(<<"name">>, B, undefined) of
        Name -> B;
        _ -> find_block(Name, Bs)
    end.
