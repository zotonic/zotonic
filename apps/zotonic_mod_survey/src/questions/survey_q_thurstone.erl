%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2011-2026 Marc Worrell
%% @end

%% Copyright 2011-2026 Marc Worrell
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

-module(survey_q_thurstone).

-export([
    answer/4,
    prep_chart/3,
    prep_answer_header/2,
    prep_answer/3,
    prep_answer_score/3,
    prep_block/2,
    prep_totals/3,
    to_block/1,
    is_multiple/1,
    test_max_points/1,
    answer_points/1
]).

-include_lib("zotonic_mod_survey/include/survey.hrl").


-spec answer( m_rsc:resource_id(), map(), list(), z:context() ) -> {ok, list()} | {error, missing}.
answer(_SurveyId, Block, Answers, Context) ->
    Name = maps:get(<<"name">>, Block, undefined),
    Props = filter_survey_prepare_thurstone:survey_prepare_thurstone(Block, false, Context),
    Options = maps:get(<<"answers">>, Props),
    case proplists:get_value(Name, Answers) of
        undefined ->
            {error, missing};
        Label when is_binary(Label) ->
            case is_defined_value(Label, Options) of
                true -> {ok, [{Name, [Label]}]};
                false -> {error, missing}
            end;
        Value when is_list(Value) ->
            Defined = lists:filter(fun(V) -> is_defined_value(V, Options) end, Value),
            {ok, [{Name, Defined}]}
    end.

is_defined_value(_Val, []) -> false;
is_defined_value(Val, [ #{ <<"value">> := Val } | _]) -> true;
is_defined_value(Val, [ _ | Options ]) -> is_defined_value(Val, Options).

-spec prep_chart( map(), list(), z:context() ) -> map() | undefined.
prep_chart(_Q, [], _Context) ->
    undefined;
prep_chart(Block, [{Name, {text, Vals0}}], Context) ->
    prep_chart(Block, [{Name, Vals0}], Context);
prep_chart(Block, [{_, Vals}], Context) ->
    Props = filter_survey_prepare_thurstone:survey_prepare_thurstone(Block, false, Context),
    Answers = maps:get(<<"answers">>, Props),
    Labels = [ maps:get(<<"option">>, Ans) || Ans <- Answers ],
    ValueLabels = [ maps:get(<<"value">>, Ans) || Ans <- Answers ],
    Values = [ proplists:get_value(C, Vals, 0) || C <- ValueLabels ],
    Sum = case lists:sum(Values) of 0 -> 1; N -> N end,
    Perc = [ round(V*100/Sum) || V <- Values ],
    #{
        <<"question">> => maps:get(<<"prompt">>, Block, undefined),
        <<"values">> => lists:zip(Labels, Values),
        <<"type">> => <<"pie">>,
        <<"data">> => [{L,P} || {L,P} <- lists:zip(Labels, Perc), P /= 0],
        <<"answers">> => Answers
    }.

prep_answer_header(Q, _Context) ->
    Name = maps:get(<<"name">>, Q, undefined),
    case is_multiple(Q) of
        true ->
            lists:map(
                fun(#{ <<"value">> := Value }) ->
                    <<Name/binary, $:, Value/binary>>
                end,
                maps:get(<<"answers">>, Q, []));
        false ->
            Name
    end.

prep_answer(PreppedBlock, [], Context) ->
    prep(PreppedBlock, [], Context);
prep_answer(PreppedBlock, [{_Name, Ans}|_], Context) when is_list(Ans) ->
    prep(PreppedBlock, Ans, Context);
prep_answer(PreppedBlock, [{_Name, Value}|_], Context) ->
    prep(PreppedBlock, [Value], Context).

prep(PreppedBlock, Vs, _Context) ->
    case is_multiple(PreppedBlock) of
        false ->
            case Vs of
                [V|_] -> V;
                [] -> undefined
            end;
        true ->
            lists:map(
                fun(#{ <<"value">> := K }) ->
                    case lists:member(K, Vs) of
                        true -> K;
                        false -> <<>>
                    end
                end,
                maps:get(<<"answers">>, PreppedBlock, []))
    end.

prep_answer_score(PreppedBlock, [], Context) ->
    prep_score(PreppedBlock, [], Context);
prep_answer_score(PreppedBlock, [{_Name,Ans}|_], Context) when is_list(Ans) ->
    prep_score(PreppedBlock, Ans, Context).

prep_score(PreppedBlock, StoredAnswer, _Context) ->
    Answer = ensure_list(proplists:get_value(answer, StoredAnswer, [])),
    Points = ensure_list(proplists:get_value(answer_points, StoredAnswer, [])),
    case is_multiple(PreppedBlock) of
        false ->
            K = case Answer of
                [Ans|_] -> Ans;
                _ -> <<>>
            end,
            [K, proplists:get_value(K, Points, 0)];
        true ->
            lists:flatten([
                begin
                    K = maps:get(<<"value">>, Ans),
                    case lists:member(K, Answer) of
                        true ->
                            [K, proplists:get_value(K, Points, 0)];
                        false ->
                            [<<>>, proplists:get_value(K, Points, 0)]
                    end
                end
                || Ans <- maps:get(<<"answers">>, PreppedBlock, [])
            ])
    end.

ensure_list(L) when is_list(L) -> L;
ensure_list(V) -> [V].


is_multiple(#{ <<"input_type">> := <<"multi">> }) ->
    true;
is_multiple(#{ <<"input_type">> := _ }) ->
    false;
is_multiple(Q) ->
    % Older 0.x surveys had the is_multiple property
    z_convert:to_bool(maps:get(<<"is_multiple">>, Q, false)).

prep_block(Block, Context) ->
    filter_survey_prepare_thurstone:survey_prepare_thurstone(Block, false, Context).

%% @doc Count the totals for answers that have an integer-like value.
-spec prep_totals(Block, AnswerCounts, Context) -> integer() | undefined when
    Block :: map(),
    AnswerCounts :: [ {QName, [ {Answer, Count} ]} ],
    QName :: binary(),
    Answer :: binary(),
    Count :: integer(),
    Context :: z:context().
prep_totals(_Block, [{_, Vals}], _Context) ->
    lists:foldl(
        fun({Answer, Count}, Sum) ->
            case to_int(Answer) of
                undefined ->
                    Sum;
                AnswerInt when Sum =:= undefined ->
                    AnswerInt * Count;
                AnswerInt when is_integer(Sum) ->
                    Sum + AnswerInt * Count
            end
        end,
        undefined,
        Vals);
prep_totals(_Block, _QVals, _Context) ->
    undefined.

to_int(S) when is_binary(S); is_list(S) ->
    try
        S1 = z_string:trim(S),
        case maybe_integer(S1) of
            true -> z_convert:to_integer(S1);
            false -> undefined
        end
    catch _:_ ->
        undefined
    end;
to_int(S) when is_integer(S) ->
    S;
to_int(_) ->
    undefined.

maybe_integer(<<>>) -> false;
maybe_integer(<<$-, S/binary>>) -> z_utils:only_digits(S);
maybe_integer(<<$+, S/binary>>) -> z_utils:only_digits(S);
maybe_integer(S) when is_binary(S) -> z_utils:only_digits(S).

% Map __very__ old questions to block format (Zotonic 0.x)
to_block(Q) ->
    Block = #{
        <<"type">> => <<"survey_thurstone">>,
        <<"is_required">> => Q#survey_question.is_required,
        <<"input_type">> => <<>>,
        <<"is_test">> => false,
        <<"name">> => z_convert:to_binary(Q#survey_question.name),
        <<"prompt">> => z_convert:to_binary(Q#survey_question.question),
        <<"answers">> => z_convert:to_binary(Q#survey_question.text)
    },
    filter_survey_prepare_thurstone:survey_prepare_thurstone(Block).

test_max_points(Block) ->
    Block1 = filter_survey_prepare_thurstone:survey_prepare_thurstone(Block),
    erlang:max(0, max_points(is_multiple(Block), Block1)).

max_points(true, #{ <<"answers">> := As }) ->
    lists:sum(lists:map(fun answer_points/1, As));
max_points(false, #{ <<"answers">> := As }) ->
    %% A wrong single-choice option can never earn its configured points.
    lists:max([0 | [ answer_points(A) || #{ <<"is_correct">> := true } = A <- As ]]).

%% @doc Use the same option weight for the maximum and for earned points.
-spec answer_points(Answer) -> integer() when
    Answer :: map().
answer_points(Answer) ->
    case z_convert:to_integer(maps:get(<<"points_int">>, Answer, 1)) of
        undefined -> 1;
        Points -> Points
    end.
