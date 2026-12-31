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

-module(survey_q_likert).

-export([
    answer/4,
    prep_chart/3,
    prep_answer_header/2,
    prep_answer/3,
    prep_block/2,
    to_block/1
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_survey/include/survey.hrl").

to_block(Q) ->
    #{
        <<"type">> => <<"survey_likert">>,
        <<"is_required">> => Q#survey_question.is_required,
        <<"name">> => z_convert:to_binary(Q#survey_question.name),
        <<"prompt">> => z_convert:to_binary(Q#survey_question.question)
    }.

answer(_SurveyId, Block, Answers, _Context) ->
    Name = maps:get(<<"name">>, Block, undefined),
    Scale = scale(Block),
    case proplists:get_value(Name, Answers) of
        undefined ->
            {error, missing};
        Value ->
            case to_point(Value) of
                N when is_integer(N), N >= 1, N =< Scale -> {ok, [{Name, N}]};
                _ -> {error, missing}
            end
    end.

%% @doc The number of points of the scale: 2 to 10, 5 when not set.
-spec scale(map()) -> 2..10.
scale(Block) ->
    case to_point(maps:get(<<"scale">>, Block, undefined)) of
        N when is_integer(N), N >= 2, N =< 10 -> N;
        _ -> 5
    end.

to_point(N) when is_integer(N) -> N;
to_point(undefined) -> undefined;
to_point(V) ->
    try z_convert:to_integer(V)
    catch _:_ -> undefined
    end.

prep_chart(_Block, [], _Context) ->
    undefined;
prep_chart(Block, [{_, Vals}], Context) ->
    Scale = scale(Block),
    Labels = lists:seq(Scale, 1, -1),
    Agree = case z_trans:lookup_fallback(maps:get(<<"agree">>, Block, <<>>), Context) of
        <<>> -> ?__("Strongly Agree", Context);
        Ag -> Ag
    end,
    DisAgree = case z_trans:lookup_fallback(maps:get(<<"disagree">>, Block, <<>>), Context) of
        <<>> -> ?__("Strongly Disagree", Context);
        DisAg -> DisAg
    end,
    LabelsDisplay = lists:map(
        fun
            (N) when N =:= Scale ->
                iolist_to_binary([integer_to_binary(N), <<" ">>, z_trans:lookup_fallback(Agree, Context)]);
            (1) ->
                iolist_to_binary([<<"1 ">>, z_trans:lookup_fallback(DisAgree, Context)]);
            (N) ->
                integer_to_binary(N)
        end,
        Labels),
    LabelsPie = [ integer_to_binary(N) || N <- Labels ],
    Values = [ get_value(C, Vals, 0) || C <- Labels ],
    Sum = case lists:sum(Values) of 0 -> 1; N -> N end,
    Perc = [ round(V*100/Sum) || V <- Values ],
    #{
        <<"question">> => maps:get(<<"prompt">>, Block, undefined),
        <<"values">> => lists:zip(LabelsDisplay, Values),
        <<"type">> => <<"pie">>,
        <<"data">> => [{L,P} || {L,P} <- lists:zip(LabelsPie, Perc), P /= 0]
    }.

get_value(C, [ {B, _} | _ ] = L, Default) when is_binary(B) ->
    proplists:get_value(z_convert:to_binary(C), L, Default);
get_value(C, L, Default) ->
    proplists:get_value(C, L, Default).

prep_answer_header(Block, _Context) ->
    maps:get(<<"name">>, Block, undefined).

prep_answer(_Q, [], _Context) ->
    <<>>;
prep_answer(_Q, [{_Name, Value}|_], _Context) ->
    Value.

prep_block(B, _Context) ->
    B.


-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

answer_stored_integer_test() ->
    Block = #{<<"name">> => <<"likert">>},
    ?assertEqual(
        {ok, [{<<"likert">>, 4}]},
        answer(undefined, Block, [{<<"likert">>, 4}], undefined)).

answer_scale_10_test() ->
    Block = #{<<"name">> => <<"likert">>, <<"scale">> => <<"10">>},
    ?assertEqual(
        {ok, [{<<"likert">>, 10}]},
        answer(undefined, Block, [{<<"likert">>, <<"10">>}], undefined)),
    ?assertEqual(
        {error, missing},
        answer(undefined, Block, [{<<"likert">>, <<"11">>}], undefined)).

answer_default_scale_test() ->
    Block = #{<<"name">> => <<"likert">>},
    ?assertEqual(
        {error, missing},
        answer(undefined, Block, [{<<"likert">>, <<"6">>}], undefined)).

answer_submitted_binary_test() ->
    Block = #{<<"name">> => <<"likert">>},
    ?assertEqual(
        {ok, [{<<"likert">>, 4}]},
        answer(undefined, Block, [{<<"likert">>, <<"4">>}], undefined)).

-endif.

