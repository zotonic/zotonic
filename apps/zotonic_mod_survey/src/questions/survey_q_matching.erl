%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2011-2023 Marc Worrell

%% Copyright 2011-2023 Marc Worrell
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

-module(survey_q_matching).

-export([
    answer/4,
    prep_chart/3,
    prep_answer_header/2,
    prep_answer/3,
    prep_block/2,
    to_block/1,
    test_max_points/1,
    test_points/3,
    test_result/3
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_survey/include/survey.hrl").

to_block(Q) ->
    #{
        <<"type">> => <<"survey_matching">>,
        <<"is_required">> => Q#survey_question.is_required,
        <<"name">> => z_convert:to_binary(Q#survey_question.name),
        <<"prompt">> => z_convert:to_binary(Q#survey_question.question),
        <<"matching">> => z_convert:to_binary(Q#survey_question.text)
    }.

-spec answer( m_rsc:resource_id(), map(), list(), z:context() ) -> {ok, list()} | {error, missing}.
answer(_SurveyId, Block, Answers, Context) ->
    Name = maps:get(<<"name">>, Block, undefined),
    Props = filter_survey_prepare_matching:survey_prepare_matching(Block, Context),
    Options = [ Val || {Val,_Text} <- maps:get(<<"options">>, Props, []) ],
    Items = maps:get(<<"items">>, Props, []),
    ItemNames = [ iolist_to_binary([Name, $_, KI]) || {KI,_} <- Items ],
    IsPartial = is_test(Block)
        andalso not z_convert:to_bool(maps:get(<<"is_required">>, Block, false)),
    case IsPartial of
        true -> partial_options(ItemNames, Options, Answers);
        false -> ensure_option(ItemNames, Options, Answers, [])
    end.

%% @doc A test can be correct with some of the matches, so keep the given ones.
partial_options(ItemNames, Options, Answers) ->
    Given = [ {Name, proplists:get_value(Name, Answers)} || Name <- ItemNames ],
    case [ A || {_, Value} = A <- Given, lists:member(Value, Options) ] of
        [] -> {error, missing};
        Found -> {ok, Found}
    end.

ensure_option([], _Options, _Answers, Acc) ->
    {ok, Acc};
ensure_option([Name|Ns], Options, Answers, Acc) ->
    case proplists:get_value(Name, Answers) of
        [] ->
            {error, missing};
        undefined ->
            {error, missing};
        Value ->
            case lists:member(Value, Options) of
                true -> ensure_option(Ns, Options, Answers, [{Name,Value}|Acc]);
                false -> {error, missing}
            end
    end.


-spec prep_chart( map(), list(), z:context() ) -> map() | undefined.
prep_chart(_Q, [], _Context) ->
    undefined;
prep_chart(Block, Answers, Context) ->
    Name = maps:get(<<"name">>, Block, undefined),
    Props = filter_survey_prepare_matching:survey_prepare_matching(Block, Context),
    Items = maps:get(<<"items">>, Props, []),
    ItemNames = [ iolist_to_binary([Name, $_, KI]) || {KI,_} <- Items ],
    Options = maps:get(<<"options">>, Props, []),
    % Options with the same text are counted together.
    Labels = [
        {Lab, [ V || {V, T} <- Options, T =:= Text ]}
        || {Lab, Text} <- maps:get(<<"menu_options">>, Props, [])
    ],
    #{
        <<"question">> => maps:get(<<"prompt">>, Block, undefined),
        <<"charts">> => [
                    prep_chart1(ItemText, proplists:get_value(ItemName, Answers, []), Labels)
                    || {ItemText,ItemName} <- lists:zip(Items, ItemNames)
                 ]
    }.

prep_chart1(_ItemText, undefined, _Labels) ->
    undefined;
prep_chart1({_,ItemText}, Vals, Labels) ->
    LabelsB = [ Lab || {Lab, _} <- Labels ],
    Values = [ lists:sum([ proplists:get_value(C, Vals, 0) || C <- Cs ]) || {_, Cs} <- Labels ],
    Sum = case lists:sum(Values) of 0 -> 1; N -> N end,
    Perc = [ round(V*100/Sum) || V <- Values ],
    #{
        <<"question">> => ItemText,
        <<"values">> => lists:zip(LabelsB, Values),
        <<"type">> => <<"pie">>,
        <<"data">> => [{L,P} || {L,P} <- lists:zip(LabelsB, Perc), P /= 0]
    }.


prep_answer_header(Block, _Context) ->
    Name = maps:get(<<"name">>, Block, undefined),
    Items = maps:get(<<"items">>, Block, []),
    [ iolist_to_binary([Name, $:, KI]) || {KI,_} <- Items ].


prep_answer(Block, Answers, _Context) ->
    Name = maps:get(<<"name">>, Block, undefined),
    Items = maps:get(<<"items">>, Block, []),
    ItemNames = [ iolist_to_binary([Name, $_, KI]) || {KI,_} <- Items ],
    [ prep_answer1(Item, Answers) || Item <- ItemNames ].

prep_answer1(Item, Answers) ->
    case proplists:get_value(Item, Answers) of
        undefined -> <<>>;
        V -> V
    end.

prep_block(Block, Context) ->
    Props = filter_survey_prepare_matching:survey_prepare_matching(Block, Context),
    maps:merge(Block, Props).

%% @doc The maximum number of points: one for every match, or one in total.
-spec test_max_points(Block) -> non_neg_integer() when
    Block :: map().
test_max_points(Block) ->
    Texts = case maps:get(<<"matching">>, Block, <<>>) of
        #trans{ tr = Tr } -> [ Text || {_, Text} <- Tr ];
        Text -> [ Text ]
    end,
    Total = lists:max([ 0 | [ length(test_pairs(Text, #context{})) || Text <- Texts ] ]),
    case is_points_per_match(Block) of
        true -> Total;
        false -> erlang:min(1, Total)
    end.

%% @doc Points for every answered item. The single point of a question that is
%% scored as a whole is given to its first answered item.
-spec test_points(Block, Answers, Context) -> #{ Name => Points } when
    Block :: map(),
    Answers :: [ {Name, binary()} ],
    Context :: z:context(),
    Name :: binary(),
    Points :: 0 | 1.
test_points(Block, Answers, Context) ->
    #{
        <<"items">> := Items,
        <<"is_correct">> := IsCorrect
    } = test_result(Block, Answers, Context),
    Answered = [ I || #{ <<"answer">> := A } = I <- Items, A =/= undefined ],
    case is_points_per_match(Block) of
        true ->
            maps:from_list([
                {Name, point(IsOk)} || #{ <<"name">> := Name, <<"is_correct">> := IsOk } <- Answered
            ]);
        false ->
            case [ Name || #{ <<"name">> := Name } <- Answered ] of
                [] -> #{};
                [First|Rest] -> maps:from_list([ {First, point(IsCorrect)} | [ {N, 0} || N <- Rest ] ])
            end
    end.

point(true) -> 1;
point(false) -> 0.

%% @doc Check the given matches. An option with the same text as the item's own
%% option is also correct, as the respondent can't see the difference.
-spec test_result(Block, Answers, Context) -> map() when
    Block :: map(),
    Answers :: [ {binary(), binary() | undefined} ],
    Context :: z:context().
test_result(Block, Answers, Context) ->
    Name = maps:get(<<"name">>, Block, <<>>),
    Pairs = test_pairs(maps:get(<<"matching">>, Block, <<>>), Context),
    Options = [ Option || {_, Option} <- Pairs ],
    Items = lists:map(
        fun({{ItemValue, ItemText}, {_, OptionText}}) ->
            ItemName = <<Name/binary, $_, ItemValue/binary>>,
            Answer = case proplists:get_value(proplists:get_value(ItemName, Answers), Options) of
                undefined -> undefined;
                Text -> Text
            end,
            #{
                <<"name">> => ItemName,
                <<"text">> => ItemText,
                <<"answer">> => Answer,
                <<"is_correct">> => Answer =:= OptionText
            }
        end,
        Pairs),
    Total = length(Items),
    Matches = length([ I || #{ <<"is_correct">> := true } = I <- Items ]),
    Needed = matches_needed(Block, Total),
    #{
        <<"items">> => Items,
        <<"total">> => Total,
        <<"matches">> => Matches,
        <<"needed">> => Needed,
        <<"is_answered">> => lists:any(fun(#{ <<"answer">> := A }) -> A =/= undefined end, Items),
        <<"is_correct">> => Total > 0 andalso Matches >= Needed
    }.

%% Lines without an item or without an option have no correct match.
test_pairs(Matching, Context) ->
    [
        Pair || {{_, Item}, {_, Option}} = Pair <- filter_survey_prepare_matching:pairs(Matching, Context),
        Item =/= <<>>,
        Option =/= <<>>
    ].

%% Without a valid number all matches are needed.
matches_needed(Block, Total) ->
    try z_convert:to_integer(maps:get(<<"test_matches_needed">>, Block, undefined)) of
        N when is_integer(N), N > 0 -> erlang:min(N, Total);
        _ -> Total
    catch
        _:_ -> Total
    end.

is_points_per_match(Block) ->
    maps:get(<<"test_points_mode">>, Block, undefined) =:= <<"match">>.

is_test(Block) ->
    z_convert:to_bool(maps:get(<<"is_test">>, Block, false)).


