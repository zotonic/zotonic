%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Check typed answers against the words and phrases of a short or long
%% answer test question.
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

-module(survey_test_words).

-export([
    test_result/2,
    test_max_points/1,
    prep_answer_score/2,
    phrases/1,
    is_match/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

%% @doc Check the answer. Every field with a matching word or phrase gives its
%% points. The answer is correct if enough fields match.
-spec test_result(Block, Answer) -> map() when
    Block :: map(),
    Answer :: binary() | undefined.
test_result(Block, Answer) ->
    Fields = fields(Block),
    Text = normalize(z_convert:to_binary(Answer)),
    Matched = [
        Points || {Points, Phrases} <- Fields,
        lists:any(fun(Phrase) -> is_match_1(Phrase, Text) end, Phrases)
    ],
    Total = length(Fields),
    Matches = length(Matched),
    Needed = matches_needed(Block, Total),
    #{
        <<"total">> => Total,
        <<"matches">> => Matches,
        <<"needed">> => Needed,
        <<"points">> => lists:sum(Matched),
        <<"is_answered">> => Text =/= <<>>,
        <<"is_correct">> => Total > 0 andalso Matches >= Needed
    }.

%% @doc The points if all fields match.
-spec test_max_points(Block) -> non_neg_integer() when
    Block :: map().
test_max_points(Block) ->
    sum_points(fields(Block), 0).

sum_points([], Total) ->
    Total;
sum_points([{Points, _} | Fields], Total) when is_integer(Points) ->
    sum_points(Fields, Total + Points).

%% @doc The given answer and its points, for the exports.
-spec prep_answer_score(Block, Answers) -> [ binary() | integer() ] when
    Block :: map(),
    Answers :: [ {binary(), proplists:proplist()} ].
prep_answer_score(_Block, []) ->
    [ <<>>, 0 ];
prep_answer_score(_Block, [{_Name, Answer}|_]) ->
    [
        z_convert:to_binary(proplists:get_value(answer, Answer)),
        proplists:get_value(points, Answer, 0)
    ].

%% The words of all languages are used, so that the score does not depend on the
%% language of the respondent or of the editor that recalculates the scores.
%% Fields without any word are ignored.
fields(Block) ->
    lists:filtermap(
        fun(Field) ->
            case phrases(maps:get(<<"words">>, Field, <<>>)) of
                [] -> false;
                Phrases -> {true, {points(maps:get(<<"points_int">>, Field, undefined)), Phrases}}
            end
        end,
        case maps:get(<<"test_answers">>, Block, []) of
            Fs when is_list(Fs) -> Fs;
            _ -> []
        end).

points(Value) ->
    case to_integer(Value) of
        N when is_integer(N) -> erlang:max(0, N);
        undefined -> 1
    end.

%% One field is needed, unless the editor chose another number or all fields.
matches_needed(#{ <<"test_matches_needed">> := <<"all">> }, Total) ->
    Total;
matches_needed(Block, Total) ->
    case to_integer(maps:get(<<"test_matches_needed">>, Block, undefined)) of
        N when is_integer(N), N > 0 -> erlang:min(N, Total);
        _ -> erlang:min(1, Total)
    end.

to_integer(Value) ->
    try z_convert:to_integer(Value)
    catch _:_ -> undefined
    end.

%% @doc Split the comma separated words and phrases. The texts of a resource are
%% stored with html entities.
-spec phrases(Words) -> [ binary() ] when
    Words :: binary() | z:trans() | undefined.
phrases(#trans{ tr = Tr }) ->
    lists:usort(lists:flatmap(fun({_, Text}) -> phrases(Text) end, Tr));
phrases(undefined) ->
    [];
phrases(Text) ->
    Parts = binary:split(z_html:unescape(z_convert:to_binary(Text)), <<",">>, [ global ]),
    [ P || P <- lists:map(fun normalize/1, Parts), P =/= <<>> ].

%% @doc Check if the text has the word or phrase. Upper and lower case are the
%% same, and only whole words match: "sun" is not found in "Sunday".
-spec is_match(Phrase, Text) -> boolean() when
    Phrase :: binary(),
    Text :: binary().
is_match(Phrase, Text) ->
    is_match_1(normalize(Phrase), normalize(Text)).

is_match_1(<<>>, _Text) ->
    false;
is_match_1(Phrase, Text) ->
    Quoted = re:replace(Phrase, <<"[][.^$*+?(){}|\\\\#/-]">>, <<"\\\\&">>, [ global, unicode, {return, binary} ]),
    RE = <<(before(Phrase))/binary, Quoted/binary, (behind(Phrase))/binary>>,
    re:run(Text, RE, [ unicode, ucp, {capture, none} ]) =:= match.

%% A number is also not found in a longer, decimal or negative number.
before(Phrase) ->
    case re:run(Phrase, <<"^(?:(\\d)|[\\p{L}\\p{N}\\p{M}])">>, [ unicode, ucp ]) of
        nomatch -> <<>>;
        {match, [_]} -> <<"(?<![\\p{L}\\p{N}\\p{M}])">>;
        {match, [_,_]} -> <<"(?<![\\p{L}\\p{N}\\p{M}-])(?<!\\d[.,])">>
    end.

behind(Phrase) ->
    case re:run(Phrase, <<"(?:(\\d)|[\\p{L}\\p{N}\\p{M}])$">>, [ unicode, ucp ]) of
        nomatch -> <<>>;
        {match, [_]} -> <<"(?![\\p{L}\\p{N}\\p{M}])">>;
        {match, [_,_]} -> <<"(?![\\p{L}\\p{N}\\p{M}])(?![.,]\\d)">>
    end.

%% Lower case, single spaces and straight quotes.
normalize(Text) ->
    case unicode:characters_to_nfc_binary(string:casefold(Text)) of
        T when is_binary(T) ->
            T1 = binary:replace(T, [ <<"‘"/utf8>>, <<"’"/utf8>> ], <<"'">>, [ global ]),
            T2 = re:replace(T1, <<"\\s+">>, <<" ">>, [ global, unicode, ucp, {return, binary} ]),
            z_string:trim(T2);
        _ ->
            <<>>
    end.
