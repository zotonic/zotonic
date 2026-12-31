%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2012 Marc Worrell

%% Copyright 2012 Marc Worrell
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

-module(filter_survey_prepare_matching).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "template_filter", "surveys", "structured_data", "transform"]
}).
-moduledoc("
Prepare the items and options of a survey matching question for rendering.

Each translated input line is split at `=` into an item and its matching
option. Optional `value#label` markers provide stable submitted values. The
result contains separate `items` and randomized `options` lists, together with
the question's test settings.

Options with identical texts are listed once in `menu_options`, for the drop-down
menus. `options` keeps all of them, as stored answers can refer to any option.
`correct_options` has for every item the value of its own option in the menu.
").

-export([
    survey_prepare_matching/2,
    pairs/2,
    split_markers/1
]).

-spec survey_prepare_matching( map(), z:context() ) -> map().
survey_prepare_matching(Blk, Context) ->
    TextPairs = pairs(maps:get(<<"matching">>, Blk, <<>>), Context),
    Pairs = maybe_randomize(
                z_convert:to_bool(maps:get(<<"is_random">>, Blk, false)),
                TextPairs),
    {Qs1,As1} = lists:unzip(Pairs),
    Unique = unique_options([ Option || {_, Option} <- TextPairs ]),
    Correct = [ {ItemValue, element(1, lists:keyfind(Text, 2, Unique))} || {{ItemValue, _}, {_, Text}} <- Pairs ],
    Props = #{
        <<"items">> => Qs1,
        <<"options">> => z_utils:randomize(As1),
        <<"menu_options">> => z_utils:randomize(Unique),
        <<"correct_options">> => Correct
    },
    case z_convert:to_bool(maps:get(<<"is_test">>, Blk, false)) of
        true ->
            Props#{
                <<"is_test">> => true,
                <<"is_test_direct">> => z_convert:to_bool(maps:get(<<"is_test_direct">>, Blk, false))
            };
        false ->
            Props#{
                <<"is_test">> => false
            }
    end.

%% @doc Keep the first of the options with the same text, in the order of the text.
-spec unique_options([ {Value, Text} ]) -> [ {Value, Text} ] when
    Value :: binary(),
    Text :: binary().
unique_options(Options) ->
    lists:reverse(
        lists:foldl(
            fun({_, Text} = Option, Acc) ->
                case lists:keymember(Text, 2, Acc) of
                    true -> Acc;
                    false -> [ Option | Acc ]
                end
            end,
            [],
            Options)).

%% @doc Split the text into items with their own option, in the order of the text.
%% The values are numbered here, before any randomizing, so that a stored value
%% always refers to the same line.
-spec pairs(Matching, Context) -> [ {Item, Option} ] when
    Matching :: binary() | z:trans() | undefined,
    Context :: z:context(),
    Item :: {Value, Text},
    Option :: {Value, Text},
    Value :: binary(),
    Text :: binary().
pairs(Matching, Context) ->
    Text = z_convert:to_binary(z_trans:lookup_fallback(Matching, Context)),
    {Qs, As} = lists:unzip([ split_option(Line) || Line <- split_lines(Text) ]),
    lists:zip(split_markers(Qs), split_markers(As)).

maybe_randomize(false, List) -> List;
maybe_randomize(true, List) -> z_utils:randomize(List).

split_lines(Text) ->
    Options = binary:split(z_string:trim(Text), <<"\n">>, [ global ]),
    [ z_string:trim(Option) || Option <- Options ].

split_option(Option) ->
    case binary:split(Option, <<"=">>) of
        [ Q, M ] ->
            {z_string:trim(Q), z_string:trim(M)};
        [ Q ] ->
            {z_string:trim(Q), <<>>}
    end.

split_markers(Qs) ->
    split_markers(Qs, 1, []).

split_markers([], _N, Acc) ->
    lists:reverse(Acc);
split_markers([[]|Qs], N, Acc) ->
    split_markers(Qs, N, Acc);
split_markers([Opt|Qs], N, Acc) ->
    split_markers(Qs, N+1, [split_marker(Opt, N)|Acc]).

split_marker(X, N) ->
    case split_kv(z_convert:to_binary(X)) of
        [Opt] -> {z_convert:to_binary(N), Opt};
        [Val,Opt] -> {Val,Opt}
    end.

split_kv(Line) ->
    split_kv(Line, <<>>).

split_kv(<<>>, Acc) -> [Acc];
split_kv(<<"&#", Rest/binary>>, Acc) -> split_kv(Rest, <<Acc/binary, "&#">>);
split_kv(<<"#", Rest/binary>>, Acc) -> [Acc,Rest];
split_kv(<<C/utf8, Rest/binary>>, Acc) -> split_kv(Rest, <<Acc/binary, C/utf8>>).
