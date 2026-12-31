%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Structured, plain-text comparisons for saved resources. Templates
%% escape every value. Keep the merge screen's flat diff independent of this.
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

-module(backup_revision_diff).
-export([groups/3, restore_summary/3]).
-include_lib("zotonic_core/include/zotonic.hrl").

%% Always compare the restore target to the live page, even if the viewer
%% is currently comparing two historical snapshots.
-spec restore_summary(integer(), map(), z:context()) -> map().
restore_summary(Id, Saved, C) ->
    case m_rsc:get(Id, C) of
        undefined -> #{};
        Live ->
            Visible = maps:filter(fun(K, _) -> z_acl:rsc_prop_visible(Id, K, C) end, Saved),
            Groups = groups(Live, Visible, C),
            #{content => lists:usort([Label || #{kind := content, rows := Rows} <- Groups,
                                              #{label := Label} <- Rows]),
              blocks => length([ok || #{kind := block} <- Groups]),
              details => lists:sum([length(Rows) || #{kind := details, rows := Rows} <- Groups])}
    end.

-spec groups(map(), map(), z:context()) -> [map()].
groups(A, B, Context) ->
    Content = [<<"title">>, <<"short_title">>, <<"subtitle">>, <<"summary">>, <<"body">>, <<"body_extra">>],
    Metadata = [<<"id">>, <<"version">>, <<"modified">>, <<"modifier_id">>, <<"backup_uri_aliases">>],
    Other = [ K || K <- keys(A, B) -- (Content ++ Metadata ++ [<<"blocks">>]),
                   not is_pivot(K) ],
    group(content, fields(Content, A, B, Context))
    ++ blocks(maps:get(<<"blocks">>, A, []), maps:get(<<"blocks">>, B, []), Context)
    ++ group(details, fields(Other, A, B, Context)).

is_pivot(<<"pivot_", _/binary>>) -> true;
is_pivot(_) -> false.

group(_, []) -> [];
group(Kind, Rows) -> [#{kind => Kind, rows => Rows}].

keys(A, B) -> lists:usort(maps:keys(A) ++ maps:keys(B)).

fields(Keys, A, B, C) ->
    lists:append([rows([label(K)], K, maps:get(K, A, undefined), maps:get(K, B, undefined), C)
                  || K <- Keys]).

%% An exact match takes precedence over a positional guess for unnamed
%% blocks. Consume each match once, even when a block was duplicated.
blocks(A, B, C) when is_list(A), is_list(B) ->
    Old = lists:enumerate(A),
    New = lists:enumerate(B),
    {Matched, Left} = lists:foldl(fun match_pass/2, {New, Old}, [exact, identity, regenerated]),
    Pairs = [ {I, V, J, W} || {J, W, {I, V}} <- Matched ],
    Previous = lists:sort([I || {I,_,_,_} <- Pairs]),
    {Groups,_} = lists:mapfoldl(fun
        ({J, W, {I, V}}, [Expected|Rest]) ->
            {block(I, V, J, W, I =/= Expected andalso I =/= J, C), Rest};
        ({J, W}, Rest) -> {block(undefined, #{}, J, W, false, C), Rest}
    end, Previous, Matched),
    lists:append(Groups ++ [block(I,V,undefined,#{},false,C) || {I,V} <- Left]);
blocks(A, B, C) ->
    group(content, rows([<<"Blocks">>], <<"blocks">>, A, B, C)).

match_pass(Pass, {Items, Old}) ->
    lists:mapfoldl(fun
        ({J, W} = Item, Available) ->
            case lists:search(fun({_, V}) -> matches(Pass, V, W) end, Available) of
                {value, Pair} -> {{J, W, Pair}, lists:delete(Pair, Available)};
                false -> {Item, Available}
            end;
        (Matched, Available) -> {Matched, Available}
    end, Old, Items).

matches(exact, V, W) -> V =:= W;
matches(identity, V, W) when is_map(V), is_map(W) ->
    identity(V) =:= identity(W);
%% Survey page breaks can get a fresh generated name on every save.
matches(regenerated, #{<<"name">> := A} = V, #{<<"name">> := B} = W)
        when is_binary(A), byte_size(A) =:= 20, is_binary(B), byte_size(B) =:= 20 ->
    generated_name(V) andalso maps:remove(<<"name">>, V) =:= maps:remove(<<"name">>, W);
matches(_, _, _) -> false.

identity(M) ->
    {maps:get(<<"type">>, M, undefined), maps:get(<<"name">>, M, <<>>),
     maps:get(<<"id">>, M, undefined)}.

block(I, V, J, W, Moved, C) ->
    M = case J of undefined -> V; _ -> W end,
    Data = case is_map(M) of true -> M; false -> #{} end,
    Rows = case is_map(V) andalso is_map(W) of
        true -> fields(keys(V,W) -- [<<"type">>, <<"name">>], V, W, C);
        false -> rows([<<"Value">>], value, V, W, C)
    end,
    case Rows =:= [] andalso not Moved andalso is_integer(I) andalso is_integer(J) of
        true -> [];
        false ->
            [#{kind => block, old_index => I, new_index => J, moved => Moved,
               type => label(maps:get(<<"type">>, Data, <<"block">>)),
               name => block_label(Data, C), rows => Rows}]
    end.

%% Generated survey identifiers are useful for matching, but a question
%% or heading gives the editor a better way to recognise the block.
block_label(Data, C) ->
    Name = maps:get(<<"name">>, Data, <<>>),
    case z_utils:is_empty(Name) orelse generated_name(Data) of
        true -> block_heading(Data, C);
        false -> Name
    end.

generated_name(#{<<"type">> := <<"survey_", _/binary>>, <<"name">> := <<_:20/binary>>}) -> true;
generated_name(_) -> false.

block_heading(Data, C) ->
    Title = maps:get(<<"prompt">>, Data, maps:get(<<"title">>, Data, <<>>)),
    z_string:truncatechars(text(title, z_trans:lookup_fallback(Title, C), C), 70).

rows(_, _, A, A, _) -> [];
rows(Path, K, #trans{tr=Tr}, B, C) -> translations(Path, K, maps:from_list(Tr), languages(B), C);
rows(Path, K, A, #trans{tr=Tr}, C) -> translations(Path, K, languages(A), maps:from_list(Tr), C);
rows(Path, K, undefined, B, C) when is_map(B) -> rows(Path, K, #{}, B, C);
rows(Path, K, A, undefined, C) when is_map(A) -> rows(Path, K, A, #{}, C);
rows(Path, _, A, B, C) when is_map(A), is_map(B) ->
    lists:append([rows(Path ++ [label(K)], K, maps:get(K,A,undefined), maps:get(K,B,undefined), C)
                  || K <- keys(A,B)]);
rows(Path, K, undefined, B, C) when is_list(B) -> rows(Path, K, [], B, C);
rows(Path, K, A, undefined, C) when is_list(A) -> rows(Path, K, A, [], C);
rows(Path, K, A, B, C) when is_list(A), is_list(B) ->
    case lists:any(fun is_map/1, A ++ B) of
        true ->
            Pairs = lists:zip(A, B, {pad, {undefined,undefined}}),
            lists:append([rows(Path ++ [integer_to_binary(I)], K, X, Y, C)
                          || {I,{X,Y}} <- lists:enumerate(Pairs)]);
        false -> leaf(Path, K, A, B, C)
    end;
rows(Path, K, A, B, C) -> leaf(Path, K, A, B, C).

languages(#trans{tr=Tr}) -> maps:from_list(Tr);
languages(undefined) -> #{};
languages(V) -> #{undefined => V}.

translations(Path, K, A, B, C) ->
    [ R#{language => Lang} || Lang <- keys(A,B),
      R <- rows(Path, K, maps:get(Lang,A,undefined), maps:get(Lang,B,undefined), C) ].

leaf(Path, K, A, B, C) ->
    Old = text(K, A, C),
    New = text(K, B, C),
    Row = #{label => iolist_to_binary(lists:join(<<" › "/utf8>>, Path))},
    case {Old, New} of
        {Same, Same} when is_binary(A), is_binary(B), A =/= B ->
            [Row#{old => A, new => B, markup => true}];
        {Same, Same} -> [];
        _ -> [Row#{old => Old, new => New}]
    end.

text(_, undefined, _) -> <<>>;
text(_, B, _) when is_binary(B) ->
    z_html:unescape(z_html:strip(binary:replace(B, [<<"</p>">>, <<"<br>">>, <<"<br/>">>, <<"<br />">>], <<"\n">>, [global])));
text(_, {{_,_,_},{_,_,_}} = D, C) -> z_datetime:format(D, "Y-m-d H:i:s", C);
text(K, Id, C) when is_integer(Id), (K =:= <<"category_id">> orelse K =:= <<"content_group_id">>
    orelse K =:= <<"rsc_id">> orelse K =:= <<"creator_id">>) ->
    Title = z_trans:lookup_fallback(m_rsc:p(Id, title, C), C),
    iolist_to_binary([text(title, Title, C), <<" #">>, integer_to_binary(Id)]);
text(<<"language">>, L, C) when is_list(L) -> text(list, lists:sort(L), C);
text(_, L, C) when is_list(L) ->
    iolist_to_binary(lists:join(<<", ">>, [text(item, X, C) || X <- L]));
text(_, V, _) when is_tuple(V); is_map(V) -> iolist_to_binary(io_lib:format("~p", [V]));
text(_, V, _) -> z_convert:to_binary(V).

label(<<"seo_title">>) -> <<"SEO title">>;
label(<<"seo_desc">>) -> <<"SEO description">>;
label(<<"survey_thurstone">>) -> <<"Multiple choice">>;
label(<<"survey_yesno">>) -> <<"Yes / No">>;
label(<<"survey_page_break">>) -> <<"Page break">>;
label(<<"survey_page_options">>) -> <<"Page options">>;
label(<<"survey_", Type/binary>>) -> label(Type);
label(K) ->
    S = binary:replace(z_convert:to_binary(K), <<"_">>, <<" ">>, [global]),
    string:titlecase(S).
