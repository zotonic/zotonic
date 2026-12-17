%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Restrict inbound record types and validate their fields and placement.
%% Unknown JSON types remain maps. UBF already materializes tuples, so an
%% unrecognized record must reject the entire request.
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

-module(z_deserialize).
-include_lib("zotonic.hrl").
-export([json/2, ubf/2, is_data/1]).

-type policy() :: data | transport.
-define(MAX_DEPTH, 64).
-define(DATA_RECORDS, [trans, rsc_tree, ratio]).

-spec json(binary() | undefined, policy() | database | backup) -> term().
json(undefined, _) -> undefined;
json(Bin, Policy) ->
    {Scope, Format, Records} = case Policy of
        database -> {data, database, [rsc_list | ?DATA_RECORDS]};
        backup -> {data, backup, [rsc_list | ?DATA_RECORDS]};
        data -> {data, json, ?DATA_RECORDS};
        transport -> {transport, json, ?DATA_RECORDS}
    end,
    %% Apply date codecs only after we know which values are translated text.
    Term = jsxrecord:decode(Bin, #{records => Records, codecs => []}),
    case {Format, Term} of
        %% The snapshot wraps a resource that already fits the database limit.
        %% Only its properties get a fresh budget, never nested envelopes.
        {backup, #{<<"zotonic_backup">> := 1, <<"resource">> := Props} = Snapshot} when is_map(Props) ->
            Meta = walk(maps:remove(<<"resource">>, Snapshot), data, backup, ?MAX_DEPTH),
            Meta#{<<"resource">> => walk(Props, data, backup, ?MAX_DEPTH)};
        _ ->
            walk(Term, Scope, Format, ?MAX_DEPTH)
    end.

%% ACL group properties arrive as native external terms, without JSON codecs.
-spec is_data(term()) -> boolean().
is_data(Term) ->
    try walk(Term, data, native, ?MAX_DEPTH) of
        Term -> true;
        _ -> false
    catch error:_ -> false end.

-spec ubf(binary(), policy()) -> {ok, term()} | {error, badarg}.
ubf(Bin, Policy) when is_binary(Bin), (Policy =:= data orelse Policy =:= transport) ->
    try
        {ok, Term, Rest} = z_ubf:decode(Bin),
        true = whitespace(Rest),
        {ok, walk(Term, Policy, ubf, ?MAX_DEPTH)}
    catch
        error:_ -> {error, badarg};
        throw:_ -> {error, badarg}
    end;
ubf(_, _) -> {error, badarg}.

whitespace(<<>>) -> true;
whitespace(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t; C =:= $\r; C =:= $\n ->
    whitespace(Rest);
whitespace(_) -> false.

%% Both codecs enter the same record clauses. Never derive a tag atom from
%% input or propagate the transport policy into arbitrary nested objects.
walk(_, _, _, D) when D =< 0 -> error(depth_limit);
walk(#rsc_list{list=Ids} = List, _, Format, _) when Format =:= database; Format =:= backup; Format =:= native ->
    true = lists:all(fun is_integer/1, Ids),
    List;
walk(#trans{tr=Tr}, _, _, _) ->
    #trans{tr=lists:map(fun translation/1, Tr)};
walk(#rsc_tree{id=Id, tree=Children}, _, Format, D) ->
    Tree = lists:map(fun(C) -> #rsc_tree{} = walk(C, data, Format, D-1) end, Children),
    Id1 = walk(Id, data, Format, D-1),
    true = is_integer(Id1) orelse is_map(Id1) orelse optional_id(Id1),
    #rsc_tree{id=Id1, tree=Tree};
walk({ratio, N, Den} = Ratio, _, _, _) when is_integer(N), is_integer(Den), Den =/= 0 ->
    Ratio;
%% jsxrecord's allowlist applies at every depth. Match transport envelopes
%% only at the root and file references only at direct form values.
walk(#{<<"_type">> := <<"postback_event">>} = M, transport, json, D) ->
    walk(#postback_event{
        postback=maps:get(<<"postback">>, M),
        trigger=maps:get(<<"trigger">>, M, undefined),
        target=maps:get(<<"target">>, M, undefined),
        triggervalue=maps:get(<<"triggervalue">>, M, undefined),
        data=maps:get(<<"data">>, M, undefined)
    }, transport, json, D);
walk(#{<<"_type">> := <<"postback_notify">>} = M, transport, json, D) ->
    walk(#postback_notify{
        message=maps:get(<<"message">>, M),
        trigger=maps:get(<<"trigger">>, M, undefined),
        target=maps:get(<<"target">>, M, undefined),
        data=maps:get(<<"data">>, M, undefined)
    }, transport, json, D);
walk(#{<<"_type">> := <<"fileuploader">>} = M, form_value, json, D) ->
    walk({fileuploader, maps:get(<<"name">>, M)}, form_value, json, D);
walk(#postback_event{postback=P, trigger=T, target=Target, triggervalue=V, data=Data} = E,
        transport, Format, D) when is_binary(P) ->
    true = optional_id(T) andalso optional_id(Target),
    true = optional_id(V) orelse (is_list(V) andalso lists:all(fun is_binary/1, V)),
    E#postback_event{data=form(Data, Format, D-1)};
walk(#postback_notify{message=M, trigger=T, target=Target, data=Data} = E,
        transport, Format, D) when is_binary(M) ->
    true = optional_id(T) andalso optional_id(Target),
    E#postback_notify{data=form(Data, Format, D-1)};
walk({fileuploader, Name} = Ref, form_value, _, _) when is_binary(Name), Name =/= <<>> ->
    Ref;
walk({Tag, Value}, _, Format, D) when Tag =:= ok; Tag =:= error ->
    {Tag, walk(Value, data, Format, D-1)};
walk(T, _, _, _) when is_tuple(T), is_atom(element(1, T)) ->
    error(badarg);
walk(T, _, Format, D) when is_tuple(T) ->
    list_to_tuple(walk_list(tuple_to_list(T), Format, D));
walk(M, _, Format, D) when is_map(M), (Format =:= ubf orelse Format =:= native) ->
    maps:fold(fun(K, V, Acc) ->
        Acc#{walk(K, data, Format, D-1) => walk(V, data, Format, D-1)}
    end, #{}, M);
walk(M, _, Format, D) when is_map(M) ->
    Fields = maps:map(fun(_, V) -> walk(V, data, Format, D-1) end, M),
    case Format of
        database -> unescape_type(Fields);
        backup -> unescape_type(Fields);
        _ -> Fields
    end;
walk(L, _, Format, D) when is_list(L) -> walk_list(L, Format, D);
%% The wire codecs recognize UTC datetimes and millisecond timestamps.
walk(<<_:10/binary, $T, _/binary>> = V, _, Format, _)
        when Format =/= ubf, Format =/= native, (byte_size(V) =:= 20 orelse byte_size(V) =:= 24) ->
    jsxrecord:decode(jsxrecord:encode(V), #{records => false});
walk(V, _, _, _) when is_binary(V); is_atom(V); is_number(V) -> V;
walk(_, _, _, _) -> error(badarg).

%% Undo z_json:encode_storage/1 only after jsxrecord has finished. The
%% restored discriminator must never go through record decoding again.
unescape_type(#{<<"_type">> := <<"$zotonic:rsc_list">>} = M) ->
    M#{<<"_type">> => <<"rsc_list">>};
unescape_type(#{<<"_type">> := <<"$zotonic:$zotonic:", Rest/binary>>} = M) ->
    M#{<<"_type">> => <<"$zotonic:", Rest/binary>>};
unescape_type(M) ->
    M.

walk_list(L, Format, D) ->
    lists:map(fun(V) -> walk(V, data, Format, D-1) end, L).

translation({Lang, Text}) when (is_atom(Lang) orelse is_binary(Lang)), is_binary(Text) ->
    {ok, Code} = z_language:to_language_atom(Lang),
    {Code, Text}.

optional_id(V) -> V =:= undefined orelse is_binary(V).

%% Only a direct query field value may refer to a fileuploader session.
%% The fileuploader module still verifies ownership before use.
form(undefined, _, _) -> undefined;
form(#{<<"q">> := Qs} = M, Format, D) ->
    Rest = walk(maps:remove(<<"q">>, M), data, Format, D),
    Rest#{<<"q">> => lists:map(fun(Q) -> query_field(Q, Format, D-2) end, Qs)};
form(M, Format, D) when is_map(M) -> walk(M, data, Format, D);
form({q, Qs}, ubf, D) ->
    {q, lists:map(fun({K, V}) when is_binary(K) ->
        {K, walk(V, form_value, ubf, D-2)}
    end, Qs)}.

query_field(#{<<"name">> := K, <<"value">> := V} = M, Format, D) when is_binary(K) ->
    Rest = walk(maps:remove(<<"value">>, M), data, Format, D),
    Rest#{<<"value">> => walk(V, form_value, Format, D-1)};
query_field(#{<<"name">> := K} = M, Format, D) when is_binary(K) ->
    walk(M, data, Format, D).
