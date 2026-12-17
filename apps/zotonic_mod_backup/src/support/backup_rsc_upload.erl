%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2021 Marc Worrell
%% @doc Restore a page from JSON or a legacy BERT backup.
%% @end

%% Copyright 2010-2021 Marc Worrell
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
-module(backup_rsc_upload).

-export([
    rsc_upload/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

rsc_upload(#rsc_upload{id=Id, format=bert, data=Data}, Context) ->
    case decode_bert(Data) of
        [ {OtherId, Props} ] when is_list(Props), is_integer(OtherId) ->
            rsc_upload(Id, Props, Context);
        [ {Prop,_} | _ ] = Props when is_list(Props), is_atom(Prop) ->
            rsc_upload(Id, Props, Context);
        [ Props ] when is_map(Props) ->
            rsc_upload(Id, Props, Context);
        _ ->
            {error, badarg}
    end;
rsc_upload(#rsc_upload{id=Id, format=json, data=Data}, Context) ->
    try maybe_json_decode(Data) of
        JSON -> restore_json(Id, JSON, Context)
    catch
        error:_ -> {error, badarg}
    end.

%% A local backup must update the selected page, even when the original
%% resource still exists. Do not fetch media or follow remote references.
restore_json(Id, #{<<"zotonic_backup">> := 1, <<"categories">> := [_|_] = Categories,
                   <<"resource">> := Props}, Context) when is_map(Props), map_size(Props) > 0 ->
    case lists:all(fun is_binary/1, Categories) of
        true -> rsc_upload(Id, Props#{<<"computed_category">> => Categories}, Context);
        false -> {error, badarg}
    end;
restore_json(_, #{<<"zotonic_backup">> := _}, _) ->
    {error, badarg};
restore_json(Id, [JSON], Context) when is_map(JSON) ->
    restore_json(Id, JSON, Context);
restore_json(Id, #{<<"uri">> := Uri, <<"resource">> := Props, <<"is_a">> := Cats} = JSON, Context)
        when is_binary(Uri), is_map(Props), is_list(Cats) ->
    %% m_rsc_import resolves a local URI without updating the page.
    case z_context:is_site_url(Uri, Context) of
        true ->
            restore_json(Id, #{<<"zotonic_backup">> => 1, <<"categories">> => lists:reverse(Cats),
                <<"resource">> => local_values(Props)}, Context);
        false -> import_json(Id, JSON, Context)
    end;
restore_json(Id, JSON, Context) when is_map(JSON) ->
    import_json(Id, JSON, Context);
restore_json(_, _, _) ->
    {error, badarg}.

%% Undo the related-resource descriptors produced by m_rsc_export:full/2.
local_values(#{<<"id">> := Id, <<"uri">> := Uri, <<"is_a">> := Cats})
        when is_integer(Id), is_binary(Uri), is_list(Cats) -> Id;
local_values(Map) when is_map(Map) -> maps:map(fun(_, V) -> local_values(V) end, Map);
local_values(List) when is_list(List) -> lists:map(fun local_values/1, List);
local_values(Value) -> Value.

import_json(Id, JSON, Context) ->
    case m_rsc_import:import(Id, JSON, [is_authoritative], Context) of
        {ok, {LocalId, _}} when Id =:= undefined; LocalId =:= Id -> {ok, LocalId};
        {ok, _} -> {error, badarg};
        {error, _} = Error -> Error
    end.

%% Older backups contain either native Erlang maps or BERT container tags.
%% Only convert tags after decoding the external term safely.
decode_bert(Data) ->
    case z_upload:decode_term(Data) of
        {ok, Term} ->
            try from_bert(Term) catch error:_ -> invalid end;
        _ -> invalid
    end.

from_bert({bert, nil}) -> [];
from_bert({bert, true}) -> true;
from_bert({bert, false}) -> false;
from_bert({bert, dict, Pairs}) -> maps:from_list(from_bert(Pairs));
from_bert(T) when is_list(T) -> lists:map(fun from_bert/1, T);
from_bert(T) when is_tuple(T) -> list_to_tuple(from_bert(tuple_to_list(T)));
from_bert(T) -> T.

maybe_json_decode(Data) when is_binary(Data) ->
    z_json:decode(Data);
maybe_json_decode(Data) ->
    Data.


rsc_upload(Id, Props, Context) ->
    Pairs = case is_map(Props) of
        true -> maps:to_list(Props);
        false -> Props
    end,
    case Pairs =/= [] andalso lists:all(fun
        ({K, _}) -> is_atom(K) orelse is_binary(K);
        (_) -> false
    end, Pairs) of
        true -> restore_props(Id, Props, Context);
        false -> {error, badarg}
    end.

restore_props(undefined, Props, Context) ->
    m_rsc_update:insert(update_props(Props, Context), [{is_escape_texts, false}, is_import], Context);
restore_props(Id, Props, Context) when is_integer(Id) ->
    m_rsc_update:update(Id, update_props(Props, Context), [{is_escape_texts, false}, is_import], Context).

update_props(Props, Context) when is_map(Props) ->
    UpdateProps = maps:filter(
        fun(K, _V) ->
            is_updateable(K)
        end,
        Props),
    UpdateProps#{
        <<"category">> => map_category(Props, Context)
    };
update_props(Props, Context) when is_list(Props) ->
    UpdateProps = lists:filter(fun({K,_}) ->
                                    is_updateable(z_convert:to_binary(K))
                               end,
                               Props),
    [{category, map_category(Props, Context)} | UpdateProps ].

map_category(#{ <<"computed_category">> := CompCat }, Context) when is_list(CompCat) ->
    case lists:dropwhile(fun(Name) ->
                            case m_category:name_to_id(Name, Context) of
                                {ok, _} -> false;
                                {error, _} -> true
                            end
                         end,
                         CompCat) of
        [] -> other;
        [N|_] -> N
    end;
%% The last native .bert exporter saved m_rsc:get/2 without computed_category.
map_category(#{<<"category_id">> := Id}, Context) when is_integer(Id) ->
    case m_category:id_to_name(Id, Context) of
        undefined -> other;
        Name -> Name
    end;
map_category(Props, _Context) when is_map(Props) ->
    other;
map_category(Props, Context) when is_list(Props) ->
    case proplists:get_value(computed_category, Props) of
        undefined ->
            other;
        List ->
            case lists:dropwhile(fun(Name) ->
                                    case m_category:name_to_id(Name, Context) of
                                        {ok, _} -> false;
                                        {error, _} -> true
                                    end
                                 end,
                                 List) of
                [] -> other;
                [N|_] -> N
            end
    end.

is_updateable(<<"id">>) -> false;
is_updateable(<<"category_id">>) -> false;
is_updateable(<<"category">>) -> false;
is_updateable(<<"version">>) -> false;
is_updateable(<<"medium">>) -> false;
is_updateable(<<"created">>) -> false;
is_updateable(<<"creator_id">>) -> false;
is_updateable(<<"modified">>) -> false;
is_updateable(<<"modifier_id">>) -> false;
is_updateable(<<"page_url">>) -> false;
is_updateable(<<"props">>) -> false;
is_updateable(<<"computed_", _/binary>>) -> false;
is_updateable(<<"pivot_", _/binary>>) -> false;
is_updateable(_) -> true.
