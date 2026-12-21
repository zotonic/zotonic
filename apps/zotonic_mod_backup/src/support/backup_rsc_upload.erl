%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2021 Marc Worrell
%% @doc Restore a page from a JSON backup.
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

rsc_upload(#rsc_upload{id=Id, format=json, data=Data}, Context) ->
    try decode_backup(Data, Context) of
        JSON -> restore_json(Id, JSON, Context)
    catch
        error:_ -> {error, badarg}
    end;
rsc_upload(_, _) ->
    {error, badarg}.

decode_backup(Data, Context) when is_binary(Data) ->
    true = byte_size(Data) =< m_backup:resource_limit(Context),
    z_deserialize:json(Data, backup);
decode_backup(Data, _) when is_map(Data) ->
    true = z_deserialize:is_data(Data),
    Data.

%% A local backup must update the selected page, even when the original
%% resource still exists. Do not fetch media or follow remote references.
restore_json(Id, #{<<"zotonic_backup">> := 1, <<"categories">> := [_|_] = Categories,
                   <<"resource">> := Props} = Backup, Context) when is_map(Props), map_size(Props) > 0 ->
    case lists:all(fun is_binary/1, Categories) of
        true ->
            %% Older backups did not distinguish filtered exports from complete snapshots.
            Options = case maps:get(<<"complete">>, Backup, false) of
                true -> [replace_custom_props];
                _ -> []
            end,
            save_props(Id, Props#{<<"computed_category">> => Categories}, Options, Context);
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
        true when Cats =/= [], map_size(Props) > 0 ->
            %% Ordinary exports may contain only a subset of properties.
            case lists:all(fun is_binary/1, Cats) of
                true -> save_props(Id, (local_values(Props))#{<<"computed_category">> => lists:reverse(Cats)}, [], Context);
                false -> {error, badarg}
            end;
        true -> {error, badarg};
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

save_props(undefined, Props, _Options, Context) ->
    m_rsc_update:insert(update_props(Props, Context), [{is_escape_texts, false}, is_import], Context);
save_props(Id, Props, Options, Context) when is_integer(Id) ->
    m_rsc_update:update(Id, update_props(Props, Context), [{is_escape_texts, false}, is_import | Options], Context).

update_props(#{<<"computed_category">> := Categories} = Props, Context) ->
    Update = maps:filter(fun(K, _) -> is_updateable(K) end, Props),
    Update#{<<"category">> => map_category(Categories, Context)}.

map_category([], _) -> other;
map_category([Name | Rest], Context) ->
    case m_category:name_to_id(Name, Context) of
        {ok, _} -> Name;
        {error, _} -> map_category(Rest, Context)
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
