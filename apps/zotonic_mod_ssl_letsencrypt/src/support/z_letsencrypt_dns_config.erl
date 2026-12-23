%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Store DNS credentials per site and select the most specific zone.
%% Only provider adapters need the credentials. Templates and the ACME client
%% use zone names and provider identifiers.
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

-module(z_letsencrypt_dns_config).

-include_lib("public_key/include/public_key.hrl").

-export([provider_modules/1, routes/1, credentials/3, load_routes/1, save/2, remove/2, route/2]).

%% The module manager registers both ordinary and process-bound observers.
-spec provider_modules(z:context()) -> [binary()].
provider_modules(Context) ->
    Observers = z_notifier:get_observers(ssl_letsencrypt_dns, Context),
    lists:usort(lists:filtermap(fun
        ({_, {Module, _}, _}) -> module_name(Module);
        ({_, {Module, _, _}, _}) -> module_name(Module);
        (_) -> false
    end, Observers)).

module_name(Module) when is_atom(Module) ->
    Name = atom_to_binary(Module, utf8),
    case keys(Name) of
        undefined -> {true, Name};
        _ -> false
    end;
module_name(_) ->
    false.

-spec routes(z:context()) -> [{binary(), binary()}].
routes(Context) ->
    case load_routes(Context) of
        {ok, Routes} -> Routes;
        {error, _} -> []
    end.

%% Only a missing file implies HTTP-only operation. An unreadable or damaged
%% configuration must stop issuance instead of changing validation methods.
-spec load_routes(z:context()) -> {ok, list()} | {error, term()}.
load_routes(Context) ->
    case read(Context) of
        {ok, Zones} ->
            Routes = [{Zone, Provider} || {Zone, #{<<"provider">> := Provider}} <- maps:to_list(Zones),
                is_binary(Provider), z_letsencrypt_utils:check_host(Zone)],
            case length(Routes) =:= map_size(Zones) of
                true -> {ok, lists:sort(Routes)};
                false -> {error, invalid_config}
            end;
        Error -> Error
    end.

%% Walk from most specific zone to least specific, on label boundaries.
-spec route(binary(), list()) -> {binary(), binary()} | undefined.
route(<<"*.", Domain/binary>>, Routes) ->
    route(Domain, Routes);
route(_, []) ->
    undefined;
route(Domain, Routes) ->
    case lists:keyfind(Domain, 1, Routes) of
        false ->
            case binary:split(Domain, <<".">>) of
                [_, Parent] -> route(Parent, Routes);
                [_] -> undefined
            end;
        Match -> Match
    end.

-spec credentials(binary(), binary(), z:context()) -> map().
credentials(Zone, Provider, Context) ->
    {ok, #{Zone := #{<<"provider">> := Provider} = Config}} = read(Context),
    Config.

-spec save(map(), z:context()) -> ok | {error, term()}.
save(Fields, Context) ->
    Zone = z_string:to_lower(field(<<"zone">>, Fields)),
    Provider = field(<<"provider">>, Fields),
    update(Zone, fun(Zones) ->
        Previous = maps:get(Zone, Zones, #{}),
        case settings(Provider, Fields, Previous, Context) of
            {ok, Config} ->
                case z_letsencrypt_utils:check_host(Zone) of
                    true -> {ok, Zones#{Zone => Config}};
                    false -> {error, invalid_zone}
                end;
            Error -> Error
        end
    end, Context).

-spec remove(binary(), z:context()) -> ok | {error, term()}.
remove(Zone, Context) ->
    update(Zone, fun(Zones) -> {ok, maps:remove(Zone, Zones)} end, Context).

%% Passwords may include spaces, including at the beginning or end.
field(<<"password">> = Key, Fields) ->
    maps:get(Key, Fields, <<>>);
field(Key, Fields) ->
    case maps:get(Key, Fields, <<>>) of
        B when is_binary(B), byte_size(B) =< 16384 -> z_string:trim(B);
        _ -> <<>>
    end.

settings(Provider, Fields, Previous, Context) ->
    case keys(Provider) of
        undefined ->
            % Keep existing manually named providers editable. Only active
            % observer modules can be selected for new routes.
            case maps:get(<<"provider">>, Previous, undefined) =:= Provider
                orelse lists:member(Provider, provider_modules(Context))
            of
                true -> {ok, #{<<"provider">> => Provider}};
                false -> {error, invalid_provider}
            end;
        Keys ->
            Old = case Previous of
                #{<<"provider">> := Provider} -> Previous;
                _ -> #{}
            end,
            Settings = maps:from_list([{K, case field(K, Fields) of
                <<>> -> maps:get(K, Old, <<>>);
                V -> V
            end} || K <- Keys]),
            case lists:all(fun({K, V}) -> valid(K, V) end, maps:to_list(Settings)) of
                true -> {ok, Settings#{<<"provider">> => Provider}};
                false -> {error, invalid_credentials}
            end
    end.

keys(<<"transip">>) -> [<<"login">>, <<"private_key">>];
keys(<<"eurodns">>) -> [<<"app_id">>, <<"api_key">>];
keys(<<"hetzner">>) -> [<<"hetzner_token">>];
keys(<<"godaddy">>) -> [<<"godaddy_token">>];
keys(<<"openprovider">>) -> [<<"username">>, <<"password">>];
keys(<<"inwx">>) -> [<<"username">>, <<"password">>];
keys(<<"ovhcloud">>) -> [<<"region">>, <<"application_key">>, <<"application_secret">>, <<"consumer_key">>];
keys(<<"cloudflare">>) -> [<<"cloudflare_zone_id">>, <<"cloudflare_token">>];
keys(<<"digitalocean">>) -> [<<"digitalocean_token">>];
keys(<<"route53">>) -> [<<"hosted_zone_id">>, <<"access_key_id">>, <<"secret_access_key">>];
keys(_) -> undefined.

valid(_, <<>>) -> false;
valid(<<"cloudflare_zone_id">>, Id) ->
    re:run(Id, <<"^[0-9a-fA-F]{32}$">>, [{capture, none}]) =:= match;
valid(<<"hosted_zone_id">>, Id) ->
    re:run(Id, <<"^Z[A-Z0-9]{1,31}$">>, [{capture, none}]) =:= match;
valid(<<"password">>, B) -> is_binary(B) andalso byte_size(B) =< 16384;
valid(<<"region">>, Region) -> lists:member(Region, [<<"eu">>, <<"ca">>, <<"us">>]);
valid(<<"private_key">>, Pem) ->
    try
        [Entry] = public_key:pem_decode(Pem),
        is_record(public_key:pem_entry_decode(Entry), 'RSAPrivateKey')
    catch _:_ -> false end;
valid(_, B) ->
    re:run(B, <<"^[!-~]+$">>, [{capture, none}]) =:= match.

update(Zone, Fun, Context) ->
    case z_acl:is_admin(Context) of
        false -> {error, eacces};
        true ->
            Result = global:trans({{?MODULE, z_context:site(Context)}, self()}, fun() ->
                case read(Context) of
                    {ok, Zones} ->
                        case Fun(Zones) of
                            {ok, New} -> write(New, Context);
                            Error -> Error
                        end;
                    Error -> Error
                end
            end),
            case Result of
                ok ->
                    Server = z_utils:name_for_site(mod_ssl_letsencrypt, Context),
                    gen_server:cast(Server, {clear_dns_test, Zone});
                Error -> Error
            end
    end.

path(Context) ->
    {ok, Dir} = z_sites_config:security_dir(z_context:site(Context)),
    filename:join([Dir, "letsencrypt", "dns.json"]).

read(Context) ->
    try read_file(path(Context))
    catch _:_ -> {error, invalid_config} end.

read_file(Path) ->
    case file:read_file(Path) of
        {error, enoent} -> {ok, #{}};
        {ok, Data} ->
            case z_json:decode(Data) of
                Zones when is_map(Zones) -> {ok, Zones};
                _ -> {error, invalid_config}
            end;
        Error -> Error
    end.

write(Zones, Context) ->
    Path = path(Context),
    Temp = z_convert:to_list(Path) ++ "." ++ binary_to_list(z_ids:id(16)),
    try
        ok = filelib:ensure_dir(Path),
        {ok, F} = file:open(Temp, [write, binary, exclusive]),
        try
            ok = file:change_mode(Temp, 8#600),
            ok = file:write(F, z_json:encode(Zones))
        after
            ok = file:close(F)
        end,
        file:rename(Temp, Path)
    catch _:_ -> {error, write_failed}
    after file:delete(Temp) end.
