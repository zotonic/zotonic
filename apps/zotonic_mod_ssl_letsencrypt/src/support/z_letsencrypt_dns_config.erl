%% Per-site DNS credentials. Keep secrets out of site configuration, templates
%% and the ACME state machine. Only the provider implementation reads them.
-module(z_letsencrypt_dns_config).
-include_lib("public_key/include/public_key.hrl").

-export([routes/1, credentials/3, load_routes/1, save/2, remove/2, route/2]).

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
    update(fun(Zones) ->
        Previous = maps:get(Zone, Zones, #{}),
        case settings(Provider, Fields, Previous) of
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
    update(fun(Zones) -> {ok, maps:remove(Zone, Zones)} end, Context).

%% Passwords may include spaces, including at the beginning or end.
field(<<"password">> = Key, Fields) ->
    maps:get(Key, Fields, <<>>);
field(Key, Fields) ->
    case maps:get(Key, Fields, <<>>) of
        B when is_binary(B), byte_size(B) =< 16384 -> z_string:trim(B);
        _ -> <<>>
    end.

settings(<<"custom">>, Fields, _) ->
    Name = field(<<"custom">>, Fields),
    case re:run(Name, <<"^[a-z][a-z0-9_-]{0,62}$">>, [{capture, none}]) =:= match
        andalso keys(Name) =:= undefined andalso Name =/= <<"custom">>
    of
        true -> {ok, #{<<"provider">> => Name}};
        false -> {error, invalid_provider}
    end;
settings(Provider, Fields, Previous) ->
    case keys(Provider) of
        undefined -> {error, invalid_provider};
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

update(Fun, Context) ->
    case z_acl:is_admin(Context) of
        false -> {error, eacces};
        true ->
            global:trans({{?MODULE, z_context:site(Context)}, self()}, fun() ->
                case read(Context) of
                    {ok, Zones} ->
                        case Fun(Zones) of
                            {ok, New} -> write(New, Context);
                            Error -> Error
                        end;
                    Error -> Error
                end
            end)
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
