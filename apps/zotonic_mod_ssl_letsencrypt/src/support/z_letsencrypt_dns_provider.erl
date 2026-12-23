%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Publish TXT values through built-in DNS adapters or a site observer.
%% Each successful operation returns a cleanup function bound to the original
%% provider and record, even if the zone configuration changes.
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

-module(z_letsencrypt_dns_provider).

-include_lib("zotonic_mod_ssl_letsencrypt/include/mod_ssl_letsencrypt.hrl").

-export([present/2, http/2]).

-define(HCLOUD, "https://api.hetzner.cloud/v1/").

-spec present(#ssl_letsencrypt_dns{}, z:context()) ->
    {ok, fun(() -> ok | {error, term()})} | {error, term()}.
present(#ssl_letsencrypt_dns{provider = Provider, zone = Zone, name = Name, value = Value} = Msg, Context) ->
    try
        Size = byte_size(Name) - byte_size(Zone) - 1,
        <<Host:Size/binary, ".", Zone/binary>> = Name,
        Add = case Provider of
            <<"transip">> -> fun transip/4;
            <<"eurodns">> -> fun eurodns/4;
            <<"hetzner">> -> fun hetzner/4;
            <<"godaddy">> -> fun godaddy/4;
            <<"openprovider">> -> fun openprovider/4;
            <<"ovhcloud">> -> fun ovhcloud/4;
            <<"inwx">> -> fun inwx/4;
            <<"cloudflare">> -> fun cloudflare/4;
            <<"digitalocean">> -> fun digitalocean/4;
            <<"route53">> -> fun z_letsencrypt_route53:present/4;
            _ -> undefined
        end,
        Cleanup = case Add of
            undefined ->
                ok = notify(Msg, Context),
                fun() -> notify(Msg#ssl_letsencrypt_dns{action = cleanup}, Context) end;
            _ ->
                Config = z_letsencrypt_dns_config:credentials(Zone, Provider, Context),
                Add(Zone, Host, Value, Config)
        end,
        {ok, fun() -> cleanup(Cleanup) end}
    catch
        throw:{dns, Reason} -> {error, Reason};
        _:_ -> {error, provider_failed}
    end.

notify(Msg, Context) ->
    case z_notifier:first(Msg, Context) of
        ok -> ok;
        undefined -> throw({dns, no_observer});
        _ -> throw({dns, observer_failed})
    end.

%% Never propagate HTTP request headers, response bodies or key data to logs.
cleanup(Fun) ->
    try Fun()
    catch
        throw:{dns, Reason} -> {error, Reason};
        _:_ -> {error, provider_failed}
    end.

transip(Zone, Host, Value, #{<<"login">> := Login, <<"private_key">> := Pem}) ->
    [Entry] = public_key:pem_decode(Pem),
    Key = public_key:pem_entry_decode(Entry),
    Body = encode(#{login => Login, nonce => z_ids:id(24), read_only => false,
        expiration_time => <<"30 minutes">>, label => <<"Zotonic ACME">>, global_key => false}),
    Signature = base64:encode(public_key:sign(Body, sha512, Key)),
    #{<<"token">> := Token} = request(post, "https://api.transip.nl/v6/auth",
        [{"Signature", binary_to_list(Signature)}], Body),
    Url = ["https://api.transip.nl/v6/domains/", Zone, "/dns"],
    Record = #{dnsEntry => #{name => Host, expire => 300, type => <<"TXT">>, content => Value}},
    request(post, Url, bearer(Token), Record),
    fun() -> request(delete, Url, bearer(Token), Record), ok end.

cloudflare(Zone, Host, Value, #{<<"cloudflare_zone_id">> := ZoneId, <<"cloudflare_token">> := Token}) ->
    Url = ["https://api.cloudflare.com/client/v4/zones/", ZoneId, "/dns_records"],
    Record = #{name => <<Host/binary, ".", Zone/binary>>, type => <<"TXT">>,
        content => <<$", Value/binary, $">>, ttl => 60},
    #{<<"success">> := true, <<"result">> := #{<<"id">> := Id}} = request(post, Url, bearer(Token), Record),
    fun() ->
        #{<<"success">> := true} = request(delete, [Url, "/", uri_string:quote(Id)], bearer(Token), undefined),
        ok
    end.

digitalocean(Zone, Host, Value, #{<<"digitalocean_token">> := Token}) ->
    Url = ["https://api.digitalocean.com/v2/domains/", Zone, "/records"],
    Record = #{name => Host, type => <<"TXT">>, data => Value, ttl => 60},
    #{<<"domain_record">> := #{<<"id">> := Id}} = request(post, Url, bearer(Token), Record),
    fun() -> request(delete, [Url, "/", integer_to_binary(Id)], bearer(Token), undefined), ok end.

godaddy(Zone, Host, Value, #{<<"godaddy_token">> := Token}) ->
    Url = ["https://api.godaddy.com/v3/domains/zones/", Zone, "/dns-records"],
    #{<<"recordId">> := Id} = request(post, Url, bearer(Token),
        #{type => <<"TXT">>, name => Host, data => Value, ttl => 600}),
    RecordId = uri_string:quote(z_convert:to_binary(Id)),
    fun() -> request(delete, [Url, "/", RecordId], bearer(Token), undefined), ok end.

hetzner(Zone, Host, Value, #{<<"hetzner_token">> := Token}) ->
    Url = [?HCLOUD, "zones/", Zone, "/rrsets/", Host, "/TXT/actions/"],
    Headers = bearer(Token),
    Records = #{records => [#{value => <<$", Value/binary, $">>}]},
    Remove = fun() ->
        await_action(request(post, [Url, "remove_records"], Headers, Records), Headers, 30)
    end,
    Add = request(post, [Url, "add_records"], Headers, Records#{ttl => 60}),
    try await_action(Add, Headers, 30) of
        ok -> Remove
    catch
        _:_ ->
            % The accepted action may finish after a failed poll. Recheck
            % its ID before removing only our value. An unresolved add can
            % still race removal, so report uncertain cleanup to the admin.
            Confirmed = cleanup(fun() -> await_action(Add, Headers, 5) end),
            case {Confirmed, cleanup(Remove)} of
                {ok, ok} -> throw({dns, action_failed});
                _ -> throw({dns, cleanup_failed})
            end
    end.

await_action(#{<<"action">> := #{<<"status">> := <<"success">>}}, _, _) -> ok;
await_action(#{<<"action">> := #{<<"status">> := <<"running">>, <<"id">> := Id}}, Headers, N)
        when N > 0 ->
    timer:sleep(1000),
    Next = request(get, [?HCLOUD, "actions/", integer_to_list(Id)], Headers, undefined),
    await_action(Next, Headers, N-1);
await_action(_, _, _) -> throw({dns, action_failed}).

eurodns(Zone, Host, Value, #{<<"app_id">> := App, <<"api_key">> := Key}) ->
    Url = ["https://rest-api.eurodns.com/dns-zones/", Zone, "/dns-records"],
    Headers = [{"X-APP-ID", binary_to_list(App)}, {"X-API-KEY", binary_to_list(Key)}],
    Quoted = <<$", Value/binary, $">>,
    Record = #{type => <<"TXT">>, host => Host, ttl => 600, rdata => Quoted},
    % The add endpoint takes an array and returns the zone. Match only our
    % value, even if the provider normalizes TXT quotes or the owner name.
    Added = request(post, Url, Headers, encode([Record])),
    Owner = <<Host/binary, ".", Zone/binary>>,
    Matches = fun
        (#{<<"type">> := <<"TXT">>, <<"host">> := H, <<"rdata">> := V}) ->
            (H =:= Host orelse H =:= Owner orelse H =:= <<Owner/binary, ".">>)
                andalso (V =:= Value orelse V =:= Quoted);
        (_) -> false
    end,
    case eurodns_records(Added, Matches) of
        [#{<<"id">> := Id}] when is_integer(Id), Id > 0 ->
            fun() ->
                Deleted = request(delete, [Url, "/", integer_to_list(Id)], Headers, undefined),
                StillPresent = fun
                    (#{<<"id">> := RecordId}) when RecordId =:= Id -> true;
                    (R) -> Matches(R)
                end,
                case eurodns_records(Deleted, StillPresent) of
                    [] -> ok;
                    _ -> throw({dns, cleanup_failed})
                end
            end;
        _ ->
            % Publication may have succeeded. Never guess which ID to delete.
            throw({dns, cleanup_failed})
    end.

eurodns_records(#{<<"records">> := Records}, Matches) when is_list(Records) ->
    lists:filter(Matches, Records);
eurodns_records(_, _) ->
    throw({dns, cleanup_failed}).

%% Openprovider's add/remove modifiers operate on individual records.
openprovider(Zone, Host, Value, #{<<"username">> := User, <<"password">> := Password}) ->
    Base = "https://api.openprovider.eu/v1beta/",
    #{<<"code">> := 0, <<"data">> := #{<<"token">> := Token}} =
        request(post, [Base, "auth/login"], [], #{username => User, password => Password}),
    Record = #{name => Host, type => <<"TXT">>, value => Value, ttl => 900, prio => 0},
    Change = fun(Action) ->
        Body = #{name => Zone, records => #{Action => [Record]}},
        #{<<"code">> := 0, <<"data">> := #{<<"success">> := true}} =
            request(put, [Base, "dns/zones/", Zone], bearer(Token), Body),
        ok
    end,
    ok = Change(add),
    fun() -> Change(remove) end.

ovhcloud(Zone, Host, Value, #{<<"region">> := Region} = Config) ->
    true = lists:member(Region, [<<"eu">>, <<"ca">>, <<"us">>]),
    Base = <<"https://api.", Region/binary, ".ovhcloud.com/1.0/">>,
    Time = request(get, [Base, "auth/time"], [], undefined),
    Offset = Time - erlang:system_time(second),
    Call = fun(Method, Path, Body) ->
        Url = <<Base/binary, "domain/zone/", Zone/binary, "/", Path/binary>>,
        ovh_request(Method, Url, Body, Config, erlang:system_time(second) + Offset)
    end,
    Record = #{fieldType => <<"TXT">>, subDomain => Host, target => Value, ttl => 60},
    #{<<"id">> := Id} = Call(post, <<"record">>, encode(Record)),
    Delete = fun() ->
        Call(delete, <<"record/", (integer_to_binary(Id))/binary>>, undefined),
        Call(post, <<"refresh">>, <<>>),
        ok
    end,
    % A failed refresh can still leave the record in the zone editor.
    try Call(post, <<"refresh">>, <<>>) of
        _ -> Delete
    catch _:_ ->
        case cleanup(Delete) of
            ok -> throw({dns, refresh_failed});
            _ -> throw({dns, cleanup_failed})
        end
    end.

%% OVHcloud requires signing the exact bytes sent, including the full URL.
ovh_request(Method, Url, Body, #{<<"application_key">> := Key,
        <<"application_secret">> := Secret, <<"consumer_key">> := Consumer}, Time) ->
    Payload = case Body of undefined -> <<>>; _ -> Body end,
    Timestamp = integer_to_binary(Time),
    Verb = string:uppercase(atom_to_binary(Method)),
    Input = lists:join($+, [Secret, Consumer, Verb, Url, Payload, Timestamp]),
    Digest = binary:encode_hex(crypto:hash(sha, Input), lowercase),
    Headers = [{"X-Ovh-Application", binary_to_list(Key)}, {"X-Ovh-Consumer", binary_to_list(Consumer)},
        {"X-Ovh-Timestamp", binary_to_list(Timestamp)}, {"X-Ovh-Signature", "$1$" ++ binary_to_list(Digest)}],
    request(Method, Url, Headers, Body).

%% Each INWX operation uses its own DomRobot session. A long propagation
%% wait cannot expire the session used to remove the record.
inwx(Zone, Host, Value, Config) ->
    Record = #{domain => Zone, name => Host, type => <<"TXT">>, content => Value, ttl => 300},
    #{<<"resData">> := #{<<"id">> := Id}} = inwx_call(<<"nameserver.createRecord">>, Record, Config),
    fun() ->
        inwx_call(<<"nameserver.deleteRecord">>, #{id => Id}, Config),
        ok
    end.

inwx_call(Method, Params, #{<<"username">> := User, <<"password">> := Password}) ->
    Url = "https://api.domrobot.com/jsonrpc/",
    Login = #{method => <<"account.login">>, params => #{user => User, pass => Password, lang => <<"en">>}},
    {Headers, #{<<"code">> := 1000}} = request_headers(post, Url, [], Login),
    [Cookie | _] = [hd(string:split(C, ";")) || {"set-cookie", "domrobot=" ++ _ = C} <- Headers],
    Session = [{"Cookie", Cookie}],
    try
        #{<<"code">> := 1000} = request(post, Url, Session, #{method => Method, params => Params})
    after
        % A logout failure must not mask a successful record creation or deletion.
        try request(post, Url, Session, #{method => <<"account.logout">>, params => #{}})
        catch _:_ -> ok end
    end.

bearer(Token) ->
    [{"Authorization", "Bearer " ++ binary_to_list(Token)}].

encode(Map) ->
    iolist_to_binary(z_json:encode(Map)).

request(Method, Path, Headers, Data) ->
    {_, Body} = request_headers(Method, Path, Headers, Data),
    Body.

request_headers(Method, Path, Headers, Data) ->
    Url = binary_to_list(iolist_to_binary(Path)),
    Req = case Data of
        undefined -> {Url, Headers};
        Bin when is_binary(Bin) -> {Url, Headers, "application/json", Bin};
        Map -> {Url, Headers, "application/json", encode(Map)}
    end,
    case http(Method, Req) of
        {Status, ResponseHeaders, Body} when Status >= 200, Status < 300 ->
            Decoded = case Body of
                <<>> -> #{};
                _ -> z_json:decode(Body)
            end,
            {ResponseHeaders, Decoded};
        {Status, _, _} -> throw({dns, {http, Status}})
    end.

%% Shared transport for JSON providers and the Route 53 XML API.
-spec http(get | post | put | delete, tuple()) -> {integer(), list(), binary()}.
http(Method, Req) ->
    Url = element(1, Req),
    Options = [{autoredirect, false}, {timeout, 15000}, {connect_timeout, 5000},
        {ssl, tls_certificate_check:options(Url)}],
    case httpc:request(Method, Req, Options, [{body_format, binary}]) of
        {ok, {{_, Status, _}, Headers, Body}} -> {Status, Headers, Body};
        {error, _} -> throw({dns, transport})
    end.
