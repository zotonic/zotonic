%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test DNS provider configuration, TXT publication, propagation checks
%% and cleanup for certificate requests and the admin DNS test.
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

-module(z_letsencrypt_dns_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_ssl_letsencrypt/include/mod_ssl_letsencrypt.hrl").

-define(ZONE, <<"example.org">>).
-define(KEY, #{<<"kty">> => <<"RSA">>, <<"e">> => <<"AQAB">>, <<"n">> => <<"abc">>}).

names_test() ->
    ?assert(z_letsencrypt_utils:check_san(<<"*.example.org">>)),
    ?assertNot(z_letsencrypt_utils:check_host(<<"*.example.org">>)),
    lists:foreach(fun(Name) -> ?assertNot(z_letsencrypt_utils:check_san(Name)) end,
        [<<"*.*.example.org">>, <<"*a.example.org">>, <<"a.*.org">>, <<"example.org\n">>,
         <<"*.example..org">>, <<"*.example.org/xyz">>, <<"-example.org">>]),
    Routes = [{?ZONE, <<"a">>}, {<<"sub.example.org">>, <<"b">>}],
    ?assertEqual({?ZONE, <<"a">>}, z_letsencrypt_dns_config:route(?ZONE, Routes)),
    ?assertEqual({<<"sub.example.org">>, <<"b">>},
        z_letsencrypt_dns_config:route(<<"*.sub.example.org">>, Routes)),
    ?assertEqual(undefined, z_letsencrypt_dns_config:route(<<"badexample.org">>, Routes)).

%% Meck replaces modules VM-wide. The full suite has live sites that use
%% z_context, z_notifier, HTTP and DNS while these tests run.
mocked_dns_test_() ->
    {setup,
        fun() ->
            % -pa prepends each path. Preserve the parent VM's build precedence.
            Args = ["-pa" | lists:reverse(code:get_path())],
            {ok, Peer, _} = peer:start_link(#{connection => standard_io, args => Args}),
            Peer
        end,
        fun peer:stop/1,
        fun(Peer) ->
            [{atom_to_list(Name), {timeout, 30, fun() ->
                peer:call(Peer, erlang, apply, [Test, []], 25000)
            end}} || Test <- [
                fun hetzner_poll_failure/0, fun provider_modules/0, fun settings/0,
                fun cleanup/0, fun providers/0, fun validation/0, fun dns_probe/0,
                fun dns_test_admin/0, fun dns_health_errors/0, fun daily_dns/0, fun route53/0
            ], {name, Name} <- [erlang:fun_info(Test, name)]]
        end}.

hetzner_poll_failure() ->
    meck:new([z_letsencrypt_dns_config, httpc]),
    try
        meck:expect(z_letsencrypt_dns_config, credentials, fun(_, _, _) ->
            #{<<"hetzner_token">> => <<"token">>}
        end),
        Reply = fun(Status) ->
            Body = z_json:encode(#{action => #{status => Status, id => 42}}),
            {ok, {{"HTTP/1.1", 200, "OK"}, [], Body}}
        end,
        meck:expect(httpc, request, fun
            (post, {Url, _, _, Body}, _, _) ->
                #{<<"records">> := Records} = z_json:decode(Body),
                case filename:basename(Url) of
                    "add_records" -> put(added, Records), Reply(<<"running">>);
                    "remove_records" -> put(removed, Records), Reply(<<"success">>)
                end;
            (get, {"https://api.hetzner.cloud/v1/actions/42", _}, _, _) ->
                case put(polled, true) of
                    undefined -> {error, timeout};
                    true -> Reply(<<"success">>)
                end
        end),
        ?assertEqual({error, action_failed},
            z_letsencrypt_dns_provider:present(record(<<"hetzner">>), #context{})),
        ?assertMatch([_], get(added)),
        ?assertEqual(erase(added), erase(removed)),
        ?assertEqual(true, erase(polled))
    after
        meck:unload([z_letsencrypt_dns_config, httpc])
    end.

record_test() ->
    ?assertMatch(#ssl_letsencrypt_dns{
        name = <<"_acme-challenge.example.org">>,
        value = <<"vWTOa63yw3TjtqjAWcFIpGxLGwd-ur1xLTlr0ZrbGRg">>
    }, record(<<"test">>)).

record(Provider) ->
    z_letsencrypt_dns:record(?ZONE, {?ZONE, Provider}, ?KEY, <<"token">>).

account_key_test() ->
    File = filename:join("/tmp", "zotonic-account-" ++ binary_to_list(z_ids:id(16))),
    Key = public_key:generate_key({rsa, 2048, 65537}),
    Pem = public_key:pem_encode([public_key:pem_entry_encode('RSAPrivateKey', Key)]),
    ok = file:write_file(File, Pem, [exclusive]),
    try
        Ref = z_letsencrypt_ssl:private_key(File, "/tmp"),
        ?assertEqual([b64, file], lists:sort(maps:keys(Ref))),
        #{<<"protected">> := Protected, <<"payload">> := Payload, <<"signature">> := Signature} =
            z_json:decode(z_letsencrypt_jws:encode(Ref, z_letsencrypt_jws:init(Ref), #{})),
        Expected = public_key:sign(<<Protected/binary, $., Payload/binary>>, sha256, Key),
        ?assertEqual(z_letsencrypt_utils:b64encode(Expected), Signature),
        ok = file:write_file(File, <<"malformed">>),
        ?assertError(invalid_private_key, z_letsencrypt_ssl:sign(Ref, <<"data">>))
    after
        file:delete(File)
    end.

provider_modules() ->
    Dir = filename:join("/tmp", "zotonic-dns-" ++ binary_to_list(z_ids:id(16))),
    Context = #context{user_id = 1},
    Provider = <<"mod_dns_example">>,
    Input = #{<<"zone">> => ?ZONE, <<"provider">> => Provider},
    Path = [<<"dns_providers">>],
    meck:new([z_sites_config, z_notifier]),
    try
        meck:expect(z_sites_config, security_dir, fun(default) -> {ok, Dir} end),
        meck:expect(z_notifier, get_observers, fun(ssl_letsencrypt_dns, #context{}) ->
            [{100, {mod_dns_other, pid_observe_ssl_letsencrypt_dns, [self()]}, self()},
             {200, {mod_dns_example, observe_ssl_letsencrypt_dns}, self()},
             {300, {mod_dns_example, observe_ssl_letsencrypt_dns}, self()},
             {400, self(), self()}]
        end),
        ?assertEqual({error, eacces}, m_ssl_letsencrypt:m_get(Path, undefined, #context{})),
        ?assertEqual({ok, {[Provider, <<"mod_dns_other">>], []}},
            m_ssl_letsencrypt:m_get(Path, undefined, Context)),
        Choices = [<<"dns_provider_choices">>],
        ?assertEqual({error, eacces}, m_ssl_letsencrypt:m_get(Choices, undefined, #context{})),
        {ok, {Buttons, []}} = m_ssl_letsencrypt:m_get(Choices, undefined, Context),
        ?assertMatch([#{label := <<"AWS Route 53">>, id := <<"route53">>} | _], Buttons),
        ?assertEqual([<<"route53">>, <<"cloudflare">>, <<"digitalocean">>, <<"eurodns">>,
            <<"godaddy">>, <<"hetzner">>, <<"inwx">>, Provider, <<"mod_dns_other">>,
            <<"openprovider">>, <<"ovhcloud">>, <<"transip">>], [Id || #{id := Id} <- Buttons]),
        ?assertEqual(ok, z_letsencrypt_dns_config:save(Input, Context)),
        ?assertEqual([{?ZONE, Provider}], z_letsencrypt_dns_config:routes(Context)),
        meck:expect(z_notifier, get_observers, fun(_, _) -> [] end),
        ?assertEqual({ok, {[], []}}, m_ssl_letsencrypt:m_get(Path, undefined, Context)),
        ?assertEqual(ok, z_letsencrypt_dns_config:save(Input, Context)),
        ?assertEqual({error, invalid_provider},
            z_letsencrypt_dns_config:save(Input#{<<"zone">> => <<"other.org">>}, Context))
    after
        meck:unload([z_sites_config, z_notifier]),
        file:del_dir_r(Dir)
    end.

settings() ->
    Dir = filename:join("/tmp", "zotonic-dns-" ++ binary_to_list(z_ids:id(16))),
    Context = #context{user_id = 1},
    File = filename:join([Dir, "letsencrypt", "dns.json"]),
    meck:new(z_sites_config),
    try
        meck:expect(z_sites_config, security_dir, fun(default) -> {ok, Dir} end),
        Input = #{<<"zone">> => ?ZONE, <<"provider">> => <<"hetzner">>, <<"hetzner_token">> => <<"test">>},
        ?assertEqual({error, eacces}, z_letsencrypt_dns_config:save(Input, #context{})),
        ?assertEqual(ok, z_letsencrypt_dns_config:save(Input, Context)),
        {ok, #file_info{mode = Mode}} = file:read_file_info(File),
        ?assertEqual(8#600, Mode band 8#777),
        ?assertEqual([{?ZONE, <<"hetzner">>}], z_letsencrypt_dns_config:routes(Context)),
        ?assertEqual(ok, z_letsencrypt_dns_config:save(Input#{<<"hetzner_token">> => <<>>}, Context)),
        ?assertMatch(#{<<"hetzner_token">> := <<"test">>},
            z_letsencrypt_dns_config:credentials(?ZONE, <<"hetzner">>, Context)),
        ?assertEqual({error, invalid_credentials},
            z_letsencrypt_dns_config:save(Input#{<<"provider">> => <<"godaddy">>}, Context)),
        Server = z_utils:name_for_site(mod_ssl_letsencrypt, Context),
        true = register(Server, self()),
        try
            Rotated = Input#{<<"zone">> => <<" EXAMPLE.ORG ">>, <<"hetzner_token">> => <<"new-token">>},
            ok = z_letsencrypt_dns_config:save(Rotated, Context),
            receive {'$gen_cast', {clear_dns_test, ?ZONE}} -> ok after 100 -> error(no_invalidation) end
        after
            unregister(Server)
        end,
        Ovh = #{<<"zone">> => ?ZONE, <<"provider">> => <<"ovhcloud">>,
            <<"region">> => <<"ca">>, <<"application_key">> => <<"key">>,
            <<"application_secret">> => <<"secret">>, <<"consumer_key">> => <<"consumer">>},
        ?assertEqual(ok, z_letsencrypt_dns_config:save(Ovh, Context)),
        ?assertEqual({error, invalid_credentials},
            z_letsencrypt_dns_config:save(Ovh#{<<"region">> => <<"other">>}, Context)),
        ?assertEqual(ok, z_letsencrypt_dns_config:save(#{<<"zone">> => ?ZONE,
            <<"provider">> => <<"ovhcloud">>, <<"region">> => <<>>}, Context)),
        ?assertMatch(#{<<"region">> := <<"ca">>},
            z_letsencrypt_dns_config:credentials(?ZONE, <<"ovhcloud">>, Context)),
        lists:foreach(fun(Provider) ->
            Login = #{<<"zone">> => ?ZONE, <<"provider">> => Provider,
                <<"username">> => <<"user">>, <<"password">> => <<" test password ">>},
            ?assertEqual(ok, z_letsencrypt_dns_config:save(Login, Context)),
            ?assertMatch(#{<<"password">> := <<" test password ">>},
                z_letsencrypt_dns_config:credentials(?ZONE, Provider, Context))
        end, [<<"openprovider">>, <<"inwx">>]),
        Cf = #{<<"zone">> => ?ZONE, <<"provider">> => <<"cloudflare">>,
            <<"cloudflare_zone_id">> => <<"0123456789abcdef0123456789abcdef">>,
            <<"cloudflare_token">> => <<"test-token">>},
        Aws = #{<<"zone">> => ?ZONE, <<"provider">> => <<"route53">>,
            <<"hosted_zone_id">> => <<"Z123">>, <<"access_key_id">> => <<"key">>,
            <<"secret_access_key">> => <<"secret">>},
        Do = #{<<"zone">> => ?ZONE, <<"provider">> => <<"digitalocean">>,
            <<"digitalocean_token">> => <<"example">>},
        lists:foreach(fun(Settings) ->
            ?assertEqual(ok, z_letsencrypt_dns_config:save(Settings, Context)),
            ?assertEqual([{?ZONE, maps:get(<<"provider">>, Settings)}], z_letsencrypt_dns_config:routes(Context))
        end, [Cf, Aws, Do]),
        ?assertEqual({error, invalid_credentials},
            z_letsencrypt_dns_config:save(Aws#{<<"hosted_zone_id">> => <<"Z123/other">>}, Context)),
        ?assertEqual({error, invalid_credentials},
            z_letsencrypt_dns_config:save(Cf#{<<"cloudflare_zone_id">> => <<"invalid">>}, Context)),
        ?assertEqual(ok, z_letsencrypt_dns_config:remove(?ZONE, Context)),
        ?assertEqual([], z_letsencrypt_dns_config:routes(Context)),
        ok = file:write_file(File, <<"broken">>),
        ?assertMatch({error, _}, z_letsencrypt_dns_config:load_routes(Context)),
        ?assertMatch({error, _}, z_letsencrypt_dns_config:save(Input, Context)),
        ?assertEqual({ok, <<"broken">>}, file:read_file(File))
    after
        meck:unload(z_sites_config),
        file:del_dir_r(Dir)
    end.

cleanup() ->
    meck:new(z_notifier),
    try
        meck:expect(z_notifier, first, fun
            (#ssl_letsencrypt_dns{provider = <<"missing">>}, _) -> undefined;
            (#ssl_letsencrypt_dns{action = Action}, _) -> track(cleanup_actions, Action), ok
        end),
        Result = z_letsencrypt_dns:with_records([record(<<"test">>), record(<<"missing">>)],
            #context{}, fun() -> error(unexpected_validation) end),
        ?assertMatch({error, {dns_publish, _, _, no_observer}}, Result),
        ?assertEqual([cleanup, present], erase(cleanup_actions))
    after
        meck:unload(z_notifier)
    end.

providers() ->
    application:ensure_all_started(tls_certificate_check),
    meck:new([z_letsencrypt_dns_config, httpc]),
    try
        Key = public_key:generate_key({rsa, 2048, 65537}),
        Pem = public_key:pem_encode([public_key:pem_entry_encode('RSAPrivateKey', Key)]),
        meck:expect(z_letsencrypt_dns_config, credentials, fun(?ZONE, _, _) ->
            #{<<"app_id">> => <<"app">>, <<"api_key">> => <<"key">>,
              <<"cloudflare_zone_id">> => <<"0123456789abcdef0123456789abcdef">>,
              <<"cloudflare_token">> => <<"cf-token">>, <<"digitalocean_token">> => <<"do-token">>,
              <<"godaddy_token">> => <<"pat">>, <<"hetzner_token">> => <<"token">>,
              <<"username">> => <<"api-user">>, <<"password">> => <<"api password">>,
              <<"region">> => <<"eu">>, <<"application_key">> => <<"app">>,
              <<"application_secret">> => <<"secret">>, <<"consumer_key">> => <<"consumer">>,
              <<"login">> => <<"user">>, <<"private_key">> => Pem}
        end),
        meck:expect(httpc, request, fun(Method, Request, Options, _) ->
            false = proplists:get_value(autoredirect, Options),
            verify_peer = proplists:get_value(verify, proplists:get_value(ssl, Options)),
            {Headers, Response} = case api(Method, Request) of
                {Hs, Data} -> {Hs, Data};
                Data -> {[], Data}
            end,
            {ok, {{"HTTP/1.1", 200, "OK"}, Headers, z_json:encode(Response)}}
        end),
        lists:foreach(fun(P) ->
            {ok, Clean} = z_letsencrypt_dns_provider:present(record(P), #context{}),
            ?assertEqual(ok, Clean())
        end, [<<"hetzner">>, <<"godaddy">>, <<"eurodns">>, <<"transip">>,
              <<"openprovider">>, <<"ovhcloud">>, <<"inwx">>, <<"cloudflare">>, <<"digitalocean">>]),
        ?assertEqual([delete, create], erase(eurodns)),
        eurodns_cleanup_checks(),
        ?assertEqual([delete, create], erase(cloudflare)),
        ?assertEqual([delete, create], erase(digitalocean)),
        ?assertEqual([refresh, delete, refresh, create], erase(ovh)),
        ?assertEqual([<<"remove">>, <<"add">>], erase(openprovider)),
        ?assertEqual([logout, delete, logout, create], erase(inwx)),
        ?assert(meck:validate(httpc))
    after
        meck:unload([z_letsencrypt_dns_config, httpc])
    end.

api(post, {"https://api.cloudflare.com/client/v4/zones/0123456789abcdef0123456789abcdef/dns_records",
        [{"Authorization", "Bearer cf-token"}], _, Body}) ->
    #{<<"type">> := <<"TXT">>, <<"name">> := <<"_acme-challenge.example.org">>,
        <<"content">> := Content} = z_json:decode(Body),
    check_value(post, z_json:decode(Content)),
    track(cloudflare, create),
    #{success => true, result => #{id => <<"record-id">>}};
api(delete, {"https://api.cloudflare.com/client/v4/zones/0123456789abcdef0123456789abcdef/dns_records/record-id",
        [{"Authorization", "Bearer cf-token"}]}) ->
    track(cloudflare, delete),
    #{success => true};
api(post, {"https://api.digitalocean.com/v2/domains/example.org/records",
        [{"Authorization", "Bearer do-token"}], _, Body}) ->
    #{<<"type">> := <<"TXT">>, <<"name">> := <<"_acme-challenge">>, <<"data">> := Content} = z_json:decode(Body),
    check_value(post, Content),
    track(digitalocean, create),
    #{domain_record => #{id => 321}};
api(delete, {"https://api.digitalocean.com/v2/domains/example.org/records/321",
        [{"Authorization", "Bearer do-token"}]}) ->
    track(digitalocean, delete),
    #{};
api(post, {"https://api.openprovider.eu/v1beta/auth/login", _, _, Body}) ->
    #{<<"username">> := <<"api-user">>, <<"password">> := <<"api password">>} = z_json:decode(Body),
    #{code => 0, data => #{token => <<"access">>}};
api(put, {"https://api.openprovider.eu/v1beta/dns/zones/example.org", [{"Authorization", "Bearer access"}], _, Body}) ->
    #{<<"records">> := Records} = z_json:decode(Body),
    [{Action, [#{<<"name">> := <<"_acme-challenge">>, <<"value">> := Value,
        <<"ttl">> := 900}]}] = maps:to_list(Records),
    check_value(Action, Value),
    track(openprovider, Action),
    #{code => 0, data => #{success => true}};
api(get, {"https://api.eu.ovhcloud.com/1.0/auth/time", []}) -> 1700000000;
api(post, {"https://api.eu.ovhcloud.com/1.0/domain/zone/example.org/" ++ Path = Url, Hs, _, Body}) ->
    verify_ovh("POST", Url, Hs, Body),
    case Path of
        "record" ->
            #{<<"target">> := V, <<"subDomain">> := <<"_acme-challenge">>} = z_json:decode(Body),
            check_value(post, V),
            track(ovh, create),
            #{id => 42};
        "refresh" ->
            track(ovh, refresh),
            null
    end;
api(delete, {"https://api.eu.ovhcloud.com/1.0/domain/zone/example.org/record/42" = Url, Hs}) ->
    verify_ovh("DELETE", Url, Hs, <<>>),
    track(ovh, delete),
    null;
api(post, {"https://api.domrobot.com/jsonrpc/", Headers, _, Body}) ->
    case z_json:decode(Body) of
        #{<<"method">> := <<"account.login">>, <<"params">> := #{<<"user">> := <<"api-user">>}} ->
            {[{"set-cookie", "domrobot=session; Secure; HttpOnly"}], #{code => 1000}};
        #{<<"method">> := Method, <<"params">> := Params} ->
            [{"Cookie", "domrobot=session"}] = Headers,
            case Method of
                <<"nameserver.createRecord">> ->
                    #{<<"domain">> := ?ZONE, <<"name">> := <<"_acme-challenge">>, <<"content">> := V} = Params,
                    check_value(post, V),
                    track(inwx, create),
                    #{code => 1000, resData => #{id => 123}};
                <<"nameserver.deleteRecord">> ->
                    #{<<"id">> := 123} = Params,
                    track(inwx, delete),
                    #{code => 1000};
                <<"account.logout">> ->
                    track(inwx, logout),
                    meck:exception(error, timeout)
            end
    end;
api(post, {"https://api.transip.nl/v6/auth", [{"Signature", _}], _, _}) ->
    #{token => <<"access">>};
api(Method, {"https://api.transip.nl/v6/domains/example.org/dns", _, _, Body}) ->
    #{<<"dnsEntry">> := #{<<"name">> := <<"_acme-challenge">>, <<"content">> := V}} = z_json:decode(Body),
    check_value(Method, V);
api(post, {"https://api.godaddy.com/v3/domains/zones/example.org/dns-records", _, _, Body}) ->
    #{<<"data">> := V} = z_json:decode(Body),
    check_value(post, V),
    #{recordId => <<"123">>};
api(delete, {"https://api.godaddy.com/v3/domains/zones/example.org/dns-records/123", _}) -> #{};
api(post, {"https://api.hetzner.cloud/v1/zones/example.org/rrsets/_acme-challenge/TXT/actions/" ++ Action, _, _, Body}) ->
    #{<<"records">> := [#{<<"value">> := V}]} = z_json:decode(Body),
    check_value(case Action of "add_records" -> post; "remove_records" -> delete end, z_json:decode(V)),
    #{action => #{status => <<"success">>}};
api(post, {"https://rest-api.eurodns.com/dns-zones/example.org/dns-records",
        [{"X-APP-ID", "app"}, {"X-API-KEY", "key"}], "application/json", Body}) ->
    [#{<<"type">> := <<"TXT">>, <<"host">> := <<"_acme-challenge">>,
        <<"ttl">> := 600, <<"rdata">> := Quoted}] = z_json:decode(Body),
    Value = z_json:decode(Quoted),
    check_value(post, Value),
    track(eurodns, create),
    New = #{type => <<"TXT">>, host => <<"_acme-challenge">>, rdata => Quoted, id => 42},
    Other = New#{id => 41, rdata => <<"keep">>},
    SameValue = New#{id => 43, host => <<"elsewhere">>},
    Records = case get(eurodns_response) of
        ambiguous -> [New, New#{id => 44}];
        missing_id -> [maps:remove(id, New)];
        normalized -> [New#{rdata => Value, host => <<"_acme-challenge.example.org.">>}];
        _ -> [Other, New, SameValue]
    end,
    put(eurodns_records, Records),
    #{records => Records};
api(delete, {"https://rest-api.eurodns.com/dns-zones/example.org/dns-records/42",
        [{"X-APP-ID", "app"}, {"X-API-KEY", "key"}]}) ->
    track(eurodns, delete),
    Records = erase(eurodns_records),
    case get(eurodns_response) of
        still_present -> #{records => Records};
        same_id -> #{records => [#{id => 42}]};
        _ -> #{records => [R || #{id := Id} = R <- Records, Id =/= 42]}
    end.

eurodns_cleanup_checks() ->
    Present = fun() -> z_letsencrypt_dns_provider:present(record(<<"eurodns">>), #context{}) end,
    put(eurodns_response, normalized),
    {ok, Clean} = Present(),
    ?assertEqual(ok, Clean()),
    ?assertEqual([delete, create], erase(eurodns)),
    lists:foreach(fun(Response) ->
        put(eurodns_response, Response),
        {ok, Failed} = Present(),
        ?assertEqual({error, cleanup_failed}, Failed()),
        ?assertEqual([delete, create], erase(eurodns))
    end, [still_present, same_id]),
    lists:foreach(fun(Response) ->
        put(eurodns_response, Response),
        ?assertEqual({error, cleanup_failed}, Present()),
        ?assertEqual([create], erase(eurodns))
    end, [ambiguous, missing_id]),
    erase(eurodns_response),
    erase(eurodns_records).

check_value(_, Value) ->
    ?assertEqual((record(<<"test">>))#ssl_letsencrypt_dns.value, Value),
    #{}.

overlap_test() ->
    Wildcard = <<"*.example.org">>,
    ?assertEqual([?ZONE, Wildcard, <<"a.b.example.org">>],
        z_letsencrypt_utils:identifiers(<<"www.example.org">>,
            [?ZONE, Wildcard, <<"a.b.example.org">>, <<"a.example.org">>, ?ZONE])),
    ?assertEqual([Wildcard], z_letsencrypt_utils:identifiers("www.example.org", [Wildcard])).

%% Both authorizations use one owner. Validation sees both records and even
%% an exception must unwind both publications in reverse order.
validation() ->
    A = record(<<"custom_dns">>),
    B = A#ssl_letsencrypt_dns{value = <<"second">>},
    meck:new(z_notifier),
    meck:new(inet_res, [unstick, passthrough]),
    try
        meck:expect(z_notifier, first, fun(#ssl_letsencrypt_dns{action = Action, value = V}, _) ->
            case Action of
                present -> put(txt, [V | txt()]);
                cleanup -> put(txt, lists:delete(V, txt()))
            end,
            ok
        end),
        meck:expect(inet_res, lookup, fun("_acme-challenge.example.org.", in, txt, [], _) ->
            [[binary_to_list(V)] || V <- txt()]
        end),
        ?assertError(validation_failed, z_letsencrypt_dns:with_records([A, B], #context{}, fun() ->
            ?assertEqual(2, length(txt())),
            error(validation_failed)
        end)),
        ?assertEqual([], txt())
    after
        meck:unload([z_notifier, inet_res])
    end.

txt() ->
    case get(txt) of undefined -> []; Values -> Values end.

track(Provider, Action) ->
    History = case get(Provider) of undefined -> []; L -> L end,
    put(Provider, [Action | History]).

verify_ovh(Verb, Url, Hs, Body) ->
    Time = proplists:get_value("X-Ovh-Timestamp", Hs),
    Input = ["secret+consumer+", Verb, "+", Url, "+", Body, "+", Time],
    Expected = "$1$" ++ binary_to_list(binary:encode_hex(crypto:hash(sha, Input), lowercase)),
    ?assertEqual(Expected, proplists:get_value("X-Ovh-Signature", Hs)).

dns_probe() ->
    R = z_letsencrypt_dns:test_record(?ZONE, <<"custom_dns">>),
    #ssl_letsencrypt_dns{name = Name, value = Value} = R,
    ?assertMatch(<<"_zotonic-test-", _/binary>>, Name),
    ?assertNotEqual(Name, (z_letsencrypt_dns:test_record(?ZONE, <<"custom_dns">>))#ssl_letsencrypt_dns.name),
    meck:new(z_notifier),
    meck:new(inet_res, [unstick, passthrough]),
    try
        meck:expect(z_notifier, first, fun(Msg, _) ->
            ?assertEqual(Name, Msg#ssl_letsencrypt_dns.name),
            ?assertEqual(Value, Msg#ssl_letsencrypt_dns.value),
            Action = Msg#ssl_letsencrypt_dns.action,
            track(probe, Action),
            case get(fail) of Action -> {error, denied}; _ -> ok end
        end),
        meck:expect(inet_res, lookup, fun(Query, in, txt, [], _) ->
            ?assertEqual(binary_to_list(Name) ++ ".", Query),
            track(probe, lookup),
            [[binary_to_list(Value)]]
        end),
        ?assertEqual(#{check => visible, cleanup => ok}, run_probe(R)),
        ?assertEqual([cleanup, lookup, present], erase(probe)),
        put(fail, cleanup),
        ?assertEqual(#{check => visible, cleanup => failed}, run_probe(R)),
        put(fail, present),
        ?assertEqual(#{check => publish_failed}, run_probe(R)),
        erase(fail),
        meck:expect(inet_res, lookup, fun(_, _, _, _, _) -> error(resolver_failed) end),
        ?assertEqual(#{check => lookup_failed, cleanup => ok}, run_probe(R))
    after
        meck:unload([z_notifier, inet_res])
    end.

run_probe(R) ->
    Self = self(),
    ok = z_letsencrypt_dns:run_test(Self, R, #context{}),
    receive {dns_test_result, Self, Result} -> Result after 100 -> error(no_result) end.

dns_test_admin() ->
    Mods = [z_letsencrypt_dns_config, z_sidejob, z_mqtt, z_context, z_trans, z_render],
    meck:new(Mods),
    try
        meck:expect(z_context, site, fun(#context{site = Site}) -> Site end),
        meck:expect(z_context, new, fun(default) -> #context{} end),
        meck:expect(z_context, hostname, fun(_) -> ?ZONE end),
        meck:expect(z_trans, trans, fun(T, _) -> z_convert:to_binary(T) end),
        meck:expect(z_render, growl_error, fun(_, Context) -> Context end),
        meck:expect(z_mqtt, publish, fun(_, _, _) -> ok end),
        meck:expect(z_letsencrypt_dns_config, routes, fun(_) -> [{?ZONE, <<"inwx">>}] end),
        meck:expect(z_letsencrypt_dns_config, load_routes, fun(_) -> {ok, [{?ZONE, <<"inwx">>}]} end),
        meck:expect(z_letsencrypt_dns_config, route, fun(?ZONE, [Route]) -> Route end),
        meck:expect(z_sidejob, start, fun(z_letsencrypt_dns, run_test, [_, _, _]) -> {ok, self()} end),
        M = mod_ssl_letsencrypt,
        Event = #postback{message = {dns_test, [{zone, ?ZONE}]}},
        ?assertEqual(#context{}, M:event(Event, #context{})),
        ?assertEqual(0, meck:num_calls(z_sidejob, start, 3)),
        {ok, Initial} = M:init([{context, #context{}}]),
        receive {'$gen_cast', load_cert} -> ok after 100 -> error(init_timeout) end,
        From = {self(), make_ref()},
        ?assertEqual({reply, {error, unknown_zone}, Initial},
            M:handle_call({dns_test, <<"unconfigured.org">>}, From, Initial)),
        {reply, ok, Running} = M:handle_call({dns_test, ?ZONE}, From, Initial),
        ?assertEqual({reply, {error, busy}, Running}, M:handle_call({dns_test, ?ZONE}, From, Running)),
        ?assertEqual(1, meck:num_calls(z_sidejob, start, 3)),
        Result = #{check => visible, cleanup => ok},
        {noreply, Done} = M:handle_info({dns_test_result, self(), Result}, Running),
        {reply, {ok, Status}, Done} = M:handle_call(status, From, Done),
        Test = proplists:get_value(dns_test, Status),
        ?assertMatch(#{zone := ?ZONE, check := visible, cleanup := ok}, Test),
        ?assertNot(maps:is_key(pid, Test)),
        ?assertEqual(none, proplists:get_value(request_status, Status))
    after
        meck:unload(Mods)
    end.

dns_health_errors() ->
    Mods = [z_letsencrypt_dns_config, z_sidejob, z_context, z_mqtt],
    meck:new(Mods),
    try
        M = mod_ssl_letsencrypt,
        meck:expect(z_context, site, fun(_) -> default end),
        meck:expect(z_context, new, fun(default) -> #context{} end),
        meck:expect(z_context, hostname, fun(_) -> ?ZONE end),
        meck:expect(z_mqtt, publish, fun(_, _, _) -> ok end),
        meck:expect(z_letsencrypt_dns_config, route, fun(_, _) -> undefined end),
        {ok, Initial} = M:init([{context, #context{}}]),
        Status = fun(State) ->
            {reply, {ok, Props}, State} = M:handle_call(status, {self(), make_ref()}, State),
            maps:from_list(Props)
        end,
        meck:expect(z_letsencrypt_dns_config, load_routes, fun(_) -> {error, invalid_config} end),
        ?assertMatch(#{dns_config_error := true, dns_routes := []}, Status(Initial)),
        meck:expect(z_letsencrypt_dns_config, load_routes, fun(_) -> {ok, []} end),
        ?assertMatch(#{dns_config_error := false, dns_routes := []}, Status(Initial)),

        Route = {?ZONE, <<"inwx">>},
        meck:expect(z_letsencrypt_dns_config, load_routes, fun(_) -> {ok, [Route]} end),
        Pid = spawn(fun() -> receive interrupt -> exit(interrupted) after 5000 -> ok end end),
        meck:expect(z_sidejob, start, fun(_, _, _) -> {ok, Pid} end),
        {noreply, Running} = M:handle_cast(dns_health_check, Initial),
        Old = #{check => visible, cleanup => ok, checked_at => {{2020,1,1},{0,0,0}}},
        {noreply, Completed} = M:handle_info({dns_health, Pid, Route, Old}, Running),
        Pid ! interrupt,
        Interrupted = receive
            {'DOWN', _, process, Pid, interrupted} = Down ->
                {noreply, Stopped} = M:handle_info(Down, Completed),
                Stopped
        after 1000 -> error(no_worker_exit)
        end,
        ?assertMatch(#{dns_routes := [#{health := Old, health_stale := true}]}, Status(Interrupted)),
        meck:expect(z_sidejob, start, fun(_, _, _) -> {error, overload} end),
        {noreply, Retry} = M:handle_cast(dns_health_check, Interrupted),
        ?assertMatch(#{dns_routes := [#{health := Old, health_stale := true}]}, Status(Retry)),
        {noreply, Missed} = M:handle_cast(dns_health_check, Initial),
        ?assertNotEqual(Initial, Missed),
        ?assertMatch(#{dns_routes := [#{health := undefined, health_stale := false}]}, Status(Missed)),

        meck:expect(z_sidejob, start, fun(_, _, _) -> {ok, self()} end),
        {noreply, Restarted} = M:handle_cast(dns_health_check, Retry),
        Fresh = Old#{checked_at => calendar:universal_time()},
        {noreply, Recovered} = M:handle_info({dns_health, self(), Route, Fresh}, Restarted),
        ?assertMatch(#{dns_routes := [#{health := Fresh, health_stale := false}]}, Status(Recovered))
    after
        meck:unload(Mods)
    end.

daily_dns() ->
    Mods = [z_letsencrypt_dns_config, z_sidejob, z_mqtt, z_context, z_notifier],
    meck:new(Mods),
    meck:new(inet_res, [unstick, passthrough]),
    try
        M = mod_ssl_letsencrypt,
        meck:expect(z_context, site, fun(#context{site = Site}) -> Site end),
        meck:expect(z_context, new, fun(default) -> #context{} end),
        meck:expect(z_context, hostname, fun(_) -> ?ZONE end),
        meck:expect(z_mqtt, publish, fun(_, _, _) -> ok end),
        meck:expect(z_letsencrypt_dns_config, load_routes, fun(_) -> {ok, []} end),
        {ok, Initial} = M:init([{context, #context{}}]),
        receive {'$gen_cast', load_cert} -> ok after 100 -> error(init_timeout) end,
        ?assertEqual({noreply, Initial}, M:handle_cast(dns_health_check, Initial)),
        ?assertEqual(0, meck:num_calls(z_sidejob, start, 3)),

        Routes = [{?ZONE, <<"custom_dns">>}, {<<"other.org">>, <<"another_dns">>}],
        meck:expect(z_letsencrypt_dns_config, load_routes, fun(_) -> {ok, Routes} end),
        meck:expect(z_letsencrypt_dns_config, routes, fun(_) -> Routes end),
        meck:expect(z_letsencrypt_dns_config, route, fun(?ZONE, [First | _]) -> First end),
        meck:expect(z_sidejob, start, fun(z_letsencrypt_dns, check_routes, Args) ->
            ok = apply(z_letsencrypt_dns, check_routes, Args),
            {ok, self()}
        end),
        meck:expect(z_notifier, first, fun
            (#ssl_letsencrypt_dns{action = present, zone = ?ZONE}, _) -> {error, denied};
            (#ssl_letsencrypt_dns{action = present, value = Value}, _) -> put(txt, Value), ok;
            (#ssl_letsencrypt_dns{action = cleanup, value = Value}, _) -> Value = erase(txt), {error, denied}
        end),
        meck:expect(inet_res, lookup, fun(_, in, txt, [], _) -> [[get(txt)]] end),
        {noreply, Running} = M:handle_cast(dns_health_check, Initial),
        ?assertEqual({noreply, Running}, M:handle_cast(dns_health_check, Running)),
        ?assertEqual(1, meck:num_calls(z_sidejob, start, 3)),
        Done = lists:foldl(fun(Route, State) ->
            receive
                {dns_health, _, Route, _} = Msg ->
                    {noreply, Next} = M:handle_info(Msg, State),
                    Next
            after 100 -> error(missing_health)
            end
        end, Running, Routes),
        From = {self(), make_ref()},
        {reply, {ok, Status}, Done} = M:handle_call(status, From, Done),
        ?assertMatch([#{health := #{check := publish_failed}},
            #{health := #{check := visible, cleanup := failed, checked_at := {_, _}}}],
            proplists:get_value(dns_routes, Status)),
        ?assertEqual(#{}, proplists:get_value(dns_test, Status)),
        ?assertEqual(none, proplists:get_value(request_status, Status)),
        % Rotating A's credentials invalidates its old result, even if the
        % provider is unchanged. B's cleanup warning and timestamp survive.
        [A, B] = proplists:get_value(dns_routes, Status),
        {noreply, Edited} = M:handle_cast({clear_dns_test, ?ZONE}, Done),
        ?assertEqual({noreply, Edited},
            M:handle_info({dns_health, self(), hd(Routes), maps:get(health, A)}, Edited)),
        {reply, {ok, Updated}, Edited} = M:handle_call(status, From, Edited),
        ?assertEqual([A#{health => undefined}, B], proplists:get_value(dns_routes, Updated)),

        % A queued probe is skipped. B still runs and attempts cleanup.
        ok = z_letsencrypt_dns:check_routes(self(), Routes, #context{}),
        ?assertEqual(5, meck:num_calls(z_notifier, first, 2)),
        receive
            {dns_health, _, {<<"other.org">>, _}, #{cleanup := failed}} -> ok
        after 100 -> error(missing_cleanup)
        end,

        % Invalidate B during DNS lookup, after publication. The worker must
        % still call the original cleanup function and discard the late result.
        meck:expect(inet_res, lookup, fun(_, in, txt, [], _) ->
            {noreply, Changed} = M:handle_cast({clear_dns_test, <<"other.org">>}, Edited),
            put(changed_state, Changed),
            [[get(txt)]]
        end),
        Filter = fun
            (#{msg := {report, #{text := <<"Failed to remove DNS test TXT record">>} = Report}}, Parent) ->
                Parent ! {cleanup_warning, Report},
                stop;
            (_, _) -> ignore
        end,
        ok = logger:add_primary_filter(dns_cleanup_test, {Filter, self()}),
        try
            ok = z_letsencrypt_dns:check_routes(self(), tl(Routes), #context{})
        after
            logger:remove_primary_filter(dns_cleanup_test)
        end,
        Changed = erase(changed_state),
        ?assertEqual(undefined, get(txt)),
        receive
            {dns_health, _, {<<"other.org">>, _}, #{cleanup := failed, name := Name}} = Late ->
                ?assertEqual({noreply, Changed}, M:handle_info(Late, Changed)),
                receive
                    {cleanup_warning, #{hostname := Name, zone := <<"other.org">>} = Warning} ->
                        ?assertNot(maps:is_key(value, Warning))
                after 1000 -> error(missing_cleanup_warning)
                end
        after 100 -> error(missing_late_result)
        end
    after
        meck:unload([inet_res | Mods])
    end.

route53() ->
    application:ensure_all_started(tls_certificate_check),
    Config = #{<<"hosted_zone_id">> => <<"Z123">>, <<"access_key_id">> => <<"test">>,
        <<"secret_access_key">> => <<"secret">>},
    Url = "https://route53.amazonaws.com/2013-04-01/hostedzone/Z123/rrset",
    ListUrl = Url ++ "?maxitems=1&name=_acme-challenge.example.org.&type=TXT",
    meck:new(httpc),
    try
        meck:expect(httpc, request, fun(Method, Req, _, _) ->
            Response = case Method of
                get ->
                    {ListUrl, _} = Req,
                    get(xml);
                post ->
                    {Url, _, "application/xml", Body} = Req,
                    put(batch, Body),
                    <<"<ChangeResourceRecordSetsResponse/>">>
            end,
            {ok, {{"HTTP/1.1", 200, "OK"}, [], Response}}
        end),
        Add = fun() -> z_letsencrypt_route53:present(?ZONE, <<"_acme-challenge">>, <<"new">>, Config) end,
        put(xml, records_xml(["keep"], "")),
        Remove = Add(),
        ?assertEqual([delete, create], actions(erase(batch), ["keep"], ["new", "keep"])),
        put(xml, records_xml(["keep", "new", "other"], "")),
        ok = Remove(),
        ?assertEqual([delete, create], actions(erase(batch), ["keep", "new", "other"], ["keep", "other"])),
        put(xml, records_xml(["other"], "<SetIdentifier>weighted</SetIdentifier>")),
        ?assertThrow({dns, unsupported_routing_policy}, Add()),
        ?assertEqual(undefined, get(batch)),
        put(xml, <<"<ListResourceRecordSetsResponse><ResourceRecordSets/></ListResourceRecordSetsResponse>">>),
        Cleanup = Add(),
        ?assertEqual([create], actions(erase(batch), [], ["new"])),
        put(xml, records_xml(["new"], "")),
        ok = Cleanup(),
        ?assertEqual([delete], actions(erase(batch), ["new"], [])),
        ?assert(meck:validate(httpc))
    after
        meck:unload(httpc)
    end.

records_xml(Values, Extra) ->
    iolist_to_binary(["<ListResourceRecordSetsResponse xmlns=\"https://route53.amazonaws.com/doc/2013-04-01/\">",
        "<ResourceRecordSets><ResourceRecordSet>",
        "<Name>_acme-challenge.example.org.</Name><Type>TXT</Type>", Extra,
        "<TTL>600</TTL><ResourceRecords>",
        [["<ResourceRecord><Value>&quot;", V, "&quot;</Value></ResourceRecord>"] || V <- Values],
        "</ResourceRecords></ResourceRecordSet></ResourceRecordSets></ListResourceRecordSetsResponse>\n"]).

actions(Batch, Old, New) ->
    [_ | Changes] = binary:split(Batch, <<"<Change>">>, [global]),
    [begin
        {Action, Values} = case Change of
            <<"<Action>DELETE</Action>", _/binary>> -> {delete, Old};
            <<"<Action>CREATE</Action>", _/binary>> -> {create, New}
        end,
        ?assertEqual(length(Values), length(binary:matches(Change, <<"<Value>">>))),
        lists:foreach(fun(V) ->
            ?assertNotEqual(nomatch, binary:match(Change, iolist_to_binary(["&#34;", V, "&#34;"])))
        end, Values),
        case Old of
            [] -> ok;
            _ -> ?assertNotEqual(nomatch, binary:match(Change, <<"<TTL>600</TTL>">>))
        end,
        Action
    end || Change <- Changes].
