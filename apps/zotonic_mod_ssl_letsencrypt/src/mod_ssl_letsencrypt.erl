%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2016-2026 Marc Worrell, Maas-Maarten Zeeman
%% @doc Request, install and renew Let's Encrypt certificates using HTTP-01 and DNS-01.
%% @end

%% Copyright 2016-2026 Marc Worrell, Maas-Maarten Zeeman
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

-module(mod_ssl_letsencrypt).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "backend_developer", "module",
        "tls_and_certificates", "security", "configure", "notification"
    ]
}).
-moduledoc("
`mod_ssl_letsencrypt` requests and renews [Let’s Encrypt](https://letsencrypt.org/)
certificates for a Zotonic site. Use **HTTP-01** for publicly reachable hostnames
or **DNS-01** for wildcard names and sites that cannot serve a public HTTP challenge.
A single certificate can use both [validation methods](https://letsencrypt.org/docs/challenge-types/).

Enable the module under **System > Modules**. As a site administrator, open
**System > SSL Certificates** and find the **Let’s Encrypt** panel.

Configure a wildcard site
-------------------------

To serve `example.org` and subdomains such as `shop.example.org` from the same
site, merge these settings into the site's `priv/zotonic_site.config` and restart
the site to load the changes.

```erlang
[
    {hostname, \"example.org\"},
    {hostalias, [\"*.example.org\"]},
    {redirect, false}
].
```

Keep a concrete primary `hostname`. Put wildcards in `hostalias`. By default,
Zotonic redirects aliases to the primary hostname. Setting `redirect` to `false`
keeps the requested hostname for **all** aliases on this site.

* An exact hostname takes precedence over a wildcard alias. While a site is
  stopped or being removed, its configured exact names stay reserved and
  requests return HTTP 503. Once the name is removed from the configuration,
  a matching wildcard can serve it.
* `*.example.org` matches one label, such as `shop.example.org`. It excludes
  both `example.org` (the apex) and `a.shop.example.org`. Add `*.shop.example.org`
  if you also need that deeper level.
* Configure public DNS separately to direct visitors to your server. For example,
  point the apex and wildcard A or AAAA records at the site. Zotonic manages
  temporary validation records only.

### Request the certificate

1. Under **DNS validation**, select the provider hosting the authoritative DNS
   zone. Enter `example.org` as the **DNS zone**, without `*.`, a URL scheme or a
   trailing dot. Expand **How to set up DNS access** below the credential fields
   for provider-specific instructions. Enter the credentials and click **Save**.
2. Click **Test DNS** next to the saved zone. Confirm that Zotonic can publish,
   resolve and remove a temporary TXT record. This test makes no certificate request.
3. In the certificate form, leave `*.example.org` checked alongside the primary
   `example.org`. Review the other checked aliases and click **Request Certificate**.
4. Follow the background request in the panel. Check HTTPS on the apex and a
   matching subdomain. If another certificate is served, check the module order
   on **SSL Certificates**. The first module that provides a certificate wins.

The apex and wildcard need separate certificate entries. If the primary hostname
is `www.example.org`, the wildcard already covers it. Zotonic omits redundant
names from the order and certificate signing request. To include the apex in
that case, also add `example.org` to `hostalias` and select it in the form.

Validation and DNS permissions
------------------------------

Configure one provider per zone. The most specific matching zone wins. For
example, a saved zone for `shop.example.org` takes precedence over `example.org`
for `*.shop.example.org`. Every name in a configured zone uses DNS-01, including
ordinary hostnames. DNS-01 needs publicly visible TXT records but does not
require public web ports or an address record for the name being validated.

Use dedicated credentials limited to the intended zone where the provider allows
it. If access is restricted by source IP, allow the Zotonic server's outbound IP.
If access is restricted by record name, allow both kinds of TXT records.

| Operation | Example record name | What Zotonic checks |
| --- | --- | --- |
| **Test DNS** and daily health check | `_zotonic-test-<random>.example.org` | Waits up to three minutes for the server's resolver to return the unique value, then reports cleanup separately. |
| Issue or renew `example.org` and `*.example.org` | `_acme-challenge.example.org` | Waits up to 15 minutes for all requested values before asking Let’s Encrypt to validate. Two TXT values can coexist at this name. |
| Issue or renew `*.shop.example.org` | `_acme-challenge.shop.example.org` | Uses the same DNS-01 process at the more specific name. |

Once a day Zotonic runs **Test DNS** for each configured zone, including zones
handled by other modules. The checks run in the background, independently of
certificate renewal, and do not request a certificate. See **DNS validation**
for the last daily result per zone. Results are kept in memory until the module
restarts or that zone’s settings change. Administrators can see the results under
**System status**. The dashboard warns about failed checks and unreadable
DNS settings. If Zotonic cannot read the configuration, check the permissions
and JSON in `letsencrypt/dns.json` in the site security directory.

Allow six hours for scheduled checks to finish. A result older than 30 hours
is marked stale. For a new zone the warning appears six hours after its first
scheduled check if no result arrived. Inspect the logs for interrupted jobs or
overload. **Test DNS** can verify access immediately. Only a completed daily
check refreshes the daily result. If cleanup fails, the log identifies the
temporary record even if the zone was edited or removed during the test.

A successful test verifies access at the test name. Check permissions for the
actual challenge name too. After validation, Zotonic attempts to remove only
the values it published. If the test reports a cleanup failure, look up the
displayed name at the provider and remove any leftover test record.
For EuroDNS, Zotonic reports a cleanup failure if the response does not
identify a unique record ID or confirm removal. Check the TXT values at
that name before deleting anything, especially for concurrent challenges.

### Built-in providers

| Provider | Credentials to enter | Required access and restrictions |
| --- | --- | --- |
| [AWS Route 53](https://docs.aws.amazon.com/Route53/latest/DeveloperGuide/specifying-conditions-route53.html) | Public hosted zone ID starting with `Z`, AWS access key ID and secret access key | Allow `route53:ListResourceRecordSets` and `route53:ChangeResourceRecordSets` on `arn:aws:route53:::hostedzone/ZONE_ID`. Allow both `CREATE` and `DELETE` for TXT records. See below. |
| [Cloudflare](https://developers.cloudflare.com/api/dns/records/methods/create/) | 32-character zone ID and API token | Grant **Zone > DNS > Edit** (DNS Write) for the selected zone. The zone ID is distinct from the account ID. |
| [DigitalOcean](https://docs.digitalocean.com/products/networking/dns/reference/api/domain-records/) | Personal access token | Grant `domain:create` and `domain:delete` to add and remove domain records. |
| [EuroDNS](https://docapi.eurodns.com/) | [API user](https://my.eurodns.com/apiusers) application ID and API key | Zotonic uses the REST API directly. MCP access is optional and can stay disabled. Allow `POST /dns-zones/{zone}/dns-records` and `DELETE /dns-zones/{zone}/dns-records/{record-id}`. Zotonic adds a single TXT record and removes it by ID. |
| [GoDaddy](https://developer.godaddy.com/en/docs/api-users/domains/manage/dns) | v3 personal access token | Grant `domains.dns:update` to create and delete individual records. The adapter uses bearer authentication. |
| [Hetzner](https://docs.hetzner.com/cloud/api/getting-started/generating-api-token/) | Hetzner Cloud API token for the project containing the zone | Select **Read & Write** to add and remove TXT values and check action status. Legacy DNS Console keys are unsupported. |
| [INWX](https://www.inwx.de/en/offer/api) | DomRobot API username and password | Allow `account.login`, `nameserver.createRecord`, `nameserver.deleteRecord` and `account.logout`. The login must work without an interactive second factor. |
| [OpenProvider](https://docs.openprovider.com/doc/all) | API username and password | Enable API login and zone updates for the standard DNS zone. Allow `POST /v1beta/auth/login` and `PUT /v1beta/dns/zones/{zone}` with the `add` and `remove` record modifiers. Zotonic uses a TTL of 900 seconds. |
| [OVHcloud](https://docs.ovhcloud.com/en/guides/manage-and-operate/api/first-steps) | API region (Europe, Canada or United States), application key, application secret and consumer key | Grant the consumer key the three zone operations listed below. |
| [TransIP](https://api.transip.nl/rest/docs.html) | Account login and unencrypted RSA private key in PEM format | Enable API access, allow the server's outbound IP and permit adding and deleting DNS entries on the domain. Zotonic signs in to obtain a short-lived, IP-restricted write token. |

**AWS Route 53.** Replace `ZONE_ID` in the resource ARN with the hosted zone ID.
The adapter uses the standard AWS partition and supports simple TXT record sets.
It lists the current values, then submits the exact deletion and replacement
together in a [transactional change batch](https://docs.aws.amazon.com/Route53/latest/APIReference/API_ChangeResourceRecordSets.html).
This preserves unrelated values and the existing TTL. Restrict any record type,
name and action conditions to the change permission, keeping the list permission
separate. Include `_zotonic-test-*.example.org` in name patterns for the daily and manual tests.

**OVHcloud.** For the example zone, authorize the following API paths. Replace
`example.org` with your own zone. The client also reads `GET /auth/time` to
synchronize request signatures.

```text
POST   /domain/zone/example.org/record
DELETE /domain/zone/example.org/record/*
POST   /domain/zone/example.org/refresh
```

### HTTP-01 for other hostnames

Names outside configured DNS zones use HTTP-01. Wildcards require DNS-01 and
remain disabled until a matching zone is configured. For HTTP-01, the form
checks that the hostname resolves to a public address and that the request
reaches this Zotonic site. Configure public `port` as `80` and `ssl_port` as
`443`. If you use a reverse proxy, forward both
`/.well-known/acme-challenge/<token>` and `/.zotonic/letsencrypt-self-ping`
to the correct site. See [Port configurations](/id/doc_developerguide_configuration_port_ssl_configuration#ref-port-ssl-configuration).

Renewal and credential storage
------------------------------

Zotonic checks daily and attempts renewal during the last month of validity.
Renewal retains previously certified aliases that are still configured.
Removed aliases and wildcards without a matching DNS configuration are
omitted and listed in the admin status. Restore the configuration and request
a new certificate to cover omitted or newly added names. If the certificate
has expired, request a new one manually.

**Save** checks the format of the settings. Use **Test DNS** to check access.
**Edit** leaves saved keys unchanged when you leave their fields blank.
**Remove** deletes the zone configuration and its credentials. A wildcard
depending on that zone needs another matching DNS configuration to renew.

Zotonic stores credentials in plaintext in `<security-dir>/<sitename>/letsencrypt/dns.json`
with file mode `0600`. Protect that file and its backups. The admin form never
displays saved secrets. The site administrator can configure and test providers.
The certificate request handler accepts administrators and users with `use`
permission on `mod_ssl_letsencrypt`.

Certificate and key files
-------------------------

Run `bin/zotonic config` to locate the security directory. Zotonic checks
`ZOTONIC_SECURITY_DIR`, `~/.zotonic/security` and, on Unix, `/etc/zotonic/security`.
The OS-specific default is `~/.config/zotonic/security/` on Linux and
`~/Library/Application Support/zotonic/security/` on macOS.

Certificates and keys normally share the site's `letsencrypt/` directory with
`dns.json`. File names use the primary hostname, even when a wildcard covers it.
If the site application contains `priv/security/letsencrypt/`, Zotonic uses that
directory for certificates and keys. The credentials stay in the site security
directory.

Custom DNS providers
--------------------

Enable the DNS provider module on the site and select its button under
**DNS validation**. Each active observer module appears once. Its full module
name (for example `mod_dns_example`) is the binary provider ID for new zones.
Existing zones keep their saved IDs. Manage credentials in the provider module.
Include `zotonic_mod_ssl_letsencrypt/include/mod_ssl_letsencrypt.hrl` in the
provider module and implement
`observe_ssl_letsencrypt_dns/2` for the `#ssl_letsencrypt_dns{}` first notification.

For example, match `provider = <<\"mod_dns_example\">>` in the observer for
`mod_dns_example`. Handle `present` and `cleanup` for the supplied
`zone`, absolute `name` without a trailing dot and TXT `value`. Preserve all other
values. Handle the temporary test names as well as ACME challenge names.
Return `ok` or `{error, Reason}` for your provider and `undefined` for others.

Events
------

* `observe_ssl_options/2` returns the site's cached certificate options.
* `observe_tick_24h/2` reloads the certificate and checks for renewal and DNS access.
* `event/2` handles `request_cert` and `dns_save` submissions and the `dns_test`
  and `dns_remove` postbacks.
").

-mod_title("SSL - Let's Encrypt").
-mod_description("Use SSL Certificate from Let's Encrypt.").
-mod_provides([]).
-mod_depends([cron]).
-mod_prio(200).

-behaviour(gen_server).

-author('Marc Worrell <marc@worrell.nl>').

-export([
    observe_ssl_options/2,
    observe_tick_24h/2,
    event/2,

    is_self_ping/2,
    get_self_ping/1,
    get_challenge/1,

    status/1,

    load_cert/1
]).

-export([
    start_link/1,
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    code_change/3,
    terminate/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_ssl_letsencrypt/include/mod_ssl_letsencrypt.hrl").

-define(SNI_CACHE_TIME, 60).
-define(DNS_CHECK_GRACE, 6 * 3600).
-define(CA_CERT_URL, "https://letsencrypt.org/certs/lets-encrypt-x3-cross-signed.pem").

-ifdef(TEST).
-define(ACME_SRV_OPTS, [staging]).
-else.
-define(ACME_SRV_OPTS, []).
-endif.


-record(state, {
    site :: atom(),
    self_ping :: binary() | undefined,
    dns_test = #{} :: map(),
    dns_test_monitor = undefined :: reference() | undefined,
    dns_health = #{} :: map(),
    dns_health_worker = undefined :: {pid(), reference(), map()} | undefined,
    % State information when requesting a new cert
    request_letsencrypt_pid = undefined :: undefined | pid(),
    request_monitor = undefined :: undefined | reference(),
    request_hostname = undefined :: binary() | undefined,
    request_san = [] :: list(binary()),
    request_start = undefined :: undefined | calendar:datetime(),
    omitted_san = [] :: [binary()],
    request_status = none :: none | requesting | ok | error,
    % Information about the current certificate
    cert_is_valid = false :: boolean(),
    cert_hostname = undefined :: binary() | undefined,
    cert_san = [] :: list( binary() ),
    cert_valid_till = undefined :: undefined | calendar:datetime()
}).


%% @doc Return the certificates of this site.
observe_ssl_options(#ssl_options{server_name=_NormalizedHostnameBin}, Context) ->
    z_depcache:memo(
        fun() ->
            case status(Context) of
                {ok, Status} ->
                    case proplists:get_value(cert_is_valid, Status) of
                        true -> ssl_options(Context);
                        false -> undefined
                    end;
                {error, _} ->
                    undefined
            end
        end,
        sni_ssl_letsencrypt,
        ?SNI_CACHE_TIME,
        Context).

%% @doc Check DNS access even on sites without a certificate.
observe_tick_24h(tick_24h, Context) ->
    load_cert(Context),
    Server = z_utils:name_for_site(?MODULE, Context),
    gen_server:cast(Server, renewal_check),
    gen_server:cast(Server, dns_health_check).

%% @doc Handle UI events
event(#postback{message = {dns_test, Args}}, Context) ->
    Zone = proplists:get_value(zone, Args),
    case z_acl:is_admin(Context) andalso
        gen_server:call(z_utils:name_for_site(?MODULE, Context), {dns_test, Zone})
    of
        ok -> z_render:growl(?__("Testing DNS configuration.", Context), Context);
        {error, busy} -> z_render:growl_error(?__("A DNS test is already running.", Context), Context);
        _ -> z_render:growl_error(?__("Could not start the DNS test.", Context), Context)
    end;
event(#submit{message = {dns_save, _}}, Context) ->
    dns_settings(fun() ->
        z_letsencrypt_dns_config:save(z_context:get_q_map_noz(Context), Context)
    end, Context);
event(#postback{message = {dns_remove, Args}}, Context) ->
    dns_settings(fun() ->
        z_letsencrypt_dns_config:remove(proplists:get_value(zone, Args), Context)
    end, Context);
event(#submit{message = {request_cert, Args}}, Context) ->
    case z_acl:is_allowed(use, mod_ssl_letsencrypt, Context)
        orelse z_acl:is_admin(Context)
    of
        true ->
            {hostname, Hostname} = proplists:lookup(hostname, Args),
            SANs = z_context:get_q_all(<<"san">>, Context),
            SANs1 = normalize_names([San || San <- SANs, is_binary(San), San /= <<>>]),
            Hostname1 = z_letsencrypt_utils:sanitize_host(z_convert:to_binary(Hostname)),
            case gen_server:call(z_utils:name_for_site(?MODULE, Context), {cert_request, Hostname1, SANs1}) of
                ok ->
                    z_render:growl(?__("Requesting certificates", Context), Context);
                {error, Reason} ->
                    ?LOG_ERROR(#{
                        text => <<"Could not start Letsencrypt cert request">>,
                        in => zotonic_mod_ssl_letsencrypt,
                        result => error,
                        reason => Reason,
                        hostname => Hostname1,
                        san => SANs1
                    }),
                    z_render:wire({alert, [
                                    {title, ?__(<<"SSL Let’s Encrypt Certificate"/utf8>>, Context)},
                                    {text, ?__("Could not start fetching the SSL certificate. Try again later.", Context)},
                                    {button, ?__("Cancel", Context)}
                                ]},
                                Context)
            end;
        false ->
            z_render:wire({alert, [
                            {title, ?__(<<"SSL Let’s Encrypt Certificate"/utf8>>, Context)},
                            {text, ?__("You need to be an administrator to request certificates.", Context)},
                            {button, ?__("Cancel", Context)}
                        ]},
                        Context)
    end;
event(_Event, Context) ->
    Context.

dns_settings(Fun, Context) ->
    case z_acl:is_admin(Context) andalso Fun() of
        ok ->
            z_render:wire({reload, []}, Context);
        {error, invalid_credentials} ->
            z_render:growl_error(?__("Check the access keys for this DNS provider.", Context), Context);
        _ ->
            z_render:growl_error(?__("Could not save DNS settings. Check the zone and permissions.", Context), Context)
    end.


%% @doc Generate a new self-ping value
-spec get_self_ping(#context{}) -> {ok, binary()}.
get_self_ping(Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, Context), get_self_ping).

%% @doc Check if the returned ping is the generated ping
-spec is_self_ping(binary()|string(), #context{}) -> boolean().
is_self_ping(Ping, Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, Context), {is_self_ping, Ping}).

%% @doc Fetch the challenge requested by the ACME handshake
-spec get_challenge(#context{}) -> {ok, map()}.
get_challenge(Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, Context), get_challenge).

%% @doc Check if the returned ping is the generated ping
-spec status(#context{}) -> {ok, list()} | {error, term()}.
status(Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, Context), status).

%% @doc Load the current certificate metadata
-spec load_cert( z:context() ) -> ok.
load_cert(Context) ->
    gen_server:cast(z_utils:name_for_site(?MODULE, Context), load_cert).


%%====================================================================
%% API
%%====================================================================
-spec start_link(list()) -> {ok, pid()} | ignore | {error, term()}.
%% @doc Starts the server
start_link(Args) when is_list(Args) ->
    {context, Context} = proplists:lookup(context, Args),
    gen_server:start_link({local, z_utils:name_for_site(?MODULE, Context)}, ?MODULE, Args, []).


%%====================================================================
%% gen_server callbacks
%%====================================================================

%% @doc Initiates the server.
init(Args) ->
    process_flag(trap_exit, true),
    {context, Context} = proplists:lookup(context, Args),
    Site = z_context:site(Context),
    logger:set_process_metadata(#{
        site => Site,
        module => ?MODULE
    }),
    gen_server:cast(self(), load_cert),
    {ok, #state{site=Site, self_ping = undefined }}.

handle_call(get_self_ping, _From, State) ->
    Ping = z_ids:id(),
    {reply, {ok, Ping}, State#state{self_ping = Ping}};
handle_call({is_self_ping, SelfPing}, _From, #state{self_ping = Ping} = State) ->
    {reply, z_convert:to_binary(SelfPing) =:= Ping, State};
handle_call({dns_test, _}, _From, #state{dns_test_monitor = Ref} = State) when is_reference(Ref) ->
    {reply, {error, busy}, State};
handle_call({dns_test, Zone}, _From, #state{site = Site} = State) ->
    Context = z_context:new(Site),
    case lists:keyfind(Zone, 1, z_letsencrypt_dns_config:routes(Context)) of
        {Zone, Provider} ->
            Record = z_letsencrypt_dns:test_record(Zone, Provider),
            case z_sidejob:start(z_letsencrypt_dns, run_test, [self(), Record, Context]) of
                {ok, Pid} ->
                    Ref = erlang:monitor(process, Pid),
                    Test = #{zone => Zone, provider => Provider, name => Record#ssl_letsencrypt_dns.name,
                        check => running, pid => Pid},
                    notify_dns_test(Site),
                    {reply, ok, State#state{dns_test = Test, dns_test_monitor = Ref}};
                Error -> {reply, Error, State}
            end;
        false -> {reply, {error, unknown_zone}, State}
    end;
handle_call({cert_request, _Hostname, _SANs}, _From, #state{request_letsencrypt_pid = Pid} = State) when is_pid(Pid) ->
    ?LOG_ERROR(#{
        text => <<"Letsencrypt cert request whilst another request is running">>,
        in => zotonic_mod_ssl_letsencrypt,
        result => error,
        reason => busy
    }),
    {reply, {error, busy}, State};
handle_call({cert_request, Hostname, SANs}, _From, State) ->
    case start_cert_request(manual, Hostname, SANs, State) of
        {ok, State1} ->
            z_mqtt:publish(<<"model/letsencrypt/event/status">>, <<"started">>, z_acl:sudo(z_context:new(State#state.site))),
            {reply, ok, State1};
        {error, Reason, State1} ->
            {reply, {error, Reason}, State1}
    end;
handle_call(get_challenge, _From, #state{request_letsencrypt_pid = undefined} = State) ->
    ?LOG_ERROR(#{
        text => <<"Fetching Letsencrypt challenge but no request running">>,
        in => zotonic_mod_ssl_letsencrypt,
        result => error,
        reason => no_request_pid
    }),
    {reply, {ok, #{}}, State};
handle_call(get_challenge, _From, #state{request_letsencrypt_pid = _Pid} = State) ->
    case z_letsencrypt:get_challenge() of
        error ->
            ?LOG_ERROR(#{
                text => <<"Error fetching Letsencrypt challenge.">>,
                in => zotonic_mod_ssl_letsencrypt,
                result => error,
                reason => challenge_fetch_faild
            }),
            {reply, {ok, #{}}, State};
        Map when is_map(Map) ->
            {reply, {ok, Map}, State}
    end;
handle_call(status, _From, State) ->
    Context = z_context:new(State#state.site),
    {Routes, ConfigError} = case z_letsencrypt_dns_config:load_routes(Context) of
        {ok, Configured} -> {Configured, false};
        {error, _} -> {[], true}
    end,
    Now = calendar:datetime_to_gregorian_seconds(calendar:universal_time()),
    Props = [
        {dns_config_error, ConfigError},
        {dns_test, maps:remove(pid, State#state.dns_test)},
        {dns_routes, [dns_route_status(Route, State#state.dns_health, Now) || Route <- Routes]},
        {dns_primary, z_letsencrypt_dns_config:route(z_context:hostname(Context), Routes) =/= undefined},
        {request_status, State#state.request_status},
        {request_start, State#state.request_start},
        {request_hostname, State#state.request_hostname},
        {request_san, State#state.request_san},
        {omitted_san, State#state.omitted_san},

        {cert_is_valid, State#state.cert_is_valid},
        {cert_hostname, State#state.cert_hostname},
        {cert_san, State#state.cert_san},
        {cert_valid_till, State#state.cert_valid_till}
    ],
    {reply, {ok, Props}, State};
handle_call(Message, _From, State) ->
    {stop, {unknown_call, Message}, State}.

handle_cast(dns_health_check, #state{dns_health_worker = undefined, site = Site} = State) ->
    Context = z_context:new(Site),
    case z_letsencrypt_dns_config:load_routes(Context) of
        {ok, []} ->
            {noreply, State#state{dns_health = #{}}};
        {ok, Routes} ->
            % Remember the first due time even if the worker never starts.
            Now = calendar:datetime_to_gregorian_seconds(calendar:universal_time()),
            Health = dns_due(Routes, State#state.dns_health, Now),
            State1 = State#state{dns_health = Health},
            case z_sidejob:start(z_letsencrypt_dns, check_routes, [self(), Routes, Context]) of
                {ok, Pid} ->
                    Worker = {Pid, erlang:monitor(process, Pid), maps:from_list(Routes)},
                    {noreply, State1#state{dns_health_worker = Worker}};
                {error, overload} ->
                    ?LOG_WARNING(#{in => zotonic_mod_ssl_letsencrypt, site => Site,
                        text => <<"Could not start daily DNS health check">>, reason => overload}),
                    {noreply, State1}
            end;
        {error, _} ->
            ?LOG_ERROR(#{in => zotonic_mod_ssl_letsencrypt, site => Site,
                text => <<"Could not read DNS configuration for daily health check">>}),
            {noreply, State}
    end;
handle_cast(dns_health_check, State) ->
    {noreply, State};
handle_cast({clear_dns_test, Zone}, State) ->
    % Skip queued probes and ignore late results, even for the same provider.
    % Never interrupt a running probe's cleanup or discard another zone's warning.
    Worker = case State#state.dns_health_worker of
        {Pid, Ref, Routes} ->
            Pid ! {skip_dns_health, Zone},
            {Pid, Ref, maps:remove(Zone, Routes)};
        undefined -> undefined
    end,
    Health = maps:filter(fun({Z, _}, _) -> Z =/= Zone end, State#state.dns_health),
    State1 = State#state{dns_health = Health, dns_health_worker = Worker},
    case State#state.dns_test of
        #{zone := Zone} ->
            case State#state.dns_test_monitor of
                undefined -> ok;
                Monitor -> erlang:demonitor(Monitor, [flush])
            end,
            {noreply, State1#state{dns_test = #{}, dns_test_monitor = undefined}};
        _ ->
            {noreply, State1}
    end;
handle_cast(load_cert, State) ->
    State1 = do_load_cert(State),
    z_mqtt:publish(<<"model/letsencrypt/event/status">>, <<"reload">>, z_acl:sudo(z_context:new(State#state.site))),
    {noreply, State1};
handle_cast({complete, Ret, LetsPid}, #state{request_letsencrypt_pid = LetsPid} = State) ->
    State1 = handle_letsencrypt_result(Ret, State),
    erlang:demonitor(State#state.request_monitor),
    gen_server:cast(self(), load_cert),
    {noreply, State1#state{
        request_letsencrypt_pid = undefined,
        request_monitor = undefined
    }};
handle_cast(renewal_check, #state{request_letsencrypt_pid = Pid} = State) when is_pid(Pid) ->
    {noreply, State};
handle_cast(renewal_check, #state{cert_is_valid = false} = State) ->
    {noreply, State};
handle_cast(renewal_check, #state{cert_is_valid = true, cert_san = SANs} = State) ->
    % We try renewal during the last month of validity
    % After the last validity we stop trying, as there is clearly something wrong.
    Now = calendar:universal_time(),
    NextMonth = z_datetime:next_month(Now),
    case NextMonth > State#state.cert_valid_till
        andalso Now < State#state.cert_valid_till
    of
        true ->
            % The certificate CN may be a wildcard covering the site hostname.
            Hostname = z_letsencrypt_utils:sanitize_host(z_context:hostname(z_context:new(State#state.site))),
            case start_cert_request(renewal, Hostname, SANs, State) of
                {ok, State1} ->
                    z_mqtt:publish(<<"model/letsencrypt/event/status">>, <<"started">>, z_acl:sudo(z_context:new(State#state.site))),
                    {noreply, State1};
                {error, Reason, State1} ->
                    ?LOG_ERROR(#{in => zotonic_mod_ssl_letsencrypt, result => error,
                        text => <<"Could not start certificate renewal">>,
                        hostname => Hostname, reason => Reason}),
                    z_mqtt:publish(<<"model/letsencrypt/event/status">>, <<"error">>, z_acl:sudo(z_context:new(State#state.site))),
                    {noreply, State1#state{request_status = error, request_start = Now}}
            end;
        false ->
            {noreply, State}
    end;
handle_cast(Message, State) ->
    {stop, {unknown_cast, Message}, State}.

handle_info({dns_health, Pid, {Zone, Provider} = Route, Result},
            #state{dns_health_worker = {Pid, _, Routes}, dns_health = Health, site = Site} = State)
        when map_get(Zone, Routes) =:= Provider ->
    case Result of
        #{check := visible, cleanup := ok} -> ok;
        #{cleanup := failed} -> ok; % Logged by the probe before delivery.
        _ ->
            ?LOG_WARNING(#{in => zotonic_mod_ssl_letsencrypt, site => Site,
                text => <<"Daily DNS health check failed">>, zone => Zone,
                provider => Provider, result => error, details => Result})
    end,
    notify_dns_test(Site),
    {noreply, State#state{dns_health = Health#{Route => Result}}};
handle_info({dns_health, _, _, _}, State) ->
    {noreply, State};
handle_info({'DOWN', Ref, process, Pid, Reason}, #state{dns_health_worker = {Pid, Ref, _}} = State) ->
    case Reason of
        normal -> ok;
        _ ->
            ?LOG_WARNING(#{in => zotonic_mod_ssl_letsencrypt, site => State#state.site,
                text => <<"Daily DNS health check interrupted">>})
    end,
    {noreply, State#state{dns_health_worker = undefined}};
handle_info({dns_test_result, Pid, Result}, #state{dns_test = #{pid := Pid}} = State) ->
    erlang:demonitor(State#state.dns_test_monitor, [flush]),
    Status = case Result of
        aborted -> #{check => busy};
        _ -> Result
    end,
    finish_dns_test(Status, State);
handle_info({dns_test_result, _, _}, State) ->
    {noreply, State};
handle_info({'DOWN', Ref, process, _, _}, #state{dns_test_monitor = Ref} = State) ->
    finish_dns_test(#{check => interrupted}, State);
handle_info({'DOWN', MRef, process, _Pid, normal}, #state{request_monitor = MRef} = State) ->
    gen_server:cast(self(), load_cert),
    {noreply, State#state{
        request_monitor = undefined,
        request_letsencrypt_pid = undefined,
        request_status = error
    }};
handle_info({'DOWN', MRef, process, _Pid, Reason}, #state{request_monitor = MRef} = State) ->
    ?LOG_ERROR(#{
        text => <<"Letsencrypt went down whilst requesting cert">>,
        in => zotonic_mod_ssl_letsencrypt,
        result => error,
        reason => Reason,
        hostname => State#state.request_hostname,
        san => State#state.request_san
    }),
    Context = z_context:new(State#state.site),
    z_letsencrypt_job:send_admin(Reason, State#state.request_hostname, Context),
    gen_server:cast(self(), load_cert),
    {noreply, State#state{
        request_monitor = undefined,
        request_letsencrypt_pid = undefined,
        request_status = error
    }};
handle_info({'DOWN', _MRef, process, _Pid, normal}, #state{request_monitor = undefined} = State) ->
    % Late down message
    {noreply, State};
handle_info({'EXIT', _Pid, _Reason}, State) ->
    {noreply, State};
handle_info(Info, State) ->
    ?LOG_WARNING(#{
        text => <<"Letsencrypt unknown info message">>,
        in => zotonic_mod_ssl_letsencrypt,
        message => Info
    }),
    {noreply, State}.

%% Keep the last result or the first due time across missed ticks.
dns_due(Routes, Health, Now) ->
    maps:from_list([{Route, maps:get(Route, Health, {due, Now})} || Route <- Routes]).

dns_route_status({Zone, Provider} = Route, Health, Now) ->
    {Result, Stale} = case maps:get(Route, Health, undefined) of
        undefined -> {undefined, false};
        {due, Since} -> {undefined, Now - Since >= ?DNS_CHECK_GRACE};
        #{checked_at := Checked} = Last ->
            Age = Now - calendar:datetime_to_gregorian_seconds(Checked),
            {Last, Age >= 86400 + ?DNS_CHECK_GRACE}
    end,
    #{zone => Zone, provider => Provider, health => Result, health_stale => Stale}.

finish_dns_test(Status, #state{site = Site, dns_test = Test} = State) ->
    notify_dns_test(Site),
    Result = maps:merge(maps:remove(pid, Test), Status),
    {noreply, State#state{dns_test = Result, dns_test_monitor = undefined}}.

notify_dns_test(Site) ->
    z_mqtt:publish(<<"model/letsencrypt/event/status">>, <<"dns_test">>, z_acl:sudo(z_context:new(Site))).

%% @doc This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any necessary
%% cleaning up. When it returns, the gen_server terminates with Reason.
%% The return value is ignored.
terminate(_Reason, _State) ->
    ok.

%% @doc Convert process state when code is changed
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.


%%====================================================================
%% Internal functions
%%====================================================================

% @doc Load the Letsencrypt certificate and extract hostnames and validity.
do_load_cert(State) ->
    Context = z_context:new(State#state.site),
    {ok, Files} = cert_files(Context),
    {certfile, CertFile} = proplists:lookup(certfile, Files),
    case filelib:is_file(CertFile) of
        true ->
            case zotonic_ssl_certs:decode_cert(CertFile) of
                {ok, CertMap} ->
                    State#state{
                        cert_is_valid = true,
                        cert_hostname = maps:get(common_name, CertMap),
                        cert_san = maps:get(subject_alt_names, CertMap, []),
                        cert_valid_till = maps:get(not_after, CertMap)
                    };
                {error, Reason} ->
                    ?LOG_ERROR(#{
                        text => <<"Could not decode Letsencrypt crt file">>,
                        in => zotonic_mod_ssl_letsencrypt,
                        result => error,
                        reason => Reason
                    }),
                    invalid_cert_status(State)
            end;
        false ->
            invalid_cert_status(State)
    end.

invalid_cert_status(State) ->
    State#state{
        cert_is_valid = false,
        cert_hostname = undefined,
        cert_san = [],
        cert_valid_till = undefined
    }.

%% @doc Letsencrypt finished, perform housekeeping and logging
handle_letsencrypt_result({ok, LEFiles}, State) ->
    ?LOG_NOTICE(#{
        text => <<"Letsencrypt successfully requested cert">>,
        in => zotonic_mod_ssl_letsencrypt,
        result => ok,
        hostname => State#state.request_hostname,
        san => State#state.request_san
    }),
    Context = z_context:new(State#state.site),
    {ok, MyFiles} = cert_files_all(Context),
    {certfile, CertFile} = proplists:lookup(certfile, MyFiles),
    {cacertfile, CaCertFile} = proplists:lookup(cacertfile, MyFiles),
    {keyfile, KeyFile} = proplists:lookup(keyfile, MyFiles),
    {CertData, IntermediateData} = split_cert_chain_file(maps:get(cert, LEFiles)),
    ok = file:write_file(CertFile, CertData),
    case IntermediateData of
        none ->
            _ = file:delete(CaCertFile),
            _ = download_cacert(Context);
        _ ->
            ok = file:write_file(CaCertFile, IntermediateData),
            _ = file:change_mode(CaCertFile, 8#00644)
    end,
    {ok, _} = file:copy(maps:get(key, LEFiles), KeyFile),
    _ = file:change_mode(CertFile, 8#00644),
    _ = file:change_mode(KeyFile, 8#00600),
    State#state{
        request_status = ok
    };
handle_letsencrypt_result({error, Reason}, State) ->
    ?LOG_ERROR(#{
        text => <<"Letsencrypt error whilst requesting cert">>,
        in => zotonic_mod_ssl_letsencrypt,
        result => error,
        reason => Reason,
        hostname => State#state.request_hostname,
        san => State#state.request_san
    }),
    State#state{
        request_status = error
    }.

normalize_names(Names) ->
    lists:usort([z_letsencrypt_utils:sanitize_host(z_convert:to_binary(N)) || N <- Names]).

start_cert_request(Mode, Hostname, SANs, #state{site = Site} = State) ->
    Context = z_context:new(Site),
    Primary = z_letsencrypt_utils:sanitize_host(z_context:hostname(Context)),
    case z_letsencrypt_dns_config:load_routes(Context) of
        {ok, Routes} when Hostname =:= Primary ->
            Aliases = case m_site:get(hostalias, Context) of
                undefined -> [];
                List -> normalize_names(List)
            end,
            case certificate_names(Mode, Primary, SANs, Aliases, Routes) of
                {ok, Names, Omitted} ->
                    request_validated(Primary, Names, State#state{omitted_san = Omitted}, Context);
                error -> {error, invalid_hostname, State}
            end;
        {ok, _} -> {error, invalid_hostname, State};
        {error, Reason} -> {error, Reason, State}
    end.

%% Never expand a renewal to newly configured aliases. Explicit requests
%% must still pass validation in full.
certificate_names(Mode, Primary, SANs, Aliases, Routes) ->
    IsAllowed = fun(Name) ->
        lists:member(Name, Aliases) andalso z_letsencrypt_utils:check_san(Name)
            andalso (z_letsencrypt_utils:check_host(Name)
                orelse z_letsencrypt_dns_config:route(Name, Routes) =/= undefined)
    end,
    {Names, Omitted} = lists:partition(IsAllowed, normalize_names(SANs) -- [Primary]),
    case z_letsencrypt_utils:check_host(Primary) andalso (Mode =:= renewal orelse Omitted =:= []) of
        true -> {ok, Names, Omitted};
        false -> error
    end.

request_validated(Hostname, SANs, State, Context) ->
    {ok, KeyFile} = ensure_key_file(Context),
    TempDir = cert_temp_dir(Context),
    ok = case file:make_dir(TempDir) of
            {error, eexist} -> ok;
            ok -> ok
         end,
    CertPath = cert_temp_dir(Context),
    LetsOpts = [
        {cert_path, CertPath},
        {key_file, KeyFile}
        | ?ACME_SRV_OPTS
    ],
    {ok, Pid} = z_letsencrypt_job:request(self(), Hostname, SANs, LetsOpts, Context),
    {ok, State#state{
        request_letsencrypt_pid = Pid,
        request_monitor = erlang:monitor(process, Pid),
        request_hostname = Hostname,
        request_san = SANs,
        request_start = calendar:universal_time(),
        request_status = requesting
    }}.


%% @doc Split the returned cert data in the certificate and the intermediate chain certs.
split_cert_chain_file(File) ->
    {ok, Data} = file:read_file(File),
    Parts = binary:split(Data, <<"-----END CERTIFICATE-----">>, [ global ]),
    Parts1 = lists:filtermap(
        fun(D) ->
            case z_string:trim(D) of
                <<>> -> false;
                D1 -> {true, <<D1/binary, 10, "-----END CERTIFICATE-----", 10>>}
            end
        end,
        Parts),
    case Parts1 of
        [ Cert ] ->
            {Cert, none};
        [ Cert | Chain ] ->
            Chain1 = lists:join(<<10>>, Chain),
            {Cert, iolist_to_binary(Chain1)}
    end.


ssl_options(Context) ->
    {ok, CertFiles} = cert_files(Context),
    CertFile = proplists:get_value(certfile, CertFiles),
    KeyFile = proplists:get_value(keyfile, CertFiles),
    case {filelib:is_file(CertFile), filelib:is_file(KeyFile)} of
        {false, false} ->
            ?LOG_NOTICE(#{
                text => <<"mod_ssl_letsencrypt: no cert and key files, skipping.">>,
                in => zotonic_mod_ssl_letsencrypt,
                cert_filename => CertFile,
                key_filename => KeyFile
            }),
            undefined;
        {false, true} ->
            ?LOG_NOTICE(#{
                text => <<"mod_ssl_letsencrypt: no cert file (though there is a key file), skipping.">>,
                in => zotonic_mod_ssl_letsencrypt,
                cert_filename => CertFile,
                key_filename => KeyFile
            }),
            undefined;
        {true, false} ->
            ?LOG_NOTICE(#{
                text => <<"mod_ssl_letsencrypt: no key file (though there is a cert file), skipping.">>,
                in => zotonic_mod_ssl_letsencrypt,
                cert_filename => CertFile,
                key_filename => KeyFile
            }),
            undefined;
        {true, true} ->
            case check_keyfile(KeyFile, Context) of
                ok -> {ok, CertFiles};
                {error, _} -> undefined
            end
    end.

cert_files(Context) ->
    SSLDir = cert_dir(Context),
    Hostname = z_context:hostname(Context),
    Files = [
        {certfile, z_convert:to_list(filename:join(SSLDir, <<Hostname/binary, ".crt">>))},
        {keyfile, z_convert:to_list(filename:join(SSLDir, <<Hostname/binary, ".key">>))}
    ] ++ z_ssl_dhfile:dh_options(),
    CaCertFile = filename:join(SSLDir, <<Hostname/binary, ".ca.crt">>),
    case filelib:is_file(CaCertFile) of
        false -> {ok, Files};
        true -> {ok, [{cacertfile, CaCertFile} | Files]}
    end.

cert_files_all(Context) ->
    SSLDir = cert_dir(Context),
    Hostname = z_context:hostname(Context),
    {ok, [
        {certfile, z_convert:to_list(filename:join(SSLDir, <<Hostname/binary, ".crt">>))},
        {cacertfile, z_convert:to_list(filename:join(SSLDir, <<Hostname/binary, ".ca.crt">>))},
        {keyfile, z_convert:to_list(filename:join(SSLDir, <<Hostname/binary, ".key">>))}
    ]}.

cert_dir(Context) ->
    PrivSSLDir = filename:join([z_path:site_dir(Context), "priv", "security", "letsencrypt"]),
    case filelib:is_dir(PrivSSLDir) of
        true ->
            PrivSSLDir;
        false ->
            {ok, SecurityDir} = z_sites_config:security_dir(z_context:site(Context)),
            filename:join([ SecurityDir, "letsencrypt" ])
    end.

cert_temp_dir(Context) ->
    filename:join([cert_dir(Context), "tmp"]).

-spec check_keyfile(string(), z:context()) -> ok | {error, no_private_keys_found|term()}.
check_keyfile(KeyFile, Context) ->
    Hostname = z_context:hostname(Context),
    case file:read_file(KeyFile) of
        {ok, Bin} ->
            case public_key:pem_decode(Bin) of
                [] ->
                    ?LOG_ERROR(#{
                        text => <<"No private keys for Letsencrypt found">>,
                        in => zotonic_mod_ssl_letsencrypt,
                        result => error,
                        hostname => Hostname,
                        reason => no_private_keys_found,
                        key_file => KeyFile
                    }),
                    {error, no_private_keys_found};
                _ ->
                    ok
            end;
        {error, Reason} = Error ->
            ?LOG_ERROR(#{
                text => <<"Cannot read Letsencrypt key file">>,
                in => zotonic_mod_ssl_letsencrypt,
                key_file => KeyFile,
                result => error,
                hostname => Hostname,
                reason => Reason
            }),
            Error
    end.

%% @doc Ensure that we have a RSA key for Letsencrypt.
-spec ensure_key_file(z:context()) -> {ok, string()} | {error, openssl|term()}.
ensure_key_file(Context) ->
    SSLDir = cert_dir(Context),
    KeyFile = filename:join(SSLDir, "letsencrypt_api.key"),
    case filelib:is_file(KeyFile) of
        true ->
            {ok, KeyFile};
        false ->
            ?LOG_NOTICE(#{
                text => <<"Generating RSA key for LetsEncrypt">>,
                in => zotonic_mod_ssl_letsencrypt,
                key_file => KeyFile
            }),
            ok = z_filelib:ensure_dir(KeyFile),
            _ = file:change_mode(filename:basename(KeyFile), 8#00700),
            Escaped = z_filelib:os_filename(KeyFile),
            Cmd = "openssl genrsa -out "
                    ++ Escaped
                    ++ " "
                    ++ integer_to_list(z_letsencrypt_ssl:rsa_key_bits()),
            Result = os:cmd(Cmd),
            case filelib:is_file(KeyFile) of
                true ->
                    _ = file:change_mode(KeyFile, 8#00600),
                    case check_keyfile(KeyFile, Context) of
                        ok ->
                            {ok, KeyFile};
                        {error, _} = Error ->
                            Error
                    end;
                false ->
                    ?LOG_ERROR(#{
                        text => <<"Error generating RSA key for LetsEncrypt">>,
                        in => zotonic_mod_ssl_letsencrypt,
                        key_file => KeyFile,
                        result => error,
                        reason => Result
                    }),
                    {error, openssl}
            end
    end.

% @doc Download the intermediate certificates
-spec download_cacert(z:context()) -> ok | {error, term()}.
download_cacert(Context) ->
    case z_url_fetch:fetch(?CA_CERT_URL, []) of
        {ok, {_Url, Hs, _Size, Cert}} ->
            case proplists:get_value("content-type", Hs) of
                "application/x-x509-ca-cert" ->
                    save_ca_cert(Cert, Context);
                "application/x-pem-file" ->
                    save_ca_cert(Cert, Context);
                CT ->
                    ?LOG_ERROR(#{
                        text => <<"Download of cert file returned unexpected content-type">>,
                        in => zotonic_mod_ssl_letsencrypt,
                        result => error,
                        reason => content_type,
                        url => ?CA_CERT_URL,
                        content_type => CT
                    }),
                    {error, content_type}
            end;
        {error, Reason} = Error ->
            ?LOG_ERROR(#{
                text => <<"Download of cert file failed">>,
                in => zotonic_mod_ssl_letsencrypt,
                result => error,
                reason => Reason,
                url => ?CA_CERT_URL
            }),
            Error
    end.

save_ca_cert(Cert, Context) ->
    SSLDir = cert_dir(Context),
    Hostname = z_context:hostname(Context),
    CaCertFile = filename:join(SSLDir, <<Hostname/binary, ".ca.crt">>),
    case file:write_file(CaCertFile, Cert) of
        ok ->
            _ = file:change_mode(CaCertFile, 8#00644),
            ok;
        {error, _} = Error ->
            Error
    end.

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

dns_overdue_test() ->
    Route = {<<"example.org">>, <<"inwx">>},
    Now = calendar:datetime_to_gregorian_seconds({{2026,1,1},{0,0,0}}),
    Due = dns_due([Route], #{}, Now),
    ?assertMatch(#{health := undefined, health_stale := false},
        dns_route_status(Route, Due, Now + 6 * 3600 - 1)),
    ?assertMatch(#{health := undefined, health_stale := true},
        dns_route_status(Route, Due, Now + 6 * 3600)),
    ?assertEqual(Due, dns_due([Route], Due, Now + 86400)),
    Last = #{check => visible, cleanup => ok, checked_at => {{2026,1,1},{0,0,0}}},
    Health = dns_due([Route], #{Route => Last}, Now + 86400),
    ?assertMatch(#{health := Last, health_stale := false},
        dns_route_status(Route, Health, Now + 30 * 3600 - 1)),
    ?assertMatch(#{health := Last, health_stale := true},
        dns_route_status(Route, Health, Now + 30 * 3600)).

renewal_names_test() ->
    Host = <<"example.org">>,
    Wild = <<"*.example.org">>,
    Www = <<"www.example.org">>,
    Old = <<"old.example.org">>,
    Aliases = [Wild, Www, <<"new.example.org">>],
    SANs = [Host, Wild, Old, Www],
    ?assertEqual({ok, [Www], [Wild, Old]}, certificate_names(renewal, Host, SANs, Aliases, [])),
    ?assertEqual({ok, [Wild, Www], [Old]},
        certificate_names(renewal, Host, SANs, Aliases, [{Host, <<"inwx">>}])),
    ?assertEqual(error, certificate_names(manual, Host, SANs, Aliases, [])),
    ?assertEqual(error, certificate_names(manual, Host, [Wild], Aliases, [])).

alias_port_test() ->
    Host = <<"example.org">>,
    Aliases = normalize_names(["WWW.Example.org:8443", "*.Example.org:443"]),
    Names = [<<"*.example.org">>, <<"www.example.org">>],
    ?assertEqual(Names, Aliases),
    ?assertEqual({ok, Names, []}, certificate_names(manual, Host,
        [<<"WWW.example.org:8443">>, <<"*.example.org:443">>], Aliases, [{Host, <<"inwx">>}])).
-endif.
