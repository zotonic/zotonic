%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2016-2026 Marc Worrell, Maas-Maarten Zeeman
%% @doc Expose certificate status and active DNS provider modules to administrators.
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

-module(m_ssl_letsencrypt).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "backend_developer", "model",
        "tls_and_certificates", "monitor"
    ]
}).
-moduledoc("
Read certificate and DNS validation status for the current site. All model
paths require administrator access and return `{error, eacces}` otherwise.

| Model path | Result |
| --- | --- |
| `/status` | Certificate details, request status, configured DNS routes and the latest DNS test result. |
| `/dns_providers` | Sorted list of distinct module names registered for `ssl_letsencrypt_dns`, as binaries. |
| `/dns_provider_choices` | Built-in and module providers sorted by display name. Each entry has an `id` and a `label`. |

For example, list the configured zones without exposing credentials.

```django
{% for route in m.ssl_letsencrypt.status.dns_routes %}
    <p>{{ route.zone|escape }} ({{ route.provider|escape }})</p>
{% endfor %}
```

Check `request_status` for `none`, `requesting`, `ok` or `error`. After a renewal
request, `omitted_san` lists previously certified aliases excluded from the
request. Check `cert_valid_till` for expiry.

If `dns_config_error` is true, the configuration is unreadable or invalid.
In this case an empty `dns_routes` list does not imply HTTP-only operation.
Each entry in `dns_routes` has a `health` map after its daily
check. Inspect `checked_at` (UTC), `name` (temporary TXT record), `check` and
`cleanup`. A current success requires `check = visible`, `cleanup = ok` and
`health_stale = false` on the route. The stale flag is set 30 hours after
the last result or six hours after the first scheduled attempt without a result.
The latest manual test is available separately in `dns_test`.

In Erlang, `m_ssl_letsencrypt:status(Context)` calls the site process directly
and returns `{ok, Props}` with a property list. This function bypasses the
model ACL check. Check permissions before exposing the result.
").

-author("Marc Worrell <marc@worrell.nl").

-behaviour(zotonic_model).

%% interface functions
-export([
    m_get/3,

    status/1
]).

%% @doc Fetch the value for the key from a model source
-spec m_get( list(), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:return().
m_get([ <<"dns_providers">> | Rest ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {z_letsencrypt_dns_config:provider_modules(Context), Rest}};
        false -> {error, eacces}
    end;
m_get([ <<"dns_provider_choices">> | Rest ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {provider_choices(z_letsencrypt_dns_config:provider_modules(Context)), Rest}};
        false -> {error, eacces}
    end;
m_get([ <<"status">> | Rest ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true ->
            case status(Context) of
                {ok, S} -> {ok, {S, Rest}};
                {error, _} = Error -> Error
            end;
        false ->
            {error, eacces}
    end;
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.


provider_choices(Modules) ->
    Builtin = [
        {<<"AWS Route 53">>, <<"route53">>},
        {<<"Cloudflare">>, <<"cloudflare">>},
        {<<"DigitalOcean">>, <<"digitalocean">>},
        {<<"EuroDNS">>, <<"eurodns">>},
        {<<"GoDaddy">>, <<"godaddy">>},
        {<<"Hetzner">>, <<"hetzner">>},
        {<<"INWX">>, <<"inwx">>},
        {<<"OpenProvider">>, <<"openprovider">>},
        {<<"OVHcloud">>, <<"ovhcloud">>},
        {<<"TransIP">>, <<"transip">>}
    ],
    Choices = Builtin ++ [{Name, Name} || Name <- Modules],
    Sorted = lists:sort([{z_string:to_lower(Label), Label, Id} || {Label, Id} <- Choices]),
    [#{label => Label, id => Id} || {_, Label, Id} <- Sorted].

status(Context) ->
    mod_ssl_letsencrypt:status(Context).
