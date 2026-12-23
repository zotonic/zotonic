%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2016-2024 Marc Worrell
%% @doc Check whether a hostname is eligible for the Let's Encrypt request form.
%% @end

%% Copyright 2016-2024 Marc Worrell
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

-module(filter_is_letsencrypt_valid_hostname).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "frontend_developer", "template_filter",
        "tls_and_certificates", "http", "validate"
    ]
}).
-moduledoc("
Check whether the certificate request form can offer a hostname or alias.
The filter lowercases the name and removes any port before checking it.

* **DNS-01** checks the syntax of names covered by a configured DNS zone,
  including wildcard aliases such as `*.example.org`. Use **Test DNS** in the
  admin panel to verify the credentials and TXT record permissions.
* **HTTP-01** requires a concrete hostname, `port` set to 80 and `ssl_port`
  set to 443. The hostname must resolve to public addresses and an HTTP
  request to `/.zotonic/letsencrypt-self-ping` must return this site's token.

For example, check the aliases configured for the current site.

```django
{% for alias in m.site.hostalias %}
    {% if alias|is_letsencrypt_valid_hostname %}
        <p>{{ alias|escape }}</p>
    {% endif %}
{% endfor %}
```
").

-export([ is_letsencrypt_valid_hostname/2 ]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("kernel/include/inet.hrl").

is_letsencrypt_valid_hostname(undefined, _Context) ->
    false;
is_letsencrypt_valid_hostname(<<>>, _Context) ->
    false;
is_letsencrypt_valid_hostname([], _Context) ->
    false;
is_letsencrypt_valid_hostname(Hostname, Context) ->
    Name = z_letsencrypt_utils:sanitize_host(z_convert:to_binary(Hostname)),
    case z_letsencrypt_dns_config:route(Name, z_letsencrypt_dns_config:routes(Context)) of
        undefined ->
            z_letsencrypt_utils:check_host(Name)
                andalso z_config:get(port) =:= 80 andalso z_config:get(ssl_port) =:= 443
                andalso is_public(Name) andalso is_this_site(Name, Context);
        _ ->
            z_letsencrypt_utils:check_san(Name)
    end.

is_public(Hostname) ->
    case inet:gethostbyname(z_convert:to_list(Hostname)) of
        {ok, #hostent{h_addr_list = []}} ->
            false;
        {error, nxdomain} ->
            false;
        {ok, #hostent{h_addr_list = Addrs}} ->
            lists:all(fun(Adr) -> z_ip_address:is_public(Adr) end, Addrs)
    end.

%% Ping the url, should return our (random) secret
is_this_site(Hostname, Context) ->
    ContextNoLang = z_context:set_language('x-default', Context),
    Url = z_dispatcher:url_for(letsencrypt_ping, ContextNoLang),
    Url1 = "http://" ++ z_convert:to_list(Hostname) ++ z_convert:to_list(Url),
    case z_fetch:fetch(Url1, [ insecure ], Context) of
        {ok, {_FinalUrl, _Hs, _Len, Body}} ->
            case mod_ssl_letsencrypt:is_self_ping(Body, Context) of
                false ->
                    ?LOG_INFO(#{
                        text => <<"The configured hostname is not mapped to this site">>,
                        in => zotonic_mod_ssl_letsencrypt,
                        result => error,
                        reason => self_ping,
                        hostname => z_convert:to_binary(Hostname),
                        url => z_convert:to_binary(Url1)
                    }),
                    false;
                true ->
                    ?LOG_DEBUG(#{
                        text => <<"The configured hostname is mapped to this site">>,
                        in => zotonic_mod_ssl_letsencrypt,
                        result => ok,
                        hostname => z_convert:to_binary(Hostname),
                        url => z_convert:to_binary(Url1)
                    }),
                    true
            end;
        {error, Reason} ->
            ?LOG_INFO(#{
                text => <<"The configured hostname could not be checked">>,
                in => zotonic_mod_ssl_letsencrypt,
                result => error,
                reason => Reason,
                hostname => z_convert:to_binary(Hostname),
                url => z_convert:to_binary(Url1)
            }),
            false
    end.
