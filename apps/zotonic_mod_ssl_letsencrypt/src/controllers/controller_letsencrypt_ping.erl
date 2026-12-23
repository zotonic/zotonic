%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2016-2024 Marc Worrell
%% @doc Return the site token used to check HTTP reachability.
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

-module(controller_letsencrypt_ping).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "controller",
        "tls_and_certificates", "http", "validate"
    ]
}).
-moduledoc("
Return the site's current reachability token as plain text.

The `letsencrypt_ping` dispatch rule handles
`GET /.zotonic/letsencrypt-self-ping`. The `is_letsencrypt_valid_hostname`
filter requests this path over HTTP to check whether a hostname reaches
the correct site. Responses are not cached or indexed.

For example, to check reverse proxy routing, request
`http://example.org/.zotonic/letsencrypt-self-ping` with the site's hostname.
Names covered by a configured DNS-01 zone skip this check.
").
-author("Marc Worrell <marc@worrell.nl>").

-export([
    service_available/1,
    allowed_methods/1,
    content_types_provided/1,
    process/4
]).

service_available(Context) ->
    Context1 = z_context:set_noindex_header(Context),
    Context2 = z_context:set_nocache_headers(Context1),
    {true, Context2}.

allowed_methods(Context) ->
    {[<<"GET">>], Context}.

content_types_provided(Context) ->
    {[ {<<"text">>, <<"plain">>, []} ], Context}.

process(_Method, _AcceptedCT, _ProvidedCT, Context0) ->
    Context = z_context:set_noindex_header(z_context:set_nocache_headers(Context0)),
    {ok, Ping} = mod_ssl_letsencrypt:get_self_ping(Context),
    {Ping, Context}.
