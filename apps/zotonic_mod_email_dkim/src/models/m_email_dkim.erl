%% @author Arjan Scherpenisse <arjan@miraclethings.nl>
%% @copyright 2016-2026 Arjan Scherpenisse
%% @doc DKIM signing of outgoing emails
%% @end

%% Copyright 2016-2026 Arjan Scherpenisse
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

-module(m_email_dkim).
-moduledoc(#{
    zotonic_keywords => ["reference", "operator", "model", "email_delivery", "dkim"]
}).
-moduledoc("
DomainKeys Identified Mail Signatures (RFC 6376) is a method to add a signature to outgoing emails. This enables
recipients to check who sent an email and if the email was not changed in transit.

This module generates an RSA keypair which will be used when signing outgoing emails.

The keys are stored in the security directory of Zotonic.

If this module is activated then a panel with information is added to the System > Email configuration menu. The panel
includes information about the DKIM key that needs to be added to the DNS.

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/admin_info/...` | Return DKIM admin info (selector/domain/status) for site mail signing configuration. |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").
-author("Arjan Scherpenisse <arjan@miraclethings.nl>").

-behaviour(zotonic_model).

%% interface functions
-export([
    m_get/3,

    check_dns/1,
    admin_info/1
]).

-include_lib("zotonic_core/include/zotonic.hrl").

%% @doc Fetch the value for the key from a model source
-spec m_get( list(), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:return().
m_get([ <<"admin_info">> | Rest ], _Msg, Context) ->
    case z_acl:is_allowed(use, mod_email_dkim, Context) of
        true ->
            {ok, {admin_info(Context), Rest}};
        false ->
            {error, eacces}
    end;
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.

admin_info(Context) ->
    {Priv, Pub} = z_email_dkim:cert_files(Context),
    #{
        <<"privkey_filepath">> => z_convert:to_binary(Priv),
        <<"pubkey_filepath">> => z_convert:to_binary(Pub),
        <<"selector">> => z_convert:to_binary(z_email_dkim:dkim_selector(Context)),
        <<"dns_entry_domain">> => z_convert:to_binary(z_email_dkim:dns_entry_domain(Context)),
        <<"dns_entry">> => z_convert:to_binary(z_email_dkim:dns_entry(Context))
    }.

%% @doc Check the configured key against authoritative DNS. Only site operators
%% may trigger network lookups; the name is derived from site configuration.
-spec check_dns(z:context()) -> ok | {error, atom()}.
check_dns(Context) ->
    case z_acl:is_allowed(use, mod_email_dkim, Context) of
        true ->
            z_email_dkim_dns:check(z_email_dkim:dns_entry_domain(Context), z_email_dkim:dns_entry(Context));
        false ->
            {error, eacces}
    end.
