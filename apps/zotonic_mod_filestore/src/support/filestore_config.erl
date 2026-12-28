%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2025 Marc Worrell
%% @doc Fetch the config of the filestore from the global config or
%% the site config. It is possible to set a system wide config, which
%% is then used for all sites. This enables backup of all sites running
%% on a single Zotonic installation.
%% @end

%% Copyright 2025 Marc Worrell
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

-module(filestore_config).

-export([
    is_config_locked/0,
    legacy_keys/0,
    is_legacy_external/1,
    service/1,
    s3url/1,
    s3key/1,
    s3secret/1,
    s3region/1,
    credentials/1,
    credentials/5,
    tls_options/1,
    is_upload_enabled/1,
    upload_enabled/1,
    is_upload_disabled_globally/0,
    configured_delete_interval/1,
    is_read_only/1,
    is_local_keep/1,
    delete_interval/1
]).

%% Default delete delay adds to the default Zotonic deletion delay
%% of 5 weeks. Anything beyond 0 extends the period that files can
%% be recovered.
-define(DEFAULT_DELETE_INTERVAL, <<"0">>).

%% @doc Check if the site config is locked, and we should only follow the
%% global config.
is_config_locked() ->
    z_convert:to_bool(get_app_config(is_config_locked)).

-spec legacy_keys() -> [atom()].
legacy_keys() ->
    [service, s3url, s3key, s3secret, s3region].

%% Conversion can only remove database settings. Never import credentials
%% inherited from a server default or leave site-file settings behind.
-spec is_legacy_external(z:context()) -> boolean().
is_legacy_external(Context) ->
    is_config_locked() orelse
    lists:any(fun(Key) ->
        not z_utils:is_empty(m_site:get(mod_filestore, Key, Context))
    end, [locations_secret | legacy_keys()]) orelse
    has_external_default(locations_secret) orelse
    (legacy_fallback(Context) andalso lists:any(fun(Key) ->
        has_external_default(Key) andalso site_value(Key, Context) =:= undefined
    end, legacy_keys())).

legacy_fallback(Context) ->
    maps:get(<<"legacy_fallback">>, filestore_locations:settings(Context), true).

%% The stock global configuration specifies "s3" even without a connection.
%% It is identical to service/1's built-in fallback.
has_external_default(service) ->
    not lists:member(z_convert:to_binary(get_app_config(service)), [<<>>, <<"s3">>]);
has_external_default(Key) ->
    not z_utils:is_empty(get_app_config(Key)).

%% @doc Get the service for the file storage. If the config is saved then this
%% is determined by the protocol of the s3url.
%% Possible values: "s3", "ftp", "webdav" or "" when disabled.
-spec service(z:context()) -> binary().
service(Context) ->
    case get_binary(service, Context) of
        <<>> -> <<"s3">>;
        Service -> Service
    end.

%% @doc Get the S3 URL from the config. The protocol defines if s3, ftp, or
%% webdav is used.
%%
%% Possible protocols for the URL:
%% - "http:" or "https:" for s3
%% - "ftp:" or "ftps:" for ftp
%% - "webdav:" or "webdavs:" for WebDAV
%% - "dav:" or "davs:" for WebDAV
-spec s3url(z:context()) -> binary().
s3url(Context) ->
    get_binary(s3url, Context).

%% @doc Get the S3 key (or FTP/WebDAV username) from the config.
-spec s3key(z:context()) -> binary().
s3key(Context) ->
    get_binary(s3key, Context).

%% @doc Get the S3 secret (or FTP/WebDAV password) from the config.
-spec s3secret(z:context()) -> binary().
s3secret(Context) ->
    get_binary(s3secret, Context).

%% @doc Get the S3 signing region. An empty region selects Signature V2.
-spec s3region(Context) -> Region when
    Context :: z:context(),
    Region :: binary().
s3region(Context) ->
    z_string:trim(get_binary(s3region, Context)).

%% @doc Build the credentials used by all remote filestore operations.
-spec credentials(Context) -> Credentials when
    Context :: z:context(),
    Credentials :: map().
credentials(Context) ->
    Cred = credentials(service(Context), s3key(Context), s3secret(Context),
                       s3region(Context), tls_options(Context)),
    case is_read_only(Context) of
        true -> Cred#{is_read_only => true};
        false -> Cred
    end.

%% @doc Build credentials for saved settings or a settings test before saving.
%% Only S3 uses the region; an empty region preserves the default V2 signing.
-spec credentials(Service, Key, Secret, Region, TLSOptions) -> Credentials when
    Service :: binary(),
    Key :: binary(),
    Secret :: binary(),
    Region :: binary(),
    TLSOptions :: list(),
    Credentials :: map().
credentials(Service, Key, Secret, Region, TLSOptions) ->
    Credentials = #{username => Key, password => Secret, tls_options => TLSOptions},
    case {Service, z_string:trim(Region)} of
        {<<"s3">>, <<>>} -> Credentials;
        {<<"s3">>, SigningRegion} ->
            Credentials#{signature_version => v4, region => SigningRegion};
        {_, _} -> Credentials
    end.

%% @doc Get the TLS options for the connection to the remote filestore.
%% The default will be set by one of the filestore application. These options
%% are passed as-is to ssl:connect or HTTP functions of the filestore application.
%% Check the ssl_verify_fun application for some possible options.
-spec tls_options(z:context()) -> list().
tls_options(Context) ->
    case get_value(tls_options, Context) of
        L when is_list(L) -> L;
        undefined -> []
    end.

%% @doc Automatic uploads follow the media destination and its permissions.
-spec is_upload_enabled(Context) -> boolean() when Context :: z:context().
is_upload_enabled(Context) ->
    not is_read_only(Context) andalso upload_enabled(Context).

-spec upload_enabled(z:context()) -> boolean().
upload_enabled(Context) ->
    not is_upload_disabled_globally() andalso filestore_locations:media_upload(Context).

%% A server-wide pause must also apply to unlocked sites with their own settings.
-spec is_upload_disabled_globally() -> boolean().
is_upload_disabled_globally() ->
    case get_app_config(is_upload_enabled) of
        undefined -> false;
        Value -> not z_convert:to_bool(Value)
    end.

%% @doc Read-only restrictions are additive: neither site settings nor database
%% settings can override a global or site-file restriction, even when locked.
-spec is_read_only(Context) -> boolean() when Context :: z:context().
is_read_only(Context) ->
    z_maintenance:is_read_only(Context) orelse z_convert:to_bool(get_app_config(is_read_only))
        orelse z_convert:to_bool(m_site:get(mod_filestore, is_read_only, Context))
        orelse z_convert:to_bool(m_config:get_value(mod_filestore, is_read_only, Context)).

%% @doc Check if after upload a local file should be kept or deleted.
%% If set to "true" then the remote filestore is acting as a backup
%% of all local files.
-spec is_local_keep(z:context()) -> boolean().
is_local_keep(Context) ->
    get_boolean(is_local_keep, Context).

%% @doc Get the delay interval after which we delete files from the remote
%% filestore.
%%
%% Possible values:
%% - "false" no deletion, keep all files on the remote
%% - an integer: the number of seconds to wait before deleting the file
%% - "N days" the number of days to wait before deleting the file
%% - "N weeks" the number of weeks to wait before deleting the file
%% - "N months" the number of months to wait before deleting the file
%%
%% Defaults "0", which means immediate deletion.
-spec delete_interval(Context) -> binary() when
    Context :: z:context().
delete_interval(Context) ->
    case is_read_only(Context) of
        true -> <<"false">>;
        false -> configured_delete_interval(Context)
    end.

configured_delete_interval(Context) ->
    case z_convert:to_binary(get_value(delete_interval, Context)) of
        <<>> -> ?DEFAULT_DELETE_INTERVAL;
        Interval -> Interval
    end.


get_boolean(Key, Context) ->
    z_convert:to_bool(get_value(Key, Context)).

get_binary(Key, Context) ->
    z_convert:to_binary(get_value(Key, Context)).

get_value(Key, Context) ->
    case is_config_locked() of
        true ->
            get_app_config(Key, Context);
        false ->
            case site_value(Key, Context) of
                undefined ->
                    case lists:member(Key, legacy_keys()) andalso not legacy_fallback(Context) of
                        true -> undefined;
                        false -> get_app_config(Key, Context)
                    end;
                Config -> Config
            end
    end.

site_value(Key, Context) ->
    case m_config:get_value(mod_filestore, Key, Context) of
        % An explicitly empty region selects V2, even with a global region.
        <<>> when Key =/= s3region -> undefined;
        Value -> Value
    end.

get_app_config(s3url, Context) ->
    Url = get_app_config(s3url),
    case z_convert:to_binary(Url) of
        <<>> -> <<>>;
        UrlBin ->
            Site = z_convert:to_binary(z_context:site(Context)),
            case binary:match(UrlBin, <<"{{site}}">>) of
                nomatch ->
                    case binary:last(UrlBin) of
                        $/ -> <<UrlBin/binary, Site/binary, $/>>;
                        _ -> <<UrlBin/binary, $/, Site/binary, $/>>
                    end;
                {_, _} ->
                    binary:replace(UrlBin, <<"{{site}}">>, Site)
            end
    end;
get_app_config(Key, _Context) ->
    get_app_config(Key).

get_app_config(Key) ->
    case application:get_env(zotonic_mod_filestore, Key) of
        {ok, Value} -> Value;
        undefined -> undefined
    end.
