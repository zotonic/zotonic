%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Named roots for the site. Existing registry rows identify their
%% location by service and absolute URL, independent of today's defaults.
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

-module(filestore_locations).

-export([settings/1, overview/1, manifest/1, protect/2, convert_legacy/2, test_credentials/2,
         insert/3, update/3, remove/2, defaults/3,
         by_name/2, for_path/2, for_url/3, media_upload/1, matches/2, disjoint/2, valid_legacy_root/2]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

-define(LEGACY, <<"legacy">>).
-define(LOCAL, <<"local">>).
-define(EMPTY, #{<<"media">> => ?LEGACY, <<"backup">> => ?LEGACY, <<"locations">> => #{}}).

%% Store the defaults and definitions together, using a secret configuration
%% key so logging masks the value and transfer links retain destination settings.
-spec settings(Context) -> map() when Context :: z:context().
settings(Context) ->
    case filestore_config:is_config_locked() of
        true -> ?EMPTY;
        false ->
            Settings = case m_config:get_value(mod_filestore, locations_secret, Context) of
                undefined -> ?EMPTY;
                <<>> -> ?EMPTY;
                Json -> z_json:decode(Json)
            end,
            media_default(Settings, Context)
    end.

%% Older sites could select remote storage and independently turn off uploads.
%% Only an explicit save of the defaults supersedes that site-level preference.
media_default(#{<<"version">> := 2} = Settings, _Context) ->
    Settings;
media_default(Settings, Context) ->
    case m_config:get_value(mod_filestore, is_upload_enabled, Context) of
        undefined -> Settings;
        <<>> -> Settings;
        Value ->
            case z_convert:to_bool(Value) of
                true -> Settings;
                false -> Settings#{<<"media">> := ?LOCAL}
            end
    end.

%% Only expose fields needed by the settings form.
-spec overview(Context) -> map() when Context :: z:context().
overview(Context) ->
    #{ <<"locations">> := Locations } = Settings = settings(Context),
    LocationsList = [
        (maps:without([<<"key">>, <<"secret">>], L))#{ <<"name">> => Name }
        || {Name, L} <- lists:sort(maps:to_list(Locations))
    ],
    Settings1 = maps:with([<<"media">>, <<"backup">>], Settings),
    Settings1#{
        <<"locations">> => LocationsList,
        <<"legacy_external">> => filestore_config:is_legacy_external(Context),
        <<"upload_enabled">> => filestore_config:is_upload_enabled(Context),
        <<"upload_disabled_globally">> => filestore_config:is_upload_disabled_globally(),
        <<"delete_interval">> => filestore_config:configured_delete_interval(Context)
    }.

%% @doc Add a location under an unused name.
-spec insert(binary(), map(), z:context()) -> ok | {error, atom()}.
insert(Name, Input, Context) ->
    change(fun(#{<<"locations">> := Locations} = S, C) ->
        case valid_name(Name) andalso not maps:is_key(Name, Locations) of
            true -> put_location(Name, Input, S, C);
            false -> {error, invalid_location}
        end
    end, Context).

%% @doc Update credentials and permissions without changing the registered root.
-spec update(binary(), map(), z:context()) -> ok | {error, atom()}.
update(Name, Input, Context) ->
    change(fun(#{<<"locations">> := Locations} = S, C) ->
        Url = trim_url(maps:get(<<"url">>, Input, <<>>)),
        case Locations of
            #{Name := #{<<"url">> := Url}} -> put_location(Name, Input, S, C);
            _ -> {error, invalid_location}
        end
    end, Context).

put_location(Name, Input, #{<<"locations">> := Locations} = S, Context) ->
    case location(Input, maps:remove(Name, Locations), Context) of
        {ok, Loc} -> S#{<<"locations">> := Locations#{Name => Loc}};
        {error, _} = Error -> Error
    end.

%% Validate the unsaved connection against every configured root. The test
%% has its own explicit consent and never persists these permissions.
-spec test_credentials(map(), z:context()) -> {ok, #filestore_credentials{}} | {error, atom()}.
test_credentials(Input, Context) ->
    case z_acl:is_admin(Context) andalso not filestore_config:is_config_locked()
            andalso not filestore_config:is_read_only(Context) of
        true ->
            Test = Input#{<<"read">> => true, <<"upload">> => true, <<"delete">> => true},
            case location(Test, maps:get(<<"locations">>, settings(Context)), Context) of
                {ok, Loc} -> {ok, credentials(Loc, Context)};
                {error, _} = Error -> Error
            end;
        false ->
            {error, eacces}
    end.

location(Input, Others, Context) ->
    Url = trim_url(maps:get(<<"url">>, Input, <<>>)),
    Key = z_string:trim(maps:get(<<"key">>, Input, <<>>)),
    Secret = z_string:trim(maps:get(<<"secret">>, Input, <<>>)),
    Service = service(Url),
    Roots = [filestore_config:s3url(Context) | roots(Others)],
    case Service =/= undefined andalso Key =/= <<>> andalso Secret =/= <<>>
            andalso disjoint(Url, Roots) of
        true ->
            {ok, #{
                <<"service">> => Service,
                <<"url">> => Url,
                <<"region">> => maps:get(<<"region">>, Input, <<>>),
                <<"key">> => Key,
                <<"secret">> => Secret,
                <<"read">> => z_convert:to_bool(maps:get(<<"read">>, Input, false)),
                <<"upload">> => z_convert:to_bool(maps:get(<<"upload">>, Input, false)),
                <<"delete">> => z_convert:to_bool(maps:get(<<"delete">>, Input, false))
            }};
        false ->
            {error, invalid_location}
    end.

trim_url(Url) ->
    Url1 = z_string:trim(Url),
    z_string:trim_right(Url1, $/).

valid_name(Name) ->
    Name =/= ?LEGACY andalso Name =/= ?LOCAL andalso
        re:run(Name, <<"^[a-z][a-z0-9_-]{0,47}\\z">>, [{capture, none}]) =:= match.

service(Url) ->
    case uri_string:parse(Url) of
        #{scheme := Scheme, host := Host} = Parsed when Host =/= <<>>,
                not is_map_key(userinfo, Parsed), not is_map_key(query, Parsed),
                not is_map_key(fragment, Parsed) ->
            case safe_path(maps:get(path, Parsed, <<>>)) of
                false -> undefined;
                true -> maps:get(Scheme, #{
                    <<"http">> => <<"s3">>, <<"https">> => <<"s3">>,
                    <<"ftp">> => <<"ftp">>, <<"ftps">> => <<"ftp">>,
                    <<"dav">> => <<"webdav">>, <<"davs">> => <<"webdav">>,
                    <<"webdav">> => <<"webdav">>, <<"webdavs">> => <<"webdav">>
                }, undefined)
            end;
        _ -> undefined
    end.

safe_path(Path) ->
    case uri_string:percent_decode(Path) of
        Decoded when is_binary(Decoded) ->
            binary:match(Decoded, <<"\\">>) =:= nomatch andalso
                not lists:any(fun(P) -> P =:= <<".">> orelse P =:= <<"..">> end,
                              binary:split(Decoded, <<"/">>, [global]));
        _ -> false
    end.

roots(Locations) ->
    [Url || #{<<"url">> := Url} <- maps:values(Locations)].

-spec valid_legacy_root(Url, Context) -> boolean()
    when
        Url :: binary(),
        Context :: z:context().
valid_legacy_root(<<>>, _) -> true;
valid_legacy_root(Url, Context) ->
    disjoint(Url, roots(maps:get(<<"locations">>, settings(Context)))).

%% Apply the same root comparison when saving locations and when
%% protecting production data. Raw URLs can differ only by a default port,
%% host case, percent encoding or a WebDAV scheme alias.
-spec disjoint(binary(), [binary() | undefined]) -> boolean().
disjoint(Url, Roots) ->
    try
        Others = [identity(root(R)) || R <- Roots, R =/= <<>>, R =/= undefined],
        not shared(root(Url), Others)
    catch
        error:_ -> false
    end.

root(Url) ->
    #{
        <<"service">> => service(Url),
        <<"url">> => Url
    }.

%% A sibling such as /media-old must never receive credentials for /media.
-spec matches(Base, Url) -> boolean()
    when
        Base :: binary(),
        Url :: binary().
matches(<<>>, _) ->
    false;
matches(Base, Url) ->
    Root = trim_url(Base),
    Size = byte_size(Root),
    case Url of
        Root -> true;
        <<Root:Size/binary, $/, Path/binary>> -> safe_path(Path);
        _ -> false
    end.

-spec remove(Name, Context) -> ok | {error, atom()} when Name :: binary(), Context :: z:context().
remove(Name, Context) ->
    change(fun(#{<<"locations">> := Locations, <<"media">> := Media, <<"backup">> := Backup} = S, C) ->
        case maps:find(Name, Locations) of
            {ok, #{<<"url">> := Root}} when Name =/= Media, Name =/= Backup ->
                case m_filestore:has_location(Root, C) of
                    true -> {error, in_use};
                    false -> S#{<<"locations">> := maps:remove(Name, Locations)}
                end;
            _ -> {error, in_use}
        end
    end, Context).

-spec defaults(Media, Backup, Context) -> ok | {error, atom()} when
    Media :: binary(), Backup :: binary(), Context :: z:context().
defaults(Media, Backup, Context) ->
    change(fun(#{<<"locations">> := Locations} = S, _C) ->
        case lists:all(fun(N) -> N =:= ?LOCAL orelse N =:= ?LEGACY orelse maps:is_key(N, Locations) end,
                       [Media, Backup]) of
            true -> S#{<<"version">> => 2, <<"media">> := Media, <<"backup">> := Backup};
            false -> {error, invalid_location}
        end
    end, Context).

change(F, Context) ->
    case z_acl:is_admin(Context) andalso not filestore_config:is_config_locked() of
        false ->
            {error, eacces};
        true ->
            m_filestore:config_transaction(
                fun(C) ->
                    case F(settings(C), C) of
                        {error, _} = Error -> Error;
                        Settings -> ok = m_config:set_value(mod_filestore, locations_secret, z_json:encode(Settings), C)
                    end
                end,
                Context)
    end.

%% Only the configuration changes. Registry rows already use absolute URLs.
-spec convert_legacy(Name :: binary(), z:context()) -> ok | {error, atom()}.
convert_legacy(Name, Context) ->
    change(fun(S, C) ->
        case {z_maintenance:is_read_only(C), filestore_config:is_legacy_external(C)} of
            {true, _} -> {error, eacces};
            {_, true} -> {error, external_config};
            {false, false} -> convert(Name, legacy(C), S, C)
        end
    end, Context).

convert(_, undefined, _, _) ->
    {error, incomplete_legacy};
convert(Name,
        #filestore_credentials{
            service = Service,
            service_url = Url,
            credentials = #{username := Key, password := Secret}
        },
        #{<<"locations">> := Locations} = S,
        Context) ->
    case is_binary(Name) andalso valid_name(Name) andalso not maps:is_key(Name, Locations)
            andalso Service =:= service(Url) andalso disjoint(Url, roots(Locations)) of
        false -> {error, invalid_location};
        true ->
            Writable = not filestore_config:is_read_only(Context),
            L = #{
                <<"service">> => Service,
                <<"url">> => Url,
                <<"key">> => Key,
                <<"secret">> => Secret,
                <<"region">> => filestore_config:s3region(Context),
                <<"read">> => true,
                <<"upload">> => Writable,
                <<"delete">> => Writable andalso filestore_config:delete_interval(Context) =/= <<"false">>
            },
            Replace = fun(?LEGACY) -> Name; (Other) -> Other end,
            Updated = S#{
                <<"locations">> := Locations#{
                    Name => L
                },
                <<"media">> := Replace(maps:get(<<"media">>, S)),
                <<"backup">> := Replace(maps:get(<<"backup">>, S)),
                % Removing the overrides must not expose the server's legacy connection.
                <<"legacy_fallback">> => false,
                <<"legacy_backup_id">> => maps:get(<<"legacy_backup_id">>, S, backup_id(Url))
            },
            lists:foreach(
                fun(K) ->
                    ok = m_config:delete(mod_filestore, K, Context)
                end,
                filestore_config:legacy_keys()),
            Updated
    end.

%% Resolve a configured root without consulting either upload default.
-spec by_name(Name, Context) -> undefined | #filestore_credentials{} when
    Name :: binary(), Context :: z:context().
by_name(?LEGACY, Context) -> legacy(Context);
by_name(Name, Context) ->
    case maps:find(Name, maps:get(<<"locations">>, settings(Context))) of
        {ok, Location} -> credentials(Location, Context);
        error -> undefined
    end.

-spec for_path(Path, Context) -> undefined | #filestore_credentials{} when
    Path :: binary(), Context :: z:context().
for_path(Path, Context) ->
    case Path of
        <<"backup/", _/binary>> ->
            backup_destination(z_context:get(backup_filestore_root, Context), Context);
        _ ->
            S = settings(Context),
            media_credentials(resolve(maps:get(<<"media">>, S), S, Context))
    end.

%% Resolve permissions and credentials anew for each part, but never redirect
%% a running publication to a new default or to a parent of a removed root.
backup_destination({Service, Root}, Context) ->
    case for_url(Service, Root, Context) of
        #filestore_credentials{service_url = Root} = Cred -> Cred;
        _ -> undefined
    end;
backup_destination(undefined, Context) ->
    S = settings(Context),
    case maps:get(<<"backup">>, S) of
        ?LOCAL -> undefined;
        ?LEGACY when not is_map_key(<<"legacy_backup_id">>, S) -> legacy(Context);
        Name -> backup_credentials(resolve(Name, S, Context), S)
    end.

resolve(?LOCAL, _, _) -> undefined;
resolve(?LEGACY, _, Context) -> legacy(Context);
resolve(Name, #{<<"locations">> := Locations}, Context) ->
    credentials(maps:get(Name, Locations), Context).

%% Forward lookups also serve direct uploads and backup mode detection.
%% Reverse lookups for existing objects retain their original permissions.
media_credentials(undefined) -> undefined;
media_credentials(#filestore_credentials{credentials = C} = Cred) ->
    case filestore_config:is_upload_disabled_globally() orelse not maps:get(allow_read, C, true) of
        true -> Cred#filestore_credentials{credentials = C#{allow_upload => false, media_upload => false}};
        false -> Cred
    end.

%% The original root owns untagged backups, even if a different legacy
%% connection is configured later. All other roots use their URL hash.
backup_credentials(undefined, _) -> undefined;
backup_credentials(#filestore_credentials{service_url = Url, credentials = C} = Cred, Settings) ->
    Id = backup_id(Url),
    case maps:get(<<"legacy_backup_id">>, Settings, undefined) of
        Id -> Cred;
        _ -> Cred#filestore_credentials{credentials = C#{backup_location => Id}}
    end.

backup_id(Url) ->
    binary:encode_hex(crypto:hash(sha256, Url)).

-spec media_upload(Context) -> boolean() when Context :: z:context().
media_upload(Context) ->
    case settings(Context) of
        #{<<"media">> := ?LEGACY} -> true;
        #{<<"media">> := ?LOCAL} -> false;
        #{<<"media">> := Name, <<"locations">> := Locations} ->
            #{<<"read">> := Read, <<"upload">> := Upload} = maps:get(Name, Locations),
            Read andalso Upload
    end.

-spec for_url(Service, Url, Context) -> undefined | #filestore_credentials{} when
    Service :: binary(), Url :: binary(), Context :: z:context().
for_url(Service, Url, Context) ->
    #{<<"locations">> := Locations} = settings(Context),
    case [L || #{<<"service">> := S, <<"url">> := Root} = L <- maps:values(Locations),
               S =:= Service, matches(Root, Url)] of
        [L] -> credentials(L, Context);
        [] ->
            case legacy(Context) of
                #filestore_credentials{service = Service, service_url = Base} = Cred ->
                    case matches(Base, Url) of
                        true -> Cred;
                        false -> undefined
                    end;
                _ -> undefined
            end;
        _ -> undefined
    end.

legacy(Context) ->
    case filestore_config:s3url(Context) of
        <<>> -> undefined;
        Url -> legacy(Url, Context)
    end.

legacy(Url, Context) ->
    case filestore_config:credentials(Context) of
        #{username := K, password := P} = Cred when K =/= <<>>, P =/= <<>> ->
            #filestore_credentials{service = filestore_config:service(Context),
                                   service_url = Url, location = Url, credentials = Cred};
        _ -> undefined
    end.

credentials(#{<<"service">> := Service, <<"url">> := Url,
              <<"key">> := Key, <<"secret">> := Secret, <<"region">> := Region,
              <<"read">> := Read, <<"upload">> := Upload, <<"delete">> := Delete}, Context) ->
    C = filestore_config:credentials(Service, Key, Secret, Region, filestore_config:tls_options(Context)),
    Locked = filestore_config:is_read_only(Context),
    #filestore_credentials{service = Service, service_url = Url, location = Url,
        credentials = C#{allow_read => Read, allow_upload => Upload, allow_delete => Delete,
                         is_read_only => Locked orelse not (Upload orelse Delete)}}.

%% Only a complete inventory can authorize selective protection. Include
%% inactive locations too: they can still hold registered media and backups.
-spec manifest(Context) -> [map()] | undefined when Context :: z:context().
manifest(Context) ->
    try
        #{<<"locations">> := Locations} = Settings = settings(Context),
        true = named_defaults(Settings, Context),
        Named = maps:values(Locations),
        All = case legacy(Context) of
            undefined -> Named;
            #filestore_credentials{service = S, service_url = U} ->
                [#{<<"service">> => S, <<"url">> => U} | Named]
        end,
        [public_root(L) || L <- All]
    catch
        error:_ -> undefined
    end.

named_defaults(#{<<"locations">> := Locations, <<"media">> := Media, <<"backup">> := Backup}, C) ->
    map_size(Locations) > 0 andalso not filestore_config:is_config_locked() andalso
        lists:all(fun
            (?LOCAL) -> true;
            (?LEGACY) -> legacy(C) =:= undefined;
            (Name) -> maps:is_key(Name, Locations)
        end, [Media, Backup]).

public_root(#{<<"service">> := S, <<"url">> := Url}) when is_binary(Url), is_binary(S) ->
    %% Reject userinfo, query strings, fragments and service mismatches.
    S = service(Url),
    #{<<"service">> => S, <<"url">> => Url}.

%% Called inside the restore transaction. Never loosen a previous restriction,
%% including site-wide read-only mode. Storage errors must abort the restore.
-spec protect(Source, Context) -> ok | {error, term()} when
    Source :: [map()] | undefined, Context :: z:context().
protect(Source, C) ->
    case protection(Source, C) of
        fallback ->
            ok = m_config:set_value(mod_filestore, is_read_only, true, C),
            m_config:set_value(mod_filestore, read_only_after_restore, true, C);
        {ok, Settings} ->
            ok = m_config:set_value(mod_filestore, locations_secret, z_json:encode(Settings), C),
            case m_config:get_value(mod_filestore, read_only_after_restore, C) of
                undefined -> ok;
                _ -> m_config:delete(mod_filestore, read_only_after_restore, C)
            end
    end.

protection([_ | _] = Source, C) ->
    %% Read the destination configuration just restored into the new schema.
    Json = m_filestore:restore_locations(C),
    try
        #{<<"locations">> := Locations} = Settings = z_json:decode(Json),
        true = named_defaults(Settings, C),
        Roots = [identity(L) || L <- Source],
        case legacy(C) of
            undefined -> ok;
            #filestore_credentials{service = S, service_url = U} ->
                false = shared(#{<<"service">> => S, <<"url">> => U}, Roots)
        end,
        Protected = maps:map(fun(_, L) ->
            case shared(L, Roots) of
                true -> L#{<<"upload">> := false, <<"delete">> := false, <<"protected">> => true};
                false -> L
            end
        end, Locations),
        {ok, Settings#{<<"locations">> := Protected}}
    catch
        error:_ -> fallback
    end;
protection(_, _) -> fallback.

identity(L) ->
    #{<<"service">> := S, <<"url">> := Url} = public_root(L),
    #{scheme := Scheme, host := Host, path := Path} = Parsed = uri_string:normalize(Url, [return_map]),
    %% WebDAV accepts both dav(s) and webdav(s). Normalize the transport
    %% before comparing default ports. Object paths remain case-sensitive.
    Protocol = case Scheme of
        <<"webdav">> -> <<"dav">>;
        <<"webdavs">> -> <<"davs">>;
        _ -> Scheme
    end,
    Defaults = #{<<"dav">> => 80, <<"davs">> => 443, <<"http">> => 80,
                 <<"https">> => 443, <<"ftp">> => 21, <<"ftps">> => 990},
    Port = maps:get(port, Parsed, maps:get(Protocol, Defaults)),
    true = is_integer(Port) andalso Port > 0 andalso Port =< 65535,
    Decoded = uri_string:percent_decode(Path),
    true = is_binary(Decoded),
    {{S, Protocol, Host, Port}, string:trim(Decoded, trailing, "/")}.

shared(L, Roots) ->
    {Endpoint, Path} = identity(L),
    lists:any(fun
        ({E, Other}) when E =:= Endpoint, Other =:= Path -> true;
        ({E, Other}) when E =:= Endpoint ->
            %% Neither root may be an ancestor of the other.
            case starts_with_dir(Path, Other) orelse starts_with_dir(Other, Path) of
                true -> error(ambiguous_root);
                false -> false
            end;
        (_) -> false
    end, Roots).

starts_with_dir(Path, Parent) ->
    binary:match(Path, <<Parent/binary, "/">>) =:= {0, byte_size(Parent) + 1}.
