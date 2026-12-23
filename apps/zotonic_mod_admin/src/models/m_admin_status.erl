%% @author Maas-Maarten Zeeman <mmzeeman@xs4all.nl>
%% @copyright 2019-2026 Maas-Maarten Zeeman
%% @doc Zotonic: admin status model
%% @end

%% Copyright 2019-2026 Maas-Maarten Zeeman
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

-module(m_admin_status).
-moduledoc(#{
    zotonic_keywords => ["reference", "site_administrator", "model", "site_management", "logging_and_monitoring", "monitor"]
}).
-moduledoc("
Model for admin status endpoints, including Zotonic version and health/status overview values.

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/zotonic_version/...` | Return the running Zotonic version string for admin users (ACL-protected). |
| `get` | `/zotonic_git_version/...` | Return the running Zotonic's git version string for admin users (ACL-protected). |
| `get` | `/database_version/...` | Return the database server version string (admin ACL-gated via `m_get/3`). |
| `get` | `/otp_version/...` | Return the exact Erlang/OTP version string (admin ACL-gated via `m_get/3`). |
| `get` | `/zotonic_config_files/...` | Return Erlang init and Zotonic configuration file paths (admin only). |
| `get` | `/site_config_files/...` | Return this site’s configuration file paths in load order (admin only). |
| `get` | `/config_dir/...` | Return the active configuration directory path. |
| `get` | `/security_dir/...` | Return the configured security directory path (`z_config:get(security_dir)`). |
| `get` | `/log_dir/...` | Return the configured log directory path (`z_config:get(log_dir)`). |
| `get` | `/data_dir/...` | Return the configured data directory path (`z_config:get(data_dir)`). |
| `get` | `/cache_dir/...` | Return the configured cache directory path (`z_config:get(cache_dir)`). |
| `get` | `/work_dir/...` | Return the current working directory of the running node. |
| `get` | `/files_dir/...` | Return the site files base directory derived from `z_path:files_subdir/2`. |
| `get` | `/tcp_connection_count/...` | Return the current number of open TCP sockets (`recon:tcp/0`). |
| `get` | `/group_sockets/...` | Return open TCP sockets grouped by peer IP with counts and ports. |
| `get` | `/excess_sockets/...` | Return peer IP addresses with more than 250 open TCP sockets (admin only). |
| `get` | `/code_update/...` | Return node-wide update activity, blocked state and restart requirement (admin-only); excludes raw failure details. |
| `get` | `/listeners/...` | Return network listener bindings, status and connection counts (admin-only). Missing listeners include explicitly marked configured bindings. |
| `get` | `/memory/used/...` | Return memory usage grouped by allocator (`recon_alloc:memory(used)`). |
| `get` | `/memory/allocated/...` | Return allocated memory grouped by allocator (`recon_alloc:memory(allocated)`). |
| `get` | `/memory/unused/...` | Return unused memory grouped by allocator (`recon_alloc:memory(unused)`). |
| `get` | `/memory/usage/...` | Return allocator memory usage ratios (`recon_alloc:memory(usage)`). |
| `get` | `/disks/...` | Return disk space information for mounted disks. |
| `get` | `/disks/alert/...` | Return whether any disk usage crosses configured alert thresholds. |
| `get` | `/os_memory/...` | Return operating-system memory statistics. |
| `get` | `/os_memory/alert/...` | Return whether OS memory pressure crosses alert thresholds. |
| `get` | `/media_maintenance/...` | Return this site’s media maintenance task counts, running flags and latest stored preview check results. Requires `use mod_admin_config`; includes queued work, retries and migration cleanup. |
| `get` | `/task_queue/...` | Return pivot/task queue counters from `z_pivot_rsc:count_tasks/1`. |
| `get` | `/media_processing/...` | Return local sandbox and cached media runner availability, without credentials. |
| `get` | `/is_ssl_application_configured/...` | Return whether the `ssl` application has session settings configured. |
| `get` | `/init_arguments/...` | Return all Erlang VM init arguments (`init:get_arguments/0`). |
| `get` | `/init_arguments/config/...` | Return only `-config` init argument values. |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").
-author("Maas-Maarten Zeeman <mmzeeman@xs4all.nl>").

-behaviour(zotonic_model).

-include_lib("zotonic_core/include/zotonic_release.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").


%% interface functions
-export([
    m_get/3,

    otp_version/0,
    zotonic_version/0,
    zotonic_git_version/0,
    database_version/1,
    tcp_connection_count/0,
    group_sockets/0,
    close_sockets/2,
    disks/0,
    disks_alert/0
]).

-spec m_get( list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([ <<"zotonic_version">> | Rest ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {zotonic_version(), Rest}};
        false -> {error, eacces}
    end;
m_get([ <<"zotonic_git_version">> | Rest ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {zotonic_git_version(), Rest}};
        false -> {error, eacces}
    end;
m_get([ <<"media_maintenance">> | Rest ], _Msg, Context) ->
    case z_acl:is_allowed(use, mod_admin_config, Context) of
        true ->
            case media_maintenance(Context) of
                {ok, Status} -> {ok, {Status, Rest}};
                {error, _} = Error -> Error
            end;
        false -> {error, eacces}
    end;
m_get(Path, Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> m_get_1(Path, Msg, Context);
        false -> {error, eacces}
    end.


m_get_1([ <<"code_update">> | Rest ], _Msg, _Context) ->
    {ok, {zotonic_filehandler_update:status(), Rest}};
m_get_1([ <<"media_processing">> | Rest ], _Msg, _Context) ->
    {ok, {media_processing(), Rest}};
m_get_1([ <<"listeners">> | Rest ], _Msg, _Context) ->
    {ok, {listeners(), Rest}};
m_get_1([ <<"database_version">> | Rest ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {database_version(Context), Rest}};
        false -> {error, eacces}
    end;
m_get_1([ <<"otp_version">> | Rest ], _Msg, Context) ->
    case z_acl:is_admin(Context) of
        true -> {ok, {otp_version(), Rest}};
        false -> {error, eacces}
    end;
m_get_1([ <<"zotonic_config_files">> | Rest ], _Msg, _Context) ->
    Files = proplists:get_value(config, init:get_arguments(), [])
        ++ z_config_files:zotonic_config_files(),
    {ok, {Files, Rest}};
m_get_1([ <<"site_config_files">> | Rest ], _Msg, Context) ->
    {ok, {z_sites_config:config_files(z_context:site(Context)), Rest}};
m_get_1([ <<"config_dir">> | Rest ], _Msg, _Context) ->
    case z_config_files:config_dir() of
        {ok, Dir} ->
            {ok, {Dir, Rest}};
        {error, _} = Error ->
            Error
    end;
m_get_1([ <<"security_dir">> | Rest ], _Msg, _Context) ->
    {ok, {z_config:get(security_dir), Rest}};
m_get_1([ <<"log_dir">> | Rest ], _Msg, _Context) ->
    {ok, {z_config:get(log_dir), Rest}};
m_get_1([ <<"data_dir">> | Rest ], _Msg, _Context) ->
    {ok, {z_config:get(data_dir), Rest}};
m_get_1([ <<"cache_dir">> | Rest ], _Msg, _Context) ->
    {ok, {z_config:get(cache_dir), Rest}};
m_get_1([ <<"work_dir">> | Rest ], _Msg, _Context) ->
    case file:get_cwd() of
        {ok, Dir} ->
            {ok, {unicode:characters_to_binary(Dir), Rest}};
        {error, _} = Error ->
            Error
    end;
m_get_1([ <<"files_dir">> | Rest ], _Msg, Context) ->
    Dir = z_path:files_subdir(".", Context),
    {ok, {filename:dirname(unicode:characters_to_binary(Dir)), Rest}};
m_get_1([ <<"tcp_connection_count">> | Rest ], _Msg, _Context) ->
    {ok, {tcp_connection_count(), Rest}};

m_get_1([ <<"group_sockets">> | Rest ], _Msg, _Context) ->
    {ok, {group_sockets(), Rest}};

m_get_1([ <<"excess_sockets">> | Rest ], _Msg, _Context) ->
    Peers = [Peer || [{count, Count} | _] = Peer <- group_sockets(), Count > 250],
    {ok, {Peers, Rest}};

m_get_1([ <<"memory">>, <<"used">> | Rest ], _Msg, _Context) ->
    {ok, {recon_alloc:memory(used), Rest}};
m_get_1([ <<"memory">>, <<"allocated">> | Rest ], _Msg, _Context) ->
    {ok, {recon_alloc:memory(allocated), Rest}};
m_get_1([ <<"memory">>, <<"unused">> | Rest ], _Msg, _Context) ->
    {ok, {recon_alloc:memory(unused), Rest}};
m_get_1([ <<"memory">>, <<"usage">> | Rest ], _Msg, _Context) ->
    {ok, {recon_alloc:memory(usage), Rest}};

m_get_1([ <<"disks">>, <<"alert">> | Rest ], _Msg, _Context) ->
    {ok, {disks_alert(), Rest}};
m_get_1([ <<"disks">> | Rest ], _Msg, _Context) ->
    {ok, {disks(), Rest}};

m_get_1([ <<"os_memory">>, <<"alert">> | Rest ], _Msg, _Context) ->
    {ok, {os_memory_alert(), Rest}};
m_get_1([ <<"os_memory">> | Rest ], _Msg, _Context) ->
    {ok, {os_memory(), Rest}};

m_get_1([ <<"task_queue">> | Rest ], _Msg, Context) ->
    case z_pivot_rsc:count_tasks(Context) of
        {ok, Ts} ->
            {ok, {Ts, Rest}};
        {error, _} = Error ->
            Error
    end;

m_get_1([ <<"is_ssl_application_configured">> | Rest ], _Msg, _Context) ->
    IsConf = case application:get_env(ssl, session_lifetime) of
        undefined -> false;
        {ok, _} -> true
    end,
    {ok, {IsConf, Rest}};

m_get_1([ <<"init_arguments">>, <<"config">> | Rest ], _Msg, _Context) ->
    {ok, {proplists:get_all_values(config, init:get_arguments()), Rest}};

m_get_1([ <<"init_arguments">> | Rest ], _Msg, _Context) ->
    {ok, {init:get_arguments(), Rest}};

m_get_1(_Path, _Msg, _Context) ->
    {error, unknown_path}.


%%
%% Helpers
%%

%% @doc Include absent listeners so disabled or missing IPv6 sockets remain visible.
%% The definitions mirror the HTTP, MQTT and SMTP listener startup configuration.
-spec listeners() -> [map()].
listeners() ->
    Definitions = [
        {zotonic_http_listener_ipv4, <<"HTTP">>, inet, listen_ip, listen_port},
        {zotonic_http_listener_ipv6, <<"HTTP">>, inet6, listen_ip6, listen_port},
        {zotonic_https_listener_ipv4, <<"HTTPS">>, inet, listen_ip, ssl_listen_port},
        {zotonic_https_listener_ipv6, <<"HTTPS">>, inet6, listen_ip6, ssl_listen_port},
        {zotonic_mqtt_listener_ipv4, <<"MQTT">>, inet, mqtt_listen_ip, mqtt_listen_port},
        {zotonic_mqtt_listener_ipv6, <<"MQTT">>, inet6, mqtt_listen_ip6, mqtt_listen_port},
        {zotonic_mqtts_listener_ipv4, <<"MQTT TLS">>, inet, mqtt_listen_ip, mqtt_listen_ssl_port},
        {zotonic_mqtts_listener_ipv6, <<"MQTT TLS">>, inet6, mqtt_listen_ip6, mqtt_listen_ssl_port},
        {zotonic_listen_smtp, <<"SMTP">>, inet, smtp_listen_ip, smtp_listen_port}
    ],
    [listener_status(Definition) || Definition <- Definitions].

listener_status({Ref, Service, Family, IpKey, PortKey}) ->
    IP = z_config:get(IpKey),
    Port = z_config:get(PortKey),
    Base = #{service => Service, family => Family},
    try ranch:info(Ref) of
        Info ->
            %% Only expose the summary, never raw transport/protocol options.
            Summary = maps:with(
                [status, port, active_connections, all_connections, max_connections],
                maps:from_list(Info)),
            maps:merge(Base, Summary#{
                ip => listener_address(proplists:get_value(ip, Info), Family),
                configured => false
            })
    catch
        error:badarg ->
            %% Ranch raises badarg when the listener is not registered.
            Status = case IP =:= none orelse Port =:= none of
                true -> disabled;
                false -> not_running
            end,
            Base#{
                status => Status,
                ip => listener_address(IP, Family),
                port => listener_port(Port),
                configured => true
            };
        _:_ ->
            %% A listener can restart while its counters are being collected.
            Base#{status => unavailable}
    end.

listener_address(any, inet) -> <<"0.0.0.0">>;
listener_address(any, inet6) -> <<"::">>;
listener_address(none, _Family) -> undefined;
listener_address(undefined, _Family) -> undefined;
listener_address(IP, _Family) when is_tuple(IP) ->
    z_convert:to_binary(inet:ntoa(IP));
listener_address(IP, _Family) ->
    z_convert:to_binary(IP).

listener_port(none) -> undefined;
listener_port(Port) -> Port.

%% @doc Include all durable phases, including delayed retries and legacy cleanup.
%% Task execution stays in the pivot sidejob; this only reads its status and queue.
-spec media_maintenance(Context) -> {ok, map()} | {error, term()} when Context :: z:context().
media_maintenance(Context) ->
    Empty = #{pending => 0, running => false},
    Initial = #{migration => Empty, previews => Empty, preview_check => Empty,
        preview_report => z_media_preview_check:status(Context)},
    case m_cafs:is_enabled(Context) of
        false -> {ok, Initial};
        true ->
            {ok, Pivot} = z_pivot_rsc:status(Context),
            TaskId = maps:get(task_id, Pivot, undefined),
            case z_db:qmap("select module, count(*) as pending,
                    coalesce(bool_or(id=$1), false) as running
                from pivot_task_queue
                where module in ('z_media_cafs_migrate', 'z_media_preview_purge', 'z_media_preview_check')
                group by module", [TaskId], [{keys, atom}], Context) of
                {ok, Rows} ->
                    {ok, lists:foldl(fun(#{module := Module} = Row, Acc) ->
                        Key = case Module of
                            <<"z_media_cafs_migrate">> -> migration;
                            <<"z_media_preview_purge">> -> previews;
                            <<"z_media_preview_check">> -> preview_check
                        end,
                        Acc#{Key => maps:remove(module, Row)}
                    end, Initial, Rows)};
                {error, _} = Error -> Error
            end
    end.

%% @doc Summarize media execution without exposing runner credentials or raw errors.
%% Remote probes share the bounded, configuration-aware ImageMagick cache.
-spec media_processing() -> map().
media_processing() ->
    SandboxMode = z_exec:sandbox_mode(),
    Sandbox = case z_exec:sandbox_status() of
        {ok, _} -> available;
        {error, {sandbox_unsupported, _}} -> unsupported;
        {error, _} -> unavailable
    end,
    Base = #{
        remote => z_media_runner_pool:configured(),
        local_fallback => z_config:get(media_runner_local_fallback, false) =:= true,
        sandbox => Sandbox,
        sandbox_mode => SandboxMode,
        local_exiftool => z_media_exiftool:local(),
        local_xberg => z_media_xberg:local(),
        local_ffmpeg => z_media_ffmpeg:local(),
        local_imagemagick => maps:with([available, version], z_media_imagemagick:local())
    },
    case z_media_imagemagick:installations() of
        {ok, Installed} ->
            Base#{runners => [media_runner_status(Runner, Reply) || {Runner, Reply} <- Installed]};
        {error, _} ->
            Base#{configuration_error => true, runners => []}
    end.

media_runner_status(#{url := Url}, {ok, Info}) ->
    #{url => Url, reachable => true,
        exiftool => maps:get(exiftool, Info, #{}),
        xberg => maps:get(xberg, Info, #{}),
        ffmpeg => maps:get(ffmpeg, Info, #{reported => false}),
        imagemagick => maps:with([available, version, major], Info)};
media_runner_status(#{url := Url}, {error, _}) ->
    #{url => Url, reachable => false}.

% Return the total number of open tcp connections in the system.
% This includes local sockets.
tcp_connection_count() ->
    length(recon:tcp()).

%% @doc Return the exact OTP version.
-spec otp_version() -> binary().
otp_version() ->
    OtpVersionFile = filename:join([
        code:root_dir(),
        "releases",
        erlang:system_info(otp_release),
        "OTP_VERSION"
    ]),
    {ok, Version} = file:read_file(OtpVersionFile),
    z_string:trim(Version).


%% @doc Return the zotonic version.
-spec zotonic_version() -> binary().
zotonic_version() ->
    z_convert:to_binary(?ZOTONIC_VERSION).

%% @doc Return the zotonic's git version.
-spec zotonic_git_version() -> binary() | undefined.
zotonic_git_version() ->
    case z_memo:get(zotonic_git_version) of
        {cached, Version} ->
            Version;
        _ ->
            % NOTE: this cached value is flushed by 'mod_admin:observe_filewatcher/2'
            GitVersion = z_utils:git_version(z_path:get_path()),
            z_memo:set(zotonic_git_version, {cached, GitVersion}),
            GitVersion
    end.

%% @doc Return the version string of the used database.
-spec database_version( z:context() ) -> binary().
database_version(Context) ->
    z_db:database_version_string(Context).

% Group open sockets per ip-address, returns a list of proplists.
group_sockets() ->
    Dict = group_sockets(recon:tcp(), dict:new()),
    [[{count, length(Ports)}, {ip, inet:ntoa(IP)}, {ports, Ports}] || {IP, Ports} <- dict:to_list(Dict)].

% Return a dict with as key the ip-address.
group_sockets([], Dict) ->
    Dict;
group_sockets([Port|Rest], Dict) ->
    case inet:peername(Port) of
        {ok, {Addr, _}} ->
            group_sockets(Rest, dict:append_list(Addr, [Port], Dict));
        _ ->
            group_sockets(Rest, Dict)
    end.

% Close sockets
close_sockets(Max, _Context) ->
    socket_reaper(Max).

% Close sockets of ip-addresses which have
socket_reaper(Max) ->
    Dict = group_sockets(recon:tcp(), dict:new()),
    socket_reaper(dict:to_list(Dict), Max, 0).

socket_reaper([], _Max, Acc) ->
    Acc;
socket_reaper([{_Ip, Ports}|Rest], Max, Acc) when length(Ports) >= Max ->
    [inet:close(Port) || Port <- Ports],
    socket_reaper(Rest, Max, length(Ports) + Acc);
socket_reaper([_|Rest], Max, Acc) ->
    socket_reaper(Rest, Max, Acc).


%% @doc Return disk space information
-spec disks() -> list( map() ).
disks() ->
    DiskData = disksup:get_disk_data(),
    Threshold = disks_threshold(),
    lists:filtermap(
        fun({Disk, Size, Capacity}) ->
            DiskBin = unicode:characters_to_binary(Disk),
            case is_hidden_disk(DiskBin) of
                true ->
                    false;
                false ->
                    {true, #{
                        disk => DiskBin,
                        size => Size,
                        percent_used => Capacity,
                        alert => Capacity > Threshold
                    }}
            end
        end,
        DiskData).

%% @doc Hide macOS system disks from the overview and disk space checks.
is_hidden_disk(<<"/Library/Developer/CoreSimulator/", _/binary>>) -> true;
is_hidden_disk(<<"/System/Volumes/xarts">>) -> true;
is_hidden_disk(<<"/System/Volumes/iSCPreboot">>) -> true;
is_hidden_disk(<<"/System/Volumes/Hardware">>) -> true;
is_hidden_disk(<<"/System/Volumes/Preboot">>) -> true;
is_hidden_disk(<<"/System/Volumes/VM">>) -> true;
is_hidden_disk(_) -> false.

%% @doc Return disk space information
-spec disks_alert() -> boolean().
disks_alert() ->
    DiskData = disksup:get_disk_data(),
    Threshold = disks_threshold(),
    lists:any(
        fun({Disk, _Size, Capacity}) ->
            DiskBin = unicode:characters_to_binary(Disk),
            not is_hidden_disk(DiskBin) andalso (Capacity > Threshold)
        end,
        DiskData).

%% @doc Return the percentage to be used as threshold.
disks_threshold() ->
    disksup:get_almost_full_threshold().


%% @doc Return true iff the system_memory alert is set.
-spec os_memory_alert() -> boolean().
os_memory_alert() ->
    false.
    % FIXME
    % This can be enabled again after the following fix has been merged to OTP:
    % https://github.com/erlang/otp/pull/8776
    %
    % Alarms = alarm_handler:get_alarms(),
    % lists:any(
    %   fun
    %       ({system_memory_high_watermark, _}) -> true;
    %       (_) -> false
    %   end,
    %   Alarms).

%% @doc Return a list with os memory statistics.
os_memory() ->
    memsup:get_system_memory_data().
