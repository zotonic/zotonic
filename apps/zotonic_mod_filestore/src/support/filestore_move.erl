%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Relocate registered remote media without changing paths or upload defaults.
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

-module(filestore_move).

-export([start/4, status/1, run/2, cli/2]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

-spec cli(Site, Request) -> term() when Site :: atom(), Request :: term().
cli(Site, Request) ->
    case z:is_module_enabled(mod_filestore, Site) of
        true ->
            C = z_acl:sudo(z_context:new(Site)),
            case Request of
                status -> status(C);
                {convert_legacy, Name} -> filestore_locations:convert_legacy(Name, C);
                {move, From, To, Delete} -> start(From, To, Delete, C)
            end;
        false -> {error, module_disabled}
    end.

-spec start(From, To, Delete, Context) -> {ok, integer()} | {error, atom()} when
    From :: binary(), To :: binary(), Delete :: boolean(), Context :: z:context().
start(From, To, Delete, C) when is_binary(From), is_binary(To), is_boolean(Delete) ->
    case z_acl:is_admin_editable(C) andalso z_acl:is_allowed(use, mod_admin_config, C) of
        false -> {error, eacces};
        true ->
            case resolve(From, To, Delete, C) of
                {ok, #filestore_credentials{service = Service, service_url = Root},
                     #filestore_credentials{service_url = Target}} ->
                    {Total, Last} = m_filestore:move_range(Service, Root, C),
                    Job = #{from => From, to => To, delete => Delete, service => Service,
                            root => Root, target => Target, last => Last, total => Total,
                            moved => 0, failed => 0, phase => running},
                    case z_sidejob:start_site_unique(?MODULE, ?MODULE, run, [Job], C) of
                        {ok, _} -> {ok, Total};
                        Error -> Error
                    end;
                Error -> Error
            end
    end.

resolve(From, To, Delete, C) ->
    Source = filestore_locations:by_name(From, C),
    Dest = filestore_locations:by_name(To, C),
    case {Source, Dest} of
        {undefined, _} -> {error, unknown_source};
        {_, undefined} -> {error, unknown_destination};
        {#filestore_credentials{service_url = A, credentials = S},
         #filestore_credentials{service_url = B, credentials = D}} ->
            Overlap = not filestore_locations:disjoint(A, [B]),
            Read = maps:get(allow_read, S, true) andalso maps:get(allow_read, D, true),
            Write = maps:get(allow_upload, D, true) andalso not filestore_config:is_read_only(C),
            Cleanup = not Delete orelse (maps:get(allow_delete, S, true)
                        andalso filestore_config:delete_interval(C) =/= <<"false">>),
            if
                Overlap -> {error, overlapping_locations};
                not Read -> {error, read_denied};
                not Write -> {error, read_only};
                not Cleanup -> {error, delete_denied};
                true -> {ok, normalize(Source), normalize(Dest)}
            end
    end.

normalize(#filestore_credentials{service_url = Url} = Cred) ->
    Cred#filestore_credentials{service_url = string:trim(Url, trailing, "/")}.

-spec status(Context) -> map() when Context :: z:context().
status(C) ->
    case z_depcache:get(?MODULE, C) of
        {ok, Status} -> Status;
        undefined -> #{phase => idle}
    end.

report(Job, C) ->
    z_depcache:set(?MODULE, maps:with([from, to, phase, total, moved, failed, reason, delete], Job),
                   86400, C).

%% Site-unique worker. Progress is advisory. Rerunning after interruption
%% automatically excludes objects already switched to the destination.
-spec run(Job, Context) -> ok when Job :: map(), Context :: z:context().
run(Job, C) ->
    z_maintenance:run(filestore_move, fun() ->
        report(Job, C),
        batch(0, Job, C)
    end, C).

batch(After, #{service := Service, root := Root, last := Last} = Job, C) ->
    case m_filestore:move_batch(Service, Root, After, Last, C) of
        {ok, []} -> report(Job#{phase := finished}, C);
        {ok, Rows} -> move_rows(Rows, Job, C);
        {error, _} -> report(Job#{phase := stopped, reason => database}, C)
    end.

move_rows([#{id := Id} = Row | Rest], Job, C) ->
    Result = try move_one(Row, Job, C)
             catch _:_ -> {error, transfer_failed}
             end,
    Next = case Result of
        ok -> Job#{moved := maps:get(moved, Job) + 1};
        {error, Reason} ->
            ?LOG_WARNING(#{text => <<"Could not move registered file">>, in => zotonic_mod_filestore,
                           id => Id, result => error, reason => Reason}),
            Job#{failed := maps:get(failed, Job) + 1, reason => Reason}
    end,
    report(Next, C),
    case Rest of
        [] -> batch(Id, Next, C);
        _ -> move_rows(Rest, Next, C)
    end.

%% Recheck both permissions and root identity before each operation. Never
%% persist credentials in job state or accept arbitrary URLs from the form.
roots(#{from := From, to := To, delete := Delete, root := A, target := B}, C) ->
    case resolve(From, To, Delete, C) of
        {ok, #filestore_credentials{service_url = A}, #filestore_credentials{service_url = B}} = Ok -> Ok;
        {ok, _, _} -> {error, changed};
        Error -> Error
    end.

move_one(#{is_move_to_local := Local, delete_started := Started, download_token := Token}, _, _)
        when Local; Started; Token =/= undefined ->
    {error, busy};
move_one(#{location := Old, size := Size, path := Path} = Row, Job, C) ->
    %% A fresh key avoids overwriting an unrelated file at the same relative
    %% path, including an original retained by an earlier move.
    Target = maps:get(target, Job),
    Url = <<Target/binary, "/moved/", (z_ids:id(32))/binary>>,
    Temp = z_tempfile:new(),
    try
        maybe
            true ?= byte_size(Url) =< 400,
            true ?= filestore_locations:matches(maps:get(root, Job), Old),
            {ok, Source, _} ?= roots(Job, C),
            ok ?= download(Source#filestore_credentials{location = Old}, Temp),
            {ok, Hash} ?= digest(Temp, Size),
            {ok, _, Dest} ?= roots(Job, C),
            Cred = Dest#filestore_credentials{location = Url},
            ok ?= upload(Cred, Temp, Size, z_media_identify:guess_mime(Path)),
            ok ?= file:delete(Temp),
            {ok, _, Verify} ?= roots(Job, C),
            ok ?= download(Verify#filestore_credentials{location = Url}, Temp),
            {ok, Hash} ?= digest(Temp, Size),
            {ok, _, _} ?= roots(Job, C),
            ok ?= m_filestore:move_commit(Row, Dest#filestore_credentials.service, Url,
                                           maps:get(delete, Job), C),
            filestore_uploader:stale_file_entry(Path, C),
            ok
        else
            false -> {error, invalid_url};
            {ok, _} -> {error, checksum_mismatch};
            {error, Reason} when is_atom(Reason) -> {error, Reason};
            _ -> {error, transfer_failed}
        end
    after
        file:delete(Temp)
    end.

download(Cred, Temp) ->
    case filestore_request:do_download(Cred, Temp) of
        ok -> ok;
        _ -> {error, download_failed}
    end.

upload(Cred, Temp, Size, Mime) ->
    case filestore_request:do_upload(Cred, {filename, Size, Temp}, Mime) of
        ok -> ok;
        _ -> {error, upload_failed}
    end.

digest(Temp, Size) ->
    case filelib:file_size(Temp) of
        Size -> z_crypto:hex_sha2_file(Temp);
        _ -> {error, size_mismatch}
    end.
