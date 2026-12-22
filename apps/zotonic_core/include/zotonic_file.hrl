%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2013-2026 Marc Worrell
%% @doc File/media interface definitions. See also z_media_request.erl
%% @end

%% Copyright 2013-2026 Marc Worrell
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

-record(z_file_info, {
        modifiedUTC :: calendar:datetime(),
        mime :: binary(),
        size :: integer(),
        acls :: list(integer()|{module, atom()}),
        encodings :: list()
    }).

%% @doc Synchronous (first) notification for managed filestore operations.
%% delete_status requests deletion for an exact path or prefix and returns absent,
%% pending (including queued uploads), or {error, Reason}. Repeated requests must
%% preserve retention deadlines. Backends persist site.filestore_used on install.
%% purge_previews removes queued legacy resizer uploads and schedules remote
%% preview/ deletion up to older_than; returns ok, pending, or {error, Reason}.
%% cafs_invalidate evicts cached bytes without deleting the remote object.
%% cafs_adopt retargets path to target_path without downloading; attach the CAFS
%% filename in the same transaction. cafs_retire schedules redundant legacy
%% deletion once the canonical remote copy is safe.
%% Both use the caller's transaction with its CAFS lock; return ok or {error, Reason}.
%% exists checks the remote registry only, without network I/O or cache writes.
%% Returns true, false, or {error, Reason}; undefined means not handled.
%% cancel_delete must use the caller's transaction and returns true only when
%% deletion is safely cancelled or the path is absent; false means it may be in
%% flight. An undefined response does not confirm cancellation.
-record(filestore, {
        action = upload :: lookup | exists | upload | delete | cancel_delete | delete_status | purge_previews | cafs_invalidate | cafs_adopt | cafs_retire,
        path :: file:filename_all() | {prefix, file:filename_all()},
        local_path :: file:filename_all() | undefined,
        filename :: file:filename_all() | undefined,
        mime :: binary() | string() | undefined,
        target_path :: binary() | undefined,
        older_than :: binary() | undefined
    }).

%% @doc Synchronous (first) notification to download, upload or delete
%% a file for a filestore service.
%% Return ok or {error, Reason} synchronously. The standard handler ignores
%% handler_pid; it does not send a separate completion message.
-record(filestore_request, {
        action = upload :: upload | download | delete,
        remote :: file:filename_all(),
        local :: file:filename_all(),
        mime :: binary() | string() | undefined,
        handler_pid :: pid() | undefined
    }).

%%% @doc Notification to find the filestore credentials to upload a file to
%%% a remote storage service. Should return filestore_credentials. 
-record(filestore_credentials_lookup, {
        id :: undefined | integer(),
        path :: binary()
    }).

%%% @doc Find the filestore_credentials for a given stored service and
%%% remote location.
-record(filestore_credentials_revlookup, {
        service :: binary(),
        location :: binary()
    }).

%%% @doc Filestore credentials, used for uploading, reading and deleting files
%%% on a remote storage service.
-record(filestore_credentials, {
        service :: binary(),
        service_url :: binary(),
        location :: binary(),
        credentials :: any()
    }).


%% @doc Used internally for all the parts of an encoding.
%% One request can consists of different parts (think concatenated js/css)
-record(part_cache, {
        acl,                    % optional associated resource id or module, for acl checks
        modified,               % modification time for this entry
        cache_pid,              % pid of cache entry
        cache_monitor,          % monitor of cache entry
        cache_key,              % stable key after the download process exits
        size,
        mime                    % optional mime type
    }).
-record(part_file, {
        acl,                    % optional associated resource id or module, for acl checks
        modified,               % modification time for this entry
        mtime,                  % modification time of the file
        filepath,               % path to static file
        size,                   % size of this file (needed for sendfile)
        mime                    % optional mime type
    }).
-record(part_data, {
        acl,                    % optional associated resource id or module, for acl checks
        modified,               % modification time for this entry
        data,                   % binary data
        template_dependencies = [], % source timestamps for rendered template files
        mime                    % optional mime type
    }).

-record(part_missing, {
        file
    }).
