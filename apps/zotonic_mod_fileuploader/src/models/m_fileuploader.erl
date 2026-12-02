%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2021-2026 Marc Worrell
%% @doc Model for uploading files
%% @end

%% Copyright 2021-2026 Marc Worrell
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

-module(m_fileuploader).
-moduledoc(#{
    zotonic_keywords => ["reference", "backend_developer", "model", "file_uploads", "upload"]
}).
-moduledoc("
Model to start uploads, upload a block and delete uploads.

Upload access is scoped to the site and authenticated user, or to the authentication
session for anonymous uploads. Upload names alone do not authorize access.
Read-only sessions cannot append data or delete uploads.



Topics
------

`model/fileuploader/post/new` starts a new fileupload.

The posted message must include the filename and the file size:


```javascript
{
    filename: \"test.jpg\",
    size: 1000
}
```

Clients can optionally send `digest`, the lowercase SHA-256 hash of the file.
Before starting an uploader, the model checks for an accessible CAFS original.
On a match it returns `is_complete: true` and `media_upload_token`, without an
upload URL or upload process. Submit `{media_upload_token: Token}` as the form
field value instead of a fileuploader reference. The bundled worker does this
automatically. The token has the same permissions and expiry as `m_media`'s
`/upload_check` API. On a miss the normal upload starts.

The upload URL and current status is returned for a normal upload:


```json
{
    \"result\": {
        \"filename\": \"test.jpg\",
        \"is_complete\": false,
        \"missing\": [
            {
                \"size\": 1000,
                \"start\": 0
            }
        ],
        \"name\": \"WZkhXoaMwrK2StUHmdpp\",
        \"received\": 0,
        \"size\": 10,
        \"upload_url\": \"https://zotonic.test:8443/fileuploader/upload/WZkhXoaMwrK2StUHmdpp\"
    },
    \"status\": \"ok\"
}
```

Status `\"error\"` is returned if the name is unknown or any error occured.

`model/fileuploader/post/delete/+name` delete a fileupload.

`model/fileuploader/post/upload/+name/+offset` upload data to a fileupload.

The offset must be an integer and the message payload must be binary data.

`model/fileuploader/get/status/+name` fetch the current fileupload status.

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/editor_is_dependent` | Editor drops default to dependent media; an explicit `mod_admin.rsc_dialog_is_dependent` setting overrides this. |
| `get` | `/max_size` | Effective maximum file size in bytes, or undefined when no ACL limit is configured. |
| `get` | `/status/+name/...` | Return sanitized upload status for `+name`: filename, total size, received bytes, completion flag, missing byte ranges, and absolute upload URL. |
| `post` | `/validate` | Check filename-derived MIME type and size against the current ACL before hashing or transferring a file. |
| `post` | `/new` | Start or resume upload `name` for payload `filename` + `size` after media-insert ACL check, then return sanitized upload status metadata. No further lookups. |
| `post` | `/delete/+name` | Stop and remove the upload worker/session identified by `+name` via `z_fileuploader:stop/1`. No further lookups. |
| `post` | `/upload/+name/+offset` | Append a binary chunk to upload `+name` at byte offset `+offset` and return updated sanitized upload status (including remaining ranges). No further lookups. |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").

-export([
    m_get/3,
    m_post/3,

    upload/4,
    status/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

%% @doc Fetch the status of an upload
-spec m_get( list(), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:return().
m_get([ <<"editor_is_dependent">> | Rest ], _Msg, Context) ->
    Value = m_config:get_value(mod_admin, rsc_dialog_is_dependent, Context),
    Dependent = case Value of
        undefined -> true;
        <<>> -> true;
        _ -> z_convert:to_bool(Value)
    end,
    {ok, {Dependent, Rest}};
m_get([ <<"max_size">> | Rest ], _Msg, Context) ->
    {ok, {z_notifier:first(#acl_max_upload_size{}, Context), Rest}};
m_get([ <<"status">>, Name | Rest ], _Msg, Context) ->
    case status(Name, Context) of
        {ok, Status} ->
            {ok, {Status, Rest}};
        {error, _} = Error ->
            Error
    end;
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.


%% @doc Start a file upload or upload a block to a file uploader
-spec m_post( list( binary() ), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:post_return().
m_post([ <<"validate">> ], #{payload := #{<<"filename">> := Filename, <<"size">> := Size}}, Context)
        when is_binary(Filename), is_integer(Size), Size > 0 ->
    MaxSize = z_notifier:first(#acl_max_upload_size{}, Context),
    case is_integer(MaxSize) andalso Size > MaxSize of
        true -> {error, file_too_large};
        false ->
            Mime = z_media_identify:guess_mime(Filename),
            case z_acl:is_allowed(insert, #acl_media{mime = Mime, size = Size}, Context) of
                true -> {ok, true};
                false -> {error, file_not_allowed}
            end
    end;
m_post([ <<"validate">> ], _Msg, _Context) ->
    {error, missing_fileinfo};
m_post([ <<"new">> ], #{ payload := Payload }, Context) when is_map(Payload) ->
    case Payload of
        #{
            <<"filename">> := Filename,
            <<"size">> := Size
        } when is_binary(Filename), is_integer(Size), Size >= 0 ->
            case z_media_upload:check(Payload, Context) of
                {ok, #{media_upload_token := Token}} ->
                    {ok, #{name => z_ids:id(), filename => Filename, size => Size,
                        received => Size, is_complete => true, missing => [],
                        media_upload_token => Token}};
                {ok, #{needed := true}} ->
                    Name = maps:get(<<"name">>, Payload, z_ids:id()),
                    case start_upload(Name, Filename, Size, Context) of
                        {ok, Status} ->
                            {ok, cleanup_status(Status, Context)};
                        {error, _} = Error ->
                            Error
                    end
            end;
        _ ->
            {error, missing_fileinfo}
    end;
m_post([ <<"delete">>, Name ], _Msg, Context) ->
    z_fileuploader:stop(Name, Context);
m_post([ <<"upload">>, Name, Offset ], #{ payload := Payload }, Context) when is_binary(Payload) ->
    % Upload a new block to the file uploader
    upload(Name, z_convert:to_integer(Offset), Payload, Context).


-spec upload( binary(), non_neg_integer(), binary(), z:context() ) -> {ok, map()} | {error, term()}.
upload(Name, Offset, Payload, Context) ->
    case z_fileuploader:upload(Name, Offset, Payload, Context) of
        {ok, Status} ->
            {ok, cleanup_status(Status, Context)};
        {error, _} = Error ->
            Error
    end.

-spec status( binary(), z:context() ) -> {ok, map()} | {error, term()}.
status(Name, Context) ->
    case z_fileuploader:status(Name, Context) of
        {ok, Status} ->
            {ok, cleanup_status(Status, Context)};
        {error, _} = Error ->
            Error
    end.

%% @doc Start the upload of a file. Check the mime type and size.
start_upload(Name, Filename, Size, Context) ->
    Mime = z_media_identify:guess_mime(Filename),
    case z_acl:is_allowed(insert, #acl_media{ mime = Mime, size = Size }, Context) of
        true ->
            case z_fileuploader:exists(Name) of
                true ->
                    Status = status(Name, Context),
                    ?LOG_INFO(#{
                        in => zotonic_mod_fileuploader,
                        text => <<"New request for existing file uploader - reusing existing one">>,
                        name => Name,
                        status => Status
                    }),
                    Status;
                false ->
                    ?LOG_INFO(#{
                        in => zotonic_mod_fileuploader,
                        text => <<"New file uploader">>,
                        name => Name,
                        filename => Filename,
                        size => Size
                    }),
                    mod_fileuploader:start_child(Name, Filename, Size, Context)
            end;
        false ->
            {error, eacces}
    end.

%% @doc Hide internal information from the returned status record
cleanup_status(#{
        name := Name,
        filename := Filename,
        is_complete := IsCompleted,
        size := Size,
        received := Received,
        missing := Missing
    }, Context) ->
    ContextNoLang = z_context:set_language('x-default', Context),
    UploadUrl = z_dispatcher:url_for(fileuploader, [ {name, Name} ], ContextNoLang),
    #{
        name => Name,
        filename => Filename,
        size => Size,
        received => Received,
        is_complete => IsCompleted,
        upload_url => z_context:abs_url(UploadUrl, Context),
        missing => [
            #{
                start => A,
                size => B - A + 1
            } || {A,B} <- Missing
        ]
    }.
