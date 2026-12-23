%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Resolve and validate stored preview images and prepare temporary replacements.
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

-module(z_media_preview_source).

-export([check/2, check_placeholder/3, with_file/3, download/2, prepare/2]).
-export_type([result/0]).

-include_lib("zotonic.hrl").
-include_lib("kernel/include/file.hrl").

-type result() :: {ok, file:filename_all(), map()} | {error, term()}.

-spec check(Medium, Context) -> ok | {ok, processing | not_applicable} | {error, term()}
    when Medium :: map(), Context :: z:context().
check(#{<<"mime">> := <<"video/mp4">>, <<"is_video_processing">> := true}, _) ->
    {ok, processing};
check(#{<<"mime">> := <<"video/mp4">>, <<"is_video_broken">> := true}, _) ->
    {error, video_broken};
check(#{<<"preview_filename">> := Name} = Medium, Context) when is_binary(Name), Name =/= <<>> ->
    with_source(Name, fun(File, Hash) ->
        case z_crypto:hex_sha2_file(File) of
            {ok, Actual} when Hash =:= undefined; Hash =:= Actual ->
                check_file(Medium, File, Context);
            {ok, _} -> {error, invalid_image};
            Error -> Error
        end
    end, Context);
check(#{<<"mime">> := Mime}, _) when
        Mime =:= <<"video/mp4">>;
        Mime =:= <<"text/html-video-embed">>;
        Mime =:= <<"text/html-oembed">> ->
    {error, no_preview};
check(_, _) ->
    {ok, not_applicable}.

check_file(Medium, File, Context) ->
    case identify(File, Context) of
        {ok, _} -> check_placeholder(Medium, File, Context);
        Error -> Error
    end.

%% Older embeds may have a copy of the bundled fallback instead of a thumbnail.
-spec check_placeholder(Medium, File, Context) -> ok | {error, placeholder}
    when Medium :: map(), File :: file:filename_all(), Context :: z:context().
check_placeholder(#{<<"mime">> := <<"text/html-video-embed">>, <<"video_embed_service">> := Service},
                  File, Context) when Service =:= <<"youtube">>; Service =:= <<"vimeo">> ->
    case z_module_indexer:find(lib, <<"images/", Service/binary, ".jpg">>, Context) of
        {ok, #module_index{filepath=Fallback}} ->
            case {z_crypto:hex_sha2_file(Fallback), z_crypto:hex_sha2_file(File)} of
                {{ok, Hash}, {ok, Hash}} -> {error, placeholder};
                _ -> ok
            end;
        _ -> ok
    end;
check_placeholder(_, _, _) -> ok.

%% Keep the CAFS pin or filestore cache reference alive throughout the read.
-spec with_file(Name, Fun, Context) -> term()
    when Name :: binary(), Fun :: fun((file:filename_all()) -> term()), Context :: z:context().
with_file(Name, Fun, Context) ->
    with_source(Name, fun(File, _Hash) -> Fun(File) end, Context).

with_source(Name, Fun, Context) ->
    case m_cafs:lookup(Name, Context) of
        {ok, Hash} ->
            case m_cafs:with_local_file(Hash, fun(File) -> {result, Fun(File, Hash)} end, Context) of
                {result, Result} -> Result;
                {error, enoent} -> missing(m_cafs:path(Hash), Context);
                Error -> Error
            end;
        {error, enoent} ->
            with_legacy_file(Name, Fun, Context)
    end.

with_legacy_file(Name, Fun, Context) ->
    Roots = case Name of <<"lib/", _/binary>> -> []; _ -> [archive] end,
    Source = case z_file_request:lookup_file(Name, Roots, [], Context) of
        {ok, Info} -> z_file_request:content_file(Info, Context);
        LookupError -> LookupError
    end,
    case Source of
        {ok, File} -> Fun(File, undefined);
        {error, enoent} when Roots =:= [archive] -> missing(<<"archive/", Name/binary>>, Context);
        Error -> Error
    end.

%% A backend in retry cooldown can fall back to a missing local file.
%% Only confirmed absence permits fetching a replacement from the provider.
missing(Path, Context) ->
    case z_file_request:remote_exists(Path, Context) of
        false -> {error, enoent};
        _ -> {error, filestore_unavailable}
    end.

%% @doc Fetch a bounded replacement and transfer the temporary file to the caller.
-spec download(Url, Context) -> result() when Url :: binary() | string(), Context :: z:context().
download(Url, Context) ->
    case m_media:download_file(Url, [{max_length, 10 * 1024 * 1024}], Context) of
        {ok, File, _} -> prepare(File, Context);
        Error -> Error
    end.

%% @doc Take ownership of a temporary file. Only a valid image passes to the caller.
-spec prepare(File, Context) -> result() when File :: file:filename_all(), Context :: z:context().
prepare(File, Context) ->
    case identify(File, Context) of
        {ok, Info} -> {ok, File, Info};
        Error ->
            file:delete(File),
            Error
    end.

identify(File, Context) ->
    case file:read_file_info(File) of
        {ok, #file_info{size=0}} -> {error, invalid_image};
        {ok, _} -> z_media_identify:identify_preview(File, Context);
        Error -> Error
    end.
