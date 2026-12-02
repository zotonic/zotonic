%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Apply metadata stripping and privacy settings to uploads.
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

-module(z_media_privacy_upload).
-moduledoc("Apply retention and optional file stripping before the original reaches archive storage.").
-export([prepare/3]).
-include_lib("zotonic_core/include/zotonic.hrl").

-spec prepare(#media_upload_prepare{}, #media_upload_preprocess{} | {error, term()}, z:context()) ->
    #media_upload_preprocess{} | {error, term()}.
prepare(_, {error, _} = Error, _) -> Error;
prepare(Event, #media_upload_preprocess{medium = Medium} = Upload, Context) ->
    case m_media_privacy:policy(Context) of
        {ok, Policy} ->
            Filtered = maps:without([<<"metadata_stripped">>, <<"metadata_stripping">>],
                z_media_metadata_privacy:filter(Medium, Policy)),
            strip(Event, Upload#media_upload_preprocess{medium = Filtered}, Policy, Context);
        Error -> Error
    end.

strip(_, #media_upload_preprocess{file = undefined} = Upload, _, _) -> Upload;
strip(Event, #media_upload_preprocess{mime = Mime, file = File, medium = Medium} = Upload,
        #{<<"strip">> := true}, Context) ->
    case lists:member(Mime, z_media_exiftool:strip_formats()) of
        true ->
            Output = filename:join(Event#media_upload_prepare.temp_dir,
                <<"stripped", (z_media_identify:extension(Mime))/binary>>),
            case z_media_metadata_strip:strip(File, Output, Mime, Context) of
                ok ->
                    % A caller-supplied old archive identity must not override the
                    % fresh archive copy or describe the unstripped bytes.
                    CleanMedium = maps:without([<<"filename">>, <<"rootname">>,
                        <<"is_deletable_file">>, <<"sha1">>, <<"digest">>], Medium),
                    Upload#media_upload_preprocess{file = Output, medium = CleanMedium#{
                        <<"size">> => filelib:file_size(Output), <<"metadata_stripped">> => true}};
                Error -> Error
            end;
        false -> Upload#media_upload_preprocess{medium = Medium#{<<"metadata_stripping">> => <<"unsupported">>}}
    end;
strip(_, Upload, _, _) -> Upload.
