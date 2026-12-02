%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Strip embedded image metadata through the media sandbox or runner.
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

-module(z_media_metadata_strip).
-moduledoc("Read-only-input metadata stripping for JPEG, PNG and GIF. ExifTool writes a new file; a separate structural check verifies protected image data and rejects residual metadata. PDF is deliberately unsupported.").
-export([strip/4]).
-include_lib("kernel/include/file.hrl").

-spec strip(Input, Output, Mime, Context) -> ok | {error, atom()} when
    Input :: file:filename_all(), Output :: file:filename_all(), Mime :: binary(), Context :: z:context().
strip(Input, Output, Mime, Context) ->
    InputPath = filename:absname(z_convert:to_binary(Input)),
    OutputPath = filename:absname(z_convert:to_binary(Output)),
    case same_file(InputPath, OutputPath) of
        true -> {error, metadata_strip_failed};
        false -> strip_new(InputPath, OutputPath, Mime, Context)
    end.

same_file(Path, Path) -> true;
same_file(Input, Output) ->
    case {file:read_file_info(Input), file:read_file_info(Output)} of
        {{ok, #file_info{inode = Inode, major_device = Device}},
         {ok, #file_info{inode = Inode, major_device = Device}}} when Inode =/= 0 -> true;
        _ -> false
    end.

strip_new(Input, Output, Mime, Context) ->
    case z_media_exiftool:available(Mime) of
        false -> {error, metadata_strip_unavailable};
        true ->
            Result = try run(Input, Output, Mime, Context)
                catch _:_ -> {error, invalid_stripped_image} end,
            case Result of
                ok -> ok;
                _ -> file:delete(Output), {error, metadata_strip_failed}
            end
    end.

run(Input, Output, Mime, Context) ->
    Preserve = case Mime of
        <<"image/jpeg">> -> " -tagsFromFile @ -ColorSpaceTags -IFD0:Orientation -IFD0:XResolution -IFD0:YResolution -IFD0:ResolutionUnit -JFIF:XResolution -JFIF:YResolution -JFIF:ResolutionUnit";
        % Physical pixel dimensions affect aspect ratio and must survive stripping.
        <<"image/png">> -> " --ICC_Profile:all --PNG-pHYs:all";
        _ -> " --ICC_Profile:all"
    end,
    % The sandbox pre-creates output files. Stream the new image to that file;
    % ExifTool's -o filename refuses existing files and requires directory writes.
    Command = ["exiftool -config '' -q -all=", Preserve, " -o - -- ",
        z_filelib:os_filename(Input), " > ", z_filelib:os_filename(Output)],
    Options = #{read => [Input], write => [Output], media_runner_strip_mime => Mime},
    case z_exec:run(exiftool_strip, Command, Options, Context) of
        {ok, _} -> z_media_strip_check:verify(Input, Output, Mime);
        Error -> Error
    end.
