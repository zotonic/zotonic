%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Report the availability and version of the local FFmpeg executable.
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

-module(z_media_ffmpeg).
-export([local/0]).

%% @doc Probe the local installation for status and runner capability reporting.
%% A fixed version command reads no uploaded media and never calls a runner.
-spec local() -> map().
local() ->
    case os:find_executable("ffmpeg") of
        false -> #{reported => true, available => false};
        Path ->
            Command = unicode:characters_to_binary([z_filelib:os_filename(Path), " -version"]),
            case z_exec:run(Command, #{timeout => 5000, max_size => 65536}) of
                {ok, Output} ->
                    case re:run(Output, <<"^ffmpeg version ([^\\s]{1,128})(?:\\s|$)">>,
                            [{capture, [1], binary}]) of
                        {match, [Version]} -> #{reported => true, available => true, version => Version};
                        nomatch -> #{reported => true, available => false}
                    end;
                {error, _} -> #{reported => true, available => false}
            end
    end.
