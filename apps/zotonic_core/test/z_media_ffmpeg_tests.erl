%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Test local FFmpeg availability and version reporting.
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

-module(z_media_ffmpeg_tests).
-include_lib("eunit/include/eunit.hrl").

local_probe_test() ->
    Dir = z_convert:to_list(z_tempfile:new("-ffmpeg-probe")),
    ok = file:make_dir(Dir),
    Executable = filename:join(Dir, "ffmpeg"),
    Path = os:getenv("PATH"),
    meck:new(z_exec, [passthrough]),
    try
        os:putenv("PATH", Dir),
        ?assertEqual(#{reported => true, available => false}, z_media_ffmpeg:local()),
        ?assertEqual(0, meck:num_calls(z_exec, run, '_')),
        ok = file:write_file(Executable, <<"#!/bin/sh\n">>),
        ok = file:change_mode(Executable, 8#755),
        lists:foreach(fun(Version) ->
            meck:expect(z_exec, run, fun(Command, Options) ->
                ?assert(is_binary(Command)),
                ?assertEqual(iolist_to_binary([z_filelib:os_filename(Executable), " -version"]),
                    iolist_to_binary(Command)),
                ?assertEqual(#{timeout => 5000, max_size => 65536}, Options),
                {ok, <<"ffmpeg version ", Version/binary, " Copyright (c) FFmpeg developers\nconfiguration: options">>}
            end),
            ?assertEqual(#{reported => true, available => true, version => Version}, z_media_ffmpeg:local())
        end, [<<"8.0.1">>, <<"7.1.1-0+deb13u1">>, <<"N-123456-gabcdef">>]),
        lists:foreach(fun(Result) ->
            meck:expect(z_exec, run, fun(_, _) -> Result end),
            ?assertEqual(#{reported => true, available => false}, z_media_ffmpeg:local())
        end, [{error, timeout}, {ok, <<"invalid output">>},
            {ok, <<"ffmpeg version ", (binary:copy(<<"x">>, 129))/binary, " Copyright">>}])
    after
        case Path of false -> os:unsetenv("PATH"); _ -> os:putenv("PATH", Path) end,
        meck:unload(z_exec),
        file:del_dir_r(Dir)
    end.
