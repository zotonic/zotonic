%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Tests for Xberg text extraction, sandbox permissions and output limits.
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

-module(z_media_xberg_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

%% Lean Linux/BSD builds omit the layout CLI option entirely, even for false.
lean_cli_command_test() ->
    File = "/tmp/document with spaces.pdf",
    meck:new(z_exec, [passthrough]),
    try
        meck:expect(z_exec, run, fun(xberg, Command, #{read := [Input]}, _) ->
            ?assertEqual(File, Input),
            Cmd = iolist_to_binary(Command),
            ?assertNotEqual(nomatch, binary:match(Cmd, <<"--no-config-discovery">>)),
            ?assertNotEqual(nomatch, binary:match(Cmd, <<"--ocr false">>)),
            ?assertNotEqual(nomatch, binary:match(Cmd, iolist_to_binary(z_filelib:os_filename(File)))),
            case binary:match(Cmd, <<"--layout">>) of
                nomatch -> {ok, <<"extracted  \ntext">>};
                _ -> {error, {unsupported_cli_option, layout}}
            end
        end),
        ?assertEqual({ok, <<"extracted text">>}, z_media_xberg:extract(File, #context{}))
    after meck:unload(z_exec) end.

profile_test() ->
    ?assertEqual(xberg, z_media_runner_protocol:profile(<<"xberg">>)),
    ?assertMatch(#{max_size := 131072, truncate_stdout := true}, z_exec:profile(xberg)).

%% Opt in on a host permitting the native sandbox. No Xberg installation needed.
stdout_policy_test_() ->
    case os:getenv("ZOTONIC_SANDBOX_TESTS") of
        "1" -> {timeout, 30, fun stdout_policy/0};
        _ -> []
    end.

stdout_policy() ->
    {ok, _} = application:ensure_all_started(erlexec),
    ?assertMatch({ok, _}, z_exec:sandbox_status()),
    ?assertEqual({ok, <<"abc">>}, z_exec:run_sandbox(xberg, "printf abcdef", #{max_size => 3})),
    ?assertMatch({error, {sandbox_command, _, #{stdout := <<"abc">>}}},
        z_exec:run_sandbox(xberg, "printf abcdef; exit 1", #{max_size => 3})),
    ?assertEqual({error, output_limit}, z_exec:run_sandbox(xberg, "printf abcdef >&2", #{max_size => 3})),
    ?assertEqual({error, timeout}, z_exec:run_sandbox(xberg,
        "printf abcdef; while :; do :; done", #{max_size => 3, timeout => 500})),
    ?assertEqual({error, output_limit}, z_exec:run_sandbox(file, "printf abcdef", #{max_size => 3})).

remote_text_is_not_a_path_test() ->
    Text = <<"document mentions __ZMR_FILE_1__ literally">>,
    Result = #{<<"status">> => <<"ok">>, <<"stdout">> => base64:encode(Text), <<"files">> => []},
    ?assertEqual({ok, Text}, z_media_runner_protocol:unpack(Result,
        #{media_runner_profile => <<"xberg">>, read => ["/tmp/input.pdf"]})).

old_runner_is_excluded_test() ->
    Old = application:get_env(zotonic, media_runner_local_fallback),
    Runner = #{url => <<"https://runner.example">>, token => <<"test">>},
    meck:new(z_media_runner_pool, [passthrough]),
    meck:new(z_media_imagemagick, [passthrough]),
    try
        application:set_env(zotonic, media_runner_local_fallback, false),
        meck:expect(z_media_runner_pool, runners, fun() -> {ok, [Runner]} end),
        meck:expect(z_media_imagemagick, installations, fun() ->
            {ok, [{Runner, {ok, #{exiftool => #{available => true}}}}]}
        end),
        ?assertEqual({error, {media_runner_unavailable, no_runner}},
            z_media_runner:run(xberg, "printf must-not-run", #{}))
    after
        meck:unload([z_media_runner_pool, z_media_imagemagick]),
        case Old of
            undefined -> application:unset_env(zotonic, media_runner_local_fallback);
            {ok, Value} -> application:set_env(zotonic, media_runner_local_fallback, Value)
        end
    end.

%% Exercise erlexec argument handling, not a mock of the version command.
local_version_probe_test_() ->
    case os:type() of
        {unix, _} -> {timeout, 15, fun local_version_probe/0};
        _ -> []
    end.

local_version_probe() ->
    {ok, _} = application:ensure_all_started(erlexec),
    Dir = unicode:characters_to_list(z_tempfile:new()) ++ " xberg's tools",
    File = filename:join(Dir, "xberg"),
    OldPath = os:getenv("PATH"),
    ok = file:make_dir(Dir),
    try
        ok = file:write_file(File, <<"#!/bin/sh\n"
            "[ \"$#\" -eq 1 ] && [ \"$1\" = --version ] || exit 2\n"
            "printf 'xberg 1.5.4\\n'\n">>),
        ok = file:change_mode(File, 8#755),
        true = os:putenv("PATH", Dir),
        ?assertEqual(#{available => true, text_version => 1, version => <<"1.5.4">>},
            z_media_xberg:local()),
        ok = file:write_file(File, <<"#!/bin/sh\nprintf 'xberg 1.5.4\\n'\nexit 1\n">>),
        ?assertEqual(#{available => false}, z_media_xberg:local()),
        ok = file:delete(File),
        ?assertEqual(#{available => false}, z_media_xberg:local())
    after
        case OldPath of false -> os:unsetenv("PATH"); _ -> os:putenv("PATH", OldPath) end,
        file:delete(File),
        file:del_dir(Dir)
    end.
