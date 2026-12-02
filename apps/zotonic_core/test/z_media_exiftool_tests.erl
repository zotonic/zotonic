%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for PDF metadata extraction using ExifTool.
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

-module(z_media_exiftool_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

local_version_test() ->
    Dir = z_convert:to_list(z_tempfile:new("-exiftool-probe")),
    ok = file:make_dir(Dir),
    Executable = filename:join(Dir, "exiftool"),
    Path = os:getenv("PATH"),
    meck:new(z_exec, [passthrough]),
    try
        os:putenv("PATH", Dir),
        ?assertMatch(#{available := false}, z_media_exiftool:local()),
        ?assertEqual(0, meck:num_calls(z_exec, run, '_')),
        ok = file:write_file(Executable, <<"#!/bin/sh\n">>),
        ok = file:change_mode(Executable, 8#755),
        meck:expect(z_exec, run, fun(Command, Options) ->
            ?assertEqual(unicode:characters_to_binary([z_filelib:os_filename(Executable), " -config '' -ver"]), Command),
            ?assertEqual(#{timeout => 5000, max_size => 1024}, Options),
            {ok, <<"13.55\n">>}
        end),
        ?assertMatch(#{available := true, version := <<"13.55">>, strip_formats := [_, _, _]},
            z_media_exiftool:local()),
        lists:foreach(fun(Result) ->
            meck:expect(z_exec, run, fun(_, _) -> Result end),
            Info = z_media_exiftool:local(),
            ?assertEqual(true, maps:get(available, Info)),
            ?assertNot(maps:is_key(version, Info))
        end, [{error, timeout}, {ok, <<"invalid output">>}])
    after
        case Path of false -> os:unsetenv("PATH"); _ -> os:putenv("PATH", Path) end,
        meck:unload(z_exec),
        file:del_dir_r(Dir)
    end.

native_pdf_test() ->
    M = decode(#{<<"PDF:Title">> => <<"Document">>, <<"PDF:Subject">> => <<"Description">>,
        <<"PDF:Author">> => <<"Author">>, <<"PDF:PageCount">> => 3,
        <<"PDF:Keywords">> => <<"Nature; Birds">>,
        <<"SourceFile">> => <<"/private/path">>}),
    ?assertMatch(#{<<"exif">> := #{<<"document_name">> := <<"Document">>,
        <<"image_description">> := <<"Description">>, <<"artist">> := <<"Author">>,
        <<"keywords">> := <<"Nature; Birds">>},
        <<"pdf">> := #{<<"PageCount">> := <<"3">>}}, M),
    ?assertNot(maps:is_key(<<"SourceFile">>, maps:get(<<"pdf">>, M))).

xmp_test() ->
    XML = <<"<x:xmpmeta xmlns:x='adobe:ns:meta/' xmlns:dc='http://purl.org/dc/elements/1.1/'><dc:title>XMP title</dc:title></x:xmpmeta>">>,
    lists:foreach(fun(Packet) ->
        M = decode(#{<<"PDF:Title">> => <<"Native title">>, <<"XMP:XMP">> => Packet}),
        ?assertMatch(#{<<"xmp">> := [_], <<"exif">> := #{<<"document_name">> := <<"XMP title">>}}, M)
    end, [XML, <<"base64:", (base64:encode(XML))/binary>>]).

limits_test() ->
    M = decode(#{<<"PDF:Subject">> => binary:copy(<<"é"/utf8>>, 40000),
        <<"XMP:XMP">> => binary:copy(<<"x">>, 65537)}),
    Text = maps:get(<<"Subject">>, maps:get(<<"pdf">>, M)),
    ?assert(byte_size(Text) + byte_size(<<"Subject">>) =< 65536),
    ?assert(is_binary(unicode:characters_to_binary(Text))),
    ?assertNot(maps:is_key(<<"xmp">>, M)),
    ?assertEqual(#{}, z_media_exiftool:decode(binary:copy(<<" ">>, 1048577))),
    ?assertEqual(#{}, z_media_exiftool:decode(<<"broken">>)),
    ?assertEqual(#{}, decode(#{<<"XMP:XMP">> => <<"base64:!broken!">>})).

optional_tool_test() ->
    meck:new(z_media_runner_pool, [passthrough]),
    meck:new(z_media_imagemagick, [passthrough]),
    meck:new(z_exec, [passthrough]),
    Old = application:get_env(zotonic, media_runner_local_fallback),
    R = #{url => <<"https://runner.example">>},
    try
        application:set_env(zotonic, media_runner_local_fallback, false),
        meck:expect(z_media_runner_pool, runners, fun() -> {ok, []} end),
        Path = os:getenv("PATH"),
        try
            os:putenv("PATH", "/nonexistent-zotonic-exiftool-test"),
            ?assertNot(z_media_exiftool:available()),
            ?assertEqual(#{}, z_media_exiftool:read_pdf("/tmp/document.pdf", #context{}))
        after
            case Path of false -> os:unsetenv("PATH"); _ -> os:putenv("PATH", Path) end
        end,
        meck:expect(z_media_runner_pool, runners, fun() -> {ok, [R]} end),
        meck:expect(z_media_imagemagick, installations, fun() -> {ok, [{R, {ok, #{}}}]} end),
        ?assertNot(z_media_exiftool:available()),
        ?assertNot(z_media_exiftool:available(<<"image/jpeg">>)),
        ?assertEqual(#{}, z_media_exiftool:read_pdf("/tmp/document.pdf", #context{})),
        ?assertEqual(0, meck:num_calls(z_exec, run, '_')),
        meck:expect(z_media_imagemagick, installations, fun() ->
            {ok, [{R, {ok, #{exiftool => #{available => true}}}}]}
        end),
        ?assert(z_media_exiftool:available()),
        ?assertNot(z_media_exiftool:available(<<"image/jpeg">>)),
        meck:expect(z_media_imagemagick, installations, fun() ->
            {ok, [{R, {ok, #{exiftool => #{available => true, strip_formats => [<<"image/jpeg">>]}}}}]}
        end),
        ?assert(z_media_exiftool:available(<<"image/jpeg">>)),
        ?assertNot(z_media_exiftool:available(<<"application/pdf">>)),
        meck:expect(z_exec, run, fun(exiftool, _, #{read := [_]}, #context{}) -> {error, timeout} end),
        ?assertEqual(#{}, z_media_exiftool:read_pdf("/tmp/document.pdf", #context{}))
    after
        meck:unload([z_media_runner_pool, z_media_imagemagick, z_exec]),
        case Old of
            undefined -> application:unset_env(zotonic, media_runner_local_fallback);
            {ok, V} -> application:set_env(zotonic, media_runner_local_fallback, V)
        end
    end.

identification_fallback_test() ->
    meck:new(z_exec, [passthrough]),
    meck:new(z_media_imagemagick, [passthrough]),
    meck:new(z_media_exiftool, [passthrough]),
    try
        meck:expect(z_exec, run, fun(_, _) -> {ok, <<"application/pdf">>} end),
        meck:expect(z_exec, run, fun(imagemagick_pdf, _, _, _) -> {error, identify} end),
        meck:expect(z_media_imagemagick, selected, fun() ->
            #{identify => "identify", major => 7, tool => magick}
        end),
        meck:expect(z_media_exiftool, read_pdf, fun(_, _) ->
            #{<<"pdf">> => #{<<"Title">> => <<"Document">>}}
        end),
        ?assertMatch({ok, #{<<"mime">> := <<"application/pdf">>,
            <<"pdf">> := #{<<"Title">> := <<"Document">>}}},
            z_media_identify:identify_file_direct("/tmp/document.pdf", "document.pdf", #context{}))
    after meck:unload([z_exec, z_media_imagemagick, z_media_exiftool]) end.

decode(Tags) -> z_media_exiftool:decode(z_json:encode([Tags])).

%% Opt in on a host with ExifTool and the native sandbox helper installed.
sandbox_pdf_test_() ->
    case os:getenv("ZOTONIC_EXIFTOOL_TESTS") of
        "1" -> {timeout, 30, fun sandbox_pdf/0};
        _ -> []
    end.

sandbox_pdf() ->
    {ok, _} = application:ensure_all_started(erlexec),
    File = filename:absname("apps/zotonic_core/test/data/sandbox.pdf"),
    {ok, Before} = file:read_file(File),
    Local = z_media_exiftool:read_pdf(File, #context{}),
    ?assertMatch(#{<<"pdf">> := #{<<"PageCount">> := <<"1">>}}, Local),
    Command = ["exiftool -config '' -j -G1 -s -b -PDF:all -XMP -- ", z_filelib:os_filename(File)],
    Options = #{read => [File]},
    {ok, Job} = z_media_runner_protocol:pack(exiftool, Command, Options),
    ?assertEqual(ok, z_media_runner_protocol:validate(Job)),
    Result = z_media_runner_protocol:execute(Job, fun(_) -> {ok, {file, File}} end),
    {ok, JSON} = z_media_runner_protocol:unpack(Result, Options),
    ?assertEqual(Local, z_media_exiftool:decode(JSON)),
    ?assertEqual({ok, Before}, file:read_file(File)).
