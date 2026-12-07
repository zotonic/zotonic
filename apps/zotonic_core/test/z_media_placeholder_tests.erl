%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test medium placeholder generation, rendering and lifecycle behavior.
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

-module(z_media_placeholder_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

source_test() ->
    ?assertEqual(undefined, z_media_placeholder:source(undefined)),
    ?assertEqual(undefined, z_media_placeholder:source(#{<<"mime">> => <<"video/mp4">>, <<"filename">> => <<"movie.mp4">>})),
    ?assertEqual(<<"poster.jpg">>, z_media_placeholder:source(#{<<"preview_filename">> => <<"poster.jpg">>, <<"filename">> => <<"movie.mp4">>})),
    ?assertEqual(<<"photo.jpg">>, z_media_placeholder:source(#{<<"mime">> => <<"image/jpeg">>, <<"filename">> => <<"photo.jpg">>})).

stored_url_test() ->
    M = medium(),
    ?assertMatch(<<"data:image/gif;base64,", _/binary>>, z_media_placeholder:data_url(M, <<"photo.jpg">>)),
    lists:foreach(fun(V) ->
        ?assertMatch(<<"data:image/gif;base64,", _/binary>>,
            z_media_placeholder:data_url(M#{<<"placeholder_version">> => V}, <<"photo.jpg">>))
    end, [1, 2]),
    ?assertEqual(undefined, z_media_placeholder:data_url(M, <<"replaced.jpg">>)),
    ?assertEqual(undefined, z_media_placeholder:data_url(M#{<<"placeholder_data_url">> => <<"data:image/gif;base64,');color:red;/*">>}, <<"photo.jpg">>)).

stored_color_test() ->
    M = medium(),
    ?assertEqual(<<"#FF4000">>, z_media_placeholder:color(M, <<"photo.jpg">>)),
    ?assertEqual(undefined, z_media_placeholder:color(M, <<"old.jpg">>)),
    lists:foreach(fun(Color) ->
        ?assertEqual(undefined, z_media_placeholder:color(
            M#{<<"placeholder_color">> => Color}, <<"photo.jpg">>))
    end, [undefined, <<"#12345">>, <<"#GGGGGG">>, <<"#123456;background:red">>]).

tag_test() ->
    Modules = [z_acl, z_mediaclass, z_dispatcher, z_media_preview, z_notifier],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    try
        meck:expect(z_notifier, first, fun(_, _) -> undefined end),
        meck:expect(z_acl, rsc_visible, fun(_, _) -> true end),
        meck:expect(z_mediaclass, expand_mediaclass, fun(Opts, _) -> {ok, Opts} end),
        meck:expect(z_dispatcher, url_for, fun(image, _, _) -> <<"/image/photo.jpg">> end),
        meck:expect(z_media_preview, size, fun(_, _, _) -> {size, 100, 75, <<"image/jpeg">>} end),
        C = #context{site = zotonic_site_testsandbox},
        Opts = [{original, true}, {placeholder, true}, {style, <<"background-image:none;color:red">>}, {class, <<"rounded">>}],
        {ok, Attrs} = z_media_tag:attributes(medium(), Opts, C),
        ?assertEqual(1, length([S || {style, S} <- Attrs])),
        Style = proplists:get_value(style, Attrs),
        ?assertMatch(<<"background-image:url(data:image/gif;base64,", _/binary>>, Style),
        ?assertNotEqual(nomatch, binary:match(Style, <<");background-image:none;color:red">>)),
        ?assertEqual(<<"z-image-placeholder rounded">>, proplists:get_value(class, Attrs)),
        ?assertEqual(undefined, proplists:get_value(placeholder, Attrs)),
        {ok, Html} = z_media_tag:tag(medium(), [{style, <<"font-family: \"Example\"">>} | proplists:delete(style, Opts)], C),
        ?assertNotEqual(nomatch, binary:match(Html, <<"&quot;Example&quot;">>)),
        ?assertEqual(nomatch, binary:match(Html, <<"&amp;quot;">>)),
        {ok, Plain} = z_media_tag:attributes(medium(), [{original, true}, {placeholder, false}], C),
        ?assertEqual(undefined, proplists:get_value(style, Plain)),
        ColorOpts = [{original, true}, placeholder_color, {class, <<"rounded">>},
            {style, <<"background-color:white;font-family: &quot;Example&quot;">>}],
        {ok, ColorAttrs} = z_media_tag:attributes(medium(), ColorOpts, C),
        ?assertEqual(<<"background-color:#FF4000;background-color:white;font-family: &quot;Example&quot;">>,
            proplists:get_value(style, ColorAttrs)),
        ?assertEqual(1, length([S || {style, S} <- ColorAttrs])),
        ?assertEqual(<<"rounded">>, proplists:get_value(class, ColorAttrs)),
        ?assertEqual(undefined, proplists:get_value(placeholder_color, ColorAttrs)),
        {ok, Both} = z_media_tag:attributes(medium(), [placeholder | ColorOpts], C),
        ?assertMatch(<<"background-color:#FF4000;background-image:url(", _/binary>>,
            proplists:get_value(style, Both)),
        ?assertEqual(1, length([S || {style, S} <- Both])),
        {ok, Disabled} = z_media_tag:attributes(medium(),
            [{placeholder_color, false} | ColorOpts], C),
        ?assertEqual(proplists:get_value(style, ColorOpts), proplists:get_value(style, Disabled)),
        lists:foreach(fun(M) ->
            {ok, Missing} = z_media_tag:attributes(M, ColorOpts, C),
            ?assertEqual(proplists:get_value(style, ColorOpts), proplists:get_value(style, Missing))
        end, [maps:remove(<<"placeholder_color">>, medium()),
              (medium())#{<<"placeholder_color">> => <<"red;background:url(evil)">>},
              (medium())#{<<"placeholder_source">> => <<"old.jpg">>}]),
        {ok, ColorHtml} = z_media_tag:tag(medium(), ColorOpts, C),
        ?assertNotEqual(nomatch, binary:match(ColorHtml, <<"&quot;Example&quot;">>)),
        ?assertEqual(nomatch, binary:match(ColorHtml, <<"&amp;quot;">>)),
        meck:expect(z_acl, rsc_visible, fun(_, _) -> false end),
        {ok, PrivateColor} = z_media_tag:attributes(medium(), ColorOpts, C),
        ?assertEqual(proplists:get_value(style, ColorOpts), proplists:get_value(style, PrivateColor)),
        {ok, Private} = z_media_tag:attributes(medium(), Opts, C),
        ?assertEqual(<<"background-image:none;color:red">>, proplists:get_value(style, Private))
    after lists:foreach(fun meck:unload/1, Modules) end.

queue_test() ->
    Modules = [m_media, z_pivot_rsc],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    try
        meck:expect(m_media, get, fun(_, _) -> maps:without(
            [<<"placeholder_source">>, <<"placeholder_version">>, <<"placeholder_data_url">>], medium()) end),
        meck:expect(z_pivot_rsc, insert_task_after_transaction,
            fun(0, z_media_placeholder, generate, Key, [123, <<"photo.jpg">>, 0], _) ->
                ?assert(is_binary(Key)), {ok, 1}
            end),
        C = #context{site = zotonic_core},
        ok = mod_base:observe_media_update_done(#media_update_done{
            id = 123, action = insert, pre_is_a = [], post_is_a = []}, C),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_task_after_transaction, '_')),
        meck:expect(m_media, get, fun(_, _) -> medium() end),
        ok = z_media_placeholder:queue(123, C),
        ok = mod_base:observe_media_update_done(#media_update_done{
            id = 123, action = delete, pre_is_a = [], post_is_a = []}, C),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_task_after_transaction, '_')),
        meck:expect(m_media, get, fun(_, _) -> (medium())#{<<"placeholder_version">> => 1} end),
        ok = z_media_placeholder:queue(123, C),
        ?assertEqual(2, meck:num_calls(z_pivot_rsc, insert_task_after_transaction, '_'))
    after lists:foreach(fun meck:unload/1, Modules) end.

%% Exercise the real sandboxed converter with only persistence and routing mocked.
worker_test_() -> {timeout, 60, fun worker/0}.
worker() ->
    {ok, _} = application:ensure_all_started(gproc),
    {ok, _} = application:ensure_all_started(erlexec),
    Installation = z_media_imagemagick:local(),
    Modules = [m_media, m_cafs, z_db, z_depcache, m_edge, jobs, z_exec, z_media_imagemagick],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    State = ets:new(placeholder_worker_test, [public, set]),
    File = z_tempfile:new(".ppm"),
    ColorFile = z_tempfile:new(".gif"),
    C = #context{site = zotonic_core},
    Initial = maps:without([<<"placeholder_source">>, <<"placeholder_version">>, <<"placeholder_data_url">>], medium()),
    ets:insert(State, {medium, Initial}),
    try
        ok = file:write_file(File, [<<"P3\n16 16\n255\n">>, lists:duplicate(256, <<"255 64 0\n">>)]),
        meck:expect(m_media, get, fun(123, _) -> ets:lookup_element(State, medium, 2) end),
        meck:expect(m_cafs, lookup, fun(_, _) -> {ok, <<"hash">>} end),
        meck:expect(m_cafs, with_local_file, fun(_, F, _) -> F(File) end),
        meck:expect(jobs, run, fun(media_preview_jobs, F) -> F() end),
        meck:expect(z_media_imagemagick, selected, fun() ->
            Installation
        end),
        meck:expect(z_exec, run, fun(Profile, Cmd, Options, _) -> z_exec:run_local(Profile, Cmd, Options) end),
        meck:expect(z_db, transaction, fun(F, Ctx) -> F(Ctx) end),
        meck:expect(z_db, qmap_props_row, fun(_, [123], _) ->
            case ets:lookup_element(State, medium, 2) of
                undefined -> {error, enoent};
                M -> {ok, M}
            end
        end),
        meck:expect(z_db, update, fun(medium, 123, Props, _) ->
            ets:insert(State, {medium, maps:merge(ets:lookup_element(State, medium, 2), Props)}),
            {ok, 1}
        end),
        meck:expect(z_depcache, flush, fun(_, _) -> ok end),
        meck:expect(m_edge, subjects, fun(_, depiction, _) -> [] end),
        ok = z_media_placeholder:generate(123, <<"photo.jpg">>, 0, C),
        M = ets:lookup_element(State, medium, 2),
        <<"data:image/gif;base64,", Encoded/binary>> = z_media_placeholder:data_url(M, <<"photo.jpg">>),
        <<"GIF", _:3/binary, W:16/little, H:16/little, Packed:8, _/binary>> = base64:decode(Encoded),
        ?assert(W =< 8 andalso H =< 8),
        ?assert((1 bsl ((Packed band 7) + 1)) =< 8),
        %% Quantization and alpha handling must not turn RGB into grayscale.
        ok = file:write_file(ColorFile, base64:decode(Encoded)),
        ?assertEqual({ok, <<"FF4000">>}, inspect_pixels(ColorFile, "%[hex:p{0,0}]")),
        ?assertEqual(<<"#FF4000">>, maps:get(<<"placeholder_color">>, M)),
        %% Replacement while the converter runs must not publish the old image.
        Changed = Initial#{<<"filename">> => <<"replacement.jpg">>},
        ets:insert(State, {medium, Initial}),
        meck:expect(z_exec, run, fun(Profile, Cmd, Options, _) ->
            Result = z_exec:run_local(Profile, Cmd, Options),
            ets:insert(State, {medium, Changed}),
            Result
        end),
        ok = z_media_placeholder:generate(123, <<"photo.jpg">>, 0, C),
        ?assertEqual(Changed, ets:lookup_element(State, medium, 2)),
        %% An RGBA source keeps a single transparent palette entry in the GIF.
        %% Four alpha levels also exercise the explicit 50% threshold.
        ets:insert(State, {medium, Initial}),
        ok = file:write_file(File, [
            <<"P7\nWIDTH 8\nHEIGHT 1\nDEPTH 4\nMAXVAL 255\nTUPLTYPE RGB_ALPHA\nENDHDR\n">>,
            <<255,0,0,0, 255,0,0,64, 255,0,0,192, 255,0,0,255,
              0,255,0,255, 0,0,255,255, 255,255,0,255, 0,255,255,255>>]),
        meck:expect(z_exec, run, fun(Profile, Cmd, Options, _) -> z_exec:run_local(Profile, Cmd, Options) end),
        ok = z_media_placeholder:generate(123, <<"photo.jpg">>, 0, C),
        <<"data:image/gif;base64,", AlphaEncoded/binary>> =
            z_media_placeholder:data_url(ets:lookup_element(State, medium, 2), <<"photo.jpg">>),
        ?assertEqual(<<"#808055">>, maps:get(<<"placeholder_color">>,
            ets:lookup_element(State, medium, 2))),
        AlphaGif = base64:decode(AlphaEncoded),
        <<"GIF", _:3/binary, 8:16/little, 1:16/little, AlphaPacked:8, _/binary>> = AlphaGif,
        ?assert((1 bsl ((AlphaPacked band 7) + 1)) =< 8),
        %% Graphic Control Extension: transparency flag and one palette index.
        ?assertMatch({match, _}, re:run(AlphaGif, <<33,249,4,"(.)..(.)",0>>, [dotall])),
        {match, [<<Flags>>, <<_Index>>]} = re:run(AlphaGif,
            <<33,249,4,"(.)..(.)",0>>, [dotall, {capture, [1,2], binary}]),
        ?assertEqual(1, Flags band 1),
        ok = file:write_file(File, AlphaGif),
        Inspect = unicode:characters_to_binary([maps:get(cmd, z_media_imagemagick:local()), " ",
            z_filelib:os_filename(z_convert:to_list(File)),
            " -format '%[fx:p{0,0}.a] %[fx:p{1,0}.a] %[fx:p{2,0}.a] %[fx:p{3,0}.a]' info:"]),
        ?assertEqual({ok, <<"0 0 1 1">>}, z_exec:run_local(imagemagick, Inspect,
            #{read => [File], max_size => 1024})),
        ?assertEqual({ok, <<"00FF00 0000FF">>},
            inspect_pixels(File, "%[hex:p{4,0}] %[hex:p{5,0}]")),
        %% Fully transparent input clears a previously stored color.
        ok = file:write_file(File, [
            <<"P7\nWIDTH 1\nHEIGHT 1\nDEPTH 4\nMAXVAL 255\nTUPLTYPE RGB_ALPHA\nENDHDR\n">>,
            <<255,0,0,0>>]),
        ok = z_media_placeholder:generate(123, <<"photo.jpg">>, 0, C),
        ?assertEqual(undefined, maps:get(<<"placeholder_color">>,
            ets:lookup_element(State, medium, 2))),
        %% Decoder failures still retry.
        meck:expect(z_exec, run, fun(_, _, _, _) -> {error, decoder_failed} end),
        ?assertEqual({delay, 60, [123, <<"photo.jpg">>, 1]}, z_media_placeholder:generate(123, <<"photo.jpg">>, 0, C)),
        ets:insert(State, {medium, undefined}),
        ok = z_media_placeholder:generate(123, <<"photo.jpg">>, 0, C)
    after
        file:delete(File), file:delete(ColorFile), ets:delete(State),
        lists:foreach(fun meck:unload/1, Modules)
    end.

%% Ignore alpha only for these RGB comparisons; opacity is checked separately.
inspect_pixels(File, Format) ->
    Cmd = unicode:characters_to_binary([maps:get(cmd, z_media_imagemagick:local()), " ",
        z_filelib:os_filename(z_convert:to_list(File)),
        " -alpha off -format ", z_filelib:os_filename(Format), " info:"]),
    z_exec:run_local(imagemagick, Cmd, #{read => [File], max_size => 1024}).

%% Real ImageMagick, CAFS and database lifecycle in the disposable test site.
lifecycle_test_() -> {timeout, 120, fun lifecycle/0}.
lifecycle() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    File = filename:join(code:priv_dir(zotonic_site_testsandbox), "files/archive/koe.jpg"),
    {ok, Id} = m_media:insert_file(File, C),
    try
        Filename = z_media_placeholder:source(m_media:get(Id, C)),
        ok = z_media_placeholder:generate(Id, Filename, 0, C),
        M = m_media:get(Id, C),
        <<"data:image/gif;base64,", Encoded/binary>> = z_media_placeholder:data_url(M, Filename),
        Data = base64:decode(Encoded),
        <<"GIF", _:3/binary, Width:16/little, Height:16/little, Packed:8, _/binary>> = Data,
        ?assert(Width =< 8 andalso Height =< 8),
        ?assert((1 bsl ((Packed band 7) + 1)) =< 8),
        ?assert(byte_size(Data) =< 512),
        ?assertMatch({match, _}, re:run(maps:get(<<"placeholder_color">>, M),
            <<"^#[0-9A-F]{6}$">>)),
        %% Obsolete tasks must not overwrite the current value or recreate deleted media.
        ok = z_media_placeholder:generate(Id, <<"old.jpg">>, 0, C),
        ?assertEqual(M, m_media:get(Id, C)),
        ok = m_rsc:delete(Id, C),
        ok = z_media_placeholder:generate(Id, Filename, 0, C),
        ?assertEqual(undefined, m_media:get(Id, C))
    after m_rsc:delete(Id, C) end.

medium() -> #{<<"id">> => 123, <<"mime">> => <<"image/jpeg">>,
    <<"filename">> => <<"photo.jpg">>, <<"width">> => 100, <<"height">> => 75,
    <<"placeholder_source">> => <<"photo.jpg">>, <<"placeholder_version">> => 3,
    <<"placeholder_color">> => <<"#FF4000">>,
    <<"placeholder_data_url">> => <<"data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7">>}.
