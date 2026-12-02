%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for image metadata stripping and output validation.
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

-module(z_media_strip_check_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

same_file_test() ->
    File = z_tempfile:new(".jpg"),
    ok = file:write_file(File, <<"original">>),
    try
        ?assertEqual({error, metadata_strip_failed}, z_media_metadata_strip:strip(
            z_convert:to_list(File), z_convert:to_binary(File), <<"image/jpeg">>, #context{})),
        ?assertEqual({ok, <<"original">>}, file:read_file(File))
    after file:delete(File) end.

same_inode_test() ->
    File = z_tempfile:new(".jpg"),
    Alias = z_tempfile:new(".jpg"),
    ok = file:write_file(File, <<"original">>),
    ok = file:make_link(File, Alias),
    try
        ?assertEqual({error, metadata_strip_failed},
            z_media_metadata_strip:strip(File, Alias, <<"image/jpeg">>, #context{})),
        ?assertEqual({ok, <<"original">>}, file:read_file(File)),
        ?assertEqual({ok, <<"original">>}, file:read_file(Alias))
    after file:delete(Alias), file:delete(File) end.

fixtures_test() ->
    lists:foreach(fun({Ext, Mime}) ->
        ?assertEqual(ok, z_media_strip_check:verify(fixture("source", Ext), fixture("clean", Ext), Mime)),
        ?assertEqual({error, invalid_stripped_image}, z_media_strip_check:verify(fixture("source", Ext), fixture("source", Ext), Mime))
    end, formats()).

residual_and_changed_payload_test() ->
    File = z_tempfile:new(".jpg"),
    {ok, JPEG} = file:read_file(fixture("clean", "jpg")),
    <<255,216,Rest/binary>> = JPEG,
    ok = file:write_file(File, <<255,216,255,254,0,8,"secret",Rest/binary>>),
    ?assertEqual({error, invalid_stripped_image}, z_media_strip_check:verify(fixture("source", "jpg"), File, <<"image/jpeg">>)),
    ok = file:write_file(File, <<JPEG/binary,"secret trailer">>),
    ?assertEqual({error, invalid_image}, z_media_strip_check:inspect(File, <<"image/jpeg">>, true)),
    %% One changed compressed byte must invalidate a stripped result.
    Size = byte_size(JPEG)-4,
    <<Head:Size/binary,B,End/binary>> = JPEG,
    ok = file:write_file(File, <<Head/binary,(B bxor 1),End/binary>>),
    ?assertEqual({error, invalid_stripped_image}, z_media_strip_check:verify(fixture("source", "jpg"), File, <<"image/jpeg">>)),
    file:delete(File).

truncated_test() ->
    File = z_tempfile:new(),
    lists:foreach(fun({Ext,Mime}) ->
        {ok, B} = file:read_file(fixture("clean", Ext)),
        ok = file:write_file(File, binary:part(B,0,byte_size(B)-4)),
        ?assertEqual({error,invalid_image},z_media_strip_check:inspect(File,Mime,true))
    end, formats()),
    file:delete(File).

%% Opt-in exercises actual local sandbox and remote wire protocol with ExifTool.
sandbox_strip_test_() ->
    case os:getenv("ZOTONIC_EXIFTOOL_TESTS") of
        "1" -> {timeout, 60, [fun sandbox_strip/0, fun sandbox_png_pixel_dimensions/0]};
        _ -> []
    end.

sandbox_strip() ->
    application:ensure_all_started(gproc),
    application:ensure_all_started(erlexec),
    lists:foreach(fun({Ext,Mime}) ->
        Input = fixture("source",Ext),
        Output = z_tempfile:new("."++Ext),
        {ok, Before} = file:read_file(Input),
        ok = z_media_metadata_strip:strip(Input,Output,Mime,#context{}),
        ?assertEqual(ok,z_media_strip_check:verify(Input,Output,Mime)),
        ?assertEqual({ok,Before},file:read_file(Input)),
        file:delete(Output),
        %% The runner receives uploaded input and returns a new file, never an in-place mutation.
        Preserve = case Ext of
            "jpg" -> " -tagsFromFile @ -ColorSpaceTags -IFD0:Orientation -IFD0:XResolution -IFD0:YResolution -IFD0:ResolutionUnit -JFIF:XResolution -JFIF:YResolution -JFIF:ResolutionUnit";
            "png" -> " --ICC_Profile:all --PNG-pHYs:all";
            _ -> " --ICC_Profile:all"
        end,
        Command = ["exiftool -config '' -q -all=",Preserve," -o - -- ",z_filelib:os_filename(Input)," > ",z_filelib:os_filename(Output)],
        Options = #{read => [Input],write => [Output]},
        {ok,Job} = z_media_runner_protocol:pack(exiftool_strip,Command,Options),
        Saved = z_tempfile:new(),
        Result = z_media_runner_protocol:execute(Job,fun(_) -> {ok,{file,Input}} end,
            fun(F,Meta) -> {ok,_}=file:copy(F,Saved),Meta end),
        {ok,_} = z_media_runner_protocol:unpack(Result,Options,fun(_,Temp,_) ->
            {ok,_}=file:copy(Saved,Temp),z_media_runner_protocol:hash_file(Temp)
        end),
        ?assertEqual(ok,z_media_strip_check:verify(Input,Output,Mime)),
        file:delete(Output),file:delete(Saved)
    end,formats()).

%% ExifTool removes pHYs with -all= unless it is explicitly retained.
%% Unequal pixel dimensions also define the image's display aspect ratio.
sandbox_png_pixel_dimensions() ->
    {ok, PNG} = file:read_file(fixture("source", "png")),
    <<Header:33/binary, Rest/binary>> = PNG,
    Chunk = <<"pHYs", 3000:32, 1500:32, 1>>,
    Input = z_tempfile:new(".png"),
    Output = z_tempfile:new(".png"),
    Before = <<Header/binary, 9:32, Chunk/binary, (erlang:crc32(Chunk)):32, Rest/binary>>,
    ok = file:write_file(Input, Before),
    try
        ?assertEqual(ok, z_media_metadata_strip:strip(Input, Output, <<"image/png">>, #context{})),
        ?assertEqual(ok, z_media_strip_check:verify(Input, Output, <<"image/png">>)),
        ?assertEqual({ok, Before}, file:read_file(Input))
    after
        file:delete(Input),
        file:delete(Output)
    end.

formats() -> [{"jpg",<<"image/jpeg">>},{"png",<<"image/png">>},{"gif",<<"image/gif">>}].
fixture(Name,Ext) -> filename:absname("apps/zotonic_core/test/data/privacy/"++Name++"."++Ext).
