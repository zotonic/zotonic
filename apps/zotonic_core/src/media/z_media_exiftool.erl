%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Optional, read-only PDF metadata extraction through the media sandbox/runner.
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

-module(z_media_exiftool).
-export([local/0, available/0, available/1, strip_formats/0, read_pdf/2, decode/1]).

-spec local() -> map().
local() ->
    case os:find_executable("exiftool") of
        false -> #{available => false, strip_version => 1, strip_formats => []};
        Path ->
            Info = #{available => true, strip_version => 1, strip_formats => strip_formats()},
            Command = unicode:characters_to_binary([z_filelib:os_filename(Path), " -config '' -ver"]),
            case z_exec:run(Command, #{timeout => 5000, max_size => 1024}) of
                {ok, Output} ->
                    Version = z_string:trim(Output),
                    case re:run(Version, <<"^[0-9][0-9A-Za-z._-]{0,127}$">>, [{capture, none}]) of
                        match -> Info#{version => Version};
                        nomatch -> Info
                    end;
                {error, _} -> Info
            end
    end.

%% Upload availability checks must not spawn a separate version probe.
installed() -> os:find_executable("exiftool") =/= false.

-spec strip_formats() -> [binary()].
strip_formats() -> [<<"image/jpeg">>, <<"image/png">>, <<"image/gif">>].

-spec available(binary()) -> boolean().
available(Mime) ->
    Local = fun() -> lists:member(Mime, strip_formats()) andalso installed() end,
    case z_media_runner_pool:runners() of
        {ok, []} -> Local();
        {ok, _} ->
            Remote = case z_media_imagemagick:installations() of
                {ok, Installed} -> lists:any(fun
                    ({_, {ok, #{exiftool := Info}}}) -> lists:member(Mime, maps:get(strip_formats, Info, []));
                    (_) -> false
                end, Installed);
                _ -> false
            end,
            Remote orelse (z_config:get(media_runner_local_fallback, false) =:= true andalso Local());
        _ -> false
    end.

%% Older runners do not advertise ExifTool and must not receive these jobs.
-spec available() -> boolean().
available() ->
    case z_media_runner_pool:runners() of
        {ok, []} -> installed();
        {ok, _} ->
            Remote = case z_media_imagemagick:installations() of
                {ok, Installed} -> lists:any(fun
                    ({_, {ok, #{exiftool := #{available := true}}}}) -> true;
                    (_) -> false
                end, Installed);
                _ -> false
            end,
            Remote orelse (z_config:get(media_runner_local_fallback, false)
                andalso installed());
        _ -> false
    end.

-spec read_pdf(File, Context) -> map() when File :: file:filename_all(), Context :: z:context() | undefined.
read_pdf(File, Context) ->
    case available() of
        false -> #{};
        true ->
            %% Disable Perl configuration loading. Select document metadata only;
            %% never extract embedded images or modify the source document.
            Command = ["exiftool -config '' -j -G1 -s -b -PDF:all -XMP -- ",
                z_filelib:os_filename(filename:absname(File))],
            case z_exec:run(exiftool, Command, #{read => [filename:absname(File)]}, Context) of
                {ok, JSON} -> decode(JSON);
                {error, _} -> #{}
            end
    end.

%% @doc Decode bounded tool output. Retain at most 64 KiB of native text and XMP
%% combined. Oversized XML is omitted whole; native text is UTF-8 truncated.
-spec decode(binary()) -> map().
decode(JSON) when byte_size(JSON) =< 1024 * 1024 ->
    try
        case z_json:decode(JSON) of
            [Tags] when is_map(Tags) -> metadata(Tags);
            _ -> #{}
        end
    catch _:_ -> #{} end;
decode(_) -> #{}.

metadata(Tags) ->
    {PDF, Budget} = lists:foldl(fun
        ({<<"PDF:", Key/binary>>, Value}, {Acc, Left}) when Left > byte_size(Key) ->
            Text = text(Value),
            Kept = truncate(Text, Left - byte_size(Key)),
            case Kept of
                <<>> -> {Acc, Left};
                _ -> {Acc#{Key => Kept}, Left - byte_size(Key) - byte_size(Kept)}
            end;
        (_, Acc) -> Acc
    end, {#{}, 65536}, lists:sort(maps:to_list(Tags))),
    XML = case maps:get(<<"XMP:XMP">>, Tags, <<>>) of
        <<"base64:", Encoded/binary>> -> base64:decode(Encoded);
        Bin when is_binary(Bin) -> Bin;
        _ -> <<>>
    end,
    XMP = case byte_size(XML) =< Budget of
        true -> z_media_metadata:from_xmp(XML);
        false -> #{}
    end,
    Native = lists:foldl(fun({From, To}, Acc) ->
        case maps:get(From, PDF, <<>>) of
            <<>> -> Acc;
            Value -> Acc#{To => Value}
        end
    end, #{}, [{<<"Title">>, <<"document_name">>},
        {<<"Subject">>, <<"image_description">>}, {<<"Author">>, <<"artist">>},
        {<<"Creator">>, <<"software">>}, {<<"Keywords">>, <<"keywords">>}]),
    Exif = maps:merge(Native, maps:get(<<"exif">>, XMP, #{})),
    maps:filter(fun(_, V) -> V =/= #{} end, XMP#{<<"pdf">> => PDF, <<"exif">> => Exif}).

text(V) when is_binary(V) -> V;
text(V) when is_integer(V); is_float(V) -> z_convert:to_binary(V);
text(_) -> <<>>.

truncate(Text, Limit) ->
    Prefix = binary:part(Text, 0, min(byte_size(Text), Limit)),
    case unicode:characters_to_binary(Prefix) of
        Bin when is_binary(Bin) -> Bin;
        {_, Valid, _} -> Valid
    end.
