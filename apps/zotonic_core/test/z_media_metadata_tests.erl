%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for JPEG, PNG and GIF metadata extraction.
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

-module(z_media_metadata_tests).
-include_lib("eunit/include/eunit.hrl").
-export([identify_metadata/0]).

%% Exercise the public identification path without requiring external tools or
%% sharing mocks with the running integration-test site.
identification_test_() ->
    {timeout, 30, fun() ->
        {ok, Peer, _} = peer:start_link(#{connection => standard_io,
            args => ["-pa" | code:get_path()]}),
        try
            ok = peer:call(Peer, ?MODULE, identify_metadata, [], 30000)
        after
            peer:stop(Peer)
        end
    end}.

identify_metadata() ->
    ok = meck:new(z_exec, [passthrough, no_link]),
    ok = meck:new(z_media_imagemagick, [passthrough, no_link]),
    try
        meck:expect(z_media_imagemagick, selected, fun() ->
            #{identify => "identify", major => 7, tool => magick}
        end),
        meck:expect(z_exec, run, fun(_, _) -> {ok, <<"image/jpeg">>} end),
        meck:expect(z_exec, run, fun(imagemagick, _, #{read := [File]}, undefined) ->
            {ok, Bytes} = file:read_file(File),
            Format = case Bytes of
                <<137, "PNG", _/binary>> -> "PNG";
                <<"GIF", _/binary>> -> "GIF";
                _ -> "JPEG"
            end,
            {ok, iolist_to_binary([File, " ", Format, " 2x3 2x3+0+0 8-bit sRGB"])}
        end),
        with_file(jpeg([segment(16#fe, <<"Upload comment">>)]), fun(File) ->
            {ok, Props} = z_media_identify:identify_file_direct(File, File),
            ?assertEqual([<<"Upload comment">>], maps:get(<<"comments">>, Props)),
            ?assertEqual(2, maps:get(<<"width">>, Props)),
            ?assertEqual(3, maps:get(<<"height">>, Props)),
            ?assertEqual(1, maps:get(<<"orientation">>, Props)),
            ?assertEqual(#{}, maps:get(<<"exif">>, Props))
        end),
        with_file(jpeg([segment(16#fe, <<"Before EXIF">>), exif(little)]), fun(File) ->
            {ok, Props} = z_media_identify:identify_file_direct(File, File),
            ?assertEqual(3, maps:get(<<"orientation">>, Props)),
            ?assertEqual({ratio, 300, 1}, maps:get(<<"x_resolution">>, maps:get(<<"exif">>, Props)))
        end),
        <<_:4/binary, "Exif", 0, 0, TIFF/binary>> = exif(little),
        lists:foreach(fun({Bytes, Mime}) ->
            with_file(Bytes, fun(File) ->
                {ok, Props} = z_media_identify:identify_file_direct(File, File),
                ?assertEqual(Mime, maps:get(<<"mime">>, Props)),
                ?assertEqual([<<"comment">>], maps:get(<<"comments">>, Props)),
                ?assertEqual(1, maps:get(<<"orientation">>, Props))
            end)
        end, [
            {png([png_chunk(<<"eXIf">>, TIFF), png_chunk(<<"tEXt">>, <<"Comment", 0, "comment">>)]), <<"image/png">>},
            {<<"GIF89a", 1:16/little, 1:16/little, 0, 0, 0,
                16#21, 16#fe, 7, "comment", 0, 16#3b>>, <<"image/gif">>}
        ])
    after
        meck:unload(z_media_imagemagick),
        meck:unload(z_exec)
    end.

exif_discovery_test() ->
    lists:foreach(fun(Endian) ->
        #{<<"exif">> := Exif, <<"xmp">> := [_], <<"comments">> := [<<"before">>]} = read(jpeg([
            segment(16#e0, <<"JFIF", 0>>),
            xmp(<<"<metadata>example</metadata>">>),
            segment(16#fe, <<"before">>),
            %% Put EXIF beyond the old file reader's 64 KiB window.
            segment(16#e2, binary:copy(<<0>>, 65533)),
            exif(Endian)
        ])),
        ?assertEqual(#{<<"orientation">> => <<"Bottom-right">>,
            <<"x_resolution">> => {ratio, 300, 1}}, Exif)
    end, [little, big]).

malformed_exif_test() ->
    Bad = segment(16#e1, <<"Exif", 0, 0, "II", 42:16/little, 100000:32/little>>),
    ?assertEqual(#{<<"comments">> => [<<"after">>]},
        read(jpeg([Bad, segment(16#fe, <<"after">>)]))),
    #{<<"exif">> := Exif} = read(jpeg([Bad, exif(little), exif(big)])),
    ?assertEqual(<<"Bottom-right">>, maps:get(<<"orientation">>, Exif)).

comments_and_iptc_test() ->
    IPTC = iolist_to_binary([
        dataset(1, 90, <<27, "%G">>),
        dataset(2, 25, <<"first">>),
        dataset(2, 25, <<"second">>),
        dataset(2, 80, <<"Photographer">>),
        dataset(2, 202, <<"preview bytes">>)
    ]),
    File = jpeg([
        segment(16#fe, <<"A comment">>),
        segment(16#ed, <<"Photoshop 3.0", 0,
            (resource(16#040c, <<"thumbnail">>))/binary,
            (resource(16#0404, IPTC))/binary>>),
        segment(16#fe, <<"Another comment">>)
    ]),
    ?assertEqual(#{
        <<"iptc">> => #{
            <<"1:90">> => [<<27, "%G">>],
            <<"2:25">> => [<<"first">>, <<"second">>],
            <<"2:80">> => [<<"Photographer">>]
        },
        <<"comments">> => [<<"A comment">>, <<"Another comment">>]
    }, read(File)).

xmp_test() ->
    XML = <<"<?xpacket begin=''?><x:xmpmeta xmlns:x='adobe:ns:meta/'>"
        "<rdf:RDF xmlns:rdf='http://www.w3.org/1999/02/22-rdf-syntax-ns#'>"
        "<rdf:Description xmlns:dc='http://purl.org/dc/elements/1.1/' "
        "xmlns:photo='http://ns.adobe.com/xap/1.0/' dc:format='image/jpeg'>"
        "<dc:title><rdf:Alt><rdf:li xml:lang='x-default'>A &amp; B</rdf:li>"
        "<rdf:li xml:lang='nl'>Titel</rdf:li></rdf:Alt></dc:title>"
        "<photo:Thumbnails><rdf:Alt><rdf:li>SECRET PREVIEW</rdf:li></rdf:Alt></photo:Thumbnails>"
        "</rdf:Description></rdf:RDF></x:xmpmeta><?xpacket end='w'?>">>,
    #{<<"xmp">> := [Tree]} = read(jpeg([xmp(XML)])),
    [RDF] = maps:get(<<"children">>, Tree),
    [Description] = maps:get(<<"children">>, RDF),
    ?assertEqual(<<"image/jpeg">>, maps:get(<<"dc:format">>, maps:get(<<"attributes">>, Description))),
    [Title] = maps:get(<<"children">>, Description),
    [Alt] = maps:get(<<"children">>, Title),
    [English, Dutch] = maps:get(<<"children">>, Alt),
    ?assertEqual([<<"A & B">>], maps:get(<<"children">>, English)),
    ?assertEqual([<<"Titel">>], maps:get(<<"children">>, Dutch)),
    ?assertEqual(<<"x-default">>, maps:get(<<"xml:lang">>, maps:get(<<"attributes">>, English))).

rights_and_keywords_xmp_test() ->
    XML = <<"<x:xmpmeta xmlns:x='adobe:ns:meta/' xmlns:r='http://www.w3.org/1999/02/22-rdf-syntax-ns#' "
        "xmlns:dc='http://purl.org/dc/elements/1.1/' xmlns:p='http://ns.adobe.com/photoshop/1.0/' "
        "xmlns:cc='http://creativecommons.org/ns#' xmlns:rights='http://ns.adobe.com/xap/1.0/rights/' "
        "p:Credit='Photo agency' p:Source='Archive 123'>"
        "<dc:subject><r:Bag><r:li>Nature</r:li><r:li>Birds</r:li></r:Bag></dc:subject>"
        "<cc:license r:resource='https://creativecommons.org/licenses/by/4.0/'/>"
        "<cc:attributionURL r:resource='https://example.com/archive/123'/>"
        "<rights:UsageTerms><r:Alt><r:li xml:lang='x-default'>Credit required</r:li></r:Alt></rights:UsageTerms>"
        "<rights:WebStatement>https://example.com/rights</rights:WebStatement>"
        "</x:xmpmeta>">>,
    #{<<"exif">> := E} = read(jpeg([xmp(XML)])),
    ?assertEqual([<<"Nature">>, <<"Birds">>], maps:get(<<"keywords">>, E)),
    ?assertEqual(<<"Photo agency">>, maps:get(<<"credit">>, E)),
    ?assertEqual(<<"Archive 123">>, maps:get(<<"source">>, E)),
    ?assertEqual(<<"https://creativecommons.org/licenses/by/4.0/">>, maps:get(<<"license">>, E)),
    ?assertEqual(<<"https://example.com/archive/123">>, maps:get(<<"source_url">>, E)),
    ?assertEqual(<<"Credit required">>, maps:get(<<"usage_terms">>, E)),
    ?assertEqual(<<"https://example.com/rights">>, maps:get(<<"rights_web_statement">>, E)),
    #{<<"exif">> := PNG} = read(png([png_chunk(<<"tEXt">>, <<"Keywords", 0, "Nature; Birds">>),
        png_chunk(<<"tEXt">>, <<"Source", 0, "Archive">>)])),
    ?assertEqual(<<"Nature; Birds">>, maps:get(<<"keywords">>, PNG)),
    ?assertEqual(<<"Archive">>, maps:get(<<"source">>, PNG)).

extended_xmp_test() ->
    XML = <<"<x:xmpmeta xmlns:x='adobe:ns:meta/'><value>extended</value></x:xmpmeta>">>,
    <<First:20/binary, Second/binary>> = XML,
    Size = byte_size(XML),
    %% Chunks can arrive out of order, and must be complete and contiguous.
    #{<<"xmp">> := [_]} = read(jpeg([extension(Size, 20, Second), extension(Size, 0, First)])),
    ?assertEqual(#{}, read(jpeg([extension(Size, 20, Second)]))),
    ?assertEqual(#{}, read(jpeg([extension(Size, 0, First), extension(Size, 19, Second)]))).

malformed_and_non_jpeg_test() ->
    ?assertEqual(#{}, read(<<"Not a JPEG">>)),
    ?assertEqual(#{}, read(<<16#ff, 16#d8, 16#ff, 16#ed, 0, 1>>)),
    ?assertEqual(#{}, read(<<16#ff, 16#d8, 16#ff, 16#ed, 0, 20, "short">>)),
    ?assertEqual(#{}, read(jpeg([xmp(<<"<!DOCTYPE x [<!ENTITY x SYSTEM 'file:///etc/passwd'>]><x>&x;</x>">>)]))),
    ?assertEqual(#{}, read(jpeg([xmp(<<"not XML">>)]))),
    ?assertEqual(#{<<"comments">> => [<<"valid">>]}, read(jpeg([
        segment(16#ed, <<"Photoshop 3.0", 0, "8BIM", 16#0404:16, 200>>),
        segment(16#fe, <<"valid">>)
    ]))).

scan_boundary_and_color_profile_test() ->
    %% ICC bytes are ignored, and COM-looking bytes in compressed pixels are not read.
    Header = jpeg([segment(16#e2, <<"ICC_PROFILE", 0, 1, 1, "color profile">>)]),
    ?assertEqual(#{}, read(<<Header/binary, (segment(16#fe, <<"pixels">>))/binary>>)).

header_limit_test() ->
    Large = segment(16#e2, binary:copy(<<0>>, 65533)),
    ?assertEqual(#{}, read(jpeg([lists:duplicate(129, Large), segment(16#fe, <<"too late">>)]))).

empty_segment_test() ->
    ?assertEqual(#{<<"comments">> => [<<>>, <<"comment">>]}, read(jpeg([
        segment(16#e0, <<>>), segment(16#fe, <<>>), segment(16#fe, <<"comment">>)
    ]))).

extended_iptc_length_test() ->
    Data = <<16#1c, 2, 120, 16#8004:16, 5:32, "hello">>,
    ?assertEqual(#{<<"iptc">> => #{<<"2:120">> => [<<"hello">>]}},
        read(jpeg([segment(16#ed, <<"Photoshop 3.0", 0, (resource(16#0404, Data))/binary>>)]))).

png_text_test() ->
    Image = png([
        png_chunk(<<"tEXt">>, <<"Author", 0, "Ren", 233>>),
        png_chunk(<<"tEXt">>, <<"Title", 0, "A title">>),
        png_chunk(<<"tEXt">>, <<"Description", 0, "A description">>),
        png_chunk(<<"zTXt">>, <<"Software", 0, 0, (zlib:compress(<<"Editor">>))/binary>>),
        png_chunk(<<"IDAT">>, <<"pixels are skipped">>),
        png_chunk(<<"tEXt">>, <<"Comment", 0, "after pixels">>),
        png_chunk(<<"iTXt">>, <<"Comment", 0, 1, 0, "nl", 0, "Opmerking", 0,
            (zlib:compress(<<"Tweede opmerking">>))/binary>>),
        png_chunk(<<"iTXt">>, <<"Description", 0, 0, 0, "en", 0, 0, "Another description">>),
        png_chunk(<<"tEXt">>, <<"Creation Time", 0, "not a date">>),
        png_chunk(<<"tIME">>, <<2026:16, 12, 1, 12, 34, 56>>)
    ]),
    #{<<"exif">> := Exif, <<"comments">> := Comments, <<"png_text">> := Texts} = read(Image),
    ?assertEqual(<<"René"/utf8>>, maps:get(<<"artist">>, Exif)),
    ?assertEqual(<<"A title">>, maps:get(<<"document_name">>, Exif)),
    ?assertEqual(<<"A description">>, maps:get(<<"image_description">>, Exif)),
    ?assertEqual(<<"Editor">>, maps:get(<<"software">>, Exif)),
    ?assertEqual(<<"2026:12:01 12:34:56">>, maps:get(<<"date_time">>, Exif)),
    ?assertEqual(false, maps:is_key(<<"date_time_original">>, Exif)),
    ?assertEqual([<<"after pixels">>, <<"Tweede opmerking">>], Comments),
    [_, #{<<"language">> := <<"nl">>, <<"translated_keyword">> := <<"Opmerking">>}] = maps:get(<<"Comment">>, Texts).

png_exif_and_xmp_test() ->
    <<_:4/binary, "Exif", 0, 0, TIFF/binary>> = exif(little),
    #{<<"exif">> := Exif, <<"xmp">> := [_]} = read(png([
        png_chunk(<<"eXIf">>, TIFF),
        png_chunk(<<"iTXt">>, <<"XML:com.adobe.xmp", 0, 0, 0, 0, 0, (descriptive_xmp())/binary>>),
        png_chunk(<<"tEXt">>, <<"Author", 0, "PNG author">>)
    ])),
    ?assertEqual(<<"Bottom-right">>, maps:get(<<"orientation">>, Exif)),
    ?assertEqual({ratio, 300, 1}, maps:get(<<"x_resolution">>, Exif)),
    ?assertEqual(<<"PNG author">>, maps:get(<<"artist">>, Exif)),
    ?assertEqual(<<"Default description">>, maps:get(<<"image_description">>, Exif)).

png_exif_precedence_test() ->
    TIFF = <<"II", 42:16/little, 8:32/little, 1:16/little,
        16#013b:16/little, 2:16/little, 5:32/little, 26:32/little, 0:32, "EXIF", 0>>,
    Text = png_chunk(<<"tEXt">>, <<"Author", 0, "PNG author">>),
    Native = png_chunk(<<"eXIf">>, TIFF),
    lists:foreach(fun(Chunks) ->
        #{<<"exif">> := #{<<"artist">> := Artist}} = read(png(Chunks)),
        ?assertEqual(<<"EXIF">>, Artist)
    end, [[Text, Native], [Native, Text]]).

png_invalid_text_test() ->
    BadCRC = <<4:32, "tEXt", "A", 0, "BC", 0:32>>,
    #{<<"comments">> := [<<"valid">>]} = read(png([
        BadCRC,
        png_chunk(<<"zTXt">>, <<"Comment", 0, 0, "bad zlib">>),
        png_chunk(<<"iTXt">>, <<"Comment", 0, 1, 1, 0, 0, "bad method">>),
        png_chunk(<<"iTXt">>, <<"Comment", 0, 0, 0, 0, 0, 255>>),
        png_chunk(<<"tIME">>, <<2026:16, 2, 31, 1, 2, 3>>),
        png_chunk(<<"tEXt">>, <<"Comment", 0, "valid">>)
    ])).

png_inflate_limit_test() ->
    Bomb = zlib:compress(binary:copy(<<"a">>, 8 * 1024 * 1024 + 1)),
    #{<<"comments">> := [Stored]} = read(png([png_chunk(<<"zTXt">>, <<"Comment", 0, 0, Bomb/binary>>)])),
    ?assertEqual(binary:copy(<<"a">>, 65536 - byte_size(<<"Comment">>)), Stored).

png_text_truncation_test() ->
    Text = binary:copy(<<"€"/utf8>>, 30000),
    lists:foreach(fun({Flag, Data}) ->
        #{<<"comments">> := [Stored], <<"png_text">> := Texts} = read(png([
            png_chunk(<<"iTXt">>, <<"Comment", 0, Flag, 0, 0, 0, Data/binary>>)
        ])),
        ?assertEqual(65529, byte_size(Stored)),
        ?assert(is_list(unicode:characters_to_list(Stored))),
        [#{<<"text">> := Stored}] = maps:get(<<"Comment">>, Texts)
    end, [{0, Text}, {1, zlib:compress(Text)}]).

png_aggregate_text_limit_test() ->
    #{<<"comments">> := [First, Second], <<"png_text">> := Texts} = read(png([
        png_chunk(<<"tEXt">>, <<"Comment", 0, (binary:copy(<<"a">>, 40000))/binary>>),
        png_chunk(<<"zTXt">>, <<"Comment", 0, 0, (zlib:compress(binary:copy(<<"b">>, 40000)))/binary>>),
        png_chunk(<<"tEXt">>, <<"Author", 0, "omitted">>)
    ])),
    ?assertEqual(65536 - 14, byte_size(First) + byte_size(Second)),
    ?assertEqual(false, maps:is_key(<<"Author">>, Texts)).

png_latin1_text_limit_test() ->
    #{<<"comments">> := [Stored]} = read(png([
        png_chunk(<<"tEXt">>, <<"Comment", 0, (binary:copy(<<233>>, 65536))/binary>>)
    ])),
    ?assertEqual(65528, byte_size(Stored)),
    ?assertEqual(binary:copy(<<"é"/utf8>>, 32764), Stored).

png_oversized_xmp_test() ->
    XML = <<"<x>", (binary:copy(<<"a">>, 65536))/binary, "</x>">>,
    lists:foreach(fun({Flag, Data}) ->
        ?assertEqual(#{}, read(png([
            png_chunk(<<"iTXt">>, <<"XML:com.adobe.xmp", 0, Flag, 0, 0, 0, Data/binary>>)
        ])))
    end, [{0, XML}, {1, zlib:compress(XML)}]).

gif_comments_test() ->
    %% Global and local palettes, a graphic control extension, image data and
    %% comments after the frame. Pixel bytes resemble extension markers.
    Image = <<"GIF89a", 1:16/little, 1:16/little, 128, 0, 0, 0:48,
        16#21, 16#f9, 4, 0:32, 0,
        16#21, 16#fe, 3, "one", 3, "two", 0,
        16#2c, 0:32, 1:16/little, 1:16/little, 128, 0:48,
        2, 4, 16#21, 16#fe, 0, 255, 0,
        16#21, 16#fe, 5, "after", 0, 16#3b>>,
    ?assertEqual(#{<<"comments">> => [<<"onetwo">>, <<"after">>]}, read(Image)).

gif_xmp_test() ->
    Trailer = list_to_binary([1 | lists:seq(255, 0, -1)]),
    Image = <<"GIF89a", 1:16/little, 1:16/little, 0, 0, 0,
        16#21, 16#ff, 11, "XMP DataXMP", (descriptive_xmp())/binary, Trailer/binary, 0,
        16#21, 16#fe, 5, "after", 0, 16#3b>>,
    #{<<"exif">> := Exif, <<"xmp">> := [_], <<"comments">> := [<<"after">>]} = read(Image),
    ?assertEqual(<<"Creator">>, maps:get(<<"artist">>, Exif)),
    ?assertEqual(<<"Default description">>, maps:get(<<"image_description">>, Exif)),
    ?assertEqual(<<"Editor">>, maps:get(<<"software">>, Exif)).

gif_truncated_test() ->
    ?assertEqual(#{}, read(<<"GIF89a", 1:16/little, 1:16/little, 0, 0, 0,
        16#21, 16#fe, 10, "short">>)),
    ?assertEqual(#{}, read(<<"GIF87a", 1:16/little, 1:16/little, 0, 0, 0, 16#3b>>)).

jpeg_aggregate_text_limit_test() ->
    Text = binary:copy(<<"é"/utf8>>, 25000),
    #{<<"comments">> := Comments} = read(jpeg([
        segment(16#fe, Text), segment(16#fe, Text), xmp(descriptive_xmp())
    ])),
    ?assertEqual(65534, lists:sum([byte_size(C) || C <- Comments])),
    ?assert(lists:all(fun(C) -> is_binary(unicode:characters_to_binary(C)) end, Comments)),
    ?assertNot(maps:is_key(<<"xmp">>, read(jpeg([
        segment(16#fe, Text), segment(16#fe, Text), xmp(descriptive_xmp())
    ])))).

iptc_aggregate_text_limit_test() ->
    Data = resource(16#0404, dataset(2, 120, binary:copy(<<"é"/utf8>>, 25000))),
    Segment = segment(16#ed, <<"Photoshop 3.0", 0, Data/binary>>),
    #{<<"iptc">> := #{<<"2:120">> := Values}} = read(jpeg([Segment, Segment])),
    ?assert(lists:sum([byte_size(V) + 5 || V <- Values]) =< 65536),
    ?assert(lists:all(fun(V) -> is_binary(unicode:characters_to_binary(V)) end, Values)).

gif_text_limit_test() ->
    Blocks = binary:copy(<<255, (binary:copy(<<"a">>, 255))/binary>>, 400),
    Image = <<"GIF89a", 1:16/little, 1:16/little, 0, 0, 0,
        16#21, 16#fe, Blocks/binary, 0, 16#3b>>,
    #{<<"comments">> := [Comment]} = read(Image),
    ?assertEqual(65535, byte_size(Comment)).

oversized_extended_xmp_test() ->
    XML = <<"<x>", (binary:copy(<<"a">>, 70000))/binary, "</x>">>,
    <<First:40000/binary, Second/binary>> = XML,
    ?assertEqual(#{}, read(jpeg([
        extension(byte_size(XML), 0, First), extension(byte_size(XML), 40000, Second)
    ]))).

png(Chunks) -> iolist_to_binary([<<137, "PNG", 13, 10, 26, 10>>, Chunks, png_chunk(<<"IEND">>, <<>>)]).
png_chunk(Type, Data) ->
    <<(byte_size(Data)):32, Type/binary, Data/binary, (erlang:crc32(<<Type/binary, Data/binary>>)):32>>.

descriptive_xmp() ->
    <<"<x:xmpmeta xmlns:x='adobe:ns:meta/'><rdf:RDF xmlns:rdf='http://www.w3.org/1999/02/22-rdf-syntax-ns#'>"
      "<rdf:Description xmlns:dc='http://purl.org/dc/elements/1.1/' xmlns:xmp='http://ns.adobe.com/xap/1.0/' xmp:CreatorTool='Editor'>"
      "<dc:creator><rdf:Seq><rdf:li>Creator</rdf:li></rdf:Seq></dc:creator>"
      "<dc:description><rdf:Alt><rdf:li xml:lang='nl'>Beschrijving</rdf:li>"
      "<rdf:li xml:lang='x-default'>Default description</rdf:li></rdf:Alt></dc:description>"
      "</rdf:Description></rdf:RDF></x:xmpmeta>">>.

read(Data) ->
    with_file(Data, fun z_media_metadata:read/1).

with_file(Data, Fun) ->
    File = filename:join("/tmp", "z_media_metadata_" ++ integer_to_list(erlang:unique_integer([positive, monotonic])) ++ ".jpg"),
    ok = file:write_file(File, Data),
    try
        Result = Fun(File),
        ?assertEqual({ok, Data}, file:read_file(File)),
        Result
    after
        file:delete(File)
    end.

jpeg(Segments) -> iolist_to_binary([<<16#ff, 16#d8>>, Segments, <<16#ff, 16#da>>]).
%% IFD0: orientation SHORT, XResolution RATIONAL at TIFF offset 50, and
%% an all-zero ASCII field which the existing EXIF normalization omits.
exif(little) ->
    segment(16#e1, <<"Exif", 0, 0, "II", 42:16/little, 8:32/little,
        3:16/little,
        16#0112:16/little, 3:16/little, 1:32/little, 3:16/little, 0:16,
        16#011a:16/little, 5:16/little, 1:32/little, 50:32/little,
        16#010e:16/little, 2:16/little, 4:32/little, 0:32,
        0:32, 300:32/little, 1:32/little>>);
exif(big) ->
    segment(16#e1, <<"Exif", 0, 0, "MM", 42:16, 8:32,
        3:16,
        16#0112:16, 3:16, 1:32, 3:16, 0:16,
        16#011a:16, 5:16, 1:32, 50:32,
        16#010e:16, 2:16, 4:32, 0:32,
        0:32, 300:32, 1:32>>).
segment(Marker, Data) -> <<16#ff, Marker, (byte_size(Data) + 2):16, Data/binary>>.
dataset(Record, Dataset, Data) when byte_size(Data) < 32768 ->
    <<16#1c, Record, Dataset, (byte_size(Data)):16, Data/binary>>;
dataset(Record, Dataset, Data) ->
    <<16#1c, Record, Dataset, 16#8004:16, (byte_size(Data)):32, Data/binary>>.
resource(Id, Data) -> <<"8BIM", Id:16, 0, 0, (byte_size(Data)):32, Data/binary, 0:((byte_size(Data) rem 2) * 8)>>.
xmp(XML) -> segment(16#e1, <<"http://ns.adobe.com/xap/1.0/", 0, XML/binary>>).
extension(Size, Offset, Data) ->
    segment(16#e1, <<"http://ns.adobe.com/xmp/extension/", 0, "0123456789ABCDEF0123456789ABCDEF", Size:32, Offset:32, Data/binary>>).
