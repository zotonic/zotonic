%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Read descriptive metadata from JPEG, PNG and GIF files without modifying the file.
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

-module(z_media_metadata).

-export([read/1, from_xmp/1]).

%% @doc Parse a bounded XMP packet, excluding thumbnails, using the image metadata schema.
-spec from_xmp(binary()) -> map().
from_xmp(XML) when byte_size(XML) =< 65536 -> finish(#{<<"xmp">> => [XML]});
from_xmp(_) -> #{}.

%% Limit both header scanning and retained metadata. Never read compressed pixels.
-define(MAX_HEADER, 8 * 1024 * 1024).
-define(MAX_TEXT, 64 * 1024).
-define(XMP, "http://ns.adobe.com/xap/1.0/").
-define(XMP_EXT, "http://ns.adobe.com/xmp/extension/").

%% @doc Return medium properties: exif (named, typed fields),
%% iptc (dataset numbers mapped to lists of raw
%% binaries), xmp (XML trees as binary-keyed maps), comments (binaries), and
%% png_text (keywords mapped to text/language/translated_keyword entry lists).
%% IPTC values retain their original encoding; dataset 1:90 describes it.
%% XMP nodes have name, attributes and children keys, retaining namespace
%% declarations, RDF arrays, language alternatives and structured properties.
%% Photoshop previews, IPTC raster data and XMP thumbnails are excluded.
%% Missing, malformed or oversized metadata is ignored. This is extraction,
%% not a validator or a guarantee that a file contains no other metadata.
-spec read(File) -> map() when File :: file:filename_all().
read(File) ->
    case file:open(File, [read, binary, raw]) of
        {ok, Fd} ->
            try
                case file:read(Fd, 8) of
                    {ok, <<16#ff, 16#d8, _/binary>>} ->
                        {ok, _} = file:position(Fd, 2),
                        finish_bounded(segments(Fd, ?MAX_HEADER, #{}));
                    {ok, <<137, "PNG", 13, 10, 26, 10>>} -> finish(png(Fd, ?MAX_HEADER, #{}));
                    {ok, <<"GIF", Version:3/binary, _/binary>>} when Version =:= <<"87a">>; Version =:= <<"89a">> ->
                        {ok, _} = file:position(Fd, 6),
                        finish_bounded(gif_start(Fd));
                    _ -> #{}
                end
            after
                file:close(Fd)
            end;
        {error, _} -> #{}
    end.

%% PNG text may follow IDAT. Seek over pixels and color profiles, but bound
%% chunk traversal, metadata reads and total decompressed text independently.
png(Fd, Budget, Acc) when Budget >= 12 ->
    case file:read(Fd, 8) of
        {ok, <<Size:32, Type:4/binary>>} when Size < 16#80000000 ->
            case Type of
                <<"IEND">> -> Acc;
                _ ->
                    case lists:member(Type, [<<"tEXt">>, <<"zTXt">>, <<"iTXt">>, <<"eXIf">>, <<"tIME">>]) of
                        true when Size + 12 =< Budget ->
                            case file:read(Fd, Size + 4) of
                                {ok, <<Data:Size/binary, CRC:32>>} ->
                                    Acc1 = case erlang:crc32(<<Type/binary, Data/binary>>) of
                                        CRC -> png_data(Type, Data, Acc);
                                        _ -> Acc
                                    end,
                                    png(Fd, Budget - Size - 12, Acc1);
                                _ -> Acc
                            end;
                        _ ->
                            case file:position(Fd, {cur, Size + 4}) of
                                {ok, _} -> png(Fd, Budget - 12, Acc);
                                _ -> Acc
                            end
                    end
            end;
        _ -> Acc
    end;
png(_, _, Acc) -> Acc.

png_data(<<"eXIf">>, TIFF, Acc) when byte_size(TIFF) =< 65527 ->
    extract(16#e1, <<"Exif", 0, 0, TIFF/binary>>, Acc);
png_data(<<"tIME">>, <<Y:16, M, D, H, I, S>>, Acc) when H < 24, I < 60, S =< 60 ->
    case calendar:valid_date({Y, M, D}) of
        true -> derived(<<"date_time">>, iolist_to_binary(io_lib:format(
            "~4..0B:~2..0B:~2..0B ~2..0B:~2..0B:~2..0B", [Y, M, D, H, I, S])), Acc);
        false -> Acc
    end;
png_data(Type, Data, Acc) when Type =:= <<"tEXt">>; Type =:= <<"zTXt">>; Type =:= <<"iTXt">> ->
    case binary:split(Data, <<0>>) of
        [Key, Rest] when byte_size(Key) >= 1, byte_size(Key) =< 79 ->
            png_text(Type, Key, Rest, Acc);
        _ -> Acc
    end;
png_data(_, _, Acc) -> Acc.

png_text(<<"tEXt">>, Key, Text, Acc) ->
    png_value(Key, unicode:characters_to_binary(Text, latin1), <<>>, <<>>, Acc);
png_text(<<"zTXt">>, Key, <<0, Compressed/binary>>, Acc) ->
    case inflate_text(Compressed, Acc) of
        {ok, Text} -> png_text(<<"tEXt">>, Key, Text, Acc);
        {truncated, _} when Key =:= <<"XML:com.adobe.xmp">> -> Acc;
        {truncated, Text} -> png_text(<<"tEXt">>, Key, Text, Acc);
        error -> Acc
    end;
png_text(<<"iTXt">>, Key, <<Flag, Method, Rest/binary>>, Acc) when Flag =< 1 ->
    case binary:split(Rest, <<0>>) of
        [Language, Tail] ->
            case binary:split(Tail, <<0>>) of
                [Translated, Text0] ->
                    Result = case {Flag, Method} of
                        {0, _} -> {ok, Text0};
                        {1, 0} -> inflate_text(Text0, Acc);
                        _ -> error
                    end,
                    case Result of
                        {truncated, _} when Key =:= <<"XML:com.adobe.xmp">> -> Acc;
                        {truncated, Text} ->
                            case {utf8_prefix(Text, byte_size(Text)), unicode:characters_to_binary(Translated)} of
                                {T, K} when is_binary(T), is_binary(K) -> png_value(Key, T, Language, K, Acc);
                                _ -> Acc
                            end;
                        {ok, Text} ->
                            case {unicode:characters_to_binary(Text), unicode:characters_to_binary(Translated)} of
                                {T, K} when is_binary(T), is_binary(K) -> png_value(Key, T, Language, K, Acc);
                                _ -> Acc
                            end;
                        error -> Acc
                    end;
                _ -> Acc
            end;
        _ -> Acc
    end;
png_text(_, _, _, Acc) -> Acc.

png_value(Key, Text, Language, Translated, Acc) ->
    Keyword = unicode:characters_to_binary(Key, latin1),
    Overhead = byte_size(Keyword) + byte_size(Language) + byte_size(Translated),
    Remaining = ?MAX_TEXT - maps:get(text_bytes, Acc, 0) - Overhead,
    case Remaining >= 0 of
        false -> Acc;
        true when Key =:= <<"XML:com.adobe.xmp">>, byte_size(Text) > Remaining ->
            % Never store or parse a truncated XML packet.
            Acc;
        true ->
            Stored = utf8_prefix(Text, Remaining),
            Used = maps:get(text_bytes, Acc, 0) + Overhead + byte_size(Stored),
            Acc1 = Acc#{text_bytes => Used},
            case Key of
                <<"XML:com.adobe.xmp">> -> append(<<"xmp">>, Stored, Acc1);
                _ ->
                    Entry = #{<<"text">> => Stored, <<"language">> => Language,
                        <<"translated_keyword">> => Translated},
                    Texts = append(Keyword, Entry,
                        maps:get(<<"png_text">>, Acc1, #{})),
                    Acc2 = Acc1#{<<"png_text">> => Texts},
                    case Key of
                        <<"Comment">> -> append(<<"comments">>, Stored, Acc2);
                        _ -> derived(png_exif_key(Key), Stored, Acc2)
                    end
            end
    end.

%% Byte budget, but never split a UTF-8 codepoint. Also accepts the final
%% partial codepoint produced when bounded decompression stops mid-character.
utf8_prefix(Text, Limit) ->
    Prefix = binary:part(Text, 0, min(byte_size(Text), Limit)),
    case unicode:characters_to_binary(Prefix) of
        Bin when is_binary(Bin) -> Bin;
        {incomplete, Bin, _} -> Bin;
        {error, _, _} -> error
    end.

png_exif_key(<<"Author">>) -> <<"artist">>;
png_exif_key(<<"Description">>) -> <<"image_description">>;
png_exif_key(<<"Title">>) -> <<"document_name">>;
png_exif_key(<<"Copyright">>) -> <<"copyright">>;
png_exif_key(<<"Software">>) -> <<"software">>;
png_exif_key(<<"Keywords">>) -> <<"keywords">>;
png_exif_key(<<"Source">>) -> <<"source">>;
png_exif_key(_) -> undefined.

%% Keep the first equivalent field. Do not invent dates, camera models or GPS
%% coordinates from free-form text such as PNG's Source and Creation Time.
derived(undefined, _, Acc) -> Acc;
derived(Key, Value, Acc) ->
    Props = maps:get(derived_exif, Acc, #{}),
    Acc#{derived_exif => maps:merge(#{Key => Value}, Props)}.

inflate_text(_Data, #{text_bytes := Used}) when Used >= ?MAX_TEXT ->
    {truncated, <<>>};
inflate_text(Data, Acc) ->
    Z = zlib:open(),
    try
        ok = zlib:inflateInit(Z),
        Result = inflate_text(Z, zlib:safeInflate(Z, Data), ?MAX_TEXT - maps:get(text_bytes, Acc, 0), []),
        case Result of
            {truncated, _} -> Result;
            _ ->
                ok = zlib:inflateEnd(Z),
                Result
        end
    catch
        _:_ -> error
    after
        zlib:close(Z)
    end.

inflate_text(Z, {Status, Output}, Left, Acc) when Status =:= continue; Status =:= finished ->
    Remaining = Left - iolist_size(Output),
    case {Remaining, Status} of
        {N, _} when N < 0; N =:= 0, Status =:= continue ->
            Chunk = iolist_to_binary(Output),
            Prefix = binary:part(Chunk, 0, Left),
            {truncated, iolist_to_binary(lists:reverse([Prefix | Acc]))};
        {_, finished} -> {ok, iolist_to_binary(lists:reverse([Output | Acc]))};
        {_, continue} -> inflate_text(Z, zlib:safeInflate(Z, []), Remaining, [Output | Acc])
    end;
inflate_text(_, _, _, _) -> error.

%% GIF has global/local color tables and sub-block encoded image data. Skip
%% these without decoding frames, so comments after animation frames are found.
gif_start(Fd) ->
    case file:read(Fd, 7) of
        {ok, <<_W:16, _H:16, Packed, _Background, _Aspect>>} ->
            skip_table(Fd, Packed),
            gif(Fd, ?MAX_HEADER, #{});
        _ -> #{}
    end.

skip_table(Fd, Packed) when Packed band 128 =/= 0 ->
    file:position(Fd, {cur, 3 * (1 bsl ((Packed band 7) + 1))});
skip_table(_, _) -> ok.

gif(Fd, Budget, Acc) when Budget > 0 ->
    case file:read(Fd, 1) of
        {ok, <<16#21>>} ->
            case file:read(Fd, 1) of
                {ok, <<16#fe>>} -> gif_blocks(Fd, Budget - 2, comments, Acc);
                {ok, <<16#ff>>} ->
                    case file:read(Fd, 1) of
                        {ok, <<Size>>} ->
                            case file:read(Fd, Size) of
                                {ok, <<"XMP DataXMP">>} -> gif_blocks(Fd, Budget - Size - 3, xmp, Acc);
                                {ok, _} -> gif_blocks(Fd, Budget - Size - 3, skip, Acc);
                                _ -> Acc
                            end;
                        _ -> Acc
                    end;
                {ok, _} -> gif_blocks(Fd, Budget - 2, skip, Acc);
                _ -> Acc
            end;
        {ok, <<16#2c>>} ->
            case file:read(Fd, 9) of
                {ok, <<_:8/binary, Packed>>} ->
                    skip_table(Fd, Packed),
                    file:position(Fd, {cur, 1}), % LZW minimum code size
                    gif_blocks(Fd, Budget - 10, skip, Acc);
                _ -> Acc
            end;
        _ -> Acc
    end;
gif(_, _, Acc) -> Acc.

gif_blocks(Fd, Budget, Mode, Acc) ->
    case gif_subblocks(Fd, Budget, Mode, []) of
        {ok, Data, Left} ->
            Acc1 = case Mode of
                comments -> append(<<"comments">>, Data, Acc);
                xmp ->
                    Trailer = list_to_binary([1 | lists:seq(255, 0, -1)]),
                    Size = byte_size(Data) - byte_size(Trailer),
                    case Data of
                        <<XML:Size/binary, Trailer/binary>> -> append(<<"xmp">>, XML, Acc);
                        _ -> Acc
                    end;
                skip -> Acc
            end,
            gif(Fd, Left, Acc1);
        error -> Acc
    end.

gif_subblocks(Fd, Budget, Mode, Acc) when Budget > 0 ->
    case file:read(Fd, 1) of
        {ok, <<0>>} -> {ok, iolist_to_binary(lists:reverse(Acc)), Budget - 1};
        {ok, <<Size>>} when Size + 1 =< Budget ->
            case Mode of
                skip ->
                    case file:position(Fd, {cur, Size}) of
                        {ok, _} -> gif_subblocks(Fd, Budget - 1, Mode, Acc);
                        _ -> error
                    end;
                _ ->
                    case file:read(Fd, Size) of
                        {ok, Data} when byte_size(Data) =:= Size ->
                            Block = case Mode of xmp -> [Size, Data]; comments -> Data end,
                            gif_subblocks(Fd, Budget - Size - 1, Mode, [Block | Acc]);
                        _ -> error
                    end
            end;
        _ -> error
    end;
gif_subblocks(_, _, _, _) -> error.

segments(_Fd, Budget, Acc) when Budget < 4 -> Acc;
segments(Fd, Budget, Acc) ->
    case file:read(Fd, 2) of
        {ok, <<16#ff, 16#ff>>} ->
            {ok, _} = file:position(Fd, {cur, -1}),
            segments(Fd, Budget - 1, Acc);
        {ok, <<16#ff, Marker>>} when Marker =:= 16#da; Marker =:= 16#d9 ->
            Acc;
        {ok, <<16#ff, Marker>>} when Marker >= 16#e0; Marker =:= 16#fe ->
            segment(Fd, Marker, Budget - 2, Acc);
        {ok, <<16#ff, Marker>>} when Marker >= 16#c0, Marker =< 16#cf ->
            segment(Fd, Marker, Budget - 2, Acc);
        {ok, <<16#ff, Marker>>} when Marker =:= 16#db; Marker =:= 16#dd; Marker =:= 16#dc ->
            segment(Fd, Marker, Budget - 2, Acc);
        _ -> Acc
    end.

segment(Fd, Marker, Budget, Acc) ->
    case file:read(Fd, 2) of
        {ok, <<2:16>>} ->
            segments(Fd, Budget - 2, extract(Marker, <<>>, Acc));
        {ok, <<Length:16>>} when Length >= 2, Length =< Budget ->
            case file:read(Fd, Length - 2) of
                {ok, Data} when byte_size(Data) =:= Length - 2 ->
                    segments(Fd, Budget - Length, extract(Marker, Data, Acc));
                _ -> Acc
            end;
        _ -> Acc
    end.

%% Use the first successfully decoded EXIF block; malformed blocks do not
%% prevent discovery of later metadata.
extract(16#e1, <<"Exif", 0, 0, _/binary>>, #{<<"exif">> := _} = Acc) -> Acc;
extract(16#e1, <<"Exif", 0, 0, _/binary>> = Data, Acc) ->
    case exif(Data) of
        Exif when map_size(Exif) > 0 -> Acc#{<<"exif">> => Exif};
        _ -> Acc
    end;
extract(16#fe, Data, Acc) -> append(<<"comments">>, Data, Acc);
extract(16#e1, <<?XMP, 0, XML/binary>>, Acc) ->
    append(<<"xmp">>, XML, Acc);
extract(16#e1, <<?XMP_EXT, 0, Guid:32/binary, Size:32, Offset:32, Data/binary>>, Acc)
    when Size =< ?MAX_TEXT, Offset + byte_size(Data) =< Size ->
    Ext = maps:get(extended, Acc, #{}),
    Acc#{extended => append(Guid, {Size, Offset, Data}, Ext)};
extract(16#ed, <<"Photoshop 3.0", 0, Resources/binary>>, Acc) ->
    resources(Resources, Acc);
extract(_, _, Acc) -> Acc.

%% erlang_exif expects a JPEG, not an isolated APP1 payload. A minimal
%% in-memory wrapper keeps TIFF offsets unchanged and avoids another file read.
%% The dependency retains its 64 KiB input limit (including this six-byte wrapper).
exif(Data) ->
    JPEG = <<16#ff, 16#d8, 16#ff, 16#e1, (byte_size(Data) + 2):16, Data/binary>>,
    try erlang_exif:read_binary(JPEG, maps) of
        {ok, Exif} ->
            maps:fold(fun
                (maker_note, _, Acc) -> Acc;
                (user_comment, _, Acc) -> Acc;
                (Tag, Value, Acc) ->
                    case is_zero_val(Value) of
                        true -> Acc;
                        false -> Acc#{atom_to_binary(Tag, utf8) => Value}
                    end
            end, #{}, Exif);
        {error, _} -> #{}
    catch
        _:_ -> #{}
    end.

is_zero_val(L) when is_list(L) -> lists:all(fun(C) -> C =:= 0 end, L);
is_zero_val(B) when is_binary(B) -> is_zero_val(binary_to_list(B));
is_zero_val(_) -> false.

%% Photoshop image resource blocks use padded Pascal names and even data lengths.
resources(<<"8BIM", Id:16, NameLen, Rest/binary>>, Acc) ->
    NameSize = NameLen + ((NameLen + 1) rem 2),
    case Rest of
        <<_Name:NameSize/binary, Size:32, Data:Size/binary, Tail/binary>> ->
            Acc1 = case Id of
                16#0404 -> iptc(Data, Acc);
                _ -> Acc
            end,
            case Tail of
                <<_Pad:(Size rem 2)/binary, Next/binary>> -> resources(Next, Acc1);
                _ -> Acc1
            end;
        _ -> Acc
    end;
resources(_, Acc) -> Acc.

iptc(<<16#1c, Record, Dataset, 0:1, Size:15, Rest/binary>>, Acc) ->
    iptc_value(Record, Dataset, Size, Rest, Acc);
iptc(<<16#1c, Record, Dataset, 1:1, Bytes:15, Rest/binary>>, Acc)
    when Bytes >= 1, Bytes =< 4 ->
    case Rest of
        <<Size:Bytes/unit:8, Tail/binary>> -> iptc_value(Record, Dataset, Size, Tail, Acc);
        _ -> Acc
    end;
iptc(_, Acc) -> Acc.

iptc_value(Record, Dataset, Size, Rest, Acc) ->
    case Rest of
        <<Value:Size/binary, Tail/binary>> ->
            %% Records 1 and 2 contain descriptive metadata. 2:200-202 are
            %% the object preview format, version and binary preview itself.
            Acc1 = case (Record =:= 1 orelse Record =:= 2)
                andalso not (Record =:= 2 andalso Dataset >= 200 andalso Dataset =< 202)
            of
                true ->
                    Key = <<(integer_to_binary(Record))/binary, ":", (integer_to_binary(Dataset))/binary>>,
                    IPTC = append(Key, Value, maps:get(<<"iptc">>, Acc, #{})),
                    Acc#{<<"iptc">> => IPTC};
                false -> Acc
            end,
            iptc(Tail, Acc1);
        _ -> Acc
    end.

append(Key, Value, Map) ->
    Map#{Key => [Value | maps:get(Key, Map, [])]}.

%% JPEG/GIF text shares a storage budget, independent of the traversal budget.
%% Keep complete XML only. Raw comments/IPTC retain their original encoding;
%% when that encoding is UTF-8, truncation must not split a codepoint.
finish_bounded(Acc) ->
    {IPTC, Left1} = lists:foldl(fun({Key, Values}, {Map, Left}) ->
        {Kept, Remaining} = bounded_values(lists:reverse(Values), byte_size(Key), Left, []),
        {Map#{Key => Kept}, Remaining}
    end, {#{}, ?MAX_TEXT}, lists:sort(maps:to_list(maps:get(<<"iptc">>, Acc, #{})))),
    {Comments, Left2} = bounded_values(lists:reverse(maps:get(<<"comments">>, Acc, [])), 1, Left1, []),
    Packets = lists:reverse(maps:get(<<"xmp">>, Acc, [])),
    Extensions = extended_packets(Acc),
    {XML, _} = lists:foldl(fun(Packet, {Kept, Left}) ->
        case byte_size(Packet) =< Left of
            true -> {[Packet | Kept], Left - byte_size(Packet)};
            false -> {Kept, Left}
        end
    end, {[], Left2}, Packets ++ Extensions),
    finish(maps:remove(extended, Acc#{<<"iptc">> => IPTC,
        <<"comments">> => Comments, <<"xmp">> => XML})).

bounded_values([Value | Rest], Overhead, Left, Acc) when Left >= Overhead ->
    Limit = Left - Overhead,
    Prefix = case unicode:characters_to_binary(Value) of
        B when is_binary(B) -> utf8_prefix(B, Limit);
        _ -> binary:part(Value, 0, min(byte_size(Value), Limit))
    end,
    Kept = binary:copy(Prefix),
    bounded_values(Rest, Overhead, Limit - byte_size(Kept), [Kept | Acc]);
bounded_values(_, _, Left, Acc) -> {Acc, Left}.

extended_packets(Acc) ->
    lists:filtermap(fun({_Guid, Chunks}) ->
        assemble(lists:keysort(2, Chunks), 0, [])
    end, lists:sort(maps:to_list(maps:get(extended, Acc, #{})))).

finish(Acc) ->
    IPTC = maps:filter(fun(_, V) -> V =/= [] end,
        maps:map(fun(_, Values) -> lists:reverse(Values) end, maps:get(<<"iptc">>, Acc, #{}))),
    Packets = lists:reverse(maps:get(<<"xmp">>, Acc, [])),
    Extensions = extended_packets(Acc),
    XMP = lists:filtermap(fun parse_xmp/1, Packets ++ Extensions),
    Derived = lists:foldl(fun(Tree, A) -> xmp_exif(Tree, #{}, A) end, Acc, XMP),
    maps:filter(fun(_, V) -> V =/= #{} andalso V =/= [] end, #{
        <<"exif">> => maps:merge(maps:get(derived_exif, Derived, #{}), maps:get(<<"exif">>, Acc, #{})),
        <<"png_text">> => maps:map(fun(_, V) -> lists:reverse(V) end, maps:get(<<"png_text">>, Acc, #{})),
        <<"iptc">> => IPTC,
        <<"xmp">> => XMP,
        <<"comments">> => lists:reverse(maps:get(<<"comments">>, Acc, []))
    }).

%% Map only descriptive XMP equivalents; retain the full tree for structured
%% values such as GPS and dates that require schema-specific interpretation.
xmp_exif(#{<<"name">> := Name, <<"attributes">> := Attrs, <<"children">> := Children}, NS, Acc) ->
    NS1 = maps:fold(fun
        (<<"xmlns">>, URI, M) -> M#{<<>> => URI};
        (<<"xmlns:", Prefix/binary>>, URI, M) -> M#{Prefix => URI};
        (_, _, M) -> M
    end, NS, Attrs),
    Value = case xmp_key(Name, NS1) of
        <<"keywords">> -> xmp_values(Children);
        _ ->
            case xmp_text(Children) of
                <<>> -> xmp_resource(Attrs, NS1);
                Text -> Text
            end
    end,
    Acc1 = xmp_derived(Name, Value, NS1, Acc),
    Acc2 = maps:fold(fun(K, V, A) -> xmp_derived(K, V, NS1, A) end, Acc1, Attrs),
    lists:foldl(fun(C, A) -> xmp_exif(C, NS1, A) end, Acc2, Children);
xmp_exif(_, _, Acc) -> Acc.

xmp_derived(Name, Value, NS, Acc) when is_binary(Value), Value =/= <<>>; is_list(Value), Value =/= [] ->
    derived(xmp_key(Name, NS), Value, Acc);
xmp_derived(_, _, _, Acc) -> Acc.

xmp_values(Children) ->
    lists:append([case C of
        Text when is_binary(Text) -> [Text];
        #{<<"children">> := Nested} -> xmp_values(Nested);
        _ -> []
    end || C <- Children]).

xmp_resource(Attrs, NS) ->
    Values = [V || {K, V} <- maps:to_list(Attrs),
        [P, <<"resource">>] <- [binary:split(K, <<":">>)],
        maps:get(P, NS, undefined) =:= <<"http://www.w3.org/1999/02/22-rdf-syntax-ns#">>],
    case Values of [Value | _] -> Value; [] -> <<>> end.

xmp_key(Name, NS) ->
    {Prefix, Local} = case binary:split(Name, <<":">>) of
        [P, L] -> {P, L};
        [L] -> {<<>>, L}
    end,
    case {maps:get(Prefix, NS, <<>>), Local} of
        {<<"http://purl.org/dc/elements/1.1/">>, <<"creator">>} -> <<"artist">>;
        {<<"http://purl.org/dc/elements/1.1/">>, <<"description">>} -> <<"image_description">>;
        {<<"http://purl.org/dc/elements/1.1/">>, <<"title">>} -> <<"document_name">>;
        {<<"http://purl.org/dc/elements/1.1/">>, <<"rights">>} -> <<"copyright">>;
        {<<"http://purl.org/dc/elements/1.1/">>, <<"subject">>} -> <<"keywords">>;
        {<<"http://purl.org/dc/elements/1.1/">>, <<"source">>} -> <<"source">>;
        {<<"http://ns.adobe.com/photoshop/1.0/">>, <<"Credit">>} -> <<"credit">>;
        {<<"http://ns.adobe.com/photoshop/1.0/">>, <<"Source">>} -> <<"source">>;
        {<<"http://creativecommons.org/ns#">>, <<"license">>} -> <<"license">>;
        {<<"http://creativecommons.org/ns#">>, <<"attributionName">>} -> <<"credit">>;
        {<<"http://creativecommons.org/ns#">>, <<"attributionURL">>} -> <<"source_url">>;
        {<<"http://ns.adobe.com/xap/1.0/rights/">>, <<"UsageTerms">>} -> <<"usage_terms">>;
        {<<"http://ns.adobe.com/xap/1.0/rights/">>, <<"WebStatement">>} -> <<"rights_web_statement">>;
        {<<"http://ns.adobe.com/xap/1.0/">>, <<"CreatorTool">>} -> <<"software">>;
        {<<"http://ns.adobe.com/tiff/1.0/">>, <<"Artist">>} -> <<"artist">>;
        {<<"http://ns.adobe.com/tiff/1.0/">>, <<"ImageDescription">>} -> <<"image_description">>;
        {<<"http://ns.adobe.com/tiff/1.0/">>, <<"Make">>} -> <<"make">>;
        {<<"http://ns.adobe.com/tiff/1.0/">>, <<"Model">>} -> <<"model">>;
        _ -> undefined
    end.

%% Prefer the default language alternative, otherwise the first value. The
%% original array and all language alternatives remain available in xmp.
xmp_text(Children) ->
    Preferred = [C || #{<<"attributes">> := #{<<"xml:lang">> := <<"x-default">>}} = C <- Children],
    xmp_first_text(Preferred ++ Children).

xmp_first_text([Text | _]) when is_binary(Text) -> Text;
xmp_first_text([#{<<"children">> := Children} | Rest]) ->
    case xmp_text(Children) of
        <<>> -> xmp_first_text(Rest);
        Text -> Text
    end;
xmp_first_text([_ | Rest]) -> xmp_first_text(Rest);
xmp_first_text([]) -> <<>>.

%% Accept only complete, contiguous extensions with consistent total lengths.
assemble([{Size, Offset, Data} | Rest], Offset, Acc) ->
    End = Offset + byte_size(Data),
    case {End, Rest} of
        {Size, []} -> {true, iolist_to_binary(lists:reverse([Data | Acc]))};
        {_, [{Size, End, _} | _]} -> assemble(Rest, End, [Data | Acc]);
        _ -> false
    end;
assemble(_, _, _) -> false.

parse_xmp(XML) ->
    %% The binary-name parser does not resolve external entities or create atoms.
    %% Reject DTDs anyway: they are not part of an XMP packet.
    case binary:match(XML, <<"<!DOCTYPE">>) of
        nomatch ->
            try z_html_parse:parse(XML, #{mode => xml, escape => false}) of
                {ok, Tree} ->
                    case xmp_node(Tree, #{}, 0) of
                        undefined -> false;
                        Node -> {true, Node}
                    end;
                _ -> false
            catch
                _:_ -> false
            end;
        _ -> false
    end.

xmp_node(_, _, Depth) when Depth > 64 -> undefined;
xmp_node({Name, Attrs, Children}, NS, Depth) when is_binary(Name), is_list(Attrs) ->
    NS1 = lists:foldl(fun
        ({<<"xmlns">>, URI}, M) -> M#{<<>> => URI};
        ({<<"xmlns:", Prefix/binary>>, URI}, M) -> M#{Prefix => URI};
        (_, M) -> M
    end, NS, Attrs),
    case is_thumbnail(Name, NS1) of
        true -> undefined;
        false ->
            #{
                <<"name">> => Name,
                <<"attributes">> => maps:from_list([
                    {K, V} || {K, V} <- Attrs, not is_thumbnail(K, NS1)
                ]),
                <<"children">> => lists:filtermap(fun(C) ->
                    case xmp_node(C, NS1, Depth + 1) of
                        undefined -> false;
                        Node -> {true, Node}
                    end
                end, Children)
            }
    end;
xmp_node(Text, _, _) when is_binary(Text) ->
    case string:trim(Text) of
        <<>> -> undefined;
        _ -> Text
    end;
xmp_node(_, _, _) -> undefined.

is_thumbnail(Name, NS) ->
    {Prefix, Local} = case binary:split(Name, <<":">>) of
        [P, L] -> {P, L};
        [L] -> {<<>>, L}
    end,
    case {maps:get(Prefix, NS, <<>>), Local} of
        {<<"http://ns.adobe.com/xap/1.0/">>, <<"Thumbnails">>} -> true;
        {<<"http://ns.adobe.com/xap/1.0/g/img/">>, _} -> true;
        _ -> false
    end.
