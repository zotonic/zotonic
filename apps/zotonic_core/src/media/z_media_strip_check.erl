%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Validate stripped images while preserving image data and rendering properties.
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

-module(z_media_strip_check).
-moduledoc("Streaming structural verification of stripped images. Compressed image data, palettes, animation controls and color data must match. Unknown output metadata is rejected. This is not content anonymization.").
-export([verify/3, inspect/3]).

-spec verify(file:filename_all(), file:filename_all(), binary()) -> ok | {error, invalid_stripped_image}.
verify(Input, Output, Mime) ->
    case {inspect(Input, Mime, false), inspect(Output, Mime, true)} of
        {{ok, Signature}, {ok, Signature}} -> ok;
        _ -> {error, invalid_stripped_image}
    end.

-spec inspect(file:filename_all(), binary(), boolean()) -> {ok, term()} | {error, invalid_image}.
inspect(File, Mime, Strict) ->
    case file:open(File, [read, binary, raw]) of
        {ok, Fd} ->
            try
                true = filelib:file_size(File) =< 1024 * 1024 * 1024,
                H = crypto:hash_init(sha256),
                Result = case Mime of
                    <<"image/jpeg">> ->
                        <<255,216>> = take(Fd, 2),
                        jpeg(Fd, H, Strict, #{}, 100000);
                    <<"image/png">> ->
                        <<137,"PNG",13,10,26,10>> = take(Fd, 8),
                        {png(Fd, H, Strict, 100000), #{}};
                    <<"image/gif">> ->
                        <<"GIF", Version:3/binary>> = take(Fd, 6),
                        true = Version =:= <<"87a">> orelse Version =:= <<"89a">>,
                        Header = take(Fd, 7),
                        <<_:4/binary, Packed, _:2/binary>> = Header,
                        H1 = crypto:hash_update(H, Header),
                        H2 = palette(Fd, Packed, H1),
                        {gif(Fd, H2, Strict, 100000), #{}}
                end,
                case Strict of true -> eof = file:read(Fd, 1); false -> ok end,
                {Digest, Exif} = Result,
                {ok, {crypto:hash_final(Digest), Exif}}
            catch _:_ -> {error, invalid_image}
            after file:close(Fd) end;
        _ -> {error, invalid_image}
    end.

take(_, 0) -> <<>>;
take(Fd, N) -> {ok, B} = file:read(Fd, N), N = byte_size(B), B.

hash_bytes(_, 0, H) -> H;
hash_bytes(Fd, N, H) when N > 0 ->
    B = take(Fd, min(N, 65536)),
    hash_bytes(Fd, N - byte_size(B), crypto:hash_update(H, B)).

skip(Fd, N) -> {ok, _} = file:position(Fd, {cur, N}), ok.

jpeg(Fd, H, Strict, Exif, Left) when Left > 0 ->
    <<255, Marker>> = take(Fd, 2),
    case Marker of
        217 -> {H, maps:merge(exif_defaults(), maps:remove(exif_seen, Exif))};
        _ ->
            <<Size:16>> = take(Fd, 2),
            true = Size >= 2,
            Data = take(Fd, Size - 2),
            {Keep, E} = jpeg_segment(Marker, Data, Strict, Exif),
            H1 = case Keep of
                true -> crypto:hash_update(H, <<Marker, Size:16, Data/binary>>);
                false -> H
            end,
            H2 = case Marker of 218 -> entropy(Fd, H1); _ -> H1 end,
            jpeg(Fd, H2, Strict, E, Left-1)
    end.

jpeg_segment(225, <<"Exif",0,0,Tiff/binary>>, Strict, Exif) ->
    false = maps:is_key(exif_seen, Exif),
    {false, (maps:merge(Exif, exif(Tiff, Strict)))#{exif_seen => true}};
jpeg_segment(226, <<"ICC_PROFILE",0,_/binary>>, _, Exif) -> {true, Exif};
jpeg_segment(238, <<"Adobe",_:7/binary>>, _, Exif) -> {true, Exif};
%% Preserve density/aspect information, but never a JFIF thumbnail.
jpeg_segment(224, <<"JFIF",0,_:2/binary,Rendering:5/binary,W,H,Thumb/binary>>, Strict, Exif) ->
    case Strict of true -> 0 = W, 0 = H, <<>> = Thumb; false -> ok end,
    {false, Exif#{jfif => Rendering}};
jpeg_segment(M, _, Strict, Exif) when M >= 224, M =< 239; M =:= 254 ->
    false = Strict,
    {false, Exif};
jpeg_segment(M, _, Strict, Exif) ->
    Rendering = lists:member(M, [16#c0,16#c1,16#c2,16#c3,16#c4,16#c5,16#c6,16#c7,
        16#c9,16#ca,16#cb,16#cc,16#cd,16#ce,16#cf,16#da,16#db,16#dc,16#dd,16#de,16#df]),
    true = Rendering orelse not Strict,
    {Rendering, Exif}.

%% Hash entropy-coded bytes, stopping before the next unescaped non-restart marker.
entropy(Fd, H) ->
    {ok, B} = file:read(Fd, 65536),
    case entropy_end(B, 0) of
        {marker, N} ->
            skip(Fd, N - byte_size(B)),
            crypto:hash_update(H, binary:part(B, 0, N));
        {more, N} ->
            true = N > 0,
            skip(Fd, N - byte_size(B)),
            entropy(Fd, crypto:hash_update(H, binary:part(B, 0, N)))
    end.

entropy_end(B, Pos) when Pos >= byte_size(B) -> {more, byte_size(B)};
entropy_end(B, Pos) ->
    case binary:match(B, <<255>>, [{scope, {Pos, byte_size(B)-Pos}}]) of
        nomatch -> {more, byte_size(B)};
        {N, 1} when N + 1 =:= byte_size(B) -> {more, N};
        {N, 1} ->
            case binary:at(B, N+1) of
                M when M =:= 0; M >= 208, M =< 215 -> entropy_end(B, N+2);
                255 -> entropy_end(B, N+1);
                _ -> {marker, N}
            end
    end.

png(Fd, H, Strict, Left) when Left > 0 ->
    <<Size:32, Type:4/binary>> = take(Fd, 8),
    true = Size < 16#80000000,
    Keep = lists:member(Type, [<<"IHDR">>,<<"PLTE">>,<<"IDAT">>,<<"IEND">>,<<"tRNS">>,
        <<"cHRM">>,<<"gAMA">>,<<"iCCP">>,<<"sRGB">>,<<"sBIT">>,<<"bKGD">>,<<"pHYs">>,
        <<"hIST">>,<<"acTL">>,<<"fcTL">>,<<"fdAT">>,<<"cICP">>,<<"mDCv">>,<<"cLLi">>]),
    H1 = case Keep of
        true -> hash_bytes(Fd, Size+4, crypto:hash_update(H, <<Size:32, Type/binary>>));
        false -> false = Strict, skip(Fd, Size+4), H
    end,
    case Type of <<"IEND">> -> 0 = Size, H1; _ -> png(Fd, H1, Strict, Left-1) end.

palette(Fd, Packed, H) when Packed band 128 =/= 0 -> hash_bytes(Fd, 3 * (1 bsl ((Packed band 7)+1)), H);
palette(_, _, H) -> H.

gif(Fd, H, Strict, Left) when Left > 0 ->
    case take(Fd, 1) of
        <<59>> -> H;
        <<44>> ->
            Descriptor = take(Fd, 9),
            <<_:8/binary, Packed>> = Descriptor,
            H1 = palette(Fd, Packed, crypto:hash_update(H, <<44,Descriptor/binary>>)),
            H2 = crypto:hash_update(H1, take(Fd, 1)),
            gif(Fd, blocks(Fd, H2, true, 10000000), Strict, Left-1);
        <<33>> ->
            <<Label, Len>> = take(Fd, 2),
            Header = take(Fd, Len),
            Keep = case {Label, Header} of
                {249, <<_:4/binary>>} -> true;
                {1, <<_:12/binary>>} -> true; % Plain-text rendering extension.
                {255, <<"NETSCAPE2.0">>} -> true;
                {255, <<"ANIMEXTS1.0">>} -> true;
                {255, <<"ICCRGBG1012">>} -> true;
                _ -> false
            end,
            H1 = case Keep of
                true -> crypto:hash_update(H, <<33,Label,Len,Header/binary>>);
                false -> false = Strict, H
            end,
            H2 = case Len of 0 -> H1; _ -> blocks(Fd, H1, Keep, 10000000) end,
            gif(Fd, H2, Strict, Left-1)
    end.

blocks(Fd, H, Keep, Left) when Left > 0 ->
    <<N>> = take(Fd, 1),
    Data = take(Fd, N),
    H1 = case Keep of true -> crypto:hash_update(H, <<N,Data/binary>>); false -> H end,
    case N of 0 -> H1; _ -> blocks(Fd, H1, Keep, Left-1) end.

%% Only rendering EXIF and the fixed mandatory fields generated by ExifTool may
%% remain. Follow every IFD pointer; reject thumbnails, arbitrary text and unknown tags.
exif(Tiff, Strict) ->
    <<Order:2/binary, _:2/binary, Offset:4/binary, _/binary>> = Tiff,
    true = Order =:= <<"II">> orelse Order =:= <<"MM">>,
    Values = ifd(Tiff, uint(Offset, Order), Order, Strict, 0, #{}),
    % Defaults are equivalent to absent rendering tags.
    maps:merge(exif_defaults(), Values).

exif_defaults() -> #{16#112 => <<1:16>>, 16#a001 => <<65535:16>>,
    16#11a => <<1:32,1:32>>, 16#11b => <<1:32,1:32>>, 16#128 => <<1:16>>}.

ifd(Tiff, Offset, Order, Strict, Depth, Acc) when Depth < 4 ->
    N = uint(binary:part(Tiff, Offset, 2), Order),
    true = N =< 512,
    Entries = binary:part(Tiff, Offset+2, N*12),
    Next = uint(binary:part(Tiff, Offset+2+N*12, 4), Order),
    case Strict of true -> 0 = Next; false -> ok end,
    lists:foldl(fun(Entry, A) -> entry(Entry, Tiff, Order, Strict, Depth, A) end,
        Acc, [E || <<E:12/binary>> <= Entries]).

entry(<<TagB:2/binary, TypeB:2/binary, CountB:4/binary, Value:4/binary>>, Tiff, Order, Strict, Depth, Acc) ->
    Tag = uint(TagB, Order), Type = uint(TypeB, Order), Count = uint(CountB, Order),
    case Tag of
        T when T =:= 16#8769; T =:= 16#a005 ->
            4 = Type, 1 = Count,
            ifd(Tiff, uint(Value, Order), Order, Strict, Depth+1, Acc);
        _ ->
            Allowed = lists:member(Tag, [16#112,16#11a,16#11b,16#128,16#213,
                16#9000,16#9101,16#a000,16#a001,16#a500,1,2]),
            true = Allowed orelse not Strict,
            case lists:member(Tag, [16#112,16#11a,16#11b,16#128,16#a001,16#a500,1]) of
                true ->
                    Bytes = Count * case Type of 2 -> 1; 3 -> 2; 5 -> 8 end,
                    true = Bytes =< 32,
                    Raw = case Bytes =< 4 of
                        true -> binary:part(Value, 0, Bytes);
                        false -> binary:part(Tiff, uint(Value, Order), Bytes)
                    end,
                    Canonical = case Type of
                        3 -> <<(uint(Raw,Order)):16>>;
                        5 -> <<A:4/binary,B:4/binary>> = Raw, <<(uint(A,Order)):32,(uint(B,Order)):32>>;
                        2 -> Raw
                    end,
                    Acc#{Tag => Canonical};
                false -> Acc
            end
    end.

uint(B, <<"II">>) -> binary:decode_unsigned(B, little);
uint(B, <<"MM">>) -> binary:decode_unsigned(B, big).
