%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Bounded native extraction of uploaded text and JSON.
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

-module(media_text_extract).
-export([is_text/1, extract/2]).

%% Medium MIME values are canonical, lowercase types without parameters.
-spec is_text(Mime) -> boolean() when Mime :: term().
is_text(<<"text/", Subtype/binary>>) -> Subtype =/= <<>>;
is_text(<<"application/json">>) -> true;
is_text(<<"application/x-ndjson">>) -> true;
is_text(<<"application/", Subtype/binary>>) when byte_size(Subtype) > 5 ->
    binary:part(Subtype, byte_size(Subtype) - 5, 5) =:= <<"+json">>;
is_text(_) -> false.

%% Bound input as well as output, including markup and multi-byte encodings.
%% A remote storage object may still need materializing before this local read.
-spec extract(File, Mime) -> {ok, binary()} | {error, term()} when
    File :: file:filename_all(), Mime :: binary().
extract(File, Mime) ->
    case file:open(File, [read, binary, raw]) of
        {ok, Device} ->
            try
                case file:read(Device, 128 * 1024) of
                    {ok, Bytes} ->
                        Text = decode(Bytes),
                        {ok, z_media_xberg:text(content(Text, Mime))};
                    eof -> {ok, <<>>};
                    {error, _} = Error -> Error
                end
            after file:close(Device) end;
        {error, _} = Error -> Error
    end.

%% BOMs take precedence; unmarked data is UTF-8. Invalid bytes become spaces,
%% while an incomplete final code unit is discarded at the bounded-read edge.
decode(<<255, 254, 0, 0, Rest/binary>>) -> utf8(Rest, {utf32, little});
decode(<<0, 0, 254, 255, Rest/binary>>) -> utf8(Rest, {utf32, big});
decode(<<255, 254, Rest/binary>>) -> utf8(Rest, {utf16, little});
decode(<<254, 255, Rest/binary>>) -> utf8(Rest, {utf16, big});
decode(<<239, 187, 191, Rest/binary>>) -> utf8(Rest, utf8);
decode(Bytes) -> utf8(Bytes, utf8).

utf8(Bytes, Encoding) ->
    iolist_to_binary(utf8_parts(Bytes, Encoding)).

utf8_parts(Bytes, Encoding) ->
    case unicode:characters_to_binary(Bytes, Encoding, utf8) of
        Text when is_binary(Text) -> Text;
        {incomplete, Text, _} -> Text;
        {error, Text, Rest} ->
            Unit = case Encoding of {utf32, _} -> 4; {utf16, _} -> 2; utf8 -> 1 end,
            case Rest of
                <<_:Unit/binary, Tail/binary>> ->
                    [Text, <<" ">>, utf8_parts(Tail, Encoding)];
                _ -> Text
            end
    end.

content(Text, <<"text/html">>) -> markup(Text, html);
content(Text, <<"text/xml">>) -> markup(Text, xml);
content(Text, _) -> Text.

%% This parser does not resolve external entities or fetch document resources.
%% Wrapping preserves text fragments and multiple top-level elements.
markup(Text, Mode) ->
    case z_html_parse:parse(<<"<div>", Text/binary, "</div>">>,
                           #{mode => Mode, escape => false, lowercase => true}) of
        {ok, Tree} -> iolist_to_binary(node_text(Tree));
        {error, nohtml} -> <<>>
    end.

node_text({Tag, _, _}) when Tag =:= <<"script">>; Tag =:= <<"style">> -> [];
node_text({_, _, Children}) -> [[node_text(Child) || Child <- Children], <<" ">>];
node_text(Text) when is_binary(Text) -> Text;
node_text(_) -> [].
