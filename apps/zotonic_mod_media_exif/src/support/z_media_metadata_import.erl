%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Derive editorial defaults from descriptive image metadata.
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

-module(z_media_metadata_import).

-export([props/1, fields/1]).

%% @doc Prefer named titles/captions, then descriptive comments. Title/summary
%% are plain text for normal resource escaping. Body is escaped text with line
%% breaks, never HTML supplied by the uploaded file.
-spec props(Medium) -> map() when Medium :: map().
props(Medium) ->
    Exif = exif_map(maps:get(<<"exif">>, Medium, #{})),
    IPTC = maps:get(<<"iptc">>, Medium, #{}),
    Description = first([
        maps:get(<<"image_description">>, Exif, undefined),
        iptc(<<"2:120">>, IPTC)
        | maps:get(<<"comments">>, Medium, [])
    ]),
    Title = first([
        maps:get(<<"document_name">>, Exif, undefined),
        iptc(<<"2:5">>, IPTC),
        iptc(<<"2:105">>, IPTC),
        first_line(Description)
    ]),
    Summary = z_string:truncate(single_line(first_paragraph(Description)), 300),
    Props = #{
        <<"title">> => z_string:truncate(single_line(Title), 120),
        <<"summary">> => Summary,
        <<"body">> => case Description =/= Summary of
            true -> z_html:nl2br(z_html:escape(Description));
            false -> <<>>
        end
    },
    maps:filter(fun(_, V) -> V =/= <<>> end, Props).

%% @doc Canonical descriptive fields, without deriving a title from a description.
-spec fields(map()) -> map().
fields(Medium) ->
    Exif = exif_map(maps:get(<<"exif">>, Medium, #{})),
    IPTC = maps:get(<<"iptc">>, Medium, #{}),
    maps:merge(Exif, maps:filter(fun(_, V) -> V =/= <<>> andalso V =/= [] end, #{
        <<"keywords">> => lists:uniq(keywords(maps:get(<<"keywords">>, Exif, []))
            ++ [T || V <- maps:get(<<"2:25">>, IPTC, []),
                T <- [text(iptc_text(V, maps:get(<<"1:90">>, IPTC, [])))], T =/= <<>>]),
        <<"credit">> => first([maps:get(<<"credit">>, Exif, undefined), iptc(<<"2:110">>, IPTC)]),
        <<"source">> => first([maps:get(<<"source">>, Exif, undefined), iptc(<<"2:115">>, IPTC)]),
        <<"document_name">> => first([maps:get(<<"document_name">>, Exif, undefined),
            iptc(<<"2:5">>, IPTC), iptc(<<"2:105">>, IPTC)]),
        <<"image_description">> => first([maps:get(<<"image_description">>, Exif, undefined),
            iptc(<<"2:120">>, IPTC) | maps:get(<<"comments">>, Medium, [])]),
        <<"artist">> => first([maps:get(<<"artist">>, Exif, undefined), iptc(<<"2:80">>, IPTC)]),
        <<"copyright">> => first([maps:get(<<"copyright">>, Exif, undefined), iptc(<<"2:116">>, IPTC)])
    })).

keywords(Value) when is_binary(Value) -> keywords(re:split(Value, <<"[,;]">>, [{return, binary}]));
keywords(Values) when is_list(Values) -> [T || V <- Values, T <- [text(V)], T =/= <<>>];
keywords(_) -> [].

first([Value | Rest]) ->
    case text(Value) of
        <<>> -> first(Rest);
        Text -> Text
    end;
first([]) -> <<>>.

text(Value) when is_binary(Value) ->
    case unicode:characters_to_binary(Value) of
        Bin when is_binary(Bin) ->
            % Ignore empty, zero-filled and markup-only metadata. Normalize
            % line endings before deriving a title or a summary paragraph.
            Clean = z_html:strip(Bin),
            NoControls = re:replace(Clean, <<"[\\x00-\\x08\\x0B\\x0C\\x0E-\\x1F\\x7F]">>,
                <<>>, [global, unicode, {return, binary}]),
            z_string:trim(binary:replace(binary:replace(NoControls, <<"\r\n">>, <<"\n">>, [global]),
                <<"\r">>, <<"\n">>, [global]));
        _ -> <<>>
    end;
text(_) -> <<>>.

first_line(Text) -> hd(binary:split(Text, <<"\n">>)).
first_paragraph(<<>>) -> <<>>;
first_paragraph(Text) -> hd(re:split(Text, <<"\n[\t ]*\n">>, [{return, binary}])).
single_line(Text) -> re:replace(Text, <<"\\s+">>, <<" ">>, [global, unicode, {return, binary}]).

iptc(Key, IPTC) ->
    Values = maps:get(Key, IPTC, []),
    Charset = maps:get(<<"1:90">>, IPTC, []),
    first([iptc_text(V, Charset) || V <- Values]).

iptc_text(Value, [<<27, "%G">>]) -> Value;
iptc_text(Value, []) when is_binary(Value) ->
    % Legacy IPTC often omits the charset. Accept UTF-8 first, Latin-1 otherwise.
    case unicode:characters_to_binary(Value) of
        Bin when is_binary(Bin) -> Bin;
        _ -> unicode:characters_to_binary(Value, latin1)
    end;
iptc_text(_, _) -> <<>>.

%% Older stored media can contain EXIF proplists.
exif_map(Exif) when is_map(Exif) -> Exif;
exif_map(Exif) when is_list(Exif) ->
    case z_props:from_list(Exif) of
        {ok, Map} -> Map;
        _ -> #{}
    end;
exif_map(_) -> #{}.
