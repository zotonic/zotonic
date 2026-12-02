%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Apply metadata retention and location privacy settings.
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

-module(z_media_metadata_privacy).
-moduledoc("Pure media metadata retention policy. Restrictive policies rebuild recognized fields; raw metadata containers are never retained alongside rounded coordinates.").
-export([defaults/0, preset/0, validate/1, filter/2, location/1, fields/0]).

-spec defaults() -> map().
defaults() -> #{<<"strip">> => false, <<"retain">> => <<"all">>,
    <<"fields">> => [<<"title">>, <<"description">>, <<"copyright">>, <<"focus_point">>],
    <<"location">> => <<"exact">>, <<"precision">> => 3,
    <<"import_title">> => true, <<"import_summary">> => true, <<"import_body">> => true}.

-spec preset() -> map().
preset() -> (defaults())#{<<"strip">> => true, <<"retain">> => <<"selected">>, <<"location">> => <<"remove">>}.

-spec fields() -> [binary()].
fields() -> [<<"title">>, <<"description">>, <<"creator">>, <<"copyright">>,
    <<"capture_date">>, <<"camera">>, <<"location">>, <<"focus_point">>,
    <<"keywords">>, <<"credit_source">>, <<"license">>].

-spec validate(term()) -> {ok, map()} | {error, metadata_privacy_config}.
validate(Map) when is_map(Map) ->
    P = maps:merge(defaults(), Map),
    Bools = [<<"strip">>, <<"import_title">>, <<"import_summary">>, <<"import_body">>],
    Selected = maps:get(<<"fields">>, P),
    Precision = maps:get(<<"precision">>, P),
    Valid = lists:all(fun(K) -> is_boolean(maps:get(K, P)) end, Bools)
        andalso lists:member(maps:get(<<"retain">>, P), [<<"all">>, <<"selected">>, <<"none">>])
        andalso lists:member(maps:get(<<"location">>, P), [<<"exact">>, <<"rounded">>, <<"remove">>])
        andalso is_integer(Precision) andalso Precision >= 0 andalso Precision =< 6
        andalso is_list(Selected) andalso lists:all(fun(F) -> lists:member(F, fields()) end, Selected)
        andalso maps:keys(maps:without(maps:keys(defaults()), Map)) =:= [],
    case Valid of true -> {ok, P}; false -> {error, metadata_privacy_config} end;
validate(_) -> {error, metadata_privacy_config}.

%% Keep raw containers only in the backwards-compatible, exact-retention mode.
-spec filter(map(), map()) -> map().
filter(Medium, #{<<"retain">> := <<"all">>, <<"location">> := <<"exact">>}) -> Medium;
filter(Medium, Policy) ->
    Base = maps:without([<<"exif">>, <<"iptc">>, <<"xmp">>, <<"png_text">>, <<"comments">>, <<"pdf">>,
        <<"location_lat">>, <<"location_lng">>], Medium),
    Fields = case maps:get(<<"retain">>, Policy) of
        <<"none">> -> [];
        <<"all">> -> fields();
        <<"selected">> -> maps:get(<<"fields">>, Policy)
    end,
    Base1 = case lists:member(<<"focus_point">>, Fields) of
        true -> Base;
        false -> maps:remove(<<"subject_point">>, Base)
    end,
    Canonical = z_media_metadata_import:fields(Medium),
    Keys = lists:append([keys(F) || F <- Fields]),
    Exif = maps:with(Keys, Canonical),
    Exif1 = case lists:member(<<"location">>, Fields) of
        true -> maps:merge(Exif, retain_location(location(Medium), Policy));
        false -> Exif
    end,
    case map_size(Exif1) of 0 -> Base1; _ -> Base1#{<<"exif">> => Exif1} end.

keys(<<"keywords">>) -> [<<"keywords">>];
keys(<<"credit_source">>) -> [<<"credit">>, <<"source">>, <<"source_url">>];
keys(<<"license">>) -> [<<"license">>, <<"usage_terms">>, <<"rights_web_statement">>];
keys(<<"title">>) -> [<<"document_name">>];
keys(<<"description">>) -> [<<"image_description">>];
keys(<<"creator">>) -> [<<"artist">>];
keys(<<"copyright">>) -> [<<"copyright">>];
keys(<<"focus_point">>) -> [<<"subject_area">>];
keys(<<"capture_date">>) -> [<<"date_time">>, <<"date_time_original">>, <<"date_time_digitized">>];
keys(<<"camera">>) -> [
    <<"make">>, <<"model">>, <<"lens_make">>, <<"lens_model">>, <<"lens_specification">>,
    <<"focal_length">>, <<"focal_length_in_35mm_film">>, <<"digital_zoom_ratio">>,
    <<"subject_distance">>, <<"subject_distance_range">>,
    <<"f_number">>, <<"aperture_value">>, <<"max_aperture_value">>,
    <<"exposure_time">>, <<"shutter_speed_value">>, <<"exposure_program">>, <<"exposure_mode">>,
    <<"exposure_bias_value">>, <<"exposure_index">>, <<"iso_speed_ratings">>,
    <<"brightness_value">>, <<"metering_mode">>, <<"light_source">>,
    <<"flash">>, <<"flash_energy">>, <<"white_balance">>
];
keys(_) -> [].

retain_location(_, #{<<"location">> := <<"remove">>}) -> #{};
retain_location({Lat, Lng}, #{<<"location">> := <<"rounded">>, <<"precision">> := Precision}) ->
    Scale = math:pow(10, Precision),
    #{<<"gps_latitude">> => round(Lat * Scale) / Scale,
      <<"gps_longitude">> => round(Lng * Scale) / Scale};
retain_location({Lat, Lng}, _) -> #{<<"gps_latitude">> => Lat, <<"gps_longitude">> => Lng};
retain_location(undefined, _) -> #{}.

%% @doc Signed, validated EXIF or XMP coordinates. Never return only half a pair.
-spec location(map()) -> {number(), number()} | undefined.
location(Medium) ->
    Exif0 = maps:get(<<"exif">>, Medium, #{}),
    Exif = case Exif0 of
        M when is_map(M) -> M;
        L when is_list(L) ->
            {ok, M} = z_props:from_list(L),
            M;
        _ -> #{}
    end,
    XMP = lists:foldl(fun(T, A) -> xmp_location(T, #{}, A) end, #{}, maps:get(<<"xmp">>, Medium, [])),
    E = maps:merge(XMP, Exif),
    Lat = coordinate(maps:get(<<"gps_latitude">>, E, undefined), maps:get(<<"gps_latitude_ref">>, E, undefined)),
    Lng = coordinate(maps:get(<<"gps_longitude">>, E, undefined), maps:get(<<"gps_longitude_ref">>, E, undefined)),
    case {Lat, Lng} of
        {A, B} when is_number(A), is_number(B), abs(A) =< 90, abs(B) =< 180 -> {A, B};
        _ -> undefined
    end.

coordinate([{ratio,D,DF},{ratio,M,MF},{ratio,S,SF}], Ref)
        when is_number(D), is_number(M), is_number(S),
             is_number(DF), is_number(MF), is_number(SF), DF > 0, MF > 0, SF > 0 ->
    signed(D/DF + M/MF/60 + S/SF/3600, Ref);
coordinate(N, Ref) when is_number(N) -> signed(N, Ref);
coordinate(Bin, Ref) when is_binary(Bin), byte_size(Bin) < 100 ->
    case re:run(Bin, <<"^([0-9]+(?:\\.[0-9]+)?),([0-9]+(?:\\.[0-9]+)?)([NSEW])$">>, [{capture, all_but_first, binary}]) of
        {match, [D, M, R]} -> signed(z_convert:to_float(D) + z_convert:to_float(M)/60, R);
        nomatch -> try signed(z_convert:to_float(Bin), Ref) catch _:_ -> undefined end
    end;
coordinate(_, _) -> undefined.

signed(N, Ref) when Ref =:= <<"S">>; Ref =:= <<"W">>; Ref =:= "S"; Ref =:= "W" -> -abs(N);
signed(N, _) -> N.

xmp_location(#{<<"name">> := Name, <<"attributes">> := Attrs, <<"children">> := Children}, NS, Acc) ->
    NS1 = maps:fold(fun
        (<<"xmlns:", P/binary>>, URI, A) -> A#{P => URI};
        (_, _, A) -> A
    end, NS, Attrs),
    Text = iolist_to_binary([B || B <- Children, is_binary(B)]),
    Acc1 = xmp_value(Name, Text, NS1, Acc),
    Acc2 = maps:fold(fun(K, V, A) -> xmp_value(K, V, NS1, A) end, Acc1, Attrs),
    lists:foldl(fun(T, A) -> xmp_location(T, NS1, A) end, Acc2, Children);
xmp_location(_, _, Acc) -> Acc.

xmp_value(Name, Value, NS, Acc) ->
    case binary:split(Name, <<":">>) of
        [Prefix, Field] ->
            case {maps:get(Prefix, NS, undefined), Field} of
                {<<"http://ns.adobe.com/exif/1.0/">>, <<"GPSLatitude">>} -> Acc#{<<"gps_latitude">> => Value};
                {<<"http://ns.adobe.com/exif/1.0/">>, <<"GPSLongitude">>} -> Acc#{<<"gps_longitude">> => Value};
                _ -> Acc
            end;
        _ -> Acc
    end.
