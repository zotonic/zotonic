%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for importing resource properties from media metadata.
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

-module(media_metadata_import_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

empty_metadata_test() ->
    ?assertEqual(#{}, z_media_metadata_import:props(#{})).

legacy_exif_test() ->
    ?assertEqual(<<"Legacy title">>, maps:get(<<"title">>,
        import(#{<<"exif">> => [{document_name, <<"Legacy title">>}]}, #{}))).

named_metadata_test() ->
    Props = import(#{<<"exif">> => #{<<"document_name">> => <<"Metadata title">>,
        <<"image_description">> => <<"A short description">>}}, #{}),
    ?assertEqual(<<"Metadata title">>, maps:get(<<"title">>, Props)),
    ?assertEqual(<<"A short description">>, maps:get(<<"summary">>, Props)),
    ?assertEqual(false, maps:is_key(<<"body">>, Props)).

iptc_fallback_test() ->
    Props = import(#{<<"iptc">> => #{
        <<"2:5">> => [<<" ">>, <<"Ren", 233>>],
        <<"2:105">> => [<<"Headline">>],
        <<"2:120">> => [<<"Caption">>]
    }}, #{}),
    ?assertEqual(<<"René"/utf8>>, maps:get(<<"title">>, Props)),
    ?assertEqual(<<"Caption">>, maps:get(<<"summary">>, Props)).

long_description_test() ->
    Description = <<"An opening paragraph.\n\nFull details on a second paragraph.">>,
    Props = import(#{<<"exif">> => #{<<"image_description">> => Description}}, #{}),
    ?assertEqual(<<"An opening paragraph.">>, maps:get(<<"title">>, Props)),
    ?assertEqual(<<"An opening paragraph.">>, maps:get(<<"summary">>, Props)),
    ?assertEqual(z_html:nl2br(Description), maps:get(<<"body">>, Props)).

preserve_supplied_text_test() ->
    Supplied = #{<<"title">> => #trans{tr = [{en, <<>>}, {nl, <<"Titel">>}]},
        <<"summary">> => <<"Editorial summary">>, <<"body">> => <<"<p>Edited</p>">>},
    Props = import(#{<<"exif">> => #{<<"document_name">> => <<"Metadata title">>,
        <<"image_description">> => <<"Summary\n\nDetails">>}}, Supplied),
    ?assertEqual(Supplied, maps:with(maps:keys(Supplied), Props)).

comments_and_empty_fields_test() ->
    Props = import(#{<<"comments">> => [<<>>, <<"\t\n">>, <<"Comment title\n\nDetails">>]},
        #{<<"title">> => <<" ">>, <<"summary">> => <<>>, <<"body">> => undefined}),
    ?assertEqual(<<"Comment title">>, maps:get(<<"title">>, Props)),
    ?assertEqual(<<"Comment title">>, maps:get(<<"summary">>, Props)),
    ?assertNotEqual(undefined, maps:get(<<"body">>, Props)).

filename_fallback_test() ->
    Props = import(#{<<"original_filename">> => <<"filename.jpg">>,
        <<"comments">> => [<<255>>, <<0, 0>>, <<"<b> </b>">>]}, #{<<"title">> => <<"  ">>}),
    % m_media's existing filename fallback runs after the observer.
    ?assert(z_utils:is_empty(maps:get(<<"title">>, Props))),
    ?assertEqual(false, maps:is_key(<<"summary">>, Props)).

replacement_and_non_image_test() ->
    Medium = #{<<"exif">> => #{<<"document_name">> => <<"New title">>}},
    lists:foreach(fun({Id, Mime}) ->
        Props = observe(
            #media_upload_rsc_props{id = Id, mime = Mime, medium = Medium, options = []}, #{}),
        ?assertEqual(false, maps:is_key(<<"title">>, Props)),
        ?assertEqual(false, maps:is_key(<<"summary">>, Props))
    end, [{123, <<"image/jpeg">>}, {insert_rsc, <<"application/zip">>}]).

unicode_and_escaping_test() ->
    Long = binary:copy(<<"é"/utf8>>, 500),
    Props = import(#{<<"exif">> => #{<<"document_name">> => Long,
        <<"image_description">> => <<Long/binary, "\n\n<script>alert(1)</script><b>Text</b> & more">>}}, #{}),
    ?assert(is_list(unicode:characters_to_list(maps:get(<<"title">>, Props)))),
    ?assert(is_list(unicode:characters_to_list(maps:get(<<"summary">>, Props)))),
    Body = maps:get(<<"body">>, Props),
    ?assertEqual(nomatch, binary:match(Body, <<"<script">>)),
    ?assertEqual(nomatch, binary:match(Body, <<"<b>">>)),
    ?assertNotEqual(nomatch, binary:match(Body, <<"&amp; more">>)).

import(Medium, Props) ->
    observe(
        #media_upload_rsc_props{id = insert_rsc, mime = <<"image/jpeg">>, medium = Medium,
            options = [{is_force_medium_props, false}]}, Props).

pdf_import_test() ->
    Medium = z_media_exiftool:decode(z_json:encode([#{<<"PDF:Title">> => <<"PDF title">>,
        <<"PDF:Subject">> => <<"Summary.\n\nFull description.">>}])),
    Props = observe(
        #media_upload_rsc_props{id = insert_rsc, mime = <<"application/pdf">>,
            medium = Medium, options = []}, #{}),
    ?assertEqual(<<"PDF title">>, maps:get(<<"title">>, Props)),
    ?assertEqual(<<"Summary.">>, maps:get(<<"summary">>, Props)),
    ?assertNotEqual(nomatch, binary:match(maps:get(<<"body">>, Props), <<"Full description.">>)).

crop_center_test() ->
    lists:foreach(fun({Point, Expected}) ->
        Props = import(#{<<"width">> => 100, <<"height">> => 200,
            <<"subject_point">> => Point}, #{}),
        ?assertEqual(Expected, maps:get(<<"medium_edit_settings">>, Props))
    end, [
        {{50, 0}, #{<<"crop_center_x">> => 0.5, <<"crop_center_y">> => 0.0}},
        {{50, 100}, #{<<"crop_center_x">> => 0.5, <<"crop_center_y">> => 0.5}},
        {{101, 100}, #{}}
    ]).

capture_date_precedence_test() ->
    Original = <<"2024:01:02 03:04:05">>,
    Digitized = <<"2025:02:03 04:05:06">>,
    Modified = <<"2026:03:04 05:06:07">>,
    Dates = #{<<"date_time_original">> => Original,
        <<"date_time_digitized">> => Digitized, <<"date_time">> => Modified},
    lists:foreach(fun({Exif, Expected}) ->
        Props = import(#{<<"exif">> => Exif}, #{}),
        lists:foreach(fun(Key) -> ?assertEqual(Expected, maps:get(Key, Props)) end,
            [<<"date_start">>, <<"date_end">>, <<"org_pubdate">>])
    end, [
        {Dates, {{2024,1,2},{3,4,5}}},
        {maps:remove(<<"date_time_original">>, Dates), {{2025,2,3},{4,5,6}}},
        {Dates#{<<"date_time_original">> => <<"0000:00:00 00:00:00">>}, {{2025,2,3},{4,5,6}}},
        {Dates#{<<"date_time_original">> => <<>>, <<"date_time_digitized">> => <<"invalid">>},
            {{2026,3,4},{5,6,7}}}
    ]),
    Editorial = #{<<"date_start">> => {{2020,1,1},{0,0,0}},
        <<"date_end">> => {{2020,1,2},{0,0,0}}, <<"org_pubdate">> => {{2019,1,1},{0,0,0}}},
    Imported = import(#{<<"exif">> => Dates}, Editorial),
    ?assertEqual(Editorial, maps:with(maps:keys(Editorial), Imported)).

invalid_date_test() ->
    lists:foreach(fun(Date) ->
        Props = import(#{<<"exif">> => #{<<"date_time">> => Date}}, #{}),
        ?assertNot(maps:is_key(<<"date_start">>, Props)),
        ?assertNot(maps:is_key(<<"org_pubdate">>, Props))
    end, [<<"0000:00:00 00:00:00">>, <<"2026:02:31 12:00:00">>, <<"2026:01:01 24:00:00">>]),
    Props = import(#{<<"exif">> => #{<<"date_time">> => <<"2026:12:01 12:30:45">>}}, #{}),
    ?assertEqual({{2026,12,1},{12,30,45}}, maps:get(<<"date_start">>, Props)).

replacement_focus_point_test() ->
    Props = #{<<"medium_edit_settings">> => #{<<"contrast">> => 10}},
    Event = #media_upload_rsc_props{id = 123, mime = <<"image/jpeg">>,
        options = [{media_metadata_update, true}],
        medium = #{<<"width">> => 100, <<"height">> => 200, <<"subject_point">> => {25, 50}}},
    ?assertEqual(#{<<"medium_edit_settings">> => #{<<"contrast">> => 10,
        <<"crop_center_x">> => 0.25, <<"crop_center_y">> => 0.25}}, observe(Event, Props)).

replacement_metadata_test() ->
    Medium = #{<<"exif">> => #{<<"document_name">> => <<"New title">>,
        <<"image_description">> => <<"New summary.\n\nFull description.">>,
        <<"date_time_original">> => <<"2026:12:01 12:00:00">>,
        <<"gps_latitude">> => 52.1, <<"gps_longitude">> => 4.2}},
    Props = #{<<"title">> => <<"Old title">>, <<"summary">> => <<"Old summary">>,
        <<"body">> => <<"Old body">>, <<"date_start">> => {{2020,1,1},{0,0,0}},
        <<"location_lat">> => 10},
    Event = #media_upload_rsc_props{id = 123, mime = <<"image/jpeg">>, medium = Medium, options = []},
    ?assertEqual(Props, observe(Event, Props)),
    Options = [{media_metadata_update, true}],
    Kept = observe(Event#media_upload_rsc_props{options = Options}, Props),
    ?assertEqual(maps:with([<<"title">>, <<"summary">>, <<"body">>], Props),
        maps:with([<<"title">>, <<"summary">>, <<"body">>], Kept)),
    ?assertEqual({{2026,12,1},{12,0,0}}, maps:get(<<"date_start">>, Kept)),
    ?assertEqual(52.1, maps:get(<<"location_lat">>, Kept)),
    Updated = observe(Event#media_upload_rsc_props{options = [{media_metadata_keep_text, false} | Options]}, Props),
    ?assertEqual(<<"New title">>, maps:get(<<"title">>, Updated)),
    ?assertEqual(<<"New summary.">>, maps:get(<<"summary">>, Updated)),
    ?assertNotEqual(<<"Old body">>, maps:get(<<"body">>, Updated)),
    ?assertEqual(Props, observe(Event#media_upload_rsc_props{medium = #{},
        options = [{media_metadata_keep_text, false} | Options]}, Props)).

observe(Upload, Props) ->
    meck:new(m_config, [passthrough]),
    try
        meck:expect(m_config, get_value, fun(mod_media_exif, metadata_privacy, _) -> undefined end),
        mod_media_exif:observe_media_upload_rsc_props(Upload, Props, #context{})
    after meck:unload(m_config) end.
