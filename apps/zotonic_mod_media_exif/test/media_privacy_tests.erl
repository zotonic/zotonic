%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for media privacy configuration and metadata filtering.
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

-module(media_privacy_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

legacy_test() ->
    P = z_media_metadata_privacy:defaults(),
    ?assertEqual({ok, P}, z_media_metadata_privacy:validate(#{})),
    ?assertEqual(medium(), z_media_metadata_privacy:filter(medium(), P)).

selected_test() ->
    M = z_media_metadata_privacy:filter(medium(), z_media_metadata_privacy:preset()),
    ?assertMatch(#{<<"orientation">> := 6, <<"width">> := 100,
        <<"exif">> := #{<<"document_name">> := <<"Title">>, <<"image_description">> := <<"Caption">>,
            <<"copyright">> := <<"Rights">>}}, M),
    ?assertEqual([<<"exif">>, <<"orientation">>, <<"width">>], lists:sort(maps:keys(M))),
    ?assertEqual(3, map_size(maps:get(<<"exif">>, M))).

none_test() ->
    P = (z_media_metadata_privacy:defaults())#{<<"retain">> => <<"none">>},
    ?assertEqual(#{<<"orientation">> => 6, <<"width">> => 100}, z_media_metadata_privacy:filter(medium(), P)).

focus_point_test() ->
    Point = {25, 50},
    Medium = #{<<"width">> => 100, <<"height">> => 200, <<"subject_point">> => Point,
        <<"exif">> => #{<<"subject_area">> => [25, 50, 10, 10], <<"artist">> => <<"Private author">>}},
    Defaults = z_media_metadata_privacy:defaults(),
    ?assert(lists:member(<<"focus_point">>, maps:get(<<"fields">>, Defaults))),
    Preset = z_media_metadata_privacy:preset(),
    Kept = z_media_metadata_privacy:filter(Medium, Preset),
    ?assertMatch(#{<<"subject_point">> := Point,
        <<"exif">> := #{<<"subject_area">> := [25, 50, 10, 10]}}, Kept),
    ?assertNot(maps:is_key(<<"artist">>, maps:get(<<"exif">>, Kept))),
    ?assertEqual(Kept, z_media_metadata_privacy:filter(Kept, Preset)),
    lists:foreach(fun(Policy) ->
        Filtered = z_media_metadata_privacy:filter(Medium, Policy),
        ?assertNot(maps:is_key(<<"subject_point">>, Filtered)),
        ?assertNot(maps:is_key(<<"subject_area">>, maps:get(<<"exif">>, Filtered, #{})))
    end, [Preset#{<<"fields">> => [<<"title">>]}, Preset#{<<"retain">> => <<"none">>}]),
    meck:new(m_media_privacy, [passthrough]),
    try
        meck:expect(m_media_privacy, policy, fun(_) -> {ok, Preset} end),
        Props = mod_media_exif:observe_media_upload_rsc_props(#media_upload_rsc_props{options = [],
            id = insert_rsc, mime = <<"image/jpeg">>, medium = Kept}, #{}, #context{}),
        ?assertMatch(#{<<"medium_edit_settings">> := #{
            <<"crop_center_x">> := 0.25, <<"crop_center_y">> := 0.25}}, Props)
    after meck:unload(m_media_privacy) end.

camera_fields_test() ->
    Camera = #{<<"make">> => <<"Example">>, <<"model">> => <<"Camera">>,
        <<"lens_make">> => <<"Example">>, <<"lens_model">> => <<"35mm">>,
        <<"lens_specification">> => [{ratio,35,1},{ratio,35,1},{ratio,2,1},{ratio,2,1}],
        <<"focal_length">> => {ratio,35,1}, <<"f_number">> => {ratio,28,10},
        <<"aperture_value">> => {ratio,3,1}, <<"exposure_time">> => {ratio,1,125},
        <<"shutter_speed_value">> => {ratio,7,1}, <<"iso_speed_ratings">> => [200],
        <<"exposure_bias_value">> => {ratio,-1,3}, <<"exposure_mode">> => <<"Manual exposure">>,
        <<"metering_mode">> => 5, <<"flash">> => 0, <<"white_balance">> => <<"Auto white balance">>},
    Exif = Camera#{<<"body_serial_number">> => <<"private body">>,
        <<"lens_serial_number">> => <<"private lens">>, <<"image_unique_id">> => <<"private id">>,
        <<"maker_note">> => <<"private note">>, <<"date_time_original">> => <<"2026:12:01 12:00:00">>},
    Medium = #{<<"exif">> => Exif},
    Policy = (z_media_metadata_privacy:preset())#{<<"fields">> => [<<"camera">>]},
    ?assertEqual(#{<<"exif">> => Camera}, z_media_metadata_privacy:filter(Medium, Policy)),
    ?assertEqual(#{}, z_media_metadata_privacy:filter(Medium, Policy#{<<"fields">> => []})).

rights_keywords_retention_test() ->
    Medium = #{<<"iptc">> => #{<<"2:25">> => [<<"Nature">>, <<"Birds">>, <<"Nature">>],
        <<"2:110">> => [<<"Photo agency">>], <<"2:115">> => [<<"Archive 123">>]},
        <<"exif">> => #{<<"keywords">> => [<<"Nature">>, <<"Landscape">>],
            <<"license">> => <<"https://creativecommons.org/licenses/by/4.0/">>,
            <<"usage_terms">> => <<"Credit required">>,
            <<"source_url">> => <<"https://example.com/source">>}},
    Policy = (z_media_metadata_privacy:preset())#{<<"fields">> =>
        [<<"keywords">>, <<"credit_source">>, <<"license">>]},
    Filtered = z_media_metadata_privacy:filter(Medium, Policy),
    Exif = maps:get(<<"exif">>, Filtered),
    ?assertEqual([<<"Nature">>, <<"Landscape">>, <<"Birds">>], maps:get(<<"keywords">>, Exif)),
    ?assertEqual(<<"Photo agency">>, maps:get(<<"credit">>, Exif)),
    ?assertEqual(Filtered, z_media_metadata_privacy:filter(Filtered, Policy)),
    ?assertEqual(#{}, z_media_metadata_privacy:filter(Medium, Policy#{<<"retain">> => <<"none">>})),
    meck:new(m_media_privacy, [passthrough]),
    try
        lists:foreach(fun({P, ExpectedRights}) ->
            meck:expect(m_media_privacy, policy, fun(_) -> {ok, P} end),
            Prepared = mod_media_exif:observe_media_upload_props(#media_upload_props{id = insert_rsc, mime = <<"image/jpeg">>, options = []}, Medium, #context{}),
            Props = mod_copyright:observe_media_upload_rsc_props(#media_upload_rsc_props{options = [],
                id = insert_rsc, mime = <<"image/jpeg">>, medium = Prepared}, #{}, #context{}),
            ?assertEqual(ExpectedRights, maps:get(<<"rights">>, Props, undefined)),
            case ExpectedRights of
                undefined -> ?assertEqual(#{}, Props);
                _ ->
                    ?assertEqual(<<"Photo agency">>, maps:get(<<"rights_attribution">>, Props)),
                    ?assertEqual(<<"Archive 123">>, iolist_to_binary(maps:get(<<"provenance_html">>, Props)))
            end
        end, [{Policy, <<"BY">>}, {z_media_metadata_privacy:defaults(), <<"BY">>},
            {Policy#{<<"retain">> => <<"none">>}, undefined}])
    after meck:unload(m_media_privacy) end.

replacement_privacy_test() ->
    Policy = (z_media_metadata_privacy:defaults())#{<<"retain">> => <<"none">>},
    Props = #{<<"title">> => <<"Editorial title">>, <<"rights">> => <<"CR">>,
        <<"location_lat">> => 10},
    meck:new(m_media_privacy, [passthrough]),
    try
        meck:expect(m_media_privacy, policy, fun(_) -> {ok, Policy} end),
        Medium = mod_media_exif:observe_media_upload_props(#media_upload_props{
            id = 123, mime = <<"image/jpeg">>, options = []}, medium(), #context{}),
        Event = #media_upload_rsc_props{id = 123, mime = <<"image/jpeg">>, medium = Medium,
            options = [{media_metadata_update, true}, {media_metadata_keep_text, false}]},
        ?assertEqual(Props, mod_media_exif:observe_media_upload_rsc_props(Event, Props, #context{})),
        ?assertEqual(Props, mod_copyright:observe_media_upload_rsc_props(Event, Props, #context{}))
    after meck:unload(m_media_privacy) end.

rounding_test() ->
    P = (z_media_metadata_privacy:defaults())#{<<"location">> => <<"rounded">>, <<"precision">> => 2},
    M = z_media_metadata_privacy:filter(medium(), P),
    ?assertEqual({-52.12, -4.12}, z_media_metadata_privacy:location(M)),
    E = maps:get(<<"exif">>, M),
    ?assertNot(maps:is_key(<<"gps_latitude_ref">>, E)),
    ?assertNot(maps:is_key(<<"gps_altitude">>, E)),
    ?assertNot(maps:is_key(<<"camera_serial_number">>, E)),
    ?assertNot(maps:is_key(<<"xmp">>, M)),
    ?assertNot(maps:is_key(<<"pdf">>, M)),
    ?assertEqual(M, z_media_metadata_privacy:filter(M, P)).

xmp_location_test() ->
    M = z_media_metadata:from_xmp(<<"<x:xmpmeta xmlns:x='adobe:ns:meta/' xmlns:e='http://ns.adobe.com/exif/1.0/' e:GPSLatitude='52,30.5S'><e:GPSLongitude>4,30.0W</e:GPSLongitude></x:xmpmeta>">>),
    {Lat, Lng} = z_media_metadata_privacy:location(M),
    ?assert(abs(Lat + 52.5083333333) < 0.000001),
    ?assertEqual(-4.5, Lng),
    P = (z_media_metadata_privacy:defaults())#{<<"location">> => <<"remove">>},
    ?assertEqual(undefined, z_media_metadata_privacy:location(z_media_metadata_privacy:filter(M, P))).

invalid_policy_test() ->
    lists:foreach(fun(P) -> ?assertEqual({error, metadata_privacy_config}, z_media_metadata_privacy:validate(P)) end,
        [#{<<"precision">> => -1}, #{<<"precision">> => 7}, #{<<"strip">> => <<"true">>},
         #{<<"fields">> => [<<"raw_xmp">>]}, #{<<"unknown">> => true}, #{<<"retain">> => <<"invalid">>}]),
    ?assertEqual(undefined, z_media_metadata_privacy:location(#{<<"exif">> => #{
        <<"gps_latitude">> => 1000, <<"gps_longitude">> => 4}})).

authorization_test() ->
    P = z_media_metadata_privacy:preset(),
    lists:foreach(fun(C) ->
        ?assertEqual({error, eacces}, m_media_privacy:save(P, C)),
        ?assertEqual({error, eacces}, m_media_privacy:m_get([<<"settings">>], undefined, C))
    end, [#context{}, #context{user_id = 1, acl_is_read_only = true}]).

resource_defaults_test() ->
    meck:new(m_media_privacy, [passthrough]),
    try
        P = (z_media_metadata_privacy:defaults())#{<<"location">> => <<"rounded">>,
            <<"precision">> => 2, <<"import_summary">> => false, <<"import_body">> => false},
        meck:expect(m_media_privacy, policy, fun(_) -> {ok, P} end),
        Props = mod_media_exif:observe_media_upload_rsc_props(#media_upload_rsc_props{options = [],
            id = insert_rsc, mime = <<"image/jpeg">>, medium = medium()},
            #{<<"location_lat">> => 10, <<"location_lng">> => 20}, #context{}),
        ?assertEqual(10, maps:get(<<"location_lat">>, Props)),
        ?assertEqual(20, maps:get(<<"location_lng">>, Props)),
        ?assertEqual(<<"Title">>, maps:get(<<"title">>, Props)),
        ?assertNot(maps:is_key(<<"summary">>, Props)),
        ?assertNot(maps:is_key(<<"body">>, Props))
    after meck:unload(m_media_privacy) end.

prepare_failure_test() ->
    meck:new(m_media_privacy, [passthrough]),
    meck:new(z_media_exiftool, [passthrough]),
    try
        meck:expect(m_media_privacy, policy, fun(_) -> {ok, z_media_metadata_privacy:preset()} end),
        meck:expect(z_media_exiftool, available, fun(_) -> false end),
        Event = #media_upload_prepare{temp_dir = <<"/tmp">>},
        U = #media_upload_preprocess{mime = <<"image/jpeg">>, file = <<"/tmp/in.jpg">>, medium = medium()},
        ?assertEqual({error, metadata_strip_unavailable}, z_media_privacy_upload:prepare(Event, U, #context{})),
        ?assertEqual({error, rejected}, z_media_privacy_upload:prepare(Event, {error, rejected}, #context{})),
        #media_upload_preprocess{medium = PDF} = z_media_privacy_upload:prepare(Event,
            U#media_upload_preprocess{mime = <<"application/pdf">>}, #context{}),
        ?assertEqual(<<"unsupported">>, maps:get(<<"metadata_stripping">>, PDF)),
        ?assertNot(maps:is_key(<<"pdf">>, PDF))
    after meck:unload([m_media_privacy,z_media_exiftool]) end.

medium() -> #{<<"width">> => 100, <<"orientation">> => 6,
    <<"exif">> => #{<<"document_name">> => <<"Title">>, <<"image_description">> => <<"Caption">>,
        <<"copyright">> => <<"Rights">>, <<"artist">> => <<"Private author">>,
        <<"gps_latitude">> => [{ratio,52,1},{ratio,7,1},{ratio,244416,10000}],
        <<"gps_longitude">> => 4.123456, <<"gps_latitude_ref">> => <<"S">>,
        <<"gps_longitude_ref">> => <<"W">>, <<"gps_altitude">> => 123,
        <<"camera_serial_number">> => <<"private serial">>},
    <<"iptc">> => #{<<"2:90">> => [<<"Private city">>]},
    <<"png_text">> => #{<<"Location">> => [#{<<"text">> => <<"52.123456">>}]},
    <<"pdf">> => #{<<"CustomLocation">> => <<"52.123456">>},
    <<"comments">> => [<<"52.123456">>],
    <<"xmp">> => [#{<<"name">> => <<"secret">>, <<"attributes">> => #{}, <<"children">> => [<<"52.123456">>]}]}.

form_validation_test() ->
    {ok, P} = m_media_privacy:from_form([{<<"strip">>,<<"1">>},{<<"retain">>,<<"selected">>},
        {<<"field_title">>,<<"1">>},{<<"location">>,<<"rounded">>},{<<"precision">>,<<"2">>}]),
    ?assertEqual(true,maps:get(<<"strip">>,P)),
    ?assertEqual([<<"title">>],maps:get(<<"fields">>,P)),
    ?assertEqual(false,maps:get(<<"import_body">>,P)),
    ?assertEqual({error,metadata_privacy_config},m_media_privacy:from_form([{<<"precision">>,<<"bad">>}])).

save_and_load_test() ->
    meck:new(m_config,[passthrough]),
    try
        Parent = self(),
        P = z_media_metadata_privacy:preset(),
        meck:expect(m_config,set_value,fun(mod_media_exif,metadata_privacy,JSON,_) ->
            Parent ! {settings,JSON},ok
        end),
        ?assertEqual(ok,m_media_privacy:save(P,#context{user_id=1})),
        receive {settings,JSON} ->
            ?assertEqual(P,z_json:decode(JSON)),
            meck:expect(m_config,get_value,fun(mod_media_exif,metadata_privacy,_) -> JSON end)
        end,
        ?assertEqual({ok,P},m_media_privacy:policy(#context{})),
        meck:expect(m_config,get_value,fun(_,_,_) -> <<"bad JSON">> end),
        ?assertEqual({error,metadata_privacy_config},m_media_privacy:policy(#context{}))
    after meck:unload(m_config) end.

privacy_templates_test() ->
    application:ensure_all_started(template_compiler),
    application:ensure_all_started(zotonic_notifier),
    meck:new(z_template_compiler_runtime,[passthrough]),
    try
        meck:expect(z_template_compiler_runtime,get_template_msgctxt,fun(_,_) -> undefined end),
        meck:expect(z_template_compiler_runtime,model_call,fun(acl,Path,Msg,C) -> m_acl:m_get(Path,Msg,C) end),
        % The optional mediarunner checkout tests its dashboard in its own suite.
        Files = ["apps/zotonic_mod_admin_config/priv/templates/admin_config_privacy.tpl",
            "apps/zotonic_mod_media_exif/priv/templates/_admin_config_privacy_panel.tpl",
            "apps/zotonic_mod_admin/priv/templates/_admin_status_media.tpl",
            "apps/zotonic_mod_admin/priv/templates/_admin_status_media_tools.tpl",
            "apps/zotonic_mod_admin/priv/templates/_media_upload_metadata_options.tpl",
            "apps/zotonic_mod_admin/priv/templates/_action_dialog_media_upload_tab_upload.tpl",
            "apps/zotonic_mod_fileuploader/priv/templates/_html_body_admin.tpl"],
        lists:foreach(fun(F) ->
            {ok,Source}=file:read_file(F),
            ?assertMatch({ok,_},template_compiler:compile_binary(Source,F,[{runtime,z_template_compiler_runtime}],#context{}))
        end, Files),
        F = "apps/zotonic_mod_media_exif/priv/templates/_admin_config_privacy_panel.tpl",
        {ok,Source}=file:read_file(F),
        {ok,M}=template_compiler:compile_binary(Source,F,[{runtime,z_template_compiler_runtime}],#context{}),
        ?assertEqual(<<>>,string:trim(iolist_to_binary(M:render(#{},#{},#context{}))))
    after meck:unload(z_template_compiler_runtime) end.

prepare_new_file_test() ->
    meck:new(m_media_privacy,[passthrough]),
    meck:new(z_media_metadata_strip,[passthrough]),
    Dir=z_tempfile:new("-privacy-test"),ok=file:make_dir(Dir),
    try
        meck:expect(m_media_privacy,policy,fun(_) -> {ok,z_media_metadata_privacy:preset()} end),
        meck:expect(z_media_metadata_strip,strip,fun(_,Out,_,_) -> file:write_file(Out,<<"clean">>) end),
        U=#media_upload_preprocess{mime = <<"image/jpeg">>,file = <<"/tmp/input.jpg">>,
            medium=(medium())#{<<"filename">> => <<"old.jpg">>,<<"digest">> => <<"old hash">>}},
        #media_upload_preprocess{file=Output,medium=Medium}=z_media_privacy_upload:prepare(
            #media_upload_prepare{temp_dir=Dir},U,#context{}),
        ?assertEqual({ok,<<"clean">>},file:read_file(Output)),
        ?assertEqual(5,maps:get(<<"size">>,Medium)),
        ?assertEqual(true,maps:get(<<"metadata_stripped">>,Medium)),
        ?assertNot(maps:is_key(<<"filename">>,Medium)),
        ?assertNot(maps:is_key(<<"digest">>,Medium))
    after
        file:del_dir_r(Dir),meck:unload([m_media_privacy,z_media_metadata_strip])
    end.
