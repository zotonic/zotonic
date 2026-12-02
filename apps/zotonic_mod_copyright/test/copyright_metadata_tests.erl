%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Test media metadata imports into copyright and provenance properties.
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

-module(copyright_metadata_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

import_test() ->
    Props = import(#{<<"credit">> => <<"Photo agency">>, <<"source">> => <<"Archive & collection\nItem 123">>,
        <<"source_url">> => <<"https://example.com/item/123">>,
        <<"license">> => <<"https://creativecommons.org/licenses/by-sa/4.0/">>}, #{}),
    ?assertEqual(<<"Photo agency">>, maps:get(<<"rights_attribution">>, Props)),
    ?assertEqual(<<"https://example.com/item/123">>, maps:get(<<"provenance_url">>, Props)),
    ?assertEqual(<<"BY,SA">>, maps:get(<<"rights">>, Props)),
    ?assertNotEqual(nomatch, binary:match(iolist_to_binary(maps:get(<<"provenance_html">>, Props)), <<"&amp;">>)),
    ?assertNot(maps:is_key(<<"rights_year">>, Props)).

licenses_test() ->
    lists:foreach(fun({Value, Expected}) ->
        ?assertEqual(Expected, maps:get(<<"rights">>, import(#{<<"license">> => Value}, #{})))
    end, [{<<"BY">>, <<"BY">>}, {<<"CC BY 4.0">>, <<"BY">>},
        {<<"http://creativecommons.org/licenses/by/4.0">>, <<"BY">>},
        {<<"https://rightsstatements.org/vocab/InC/1.0/">>, <<"InC">>},
        {<<"https://creativecommons.org/publicdomain/zero/1.0/">>, <<"CC0">>}]),
    lists:foreach(fun(Value) ->
        ?assertEqual(#{}, import(#{<<"license">> => Value}, #{}))
    end, [<<"https://creativecommons.org/licenses/by/3.0/">>,
        <<"https://creativecommons.org.evil.example/licenses/by/4.0/">>,
        <<"https://user@creativecommons.org/licenses/by/4.0/">>,
        <<"https://creativecommons.org/licenses/by/4.0/?different=terms">>,
        <<"CC BY 3.0">>, <<"ask the photographer">>, <<"javascript:alert(1)">>]),
    ?assertEqual(#{<<"rights">> => <<"BY">>}, import(#{<<"usage_terms">> => <<"CC BY 4.0">>}, #{})),
    ?assertEqual(#{}, import(#{<<"copyright">> => <<"Public Domain">>,
        <<"date_time_original">> => <<"2026:12:01 00:00:00">>}, #{})).

source_urls_and_escaping_test() ->
    ?assertEqual(#{<<"provenance_url">> => <<"https://example.com/item">>},
        import(#{<<"source">> => <<"https://example.com/item">>}, #{})),
    Props = import(#{<<"source_url">> => <<"javascript:alert(1)">>,
        <<"source">> => <<"<script>alert(1)</script><b>Archive</b> & collection">>}, #{}),
    ?assertNot(maps:is_key(<<"provenance_url">>, Props)),
    HTML = iolist_to_binary(maps:get(<<"provenance_html">>, Props)),
    ?assertEqual(nomatch, binary:match(HTML, <<"<script">>)),
    ?assertEqual(nomatch, binary:match(HTML, <<"<b>">>)),
    ?assertNotEqual(nomatch, binary:match(HTML, <<"&amp;">>)).

preserve_editorial_test() ->
    Props = #{<<"rights">> => <<"CR">>, <<"rights_attribution">> => <<"Editor">>,
        <<"rights_year">> => <<"2020">>, <<"provenance_url">> => <<"https://example.com/editor">>,
        <<"provenance_html">> => #trans{tr = [{en, <<>>}, {nl, <<"Archief">>}]}},
    Exif = #{<<"license">> => <<"BY">>, <<"credit">> => <<"Agency">>,
        <<"source">> => <<"Collection">>, <<"source_url">> => <<"https://example.com/source">>},
    ?assertEqual(Props, import(Exif, Props)),
    ?assertEqual(#{}, mod_copyright:observe_media_upload_rsc_props(#media_upload_rsc_props{options = [],
        id = 123, mime = <<"image/jpeg">>, medium = #{<<"exif">> => Exif}}, #{}, #context{})),
    ?assertEqual(#{}, mod_copyright:observe_media_upload_rsc_props(#media_upload_rsc_props{options = [],
        id = insert_rsc, mime = <<"application/zip">>, medium = #{<<"exif">> => Exif}}, #{}, #context{})),
    ?assertEqual(#{<<"rights">> => <<"BY">>}, mod_copyright:observe_media_upload_rsc_props(
        #media_upload_rsc_props{options = [], id = insert_rsc, mime = <<"application/pdf">>,
            medium = #{<<"exif">> => #{<<"license">> => <<"BY">>}}}, #{}, #context{})).

replacement_metadata_test() ->
    Props = #{<<"rights">> => <<"CR">>, <<"rights_attribution">> => <<"Editor">>,
        <<"provenance_url">> => <<"https://example.com/existing">>},
    Event = #media_upload_rsc_props{id = 123, mime = <<"image/jpeg">>,
        medium = #{<<"exif">> => #{<<"license">> => <<"BY">>, <<"credit">> => <<"Agency">>}},
        options = [{media_metadata_update, true}, {media_metadata_keep_text, true}]},
    ?assertEqual(Props#{<<"rights">> => <<"BY">>, <<"rights_attribution">> => <<"Agency">>},
        mod_copyright:observe_media_upload_rsc_props(Event, Props, #context{})),
    ?assertEqual(Props, mod_copyright:observe_media_upload_rsc_props(
        Event#media_upload_rsc_props{medium = #{}}, Props, #context{})).

import(Exif, Props) ->
    mod_copyright:observe_media_upload_rsc_props(#media_upload_rsc_props{options = [],
        id = insert_rsc, mime = <<"image/jpeg">>, medium = #{<<"exif">> => Exif}}, Props, #context{}).
