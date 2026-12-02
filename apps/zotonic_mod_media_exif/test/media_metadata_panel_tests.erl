%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for displaying extracted media metadata.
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

-module(media_metadata_panel_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

metadata_panel_test() ->
    Unsafe = <<"<script>alert(1)</script>">>,
    Tree = #{<<"name">> => <<"dc:description">>,
        <<"attributes">> => #{<<"xml:lang">> => <<"nl">>, <<"xmlns:dc">> => <<"namespace">>},
        <<"children">> => [Unsafe]},
    Html = render(#{
        <<"exif">> => #{<<"artist">> => Unsafe},
        <<"pdf">> => #{Unsafe => Unsafe},
        <<"comments">> => [Unsafe, <<"Second comment\nNew line">>],
        <<"iptc">> => #{<<"2:25">> => [Unsafe, <<"Second keyword">>]},
        <<"png_text">> => #{Unsafe => [#{<<"text">> => Unsafe,
            <<"language">> => <<"nl">>, <<"translated_keyword">> => Unsafe}]},
        <<"xmp">> => [Tree]
    }),
    lists:foreach(fun(Text) -> ?assertNotEqual(nomatch, binary:match(Html, Text)) end,
        [<<"EXIF">>, <<"PDF">>, <<"Comments">>, <<"IPTC">>, <<"PNG text">>, <<"XMP">>,
         <<"Second keyword">>, <<"Second comment<br">>, <<"dc:description / @xml:lang">>,
         <<"&lt;script&gt;">>]),
    ?assertEqual(nomatch, binary:match(Html, <<"<script>">>)),
    ?assertEqual(nomatch, binary:match(Html, <<"xmlns:dc">>)).

keywords_panel_test() ->
    Html = render(#{<<"exif">> => #{<<"keywords">> => [<<"Landscape">>, <<"<Nature>">>]}}),
    ?assertNotEqual(nomatch, binary:match(Html, <<"Landscape, &lt;Nature&gt;">>)).

empty_panel_test() ->
    ?assertEqual(<<>>, string:trim(render(#{}))).

xmp_arrays_test() ->
    Child = fun(Value) -> #{<<"name">> => <<"rdf:li">>, <<"attributes">> => #{},
        <<"children">> => [Value]} end,
    Tree = #{<<"name">> => <<"rdf:Seq">>, <<"attributes">> => #{},
        <<"children">> => [Child(<<"one">>), Child(<<"two">>)]},
    ?assertEqual([{<<"rdf:Seq[1] / rdf:li">>, <<"one">>},
                  {<<"rdf:Seq[2] / rdf:li">>, <<"two">>}],
        filter_media_xmp_rows:media_xmp_rows([Tree], #context{})).

render(Medium) ->
    {ok, _} = application:ensure_all_started(template_compiler),
    Filename = filename:join(code:priv_dir(zotonic_mod_media_exif),
        "templates/_admin_edit_media_metadata_extra.tpl"),
    {ok, Source} = file:read_file(Filename),
    Context = #context{language = [en]},
    {ok, Module} = template_compiler:compile_binary(Source, Filename, [], Context),
    iolist_to_binary(Module:render(#{<<"medium">> => Medium}, #{}, Context)).
