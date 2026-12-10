%% @author Arjan Scherpenisse <arjan@scherpenisse.net>
%% @hidden

-module(z_lib_include_tests).

-include_lib("zotonic.hrl").

-include_lib("eunit/include/eunit.hrl").


uncollapse_test() ->
    ?assertEqual([],
                 z_lib_include:uncollapse("")),

    ?assertEqual([ <<"/a/b1.js">>, <<"/a/b2.js">>, <<"/a/b/c.js">>, <<"/a/b3.js">> ],
                 z_lib_include:uncollapse(<<"/a/b1~b2~b/c~/a/b3~63415422477.js">>)),
    ?assertEqual([ <<"/a/b1.js">> ],
                 z_lib_include:uncollapse(<<"/a/b1~63415422477.js">>)),
    ?assertEqual([ <<"/a1.js">>, <<"/a2.js">>],
                 z_lib_include:uncollapse(<<"/a1~a2~63415422477.js">>)),
    ok.


tag_test() ->
    C = z_context:new(zotonic_site_testsandbox),
    ?assertEqual([_LinkElem = [], _ScriptElem = []],
                 z_lib_include:tag([], C)),
    ?assertEqual([_LinkElem = [], _ScriptElem = []],
                 z_lib_include:tag([ <<"/images/test.jpg">> ], C)).

    %% These tests break on test systems with a timezone different than GMT+2 and are not generally very useful tests anyway.

    %% ?assertEqual([[], <<"<script src=\"/lib/js/a~62167258800.js\" type=\"text/javascript\"></script>">>],
    %%              z_lib_include:tag(["/js/a.js"], C)),
    %% ?assertEqual([[], <<"<script src=\"/lib/js/a~b~62167258800.js\" type=\"text/javascript\"></script>">>],
    %%              z_lib_include:tag(["/js/a.js", "/js/b.js"], C)),

    %% ?assertEqual([<<"<link href=\"/lib/css/a~62167258800.css\" type=\"text/css\" media=\"all\" rel=\"stylesheet\"/>">>,
    %%               <<"<script src=\"/lib/js/b~62167258800.js\" type=\"text/javascript\"></script>">>],
    %%              z_lib_include:tag(["/css/a.css", "/js/b.js"], C)).






uncollapse_without_checksum_test() ->
    ?assertEqual([<<"js/a.js">>], z_lib_include:uncollapse(<<"js/a.js">>)),
    ?assertEqual([<<"js/a.js">>, <<"js/b.js">>],
        z_lib_include:uncollapse(<<"js/a~b.js">>)),
    ?assertEqual([<<"js/a.js">>, <<"js/sub/b.js">>, <<"/other/c.js">>],
        z_lib_include:uncollapse(<<"js/a~sub/b~/other/c.js">>)),
    ?assertEqual([<<"css/a.min.css">>, <<"css/b.min.css">>],
        z_lib_include:uncollapse(<<"css/a.min~b.min.css">>)).

has_checksum_test() ->
    lists:foreach(fun(Path) -> ?assert(z_lib_include:has_checksum(Path)) end,
        [<<"js/a~123.js">>, "css/a~b~123.css"]),
    lists:foreach(fun(Path) -> ?assertNot(z_lib_include:has_checksum(Path)) end,
        [<<>>, <<"123.js">>, <<"js/a.js">>, <<"js/a~b.js">>,
         <<"js/a~.js">>, <<"js/a~-123.js">>, <<"js/a~123x.js">>, <<"js/a~123">>]).
