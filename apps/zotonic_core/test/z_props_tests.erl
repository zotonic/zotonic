-module(z_props_tests).

-include_lib("eunit/include/eunit.hrl").
-include("../include/zotonic.hrl").

props_test() ->
    {ok, Ps} = z_props:from_qs([
        {<<"dt:y:0:publication_start">>, <<"2008">>},
        {<<"dt:m:0:publication_start">>, <<"12">>},
        {<<"dt:d:0:publication_start">>, <<"10">>},
        {<<"dt:y:1:publication_end">>, <<"">>},
        {<<"dt:m:1:publication_end">>, <<"">>},
        {<<"dt:d:1:publication_end">>, <<"">>},
        {<<"plop">>, <<"hello">>}
    ]),
    #{
        <<"plop">> := <<"hello">>,
        <<"publication_end">> := ?ST_JUTTEMIS,
        <<"publication_start">> := {{2008, 12, 10}, {0, 0, 0}}
    } = Ps,
    %%
    {ok,#{<<"date_end">> := {{2009,12,31},{23,59,59}}}} = z_props:from_qs([{<<"dt:y:0:date_end">>,<<"2009">>}]),
    %%
    {ok,#{<<"date_start">> := {{-4700,1,1},{0,12,0}}}} = z_props:from_qs([{<<"dt:i:0:date_start">>,<<"12">>}]),
    %%
    {ok,#{<<"date_start">> := undefined}} = z_props:from_qs([{<<"dt:i:0:date_start">>,<<>>}]),
    %%
    {ok, #{<<"title">> := #trans{ tr = [
            {en, <<"Hello">>},
            {nl, <<"Hallo">>}
        ] }} } = z_props:from_qs([
                {<<"title$nl">>, <<" Hallo ">>},
                {<<"title$en">>, <<"Hello ">>}
            ]),
    %%
    {ok, #{ <<"a">> := #{ <<"b">> := #{ <<"c">> := 4 }, <<"d">> := 5 }}} =
        z_props:from_qs([
                {<<"a.b.c">>, 4},
                {<<"a.d">>, 5}
            ]),
    %%
    {ok, #{ <<"a">> := [ 1, 2, 3 ]}} =
        z_props:from_qs([
                {<<"a[]">>, 1},
                {<<"a[]">>, 2},
                {<<"a[]">>, 3}
            ]),
    %%
    {ok, #{ <<"a">> := [ #{ <<"b">> := 1, <<"c">> := 2 } ]}} =
        z_props:from_qs([
                {<<"a[].b">>, 1},
                {<<"a[].c">>, 2}
            ]),
    %%
    {ok, #{ <<"a">> := [ #{ <<"b">> := 1 }, #{ <<"c">> := 2 } ]}} =
        z_props:from_qs([
                {<<"a[].b">>, 1},
                {<<"a[].">>, <<>>},
                {<<"a[].c">>, 2}
            ]),
    %%
    {ok, #{
        <<"a">> := [
            #{ <<"b">> := #trans{ tr = [
                    {en, <<"Hello">> },
                    {nl, <<"Hallo">> }
                ]}
            },
            #{
                <<"c">> := 2
            }
        ]}} =
        z_props:from_qs([
                {<<"a[].b$nl">>, <<"Hallo">>},
                {<<"a[].b$en">>, <<"Hello">>},
                {<<"a[].">>, <<>>},
                {<<"a[].c">>, 2}
            ]),
    %%
    %%
    #{ <<"a">> := 1 }           = z_props:from_props([ {a, 1} ]),
    #{ <<"a">> := <<"hello">> } = z_props:from_props([ {a, "hello"} ]),
    #{ <<"a">> := [ 1, 256 ] }  = z_props:from_props([ {a, [ 1, 256 ]} ]),
    #{ <<"a">> := true }        = z_props:from_props([ a ]),
    %%
    #{
        <<"a">> := [
            #{ <<"b">> := true },
            #{ <<"c">> := false }
        ] } = z_props:from_props([ {a, [ [{b, true}], [{c, false }] ]} ]),
    %%
    %%
    [] = z_props:extract_languages( #{ <<"a">> => <<>> }),
    [ en ] = z_props:extract_languages( #{ <<"a">> => #trans{ tr = [ {en, <<>>} ] } }),
    [ en, nl ] = z_props:extract_languages(
            #{ <<"a">> => [
                    #trans{ tr = [ {en, <<>>} ] },
                    #{
                        <<"a">> => #trans{ tr = [ {nl, <<>>}, {en, <<>>} ] }
                    }
                ]
            }),
    #{ <<"a">> := #trans{ tr = [] } } = z_props:prune_languages( #{ <<"a">> => #trans{ tr = [ {en, <<>>} ] } }, [ nl] ),
    #{ <<"a">> := #trans{ tr = [ {en, <<>>} ] } } = z_props:prune_languages( #{ <<"a">> => #trans{ tr = [ {en, <<>>} ] } }, [ en, nl ] ),
    #{ <<"a">> := [
            #trans{ tr = [ {en, <<>>} ] },
            #{
                <<"a">> := #trans{ tr = [ {nl, <<>>}, {en, <<>>} ] }
            }
        ]
    } = z_props:prune_languages(
            #{ <<"a">> => [
                    #trans{ tr = [ {en, <<>>} ] },
                    #{
                        <<"a">> => #trans{ tr = [ {nl, <<>>}, {en, <<>>} ] }
                    }
                ]
            }, [ nl, en ]),
    #{ <<"a">> := [
            #trans{ tr = [] },
            #{
                <<"a">> := #trans{ tr = [ {nl, <<>>} ] }
            }
        ]
    } = z_props:prune_languages(
            #{ <<"a">> => [
                    #trans{ tr = [ {en, <<>>} ] },
                    #{
                        <<"a">> => #trans{ tr = [ {nl, <<>>}, {en, <<>>} ] }
                    }
                ]
            }, [ nl, de ]),

    % Property indices - appending and merging special cases
    {ok, #{
        <<"a">> := [ <<"a1">>, <<"b1">> ]
    }} = z_props:from_qs([ {<<"a[]">>, <<"a1">>}, {<<"a[]">>, <<"b1">>} ]),
    {ok, #{
        <<"a">> := [ <<"a1">>, <<"b1">> ]
    }} = z_props:from_qs([ {<<"a[1]">>, <<"a1">>}, {<<"a[2]">>, <<"b1">>} ]),
    {ok, #{
        <<"a">> := [ <<"b1">>, <<"a1">> ]
    }} = z_props:from_qs([ {<<"a[2]">>, <<"a1">>}, {<<"a[1]">>, <<"b1">>} ]),
    {ok, #{
        <<"a">> := [ <<"b1">>, undefined, <<"a1">> ]
    }} = z_props:from_qs([ {<<"a[3]">>, <<"a1">>}, {<<"a[1]">>, <<"b1">>} ]),

    % Property indices - appending and merging special cases
    {ok, #{
        <<"a">> := [ #trans{ tr = [ {en, <<"a1">>}, {nl, <<"b1">>} ] } ]
    }} = z_props:from_qs([ {<<"a[1]$en">>, <<"a1">>}, {<<"a[1]$nl">>, <<"b1">>} ]),
    {ok, #{
        <<"a">> := [
            #trans{ tr = [ {en, <<"a1">>} ] },
            #trans{ tr = [ {nl, <<"b1">>} ] }
        ]
    }} = z_props:from_qs([ {<<"a[1]$en">>, <<"a1">>}, {<<"a[2]$nl">>, <<"b1">>} ]),
    {ok, #{
        <<"a">> := [ #trans{ tr = [ {en, <<"a1">>}, {nl, <<"b1">>} ] } ]
    }} = z_props:from_qs([ {<<"a[]$en">>, <<"a1">>}, {<<"a[]$nl">>, <<"b1">>} ]),
    {ok, #{
        <<"a">> := [
            #trans{ tr = [ {en, <<"a1">>} ] },
            #trans{ tr = [ {en, <<"b1">>} ] }
        ]
    }} = z_props:from_qs([ {<<"a[]$en">>, <<"a1">>}, {<<"a[]$en">>, <<"b1">>} ]),
    ok.

to_qs_test() ->
    ?assertEqual(
        [ {<<"a">>, 1} ],
        z_props:to_qs(#{ <<"a">> => 1 })),

    ?assertEqual(
        [
            {<<"a.b.c">>, 4},
            {<<"a.d">>, 5}
        ],
        z_props:to_qs(#{
            <<"a">> => #{
                <<"b">> => #{ <<"c">> => 4 },
                <<"d">> => 5
            }
        })),

    ?assertEqual(
        [
            {<<"a[]">>, 1},
            {<<"a[]">>, 2},
            {<<"a[]">>, 3}
        ],
        z_props:to_qs(#{ <<"a">> => [ 1, 2, 3 ] })),

    ?assertEqual(
        [
            {<<"a[].b">>, 1},
            {<<"a[].">>, <<>>},
            {<<"a[].c">>, 2}
        ],
        z_props:to_qs(#{ <<"a">> => [
            #{ <<"b">> => 1 },
            #{ <<"c">> => 2 }
        ] })),

    ?assertEqual(
        [
            {<<"a[].">>, <<>>}
        ],
        z_props:to_qs(#{ <<"a">> => [ #{} ] })),

    roundtrip_qs(#{
        <<"a">> => [
            #{},
            1,
            #{},
            #{ <<"b">> => 2 },
            #{}
        ]
    }),

    ?assertEqual(
        [
            {<<"title$en">>, <<"Hello">>},
            {<<"title$nl">>, <<"Hallo">>}
        ],
        z_props:to_qs(#{ <<"title">> => #trans{ tr = [
            {en, <<"Hello">>},
            {nl, <<"Hallo">>}
        ] }})),

    ?assertEqual(
        [
            {<<"dt:ymd:0:publication_start">>, <<"2008-12-10">>},
            {<<"dt:his:0:publication_start">>, <<"11:12:13">>}
        ],
        z_props:to_qs(#{ <<"publication_start">> => {{2008, 12, 10}, {11, 12, 13}} })),

    ?assertEqual(
        [
            {<<"dt:ymd:1:publication_end">>, <<"2008-12-31">>},
            {<<"dt:his:1:publication_end">>, <<"23:59:59">>}
        ],
        z_props:to_qs(#{ <<"publication_end">> => {{2008, 12, 31}, {23, 59, 59}} })),

    ?assertEqual(
        [
            {<<"blocks[].dt:ymd:0:date_start">>, <<"2026-6-10">>},
            {<<"blocks[].dt:his:0:date_start">>, <<"12:30:45">>}
        ],
        z_props:to_qs(#{ <<"blocks">> => [
            #{ <<"date_start">> => {{2026, 6, 10}, {12, 30, 45}} }
        ] })),

    roundtrip_qs(#{
        <<"publication_start">> => {{2008, 12, 10}, {11, 12, 13}},
        <<"publication_end">> => {{2008, 12, 31}, {23, 59, 59}},
        <<"blocks">> => [
            #{
                <<"title">> => <<"First">>,
                <<"date_start">> => {{2026, 6, 10}, {12, 30, 45}}
            }
        ]
    }),

    roundtrip_qs(#{
        <<"a">> => [
            #{ <<"b">> => #trans{ tr = [
                {en, <<"Hello">>},
                {nl, <<"Hallo">>}
            ] }},
            #{ <<"c">> => 2 }
        ],
        <<"title">> => #trans{ tr = [
            {en, <<"Hello">>},
            {nl, <<"Hallo">>}
        ] }
    }),

    roundtrip_qs(#{
        <<"a">> => [
            #trans{ tr = [ {en, <<"a1">>} ] },
            #trans{ tr = [ {nl, <<"b1">>} ] }
        ]
    }),
    ok.

roundtrip_qs(Props) ->
    {ok, Props} = z_props:from_qs(z_props:to_qs(Props)).

common_properties_test() ->
    Props = z_props:common_properties(),
    true = is_list(Props),
    true = length(Props) > 0,
    true = lists:all(fun is_binary/1, Props),
    true = lists:member(<<"id">>, Props),
    true = lists:member(<<"title">>, Props),
    true = lists:member(<<"is_published">>, Props),
    true = lists:member(<<"body">>, Props),
    true = lists:member(<<"email">>, Props),
    ok.

property_name_type_hint_test() ->
    %% Key-specific matches
    id       = z_props:property_name_type_hint(<<"id">>),
    id       = z_props:property_name_type_hint(<<"creator_id">>),
    id       = z_props:property_name_type_hint(<<"modifier_id">>),
    id       = z_props:property_name_type_hint(<<"rsc_id">>),
    id       = z_props:property_name_type_hint(<<"rsc_id2">>),
    binary   = z_props:property_name_type_hint(<<"name">>),
    binary   = z_props:property_name_type_hint(<<"type">>),
    binary   = z_props:property_name_type_hint(<<"tz">>),
    int      = z_props:property_name_type_hint(<<"version">>),
    int      = z_props:property_name_type_hint(<<"visible_for">>),
    int      = z_props:property_name_type_hint(<<"privacy">>),
    datetime = z_props:property_name_type_hint(<<"created">>),
    datetime = z_props:property_name_type_hint(<<"modified">>),
    datetime = z_props:property_name_type_hint(<<"date_start">>),
    datetime = z_props:property_name_type_hint(<<"date_end">>),
    datetime = z_props:property_name_type_hint(<<"publication_start">>),
    datetime = z_props:property_name_type_hint(<<"publication_end">>),
    list     = z_props:property_name_type_hint(<<"language">>),
    list     = z_props:property_name_type_hint(<<"blocks">>),
    list     = z_props:property_name_type_hint(<<"is_a">>),
    language = z_props:property_name_type_hint(<<"pref_language">>),
    language = z_props:property_name_type_hint(<<"medium_language">>),
    float    = z_props:property_name_type_hint(<<"location_lat">>),
    float    = z_props:property_name_type_hint(<<"location_lng">>),
    uri      = z_props:property_name_type_hint(<<"@id">>),
    uri      = z_props:property_name_type_hint(<<"website">>),
    email    = z_props:property_name_type_hint(<<"email">>),
    html     = z_props:property_name_type_hint(<<"body">>),
    html     = z_props:property_name_type_hint(<<"body_extra">>),
    text     = z_props:property_name_type_hint(<<"title">>),
    text     = z_props:property_name_type_hint(<<"summary">>),
    text     = z_props:property_name_type_hint(<<"chapeau">>),
    text     = z_props:property_name_type_hint(<<"subtitle">>),
    %% is_/date_is_ prefix patterns -> bool
    bool     = z_props:property_name_type_hint(<<"is_published">>),
    bool     = z_props:property_name_type_hint(<<"is_featured">>),
    bool     = z_props:property_name_type_hint(<<"is_anything">>),
    bool     = z_props:property_name_type_hint(<<"date_is_all_day">>),
    bool     = z_props:property_name_type_hint(<<"seo_noindex">>),
    %% Suffix extraction fallback (last segment after final underscore)
    int      = z_props:property_name_type_hint(<<"foo_int">>),
    uri      = z_props:property_name_type_hint(<<"link_url">>),
    uri      = z_props:property_name_type_hint(<<"ref_uri">>),
    email    = z_props:property_name_type_hint(<<"contact_email">>),
    html     = z_props:property_name_type_hint(<<"intro_html">>),
    list     = z_props:property_name_type_hint(<<"items_list">>),
    id       = z_props:property_name_type_hint(<<"parent_id">>),
    datetime = z_props:property_name_type_hint(<<"expiry_date">>),
    unsafe   = z_props:property_name_type_hint(<<"raw_unsafe">>),
    %% property_name_type_hint_1 prefix patterns
    email    = z_props:property_name_type_hint(<<"email_from">>),
    datetime = z_props:property_name_type_hint(<<"date_next">>),
    binary   = z_props:property_name_type_hint(<<"address_city">>),
    binary   = z_props:property_name_type_hint(<<"mail_street_1">>),
    binary   = z_props:property_name_type_hint(<<"billing_country">>),
    %% location specific keys
    int      = z_props:property_name_type_hint(<<"location_zoom_level">>),
    float    = z_props:property_name_type_hint(<<"location_lat">>),
    float    = z_props:property_name_type_hint(<<"location_lng">>),
    %% Unknown key -> undefined
    undefined = z_props:property_name_type_hint(<<"unknown_key">>),
    undefined = z_props:property_name_type_hint(<<"foobar">>),
    ok.

map_languages_test() ->
    Props = #{
        <<"title">> => #trans{tr = [{nl, <<"Hallo">>}, {en, <<"Hello">>}]},
        <<"blocks">> => [#{<<"body">> => #trans{tr = [{fr, <<"Bonjour">>}, {en, <<"Hello">>}]}}],
        <<"nested">> => #{<<"text">> => #trans{tr = [{de, <<"Guten Tag">>}]}},
        <<"empty">> => #trans{tr = []},
        <<"plain">> => <<"Untranslated">>
    },
    Mapped = z_props:map_languages(Props, #{nl => 'nl-be'}, ['nl-be']),
    ?assertEqual(#trans{tr = [{'nl-be', <<"Hallo">>}]}, maps:get(<<"title">>, Mapped)),
    ?assertEqual([#{<<"body">> => #trans{tr = [{'nl-be', <<"Hello">>}]}}],
        maps:get(<<"blocks">>, Mapped)),
    ?assertEqual(#{<<"text">> => #trans{tr = [{'nl-be', <<"Guten Tag">>}]}},
        maps:get(<<"nested">>, Mapped)),
    ?assertEqual(#trans{tr = []}, maps:get(<<"empty">>, Mapped)),
    ?assertEqual(<<"Untranslated">>, maps:get(<<"plain">>, Mapped)).

map_languages_fallback_test() ->
    Map = fun(Tr) ->
        maps:get(<<"text">>, z_props:map_languages(#{<<"text">> => #trans{tr = Tr}}, #{}, [nl]))
    end,
    ?assertEqual(#trans{tr = [{nl, <<"Hallo">>}]},
        Map([{en, <<"Hello">>}, {'nl-be', <<"Hallo">>}])),
    ?assertEqual(#trans{tr = [{nl, <<"Bonjour">>}]},
        Map([{en, <<>>}, {fr, <<"Bonjour">>}])),
    ?assertEqual(#trans{tr = [{nl, <<"Hello">>}]},
        Map([{fr, <<"Bonjour">>}, {en, <<"Hello">>}])),
    ?assertEqual(#trans{tr = [{nl, <<>>}]}, Map([{fr, <<>>}])).
