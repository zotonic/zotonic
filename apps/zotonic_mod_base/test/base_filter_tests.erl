%% @hidden

-module(base_filter_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

-define(fequal(A, B),  true = (abs(A - B) < 0.001)).

sanitize_html_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Keys = [link_noreferrer, link_nofollow],
    Previous = [{Key, m_config:get_value(site, Key, C)} || Key <- Keys],
    Html = <<"<a href=\"https://external.test/\" target=\"_blank\">Link</a>">>,
    try
        lists:foreach(fun(Key) -> ok = m_config:delete(site, Key, C) end, Keys),
        Default = filter_sanitize_html:sanitize_html(Html, C),
        ?assertNotEqual(nomatch, binary:match(Default, <<"rel=\"nofollow noopener noreferrer\"">>)),
        ?assertEqual(Default, filter_sanitize_html:sanitize_html(binary_to_list(Html), C)),
        ?assertEqual(Default, filter_sanitize_html:sanitize_html(#trans{tr = [{en, Html}]}, C)),
        ?assertEqual(undefined, filter_sanitize_html:sanitize_html(undefined, C)),
        ok = m_config:set_value(site, link_noreferrer, false, C),
        WithoutReferrer = filter_sanitize_html:sanitize_html(Default, C),
        ?assertNotEqual(nomatch, binary:match(WithoutReferrer, <<"rel=\"nofollow noopener\"">>)),
        % An editor default is not permission to approve arbitrary filtered HTML.
        ok = m_config:set_value(site, link_nofollow, false, C),
        ?assertEqual(WithoutReferrer, filter_sanitize_html:sanitize_html(Default, C)),
        Sanitized = filter_sanitize_html:sanitize_html(
            <<"<a href=\"https://external.test/\">Link</a>">>, C),
        % Attribute order is not part of the sanitizer's contract.
        {ok, {<<"a">>, Attrs, [<<"Link">>]}} = z_html_parse:parse(Sanitized),
        ?assertEqual(
            [{<<"href">>, <<"https://external.test/">>}, {<<"rel">>, <<"nofollow">>}],
            lists:sort(Attrs))
    after
        lists:foreach(fun
            ({Key, undefined}) -> m_config:delete(site, Key, C);
            ({Key, Value}) -> m_config:set_value(site, Key, Value, C)
        end, Previous)
    end.

is_site_url_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:new(zotonic_site_testsandbox),

    true = filter_is_site_url:is_site_url("#foo", C),
    true = filter_is_site_url:is_site_url("/path", C),
    true = filter_is_site_url:is_site_url("https://localhost/", C),
    true = filter_is_site_url:is_site_url("//sandbox.test/", C),

    false = filter_is_site_url:is_site_url("https://example.com/", C),
    false = filter_is_site_url:is_site_url(<<"https://example.com/">>, C),

    false = filter_is_site_url:is_site_url(<<"script:localhost">>, C),

    ok.

round_significant_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:new(zotonic_site_testsandbox),
    1260 = filter_round_significant:round_significant(1256, 3, C),
    1300 = filter_round_significant:round_significant(1256, 2, C),
    1000 = filter_round_significant:round_significant(1256, 1, C),

    ?fequal(1235.0, filter_round_significant:round_significant(1234.56, 4, C)),
    ?fequal(1234.6, filter_round_significant:round_significant(1234.56, 5, C)),
    ?fequal(1200.0, filter_round_significant:round_significant(1234.56, 2, C)),

    ok.

truncatechars_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:new(zotonic_site_testsandbox),
    <<"abcxyz">> = filter_truncatechars:truncatechars(<<"abcd">>, 3, <<"xyz">>, C),
    <<"abcxyz">> = filter_truncatechars:truncatechars("abcd", 3, "xyz", C),
    <<"abc…"/utf8>> = filter_truncatechars:truncatechars(<<"abcd">>, 3, C),
    <<"abcd"/utf8>> = filter_truncatechars:truncatechars(<<"abcd">>, 4, C),
    <<"abcd"/utf8>> = filter_truncatechars:truncatechars(<<"abcd">>, 5, C),
    <<"a&amp;c…"/utf8>> = filter_truncatechars:truncatechars(<<"a&amp;cd">>, 3, C),
    <<"a&#39;c…"/utf8>> = filter_truncatechars:truncatechars(<<"a&#39;cd">>, 3, C),
    ok.

escapejson_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:new(zotonic_site_testsandbox),

    <<>> = filter_escapejson:escapejson(undefined, C),
    <<"true">> = filter_escapejson:escapejson(true, C),
    <<"false">> = filter_escapejson:escapejson(false, C),
    <<"atom">> = filter_escapejson:escapejson(atom, C),
    <<"42">> = filter_escapejson:escapejson(42, C),

    <<>> = filter_escapejson:escapejson([], C),
    <<"test1234">> = filter_escapejson:escapejson(["test", "1234"], C),

    <<"\\\"">> = filter_escapejson:escapejson(<<$">>, C),
    <<"Feest">> = filter_escapejson:escapejson({trans,[{en,<<"Feest">>}]}, C),

    <<"2025-04-02T14:29:08Z">> = filter_escapejson:escapejson({{2025,4,2},{14,29,8}}, C),

    <<"This is a \\\"test\\\" string with a backslash \\\\ and new line \\n and tab \\t characters.">> =
        filter_escapejson:escapejson(<<"This is a \"test\" string with a backslash \\ and new line \n and tab \t characters.">>, C),

    ok.

is_a_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Context = z_context:new(zotonic_site_testsandbox),
    [1] = filter_is_a:is_a([1], person, Context),
    [] = filter_is_a:is_a([1], text, Context),
    [1,1] = filter_is_a:is_a([1,1,1], person, 2, Context),
    [1,1,1] = filter_is_a:is_a([1,1,1], person, 4, Context),
    [] = filter_is_not_a:is_not_a([1], person, Context),
    [1] = filter_is_not_a:is_not_a([1], text, Context),
    [-1, undefined, null] = filter_is_not_a:is_not_a([-1, undefined, 1, null], person, Context),
    true = filter_is_a:is_a(1, person, Context),
    true = filter_is_a:is_a(<<"1">>, person, Context),
    false = filter_is_a:is_a(<<"1">>, text, Context),
    ok.


merge_tag_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Context = z_context:new(zotonic_site_testsandbox),
    <<"The sum is 300">> = filter_merge_tags:merge_tags(<<"The sum is {{ 100 + 200 }}">>, #{}, Context),
    <<"Hello World.">> = filter_merge_tags:merge_tags(<<"Hello {{ a }}.">>, #{ <<"a">> => <<"World">> }, Context),
    <<"Hello &lt;&gt;.">> = filter_merge_tags:merge_tags(<<"Hello {{ a }}.">>, #{ <<"a">> => <<"<>">> }, Context),
    <<"Hello administrator.">> = filter_merge_tags:merge_tags(<<"Hello {{ name }}.">>, #{ <<"id">> => 1 }, Context),
    <<"Hello foo.">> = filter_merge_tags:merge_tags(<<"Hello {{ name }}.">>, #{ <<"id">> => 1, <<"name">> => <<"foo">> }, Context),
    ok.

replace_args_test() ->
    Context = #context{},
    ?assertEqual(<<"Your €300 donation"/utf8>>, unicode:characters_to_binary(filter_replace_args:replace_args(<<"Your €$1 donation"/utf8>>, ["300"], Context))),
    ?assertEqual(<<"Your €10 donation"/utf8>>, unicode:characters_to_binary(filter_replace_args:replace_args(<<"Your $2$1 donation"/utf8>>, ["10", "€"], Context))),
    ?assertEqual(<<"Your €5.95 donation"/utf8>>, unicode:characters_to_binary(filter_replace_args:replace_args(<<"Your $2$1 donation"/utf8>>, ["5.95", <<"€"/utf8>>], Context))),
    ok.

replace_args_map_test() ->
    Context = #context{},
    ?assertEqual(<<"Ada has 3 messages. Ada!">>, filter_replace_args:replace_args(
        <<"{name} has {n} messages. {name}!">>, #{name => <<"Ada">>, <<"n">> => 3}, Context)),
    ?assertEqual(<<"café voilà 1.5"/utf8>>, filter_replace_args:replace_args(
        "café {name} {n}", #{<<"name">> => <<"voilà"/utf8>>, n => 1.5}, Context)),
    ?assertEqual(<<"{n} 3 {missing} $1">>, filter_replace_args:replace_args(
        <<"{name} {n} {missing} $1">>, #{name => <<"{n}">>, n => 3}, Context)),
    ?assertEqual(<<"binary">>, filter_replace_args:replace_args(
        <<"{name}">>, #{name => <<"atom">>, <<"name">> => <<"binary">>}, Context)),
    ?assertEqual(<<"{name}">>, filter_replace_args:replace_args(<<"{name}">>, #{}, Context)),
    ?assertEqual(undefined, filter_replace_args:replace_args(undefined, #{name => <<"Ada">>}, Context)).

replace_args_map_translation_test() ->
    Text = #trans{tr = [{en, <<"Hello {name}">>}, {nl, <<"Hallo {name}">>}]},
    ?assertEqual(<<"Hallo Ada">>, filter_replace_args:replace_args(
        Text, #{name => <<"Ada">>}, #context{language=[nl, en]})),
    ?assertEqual(<<"Hello Ada">>, filter_replace_args:replace_args(
        Text, #{name => <<"Ada">>}, #context{language=[en]})).

replace_args_positional_test() ->
    ?assertEqual(<<"second first first $3 {name} $1">>, unicode:characters_to_binary(
        filter_replace_args:replace_args(<<"$2 $1 $1 $3 {name} \\$1">>,
            [<<"first">>, <<"second">>], #context{}))).
