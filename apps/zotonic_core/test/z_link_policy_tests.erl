%% Copyright 2026 Marc Worrell. Apache-2.0.
-module(z_link_policy_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([resource_acl/2, property_acl/2]).

normalization_test() ->
    ?assertEqual([<<"https://example.test/?x=1&y=2">>],
        z_link_policy:normalize_list(<<" https://example.test/?x=1&y=2\nhttps://example.test/?x=1&y=2\njavascript:alert(1)\n/relative">>)),
    ?assertEqual([<<"https://example.test/?x=1&amp;y=2">>],
        z_link_policy:stored_urls([<<"https://example.test/?x=1&amp;amp;y=2">>])),
    ?assertEqual([], z_link_policy:normalize_list([#{bad => input}, 42])).

browser_url_policy_test() ->
    Urls = [<<"https://example.test/a b">>, <<"https://example.test/café"/utf8>>,
        <<"https://example.test/?q={x}">>, <<"//example.test/a b">>,
        <<"HTTPS://example.test/a b">>, <<"https:\\example.test/a">>],
    lists:foreach(fun(Url) ->
        Html = <<"<a href=\"", Url/binary, "\" target=\"_blank\">Link</a>">>,
        assert_tokens(z_sanitize:html(Html), [<<"nofollow">>, <<"noreferrer">>, <<"noopener">>]),
        ?assertEqual([z_link_policy:normalize(Url)], z_link_policy:normalize_list([Url])),
        Approved = z_html:sanitize(Html, [{link_rel, z_link_policy:rel_fun([Url], undefined)}]),
        assert_tokens(Approved, [<<"noreferrer">>, <<"noopener">>])
    end, Urls),
    assert_tokens(z_sanitize:html(<<"<a href=\"/local\">Local</a>">>), []).

placeholder_links_test() ->
    lists:foreach(fun(Url) ->
        Html = <<"<a href=\"", Url/binary, "\">Link</a>">>,
        Out = z_sanitize:html(Html),
        ?assertNotEqual(nomatch, binary:match(Out, <<"href=\"", Url/binary, "\"">>)),
        ?assertEqual(Out, z_sanitize:html(Out))
    end, [<<"{{ foobar }}">>, <<"https://example.test/{{ foobar }}">>]).

link_attribute_escaping_test() ->
    % Character references are decoded by the parser, then escaped for output.
    Html = <<"<a href=\"{{ foobar }}?q=&quot;x&quot;&amp;b=2\" "
        "title=\"&quot;&lt;tag&gt;&amp;\">Link</a>">>,
    ?assertEqual(Html, z_sanitize:html(Html)),
    ?assertEqual(Html, z_sanitize:html(z_sanitize:html(Html))).

javascript_links_test() ->
    lists:foreach(fun(Url) ->
        Html = <<"<a href=\"", Url/binary, "\">Link</a>">>,
        ?assertEqual(<<"<a href=\"#script-removed\">Link</a>">>, z_sanitize:html(Html)),
        ?assertEqual([], z_link_policy:normalize_list([Url]))
    end, [<<"javascript:alert(1)">>, <<"JaVaScRiPt:alert(1)">>,
        <<"java\nscript:alert(1)">>, <<"javascript:{{ foobar }}">>]).

resource_policy_test_() -> {timeout, 60, fun resource_policy/0}.

resource_policy() ->
    Base = z_context:new(zotonic_site_testsandbox),
    Admin = z_acl:sudo(Base),
    OldReferrer = m_config:get_value(site, link_noreferrer, Admin),
    OldFollow = m_config:get_value(site, link_nofollow, Admin),
    ok = m_config:delete(site, link_noreferrer, Admin),
    ok = m_config:delete(site, link_nofollow, Admin),
    Url = <<"https://external.test/?a=1&b=2">>,
    Html = <<"<p><a href=\"https://external.test/?a=1&amp;b=2\" target=\"_blank\" rel=\"sponsored ugc\">Link</a></p>">>,
    {ok, User} = m_rsc:insert(#{<<"category_id">> => person}, Admin),
    Context = z_context:set(link_policy_test, true, Base#context{user_id = User}),
    {ok, Id} = m_rsc:insert(#{<<"category_id">> => text, <<"language">> => [en],
        <<"body">> => #trans{tr = [{en, Html}]},
        <<"blocks">> => [#{<<"name">> => <<"b1">>, <<"type">> => <<"text">>, <<"body">> => Html}]}, Admin),
    z_notifier:observe(acl_is_allowed, {?MODULE, resource_acl}, 1, Context),
    z_notifier:observe(acl_is_allowed_prop, {?MODULE, property_acl}, 1, Context),
    try
        ?assert(z_link_policy:setting(link_nofollow, Admin)),
        ?assert(z_link_policy:setting(link_noreferrer, Admin)),
        assert_tokens(body(Id, Admin), [<<"nofollow">>, <<"noreferrer">>, <<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        % No target is needed, and // is an external URL too.
        assert_tokens(z_sanitize:html(<<"<a href=\"//external.test/\">x</a>">>, Admin), [<<"nofollow">>, <<"noreferrer">>]),
        assert_tokens(z_sanitize:html(<<"<a href=\"/local\" target=\"_blank\">x</a>">>, Admin), [<<"noopener">>]),
        ?assertEqual(false, z_acl:is_allowed_prop(update, Id, link_follow_url_list, Context)),
        ?assertEqual({error, eacces}, m_rsc:update(Id,
            #{<<"link_follow_url_list">> => [Url]}, Context)),
        % Translation saves must check the same ACL and replace the whole list,
        % including when the editor unchecks the last approved URL.
        Approval = #{<<"body">> => Html, <<"link_follow_url_list">> => [Url]},
        ?assertEqual({error, eacces}, m_rsc:update_translation(Id, en, Approval, Context)),
        {ok, Id} = m_rsc:update_translation(Id, en, Approval, Admin),
        ?assertEqual([Url], z_link_policy:stored_urls(m_rsc:p(Id, link_follow_url_list, Admin))),
        {ok, Id} = m_rsc:update_translation(Id, en, Approval#{<<"link_follow_url_list">> => []}, Admin),
        assert_tokens(body(Id, Admin), [<<"nofollow">>, <<"noreferrer">>, <<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        {ok, Id} = m_rsc:update(Id, #{<<"link_follow_url_list">> => [Url]}, Admin),
        assert_tokens(body(Id, Admin), [<<"noreferrer">>, <<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        [Block] = m_rsc:p(Id, blocks, Admin),
        assert_tokens(maps:get(<<"body">>, Block), [<<"noreferrer">>, <<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        % Lower-privilege saves and translation updates keep existing approvals.
        {ok, Id} = m_rsc:update_translation(Id, en, #{<<"body">> => Html}, Context),
        assert_tokens(body(Id, Admin), [<<"noreferrer">>, <<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        {ok, Copy} = m_rsc:duplicate(Id, #{}, Admin),
        assert_tokens(body(Copy, Admin), [<<"noreferrer">>, <<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        ok = m_rsc:delete(Copy, Admin),
        ok = m_config:set_value(site, link_noreferrer, false, Admin),
        {ok, Id} = m_link_policy:resanitize(Id, Admin),
        assert_tokens(body(Id, Admin), [<<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        % The editor default cannot grant approval to arbitrary API input.
        ok = m_config:set_value(site, link_nofollow, false, Admin),
        {ok, Id} = m_rsc:update(Id, #{<<"link_follow_url_list">> => []}, Admin),
        assert_tokens(body(Id, Admin), [<<"nofollow">>, <<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        % A site observer can grant the protected property independently of mod_admin.
        Custom = z_context:set(link_policy_approve, true, Context),
        {ok, Id} = m_rsc:update(Id, #{<<"link_follow_url_list">> => [Url]}, Custom),
        assert_tokens(body(Id, Admin), [<<"noopener">>, <<"sponsored">>, <<"ugc">>]),
        % Entity spellings are not aliases for a different URL.
        Mismatch = <<"<a href=\"https://external.test/?a=1&amp;amp;b=2\">Different URL</a>">>,
        {ok, Id} = m_rsc:update_translation(Id, en, #{<<"body">> => Mismatch}, Admin),
        assert_tokens(body(Id, Admin), [<<"nofollow">>]),
        {ok, Id} = m_rsc:update(Id, #{<<"link_follow_url_list">> => [<<"https://external.test/?a=1&amp;b=2">>]}, Admin),
        assert_tokens(body(Id, Admin), []),
        {ok, Id} = m_link_policy:resanitize(Id, Admin),
        assert_tokens(body(Id, Admin), []),
        ?assertEqual([<<"https://external.test/?a=1&amp;b=2">>],
            z_link_policy:stored_urls(m_rsc:p(Id, link_follow_url_list, Admin))),
        templates(Admin, Id)
    after
        z_notifier:detach(acl_is_allowed, Context),
        z_notifier:detach(acl_is_allowed_prop, Context),
        m_rsc:delete(Id, Admin),
        m_rsc:delete(User, Admin),
        restore_config(link_noreferrer, OldReferrer, Admin),
        restore_config(link_nofollow, OldFollow, Admin)
    end.

body(Id, Context) -> z_trans:lookup_fallback(m_rsc:p(Id, body, Context), Context).

assert_tokens(Html, Expected) ->
    Tokens = case re:run(Html, <<"rel=\"([^\"]*)\"">>, [{capture, [1], binary}]) of
        nomatch -> [];
        {match, [Rel]} -> binary:split(Rel, <<" ">>, [global])
    end,
    ?assertEqual(lists:sort(Expected), lists:sort(Tokens)).

restore_config(Key, undefined, Context) -> m_config:delete(site, Key, Context);
restore_config(Key, Value, Context) -> m_config:set_value(site, Key, Value, Context).

templates(Context, Id) ->
    RenderContext = z_context:set_csp_nonce(Context),
    lists:foreach(fun({Block, Template, Expected}) ->
        {Html, _} = z_template:render_block_to_iolist(Block, Template, [{id, Id}], RenderContext),
        Rendered = iolist_to_binary(Html),
        ?assertNotEqual(nomatch, binary:match(Rendered, Expected))
    end, [{undefined, "_editor_link_policy.tpl", <<"z_editor_link_policy.configure">>},
          {content, "admin_config_privacy.tpl", <<"privacy-link-noreferrer">>},
          {content, "admin_seo.tpl", <<"seo-link-nofollow">>}]).

resource_acl(#acl_is_allowed{action = use, object = mod_admin}, Context) ->
    case z_context:get(link_policy_test, Context) of true -> false; _ -> undefined end;
resource_acl(#acl_is_allowed{}, Context) ->
    case z_context:get(link_policy_test, Context) of true -> true; _ -> undefined end.

property_acl(#acl_is_allowed_prop{prop = <<"link_follow_url_list">>}, Context) ->
    case z_context:get(link_policy_approve, Context) of true -> true; _ -> undefined end;
property_acl(_, _) -> undefined.
