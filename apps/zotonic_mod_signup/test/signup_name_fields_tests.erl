-module(signup_name_fields_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

name_fields_test_() ->
    z_test_support:isolated(fun name_fields/0).

name_fields() ->
    Modules = [m_config, m_identity, z_notifier, z_render],
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, Modules),
    try
        meck:expect(m_config, get_boolean, fun(mod_signup, Key, Default, Context) ->
            z_context:get(Key, Context, Default)
        end),
        meck:expect(z_notifier, foldr, fun(signup_form_fields, Fields, _) -> Fields end),
        % Stop after collecting the form fields: an existing username is reported.
        meck:expect(m_identity, normalize_key, fun(email, Email) -> string:lowercase(Email) end),
        meck:expect(m_identity, lookup_by_username, fun(_, _) -> [{id, 42}, {rsc_id, 42}, {type, <<"username_pw">>}] end),
        meck:expect(m_identity, lookup_users_by_verified_type_and_key, fun(_, _, _) -> [] end),
        meck:expect(z_render, wire, fun(_, C) -> C end),
        Context = #context{props = #{
            q => [{<<"email">>, <<"test@example.com">>}, {<<"signup_tos_agree">>, <<"1">>},
                  {<<"username">>, <<"test">>}],
            q_validated => [{<<"password">>, <<"test-password">>}]
        }},
        ?assertEqual([{name_first, true}, {name_surname_prefix, false}, {name_surname, true}],
            m_signup:name_fields([], Context)),
        ?assertThrow({not_validated, <<"name_first">>}, submit([], Context)),
        Hidden = [{show_signup_name_first, false}, {show_signup_name_prefix, false},
                  {show_signup_name_last, false}],
        ?assertEqual([], m_signup:name_fields(Hidden, Context)),
        ?assertEqual(Context, submit(Hidden, Context)),
        Configured = z_context:set(Hidden, Context),
        ?assertEqual([], m_signup:name_fields([], Configured)),
        ?assertEqual(Configured, submit([], Configured)),
        ?assertThrow({not_validated, <<"name_surname">>},
            submit([{show_signup_name_last, true}], Configured)),
        Validated = z_context:set(q_validated,
            [{<<"password">>, <<"test-password">>}, {<<"name_first">>, <<"First">>},
             {<<"name_surname">>, <<"Last">>}], Context),
        ?assertEqual(Validated, submit([], Validated)),
        % Unsigned query values cannot disable validation.
        Tampered = z_context:set(q, [{<<"show_signup_name_first">>, <<"false">>}
            | z_context:get(q, Context)], Context),
        ?assertThrow({not_validated, <<"name_first">>}, submit([], Tampered))
    after
        lists:foreach(fun meck:unload/1, Modules)
    end.

submit(Args, Context) ->
    controller_signup:event(#submit{message = {signup_email_step3,
        [{email, <<"test@example.com">>} | Args]}}, Context).

signup_render_test() ->
    Context = integration_context(),
    Keys = [show_signup_name_first, show_signup_name_prefix, show_signup_name_last],
    Original = [{K, m_config:get_value(mod_signup, K, Context)} || K <- Keys],
    try
        [m_config:set_value(mod_signup, K, true, Context) || K <- Keys],
        Html = render([], Context),
        ?assertNotEqual(nomatch, binary:match(Html, <<"name=\"name_first\"">>)),
        ?assertNotEqual(nomatch, binary:match(Html, <<"name=\"name_surname\"">>)),
        [m_config:set_value(mod_signup, K, false, Context) || K <- Keys],
        Hidden = render([], Context),
        ?assertEqual(nomatch, binary:match(Hidden, <<"name=\"name_first\"">>)),
        ?assertEqual(nomatch, binary:match(Hidden, <<"name=\"name_surname\"">>)),
        ?assertEqual(nomatch, binary:match(Hidden, <<"name=\"surprefix\"">>)),
        Override = render([{show_signup_name_first, true}], Context),
        ?assertNotEqual(nomatch, binary:match(Override, <<"name=\"name_first\"">>)),
        ?assertEqual(nomatch, binary:match(Override, <<"name=\"name_surname\"">>))
    after
        lists:foreach(fun
            ({K, undefined}) -> m_config:delete(mod_signup, K, Context);
            ({K, Value}) -> m_config:set_value(mod_signup, K, Value, Context)
        end, Original)
    end.

signup_title_test() ->
    Context = integration_context(),
    Email = <<"signup-name-test@example.invalid">>,
    lists:foreach(fun({Extra, Expected}) ->
        {ok, Id} = mod_signup:signup(Extra#{<<"email">> => Email}, [], false, Context),
        try
            ?assertEqual(Expected, m_rsc:p_no_acl(Id, title, Context))
        after
            m_rsc:delete(Id, Context)
        end
    end, [
        {#{}, <<"Nomen Nescio">>},
        {#{<<"name_first">> => <<" ">>, <<"name_surname">> => <<" ">>}, <<"Nomen Nescio">>},
        {#{<<"name_first">> => <<"First">>, <<"name_surname">> => <<"Last">>}, <<"First Last">>},
        {#{<<"title">> => <<"Explicit title">>}, <<"Explicit title">>}
    ]).

integration_context() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Context = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    ok = z_module_manager:activate_await(mod_signup, Context),
    await_template(Context, 30),
    Context.

render(Vars, Context) ->
    {Html, _} = z_template:render_to_iolist("_signup_with_email_step3.tpl",
        [{email, <<"signup-name-test@example.invalid">>}, {props, #{}} | Vars], Context),
    iolist_to_binary(Html).

await_template(_Context, 0) -> error(template_index_timeout);
await_template(Context, Tries) ->
    case z_module_indexer:find(template, <<"_signup_with_email_step3.tpl">>, Context) of
        {ok, _} -> ok;
        {error, enoent} ->
            timer:sleep(100),
            await_template(Context, Tries - 1)
    end.
