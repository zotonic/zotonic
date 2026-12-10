-module(authentication_terms_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

agreement_test_() ->
    z_test_support:isolated({foreach, fun setup/0, fun cleanup/1, [
        fun disabled_and_anonymous/0, fun records_exact_revisions/0,
        fun stale_and_invalid_tokens/0, fun account_and_purpose_binding/0,
        fun excluded_documents/0, fun signup_acceptance/0, fun explicit_acceptance/0,
        fun storage_failure/0, fun removing_policy/0
    ]}).

setup() ->
    ets:new(terms_test, [named_table, public]),
    ets:insert(terms_test, [{enabled, true}, {date, {{2026,1,1},{0,0,0}}}]),
    Modules = [m_config, m_rsc, m_identity, z_ids],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    meck:expect(m_config, get_boolean, fun(mod_authentication, tos_update_agree, _) -> value(enabled) end),
    meck:expect(z_ids, sign_key, fun(_) -> <<"terms-test-signing-key">> end),
    meck:expect(m_rsc, rid, fun
        (signup_tos, _) -> 101;
        (signup_privacy, _) -> 102
    end),
    meck:expect(m_rsc, is_visible, fun(Id, _) -> value({hidden, Id}) =/= true end),
    meck:expect(m_rsc, is_published_date, fun(Id, _) -> value({unpublished, Id}) =/= true end),
    meck:expect(m_rsc, p, fun(_, publication_start, _) -> value(date) end),
    meck:expect(m_identity, get_rsc_by_type, fun(User, terms_agreement, _) ->
        [[{propb, Snapshot}] || {{accepted, U, _}, Props} <- ets:tab2list(terms_test),
            U =:= User, {term, Snapshot} <- [proplists:get_value(propb, Props)]]
    end),
    meck:expect(m_identity, insert, fun(User, terms_agreement, Key, Props, _) ->
        ets:insert(terms_test, {{accepted, User, Key}, Props}),
        {ok, 1}
    end),
    Modules.

cleanup(Modules) ->
    lists:foreach(fun meck:unload/1, Modules),
    ets:delete(terms_test).

value(Key) ->
    case ets:lookup(terms_test, Key) of [{_, V}] -> V; [] -> undefined end.
context() -> #context{site=terms_test, user_id=42}.
token() -> maps:get(token, m_authentication_terms:status(context())).
change_date() -> ets:insert(terms_test, {date, {{2026,2,1},{0,0,0}}}).

disabled_and_anonymous() ->
    ?assert(m_authentication_terms:is_agreed(#context{})),
    ?assertEqual({error, eacces}, m_authentication_terms:accept(token(), #context{})),
    ets:insert(terms_test, {enabled, false}),
    ?assert(m_authentication_terms:is_agreed(context())),
    ?assertEqual(<<>>, m_authentication_terms:signup_token(context())),
    ?assertEqual(ok, m_authentication_terms:validate_signup(undefined, context())),
    ?assertEqual(0, meck:num_calls(m_identity, insert, '_')).

records_exact_revisions() ->
    C = context(),
    #{required := true, token := Token, revision := Key, documents := [101,102]} = m_authentication_terms:status(C),
    ?assertEqual(ok, m_authentication_terms:accept(Token, C)),
    ?assert(m_authentication_terms:is_agreed(C)),
    {term, #{revisions := [{101,_},{102,_}], agreed_at := {{_,_,_},{_,_,_}}}} =
        proplists:get_value(propb, value({accepted, 42, Key})),
    %% Unchanged publication dates (including ordinary text edits) remain accepted.
    ?assertEqual(ok, m_authentication_terms:accept(Token, C)),
    change_date(),
    ?assertNot(m_authentication_terms:is_agreed(C)).

stale_and_invalid_tokens() ->
    Token = token(),
    change_date(),
    ?assertEqual({error, terms_changed}, m_authentication_terms:accept(Token, context())),
    ?assertEqual({error, invalid_token}, m_authentication_terms:accept(<<"tampered">>, context())),
    ?assertEqual({error, invalid_token}, m_authentication_terms:accept(#{}, context())),
    ?assertEqual(0, meck:num_calls(m_identity, insert, '_')).

account_and_purpose_binding() ->
    ?assertEqual({error, invalid_token}, m_authentication_terms:accept(token(), (context())#context{user_id=43})),
    ?assertEqual({error, eacces}, m_authentication_terms:accept(token(), (context())#context{acl_is_read_only=true})),
    Signup = m_authentication_terms:signup_token(#context{}),
    ?assertEqual({error, invalid_token}, m_authentication_terms:accept(Signup, context())),
    ?assertEqual({error, invalid_token}, m_authentication_terms:accept_signup(token(), context())),
    ?assertEqual(0, meck:num_calls(m_identity, insert, '_')).

excluded_documents() ->
    ets:insert(terms_test, [{{hidden, 101}, true}, {{unpublished, 102}, true}]),
    ?assert(m_authentication_terms:is_agreed(context())),
    meck:expect(m_rsc, rid, fun(_, _) -> undefined end),
    ?assert(m_authentication_terms:is_agreed(context())).

signup_acceptance() ->
    Token = m_authentication_terms:signup_token(#context{}),
    ?assertEqual(ok, m_authentication_terms:validate_signup(Token, #context{})),
    ?assertEqual({error, eacces}, m_authentication_terms:accept_signup(Token, #context{})),
    ?assertEqual(ok, m_authentication_terms:accept_signup(Token, context())),
    ?assert(m_authentication_terms:is_agreed(context())),
    change_date(),
    ?assertEqual({error, terms_changed}, m_authentication_terms:validate_signup(Token, #context{})),
    ?assertEqual({error, terms_changed}, m_authentication_terms:accept_signup(Token, context())).

explicit_acceptance() ->
    ?assertEqual({error, agreement_required}, m_authentication_terms:m_post([<<"accept">>],
        #{payload => #{<<"token">> => token(), <<"agree">> => false}}, context())),
    ?assertEqual(ok, m_authentication_terms:m_post([<<"accept">>],
        #{payload => #{<<"token">> => token(), <<"agree">> => true, <<"user_id">> => 99}}, context())),
    ?assert(m_authentication_terms:is_agreed(context())),
    ?assertNot(m_authentication_terms:is_agreed((context())#context{user_id=99})).

storage_failure() ->
    meck:expect(m_identity, insert, fun(_, _, _, _, _) -> {error, invalid_key} end),
    ?assertEqual({error, invalid_key}, m_authentication_terms:accept(token(), context())),
    ?assertNot(m_authentication_terms:is_agreed(context())).

removing_policy() ->
    ?assertEqual(ok, m_authentication_terms:accept(token(), context())),
    ets:insert(terms_test, {{unpublished, 102}, true}),
    ?assert(m_authentication_terms:is_agreed(context())),
    ets:insert(terms_test, {{unpublished, 102}, false}),
    ?assert(m_authentication_terms:is_agreed(context())),
    change_date(),
    ?assertNot(m_authentication_terms:is_agreed(context())).
