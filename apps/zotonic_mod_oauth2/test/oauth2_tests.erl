-module(oauth2_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

oauth2_request_test() ->
    {timeout, 20,
     fun() ->
        ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
        Context = z_context:new(zotonic_site_testsandbox),
        SudoContext = z_acl:sudo(Context),
        ok = z_module_manager:activate_await(mod_oauth2, Context),
        ok = z_module_manager:upgrade_await(Context),

        App = #{
            <<"is_enabled">> => true,
            <<"description">> => <<"TestApp">>
        },
        {ok, AppId} = m_oauth2:insert_app(App, z_acl:sudo(Context)),

        % Make a new OAuth2 token with full access to the admin (user 1) account
        TPs = #{
            <<"is_read_only">> => false,
            <<"is_full_access">> => true
        },

        % Should have permission to make a token for user 1
        {error, eacces} = m_oauth2:insert_token(AppId, 1, <<"test">>, TPs, Context),

        {ok, TId_1} = m_oauth2:insert_token(AppId, 1, <<"test">>, TPs, SudoContext),
        {ok, Token_1} = m_oauth2:encode_bearer_token(TId_1, 60, SudoContext),
        {ok, #{ <<"id">> := TId_1}} = m_oauth2:decode_bearer_token(Token_1, Context),

        {ok, Token_1a} = m_oauth2:encode_bearer_token(TId_1, undefined, SudoContext),
        {ok, #{ <<"id">> := TId_1 }} = m_oauth2:decode_bearer_token(Token_1a, Context),

        % Tokens can expire
        {ok, Token_1t} = m_oauth2:encode_bearer_token(TId_1, -1, SudoContext),
        {error, expired} = m_oauth2:decode_bearer_token(Token_1t, Context),

        Url = z_context:abs_url( z_dispatcher:url_for(api, [ {star, <<"model/acl/get/user">> } ], Context), Context),

        % No token
        {ok, {_, _, _, NoT}} = z_url_fetch:fetch(Url, [ insecure ]),
        #{ <<"result">> := undefined, <<"status">> := <<"ok">> } = z_json:decode(NoT),

        % Valid tokens
        {ok, {_, _, _, T1}} = z_url_fetch:fetch(Url, [ {authorization, <<"Bearer ", Token_1/binary>>}, insecure ]),
        #{ <<"result">> := 1, <<"status">> := <<"ok">> } = z_json:decode(T1),

        {ok, {_, _, _, T1a}} = z_url_fetch:fetch(Url, [ {authorization, <<"Bearer ", Token_1a/binary>>}, insecure ]),
        #{ <<"result">> := 1, <<"status">> := <<"ok">> } = z_json:decode(T1a),

        % Expired token
        {ok, {_, _, _, T1t}} = z_url_fetch:fetch(Url, [ {authorization, <<"Bearer ", Token_1t/binary>>}, insecure ]),
        #{ <<"result">> := undefined, <<"status">> := <<"ok">> } = z_json:decode(T1t),

        % Illegal token
        {ok, {_, _, _, Tx}} = z_url_fetch:fetch(Url, [ {authorization, <<"Bearer ", Token_1/binary, "xxx">>}, insecure ]),
        #{ <<"result">> := undefined, <<"status">> := <<"ok">> } = z_json:decode(Tx),

        % Uknown token
        {ok, {_, _, _, Tu}} = z_url_fetch:fetch(Url, [ {authorization, <<"Bearer xxx">>}, insecure ]),
        #{ <<"result">> := undefined, <<"status">> := <<"ok">> } = z_json:decode(Tu),

        % TODO:
        % - test limitations on groups
        % - test read only flag
        % - test IP restrictions

        ok
    end}.


backup_post_restore_test() ->
    Context = z_context:new(zotonic_site_testsandbox),
    Result = z_db:transaction(fun(C) ->
        z_db:q("set local search_path to pg_temp", C),
        Same = #backup_post_restore{source_environment = production, destination_environment = production},
        Copy = Same#backup_post_restore{destination_environment = test},
        ok = mod_oauth2:observe_backup_post_restore(Copy, C),
        z_db:q("create temp table oauth2_app (id int, is_enabled boolean, app_secret text,
                app_sign_secret text, modified timestamptz)", C),
        z_db:q("insert into oauth2_app values (1,true,'old','old',now()), (2,false,'old','old',now())", C),
        z_db:q("create temp table oauth2_token (id int)", C),
        z_db:q("insert into oauth2_token values (1)", C),
        z_db:q("create temp table oauth2_consumer_app (is_use_auth boolean, is_use_import boolean,
                is_extend_automatic boolean, app_code text, app_secret text, modified timestamptz)", C),
        z_db:q("insert into oauth2_consumer_app values (true,true,true,'client','old',now())", C),
        z_db:q("create temp table identity (type text)", C),
        z_db:q("insert into identity values ('mod_oauth2'), ('username_pw')", C),
        ok = mod_oauth2:observe_backup_post_restore(Same, C),
        ?assertEqual(1, z_db:q1("select count(*) from oauth2_token", C)),
        ?assertEqual(2, z_db:q1("select count(*) from identity", C)),
        ?assert(z_db:q1("select is_enabled and app_secret='old' from oauth2_app where id=1", C)),
        ?assert(z_db:q1("select is_extend_automatic from oauth2_consumer_app", C)),
        ok = mod_oauth2:observe_backup_post_restore(Copy, C),
        ?assertEqual(0, z_db:q1("select count(*) from oauth2_token", C)),
        ?assertEqual([{<<"username_pw">>}], z_db:q("select type from identity", C)),
        ?assertEqual(2, z_db:q1("select count(distinct app_secret) from oauth2_app
                where not is_enabled and app_secret <> 'old' and app_sign_secret <> 'old'
                  and app_secret <> app_sign_secret", C)),
        ?assert(z_db:q1("select not (is_use_auth or is_use_import or is_extend_automatic)
                and app_code='' and app_secret='' from oauth2_consumer_app", C)),
        {rollback, checked}
    end, Context),
    ?assertEqual({rollback, checked}, Result).
