%% @hidden
-module(m_rsc_prop_acl_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([allow_resource/2, property_acl/2]).

property_saves_test_() ->
    {timeout, 60, fun property_saves/0}.

property_saves() ->
    Base = z_context:new(zotonic_site_testsandbox),
    Admin = z_acl:sudo(Base),
    {ok, UserId} = m_rsc:insert(#{<<"category_id">> => person}, Admin),
    Context = z_context:set(prop_acl_test, true, Base#context{user_id = UserId}),
    {ok, Id} = m_rsc:insert(#{<<"category_id">> => text,
        <<"title">> => <<"Original">>, <<"protected_value">> => <<"Original">>}, Admin),
    z_notifier:observe(acl_is_allowed, {?MODULE, allow_resource}, 1, Context),
    z_notifier:observe(acl_is_allowed_prop, {?MODULE, property_acl}, 1, Context),
    try
        Denied = z_context:set(prop_acl_deny, <<"protected_value">>, Context),
        ?assertEqual({error, eacces}, m_rsc:update(Id,
            #{<<"protected_value">> => <<"Changed">>, <<"title">> => <<"Rejected">>}, Denied)),
        ?assertEqual(<<"Original">>, m_rsc:p(Id, title, Admin)),
        ?assertEqual(<<"Original">>, m_rsc:p(Id, protected_value, Admin)),
        ?assertEqual({error, eacces}, m_rsc:update(Id,
            #{<<"title">> => <<"Read only">>}, Context#context{acl_is_read_only = true})),
        ?assertEqual({error, eacces}, m_rsc:update(Id,
            #{<<"title">> => <<"Anonymous">>}, Base)),
        ?assertEqual({error, eacces}, m_rsc:update(Id,
            #{<<"protected_value">> => undefined}, Denied)),
        ?assertEqual({error, eacces}, m_rsc:update(Id,
            fun(_, _, _) -> {ok, #{<<"protected_value">> => <<"Changed">>}} end, Denied)),
        % An unchanged denied field does not prevent editing another field.
        ?assertEqual({ok, Id}, m_rsc:update(Id,
            #{<<"protected_value">> => <<"Original">>, <<"title">> => <<"Allowed">>}, Denied)),
        ?assertEqual(<<"Allowed">>, m_rsc:p(Id, title, Admin)),
        % Complete snapshots can only clear or replace editable properties.
        {ok, Id} = m_rsc:update(Id, #{<<"added_later">> => <<"Extra">>}, Admin),
        ?assertEqual({ok, Id}, m_rsc:update(Id, #{<<"title">> => <<"Snapshot">>},
            [is_import, replace_custom_props], Denied)),
        ?assertEqual(undefined, m_rsc:p(Id, added_later, Admin)),
        ?assertEqual(<<"Original">>, m_rsc:p(Id, protected_value, Admin)),
        % An undefined observer response still permits ordinary properties.
        ?assertEqual({ok, Id}, m_rsc:update(Id, #{<<"ordinary">> => <<"Allowed">>}, Context)),
        ?assertEqual(<<"Allowed">>, m_rsc:p(Id, ordinary, Admin)),
        ?assertEqual({error, eacces}, m_rsc:update_translation(Id, en,
            #{<<"protected_value">> => <<"Translated">>}, Denied)),
        ?assertEqual({error, eacces}, m_rsc:update(Id,
            #{<<"category">> => article}, z_context:set(prop_acl_deny, <<"category_id">>, Context))),
        % Inserts must check properties already persisted in the provisional row.
        ?assertEqual({error, eacces}, m_rsc:insert(#{<<"category_id">> => text,
            <<"name">> => <<"prop_acl_rejected_insert">>},
            z_context:set(prop_acl_deny, <<"category_id">>, Context))),
        ?assertEqual(undefined, z_db:q1("select id from rsc where name = $1",
            [<<"prop_acl_rejected_insert">>], Admin)),
        {ok, InsertId} = m_rsc:insert(#{<<"category_id">> => text,
            <<"ordinary">> => <<"Inserted">>}, Context),
        ok = m_rsc:delete(InsertId, Admin),
        ?assertEqual({ok, Id}, m_rsc:update(Id,
            #{<<"protected_value">> => <<"Bypass">>}, [{is_acl_check, false}], Denied)),
        ?assertEqual(<<"Bypass">>, m_rsc:p(Id, protected_value, Admin)),
        ?assertEqual({ok, Id}, m_rsc:update(Id,
            #{<<"protected_value">> => <<"Sudo">>}, z_acl:sudo(Denied))),
        ?assertEqual(<<"Sudo">>, m_rsc:p(Id, protected_value, Admin))
    after
        z_notifier:detach(acl_is_allowed, Context),
        z_notifier:detach(acl_is_allowed_prop, Context),
        m_rsc:delete(Id, Admin),
        m_rsc:delete(UserId, Admin)
    end.

authenticated_property_observer_test() ->
    ?assertEqual(undefined, mod_acl_user_groups:observe_acl_is_allowed_prop(
        #acl_is_allowed_prop{action = update, object = 42, prop = <<"title">>},
        #context{user_id = 42})).

allow_resource(#acl_is_allowed{}, Context) ->
    case z_context:get(prop_acl_test, Context) of
        true -> true;
        _ -> undefined
    end.

property_acl(#acl_is_allowed_prop{action = Action, object = Id, prop = Prop}, Context)
        when Action =:= insert; Action =:= update ->
    case z_context:get(prop_acl_test, Context) of
        true ->
            ?assert(is_integer(Id)),
            case z_context:get(prop_acl_deny, Context) of
                Prop -> false;
                _ -> undefined
            end;
        _ -> undefined
    end;
property_acl(#acl_is_allowed_prop{}, _Context) ->
    undefined.
