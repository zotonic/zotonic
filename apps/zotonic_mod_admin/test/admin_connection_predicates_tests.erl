%% @doc Regression coverage for category restrictions and existing edges in the editor.
-module(admin_connection_predicates_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([edge_acl/2]).

connection_predicates_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:set_csp_nonce(z_acl:logon(1, z_context:new(zotonic_site_testsandbox))),
    {ok, Id} = m_rsc:insert(#{category => text, title => <<"Predicate test">>}, C),
    try
        HasPart = m_rsc:rid(haspart, C),
        Depiction = m_rsc:rid(depiction, C),
        ?assertNot(lists:member(HasPart, allowed(outgoing, Id, C))),
        ?assert(lists:member(Depiction, allowed(outgoing, Id, C))),
        ?assertNot(lists:member(Depiction, allowed(incoming, Id, C))),
        %% Simulate a connection that predates a change in category.
        {ok, _} = m_edge:insert(Id, haspart, text, C),
        Vars = #{id => Id, predicate_ids => [HasPart], editor_shortcuts => true},
        List = render(<<"_admin_edit_content_page_connections.tpl">>, Vars, C),
        ?assertMatch({_, _}, binary:match(List, <<"<h4>">>)),
        ?assertMatch({_, _}, binary:match(List, <<"href=\"#connect\"">>)),
        Dialog = render(<<"_action_dialog_connect_select_predicate.tpl">>, #{subject_id => Id}, C),
        ?assertEqual(nomatch, binary:match(Dialog, <<"value=\"haspart\"">>)),
        ?assertMatch({_, _}, binary:match(Dialog, <<"value=\"depiction\"">>)),
        check_edge_acl(Id, Depiction, C),
        ReadOnly = z_acl:set_read_only(true, C),
        ?assertEqual([], allowed(outgoing, Id, ReadOnly)),
        ?assertEqual([], allowed(incoming, Id, ReadOnly)),
        ReadList = render(<<"_admin_edit_content_page_connections.tpl">>, Vars, ReadOnly),
        ?assertMatch({_, _}, binary:match(ReadList, <<"<h4>">>)),
        ?assertEqual(nomatch, binary:match(ReadList, <<"href=\"#connect\"">>)),
        ?assertEqual(nomatch, binary:match(ReadList, <<"z-btn-remove">>))
    after
        m_rsc:delete(Id, C)
    end.

allowed(Direction, Id, C) ->
    {ok, {Ids, []}} = m_admin:m_get([<<"connect_predicates">>, atom_to_binary(Direction), Id], undefined, C),
    Ids.

render(Template, Vars, C) ->
    {Html, _} = z_template:render_to_iolist(Template, Vars, C),
    iolist_to_binary(Html).

%% A general link check succeeds for this editor, but depiction is denied.
check_edge_acl(Id, Depiction, C) ->
    Editor = C#context{user_id = Id, acl = undefined},
    ok = z_notifier:observe(acl_is_allowed, {?MODULE, edge_acl}, -100, Editor),
    try
        ?assert(z_acl:is_allowed(link, Id, Editor)),
        ?assertNot(lists:member(Depiction, allowed(outgoing, Id, Editor))),
        ?assert(lists:member(m_rsc:rid(relation, C), allowed(outgoing, Id, Editor))),
        ?assertEqual({ok, {false, []}},
            m_admin:m_get([<<"can_disconnect">>, Id, haspart, text], undefined, Editor))
    after
        z_notifier:detach(acl_is_allowed, Editor)
    end.

edge_acl(#acl_is_allowed{action = view}, _) -> true;
edge_acl(#acl_is_allowed{action = insert, object = #acl_edge{predicate = P}}, _) -> P =/= depiction;
edge_acl(#acl_is_allowed{action = delete, object = #acl_edge{}}, _) -> false;
edge_acl(_, _) -> undefined.
