%% Copyright 2026 Marc Worrell
%% SPDX-License-Identifier: Apache-2.0

-module(m_acl_account).
-moduledoc("Account memberships for the user group ACL provider. The memberships
path takes an account id. Only visible groups are returned. Changes operate on
individual direct edges and preserve unrelated and hidden memberships.").
-behaviour(zotonic_model).

-export([m_get/3, memberships/2, change/5, set_groups/5]).
-include_lib("zotonic_core/include/zotonic.hrl").

m_get([<<"memberships">>, Id | Rest], _Msg, Context) ->
    case memberships(m_rsc:rid(Id, Context), Context) of
        {ok, Data} -> {ok, {Data, Rest}};
        Error -> Error
    end;
m_get([<<"can_join">>, Id, Group | Rest], _Msg, Context) ->
    User = m_rsc:rid(Id, Context),
    G = m_rsc:rid(Group, Context),
    {ok, {can_edit(User, Context) andalso allowed(User, G, none, member, Context), Rest}};
m_get(_, _, _) ->
    {error, unknown_path}.

-spec memberships(integer() | undefined, z:context()) -> {ok, map()} | {error, eacces}.
memberships(User, Context) ->
    case is_integer(User) andalso
         (User =:= z_acl:user(Context) orelse z_acl:is_admin(Context)
          orelse identity_manager(User, Context)) andalso m_identity:is_user(User, Context) of
        true -> {ok, account(User, Context)};
        false -> {error, eacces}
    end.

account(User, Context) ->
    Edit = can_edit(User, Context),
    %% Calculate published memberships with the same defaults and observers
    %% as logon, independent of the viewer's session and draft ACL rules.
    Target = acl_user_groups_checks:acl_logon(
        #acl_logon{id=User, options=#{}}, z_context:new(z_context:site(Context))),
    Direct = m_edge:objects(User, hasusergroup, Context),
    Effective = lists:usort(acl_user_groups_checks:user_groups(Target)),
    Inherited = acl_user_groups_checks:user_groups_all(Target) -- Effective,
    Visible = fun(G) -> m_rsc:is_visible(G, Context) end,
    Hierarchy = case Edit of
        true -> [ proplists:get_value(id, Props) || Props <- m_hierarchy:tree_flat(acl_user_group, Context) ];
        false -> []
    end,
    Rows = [ #{id => G, remove => Edit andalso allowed(User, G, direct, none, Context)}
             || G <- Direct, Visible(G) ],
    Managers = m_edge:subjects(User, hascollabmanager, Context),
    Members = m_edge:subjects(User, hascollabmember, Context),
    Collabs = acl_user_groups_checks:has_collab_groups(Target) ++ Managers ++ Members,
    #{
        edit => Edit,
        direct => Rows,
        removable => [ G || #{id := G, remove := true} <- Rows, lists:member(G, Hierarchy) ],
        automatic => lists:filter(Visible, Effective -- Direct),
        inherited => lists:filter(Visible, Inherited -- Direct),
        available => [ G || G <- Hierarchy -- Direct, allowed(User, G, none, direct, Context) ],
        collabs => [ collab(User, G, role(lists:member(G, Members), lists:member(G, Managers)),
                            Edit, Context) || G <- lists:usort(Collabs), Visible(G) ]
    }.

identity_manager(User, Context) ->
    z_acl:is_allowed(use, mod_admin_identity, Context) andalso z_acl:rsc_editable(User, Context).

can_edit(User, Context) ->
    is_integer(User) andalso User > 1 andalso User =/= z_acl:user(Context)
    andalso z_auth:is_auth(Context) andalso not z_acl:is_read_only(Context)
    andalso identity_manager(User, Context).

collab(User, G, Role, Edit, Context) ->
    Can = fun(To) -> Edit andalso Role =/= none andalso allowed(User, G, Role, To, Context) end,
    #{id => G, role => Role, remove => Can(none), promote => Can(manager), demote => Can(member)}.

role(true, true) -> both;
role(true, false) -> member;
role(false, true) -> manager;
role(false, false) -> none.

%% The signed postback contains the role seen by the operator. Re-read it
%% under a row lock so a stale page cannot overwrite a concurrent change.
-spec change(integer(), integer(), atom(), atom(), z:context()) -> ok | {error, term()}.
change(User, G, From, To, Context) ->
    change_many(User, [{G, From, To}], Context).

%% Original and Available are signed with the dialog. Only apply the operator's
%% changes, leaving hidden groups and unrelated concurrent changes alone.
-spec set_groups(integer(), [integer()], [integer()], [integer()], z:context()) -> ok | {error, term()}.
set_groups(User, Original, Available, Selected, Context) ->
    Groups = lists:usort(Selected),
    case Groups -- (Original ++ Available) of
        [] ->
            Add = [{G, none, direct} || G <- Groups -- Original],
            Remove = [{G, direct, none} || G <- Original -- Groups],
            change_many(User, Add ++ Remove, Context);
        _ -> {error, eacces}
    end.

change_many(User, Changes, Context) ->
    Result = z_db:transaction(fun(Ctx) ->
        case z_db:q1("select id from rsc where id=$1 for no key update", [User], Ctx) of
            User when is_integer(User) ->
                case can_edit(User, Ctx) andalso m_identity:is_user(User, Ctx)
                     andalso lists:all(fun({G, From, To}) ->
                         allowed(User, G, From, To, Ctx)
                     end, Changes) of
                    true -> update_all(User, Changes, Ctx);
                    false -> {error, eacces}
                end;
            _ -> {error, eacces}
        end
    end, Context),
    case Result of
        ok ->
            z_depcache:flush(User, Context),
            lists:foreach(fun({G, _, _}) -> z_depcache:flush(G, Context) end, Changes),
            ok;
        {rollback, _} -> {error, update_failed};
        Error -> Error
    end.

allowed(U, G, From, To, Context) ->
    Category = category(From, To),
    Category =/= undefined andalso is_integer(G) andalso G =/= U
    andalso m_rsc:is_visible(G, Context) andalso m_rsc:is_a(G, Category, Context)
    andalso lists:all(fun({Action, Edge}) -> z_acl:is_allowed(Action, Edge, Context) end,
                      changes(U, G, From, To)).

category(direct, none) -> acl_user_group;
category(none, direct) -> acl_user_group;
category(Role, Role) -> undefined;
category(From, To) ->
    case lists:member(From, [none, member, manager, both])
         andalso lists:member(To, [none, member, manager]) of
        true -> acl_collaboration_group;
        false -> undefined
    end.

changes(U, G, From, To) ->
    Old = edges(U, G, From),
    New = edges(U, G, To),
    [{delete, E} || E <- Old -- New] ++ [{insert, E} || E <- New -- Old].

edges(_, _, none) -> [];
edges(U, G, direct) -> [#acl_edge{subject_id=U, predicate=hasusergroup, object_id=G}];
edges(U, G, member) -> [#acl_edge{subject_id=G, predicate=hascollabmember, object_id=U}];
edges(U, G, manager) -> [#acl_edge{subject_id=G, predicate=hascollabmanager, object_id=U}];
edges(U, G, both) -> edges(U, G, member) ++ edges(U, G, manager).

%% Validate every changed edge before writing any of them.
update_all(U, Changes, Context) ->
    case lists:all(fun({G, From, To}) -> current(U, G, From, To, Context) =:= From end, Changes) of
        true ->
            lists:foreach(fun({G, From, To}) -> update(U, G, From, To, Context) end, Changes);
        false -> {error, stale}
    end.

current(U, G, From, To, Context) ->
    case From =:= direct orelse To =:= direct of
        true ->
            case m_edge:get_id(U, hasusergroup, G, Context) of
                undefined -> none;
                _ -> direct
            end;
        false ->
            role(m_edge:get_id(G, hascollabmember, U, Context) =/= undefined,
                 m_edge:get_id(G, hascollabmanager, U, Context) =/= undefined)
    end.

update(U, G, From, To, Context) ->
    lists:foreach(fun
        ({delete, #acl_edge{subject_id=S, predicate=P, object_id=O}}) ->
            ok = m_edge:delete(S, P, O, Context);
        ({insert, #acl_edge{subject_id=S, predicate=P, object_id=O}}) ->
            {ok, _} = m_edge:insert(S, P, O, Context)
    end, changes(U, G, From, To)).
