%% @copyright 2015-2016 Marc Worrell
%% @doc Import/export of all ACL rules, including the group and user hierarchies
%% @end

%% Copyright 2015-2016 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.


-module(acl_user_groups_export).

-export([
    export/1,
    decode/1,
    import/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").


%% Validate all sections before changing groups, hierarchies or rules.
-spec decode(binary()) -> {ok, tuple()} | {error, badarg}.
decode(Binary) ->
    case z_upload:decode_term(Binary) of
        {ok, {acl_export, 1, CG, UG, CM, UM, RR, MR}} ->
            validate_export({acl_export, 2, CG, UG, CM, UM, RR, MR, [], []});
        {ok, {acl_export, 2, _, _, _, _, _, _, _, _} = Data} ->
            validate_export(Data);
        _ -> {error, badarg}
    end.

validate_export({acl_export, 2, CG, UG, CM, UM, RR, MR, CR, Config} = Data) ->
    Valid = lists:all(fun is_list/1, [CG, UG, CM, UM, RR, MR, CR, Config])
        andalso lists:all(fun valid_group/1, CG ++ UG)
        andalso valid_menu(CM) andalso valid_menu(UM)
        andalso lists:all(fun(R) -> valid_rule(rsc, R) end, RR)
        andalso lists:all(fun(R) -> valid_rule(module, R) end, MR)
        andalso lists:all(fun(R) -> valid_rule(collab, R) end, CR)
        andalso lists:all(fun
            ({K, V}) -> lists:member(K, configs()) andalso (is_binary(V) orelse V =:= undefined);
            (_) -> false
        end, Config),
    case Valid of
        true -> {ok, Data};
        false -> {error, badarg}
    end.

valid_rule(Kind, #{<<"actions">> := Actions} = Rule) when is_list(Actions) ->
    Allowed = case Kind of
        module -> [use];
        _ -> [view, insert, update, delete, link]
    end,
    lists:all(fun
        ({Action, true}) -> lists:member(Action, Allowed);
        (_) -> false
    end, Actions)
    andalso (Kind =:= collab orelse valid_ref(maps:get(<<"acl_user_group_id">>, Rule, undefined)))
    andalso (Kind =/= module orelse is_binary(maps:get(<<"module">>, Rule, undefined)))
    andalso lists:all(fun({K,V}) -> valid_column(Kind, K, V) end, maps:to_list(Rule));
valid_rule(_, _) -> false.

valid_column(_, <<"actions">>, _) -> true;
valid_column(_, <<"is_edit">>, V) -> V =:= true;
valid_column(_, <<"is_block">>, V) -> is_boolean(V);
valid_column(_, <<"managed_by">>, V) -> V =:= undefined orelse is_binary(V);
valid_column(_, K, V) when K =:= <<"created">>; K =:= <<"modified">> ->
    valid_date(V);
valid_column(_, K, V) when K =:= <<"creator_id">>; K =:= <<"modifier_id">> ->
    V =:= undefined orelse valid_ref(V);
valid_column(module, <<"module">>, V) -> is_binary(V);
valid_column(Kind, <<"acl_user_group_id">>, V) when Kind =/= collab -> valid_ref(V);
valid_column(rsc, <<"content_group_id">>, V) -> V =:= undefined orelse valid_ref(V);
valid_column(Kind, <<"category_id">>, V) when Kind =/= module -> V =:= undefined orelse valid_ref(V);
valid_column(Kind, <<"visibility">>, V) when Kind =/= module -> V =:= undefined orelse is_integer(V);
valid_column(Kind, K, V) when Kind =/= module, (K =:= <<"is_owner">> orelse K =:= <<"is_category_exact">>) ->
    is_boolean(V);
valid_column(_, _, _) -> false.

valid_date(undefined) -> true;
valid_date({{Y,M,D}, {H,I,S}}) when is_integer(Y), is_integer(M), is_integer(D),
        is_integer(H), H >= 0, H < 24, is_integer(I), I >= 0, I < 60,
        is_integer(S), S >= 0, S < 60 ->
    calendar:valid_date(Y, M, D);
valid_date(_) -> false.

valid_ref({id, Site, Cats, Id}) ->
    is_atom(Site) andalso is_integer(Id) andalso Id > 0 andalso valid_categories(Cats);
valid_ref(Name) -> is_binary(Name) andalso Name =/= <<>>.

valid_categories(Cats) ->
    is_list(Cats) andalso lists:all(fun(C) -> is_atom(C) orelse is_binary(C) end, Cats).

valid_group({rsc, Cats, CG, Props}) when is_list(Props) ->
    try valid_group({rsc, Cats, CG, z_props:from_props(Props)}) catch error:_ -> false end;
valid_group({rsc, Cats, CG, #{<<"name">> := Name} = Props}) ->
    valid_categories(Cats) andalso is_binary(Name) andalso Name =/= <<>>
        andalso (is_binary(CG) orelse CG =:= undefined) andalso z_deserialize:is_data(Props);
valid_group(_) -> false.

valid_menu(Menu) ->
    is_list(Menu) andalso lists:all(fun
        ({Name, Children}) -> is_binary(Name) andalso valid_menu(Children);
        (_) -> false
    end, Menu).

%% @doc Import an export
import({acl_export, 1, CGs, UGs, CGMenu, UGMenu, RscRules, ModRules}, Context) ->
    import({acl_export, 2, CGs, UGs, CGMenu, UGMenu, RscRules, ModRules, [], []}, Context);
import({acl_export, 2, _, _, _, _, _, _, _, _} = Data, Context) ->
    case validate_export(Data) of
        {ok, Data} ->
            case z_db:transaction(fun(Ctx) -> import_transaction(Data, Ctx) end, Context) of
                ok when Context#context.dbc =:= undefined -> mod_acl_user_groups:rebuild(edit, Context);
                ok -> ok;
                {rollback, _} -> {error, badarg};
                {error, _} = Error -> Error
            end;
        Error -> Error
    end;
import(_, _) -> {error, badarg}.

%% References may point at groups declared in this export. Check them before
%% inserting groups, then resolve the new IDs within the same transaction.
import_transaction({acl_export, 2, CGs, UGs, CGMenu, UGMenu, RR, MR, CR, Config}, Context) ->
    CGNames = group_names(CGs),
    UGNames = group_names(UGs),
    0 = map_size(maps:with(maps:keys(UGNames), CGNames)),
    validate_menu_refs(CGMenu, CGNames, content_group, Context),
    validate_menu_refs(UGMenu, UGNames, acl_user_group, Context),
    lists:foreach(fun({rsc, _, Name, _}) ->
        check_ref(Name, CGNames, content_group, Context)
    end, CGs ++ UGs),
    lists:foreach(fun(Rule) ->
        check_ref(maps:get(<<"acl_user_group_id">>, Rule, undefined), UGNames, acl_user_group, Context),
        check_ref(maps:get(<<"content_group_id">>, Rule, undefined), CGNames, rule_content_group, Context),
        check_ref(maps:get(<<"category_id">>, Rule, undefined), #{}, category, Context)
    end, RR ++ MR ++ CR),
    ok = import_all(content_group, CGs, [], Context),
    ok = import_all(acl_user_group, UGs, [], Context),
    ok = m_hierarchy:save(content_group, menu_from_names(CGMenu, Context), Context),
    {ok, _} = m_hierarchy:ensure(content_group, Context),
    ok = m_hierarchy:save(acl_user_group, menu_from_names(UGMenu, Context), Context),
    {ok, _} = m_hierarchy:ensure(acl_user_group, Context),
    ok = m_acl_rule:import_rules(rsc, edit, RR, Context),
    ok = m_acl_rule:import_rules(module, edit, MR, Context),
    ok = m_acl_rule:import_rules(collab, edit, CR, Context),
    lists:foreach(fun({K,V}) ->
        ok = m_config:set_value(mod_acl_user_groups, K, V, Context)
    end, Config).

group_names(Groups) ->
    Names = maps:from_list([{maps:get(<<"name">>, group_props(P)), true} || {rsc, _, _, P} <- Groups]),
    true = map_size(Names) =:= length(Groups),
    Names.

group_props(P) when is_map(P) -> P;
group_props(P) -> z_props:from_props(P).

validate_menu_refs(Menu, Names, Cat, Context) ->
    lists:foreach(fun({Name, Children}) ->
        check_ref(Name, Names, Cat, Context),
        validate_menu_refs(Children, Names, Cat, Context)
    end, Menu).

check_ref(undefined, _, _, _) -> ok;
check_ref({id, Site, Cats, Id}, _, Cat, Context) ->
    Site = z_context:site(Context),
    Cats = m_rsc:is_a(Id, Context),
    true = valid_ref_category(Id, Cat, Context);
check_ref(Name, Names, Cat, Context) ->
    case m_rsc:rid(Name, Context) of
        undefined when is_map_key(Name, Names) -> ok;
        Id when is_integer(Id) -> true = valid_ref_category(Id, Cat, Context);
        _ -> throw({rollback, unknown_reference})
    end.

%% The rule editor also offers a single collaboration group or the category
%% itself as the sentinel for all collaboration groups.
valid_ref_category(Id, rule_content_group, Context) ->
    Id =:= m_rsc:rid(acl_collaboration_group, Context)
        orelse m_rsc:is_a(Id, acl_collaboration_group, Context)
        orelse m_rsc:is_a(Id, content_group, Context);
valid_ref_category(Id, Cat, Context) ->
    m_rsc:is_a(Id, Cat, Context).

%% @doc Make an export structure of all data related to the access control
%% @todo Peform a dependency sort of all groups, so that content_group are inserted
%%       in the correct order (ie the content groups of the content groups first)
export(Context) ->
    ?LOG_NOTICE(#{
        text => <<"ACL export">>,
        in => zotonic_mod_acl_user_groups,
        user_id => z_acl:user(Context)
    }),
    ensure_name(content_group, Context),
    ensure_name(acl_user_group, Context),
    {acl_export, 2,
        fetch_all(content_group, Context),
        fetch_all(acl_user_group, Context),
        menu_to_names(m_hierarchy:menu(content_group, Context), Context),
        menu_to_names(m_hierarchy:menu(acl_user_group, Context), Context),
        m_acl_rule:ids_to_names(m_acl_rule:all_rules(rsc, edit, Context), Context),
        m_acl_rule:ids_to_names(m_acl_rule:all_rules(module, edit, Context), Context),
        m_acl_rule:ids_to_names(m_acl_rule:all_rules(collab, edit, Context), Context),
        [ {K, m_config:get_value(mod_acl_user_groups, K, Context)} || K <- configs() ]
    }.

configs() ->
    [
        collab_group_update,
        collab_group_link
    ].

% @doc Fetch all resources within the given category
fetch_all(Category, Context) ->
    m_category:fold(
        Category,
        fun(Id, Acc, Ctx) ->
            Ps = m_rsc:get(Id, Ctx),
            Ps1 = cleanup_rsc(Ps),
            CGId = maps:get(<<"content_group_id">>, Ps),
            Rsc = {rsc,
                   m_rsc:is_a(Id, Ctx),
                   m_rsc:p_no_acl(CGId, <<"name">>, Ctx),
                   Ps1},
            [ Rsc | Acc ]
        end,
        [],
        Context).

cleanup_rsc(Ps) ->
    lists:foldl(
        fun(P,Acc) ->
            maps:remove(P, Acc)
        end,
        Ps,
        [
            <<"id">>,
            <<"version">>,
            <<"category_id">>,
            <<"content_group_id">>,
            <<"creator_id">>,
            <<"modifier_id">>,
            <<"created">>,
            <<"modified">>,
            <<"page_path">>,
            <<"pivot_geocode">>,
            <<"installed_by">>
        ]).

%% @doc Ensure that all resources of this category are present in the database
import_all(_Cat, [], _IdsAcc, _Context) ->
    ok;
import_all(Cat, [Rsc|Rest], IdsAcc, Context) ->
    IdsAcc1 = import_1(Cat, Rsc, IdsAcc, Context),
    import_all(Cat, Rest, IdsAcc1, Context).

import_1(Cat, {rsc, IsA, CGName, Ps0}, IdsAcc, Context) when is_list(Ps0) ->
    Map = z_props:from_props(Ps0),
    import_1(Cat, {rsc, IsA, CGName, Map}, IdsAcc, Context);
import_1(Cat, {rsc, IsA, CGName, RscProps}, IdsAcc, Context) ->
    Name = maps:get(<<"name">>, RscProps),
    RscPropsClean = cleanup_rsc(RscProps),
    Cat1 = select_cat(Cat, lists:reverse(IsA), Context),
    true = m_category:is_a(Cat1, Cat, Context),
    RscPropsCat = RscPropsClean#{
        <<"category_id">> => Cat1
    },
    case m_rsc:rid(Name, Context) of
        undefined ->
            ?LOG_INFO(#{
                text => <<"ACL export, inserting named category">>,
                in => zotonic_mod_acl_user_groups,
                category_id => Cat1,
                name => Name
            }),
            case Name of
                CGName ->
                    {ok, Id} = m_rsc:insert(RscPropsCat, Context),
                    {ok, Id} = m_rsc:update(Id, [{content_group_id, Id}], Context),
                    [{Name,Id}|IdsAcc];
                _Other ->
                    {CGId, IdsAcc1} = ensure_content_group(CGName, IdsAcc, Context),
                    Props1 = RscPropsCat#{
                        <<"content_group_id">> => CGId
                    },
                    {ok, Id} = m_rsc:insert(Props1, Context),
                    [{Name, Id}|IdsAcc1]
            end;
        ExistingId ->
            true = m_rsc:is_a(ExistingId, Cat, Context),
            case proplists:get_value(Name, IdsAcc) of
                undefined ->
                    IdsAcc;
                Id ->
                    {CGId, IdsAcc1} = ensure_content_group(CGName, IdsAcc, Context),
                    Props1 = RscPropsCat#{
                        <<"content_group_id">> => CGId
                    },
                    case z_acl:rsc_editable(Id, Context) of
                        true ->
                            ?LOG_INFO(#{
                                text => <<"ACL export, updating name of category">>,
                                in => zotonic_mod_acl_user_groups,
                                category_id => Cat1,
                                name => Name
                            }),
                            {ok, Id} = m_rsc:update(Id, Props1, Context);
                        false ->
                            throw({rollback, eacces})
                    end,
                    [{Name, Id}|IdsAcc1]
            end
    end.

select_cat(Cat, [], Context) ->
    {ok, Id} = m_category:name_to_id(Cat, Context),
    Id;
select_cat(Cat, [C|Cs], Context) ->
    case m_category:name_to_id(C, Context) of
        {ok, Id} -> Id;
        {error, _} -> select_cat(Cat, Cs, Context)
    end.

ensure_content_group(CGName, IdsAcc, Context) ->
    case proplists:get_value(CGName, IdsAcc) of
        undefined ->
            case m_rsc:rid(CGName, Context) of
                undefined ->
                    Props = #{
                        <<"category_id">> => content_group,
                        <<"title">> => CGName,
                        <<"name">> => CGName
                    },
                    ?LOG_INFO(#{
                        text => <<"ACL export, inserting named content_group">>,
                        in => zotonic_mod_acl_user_groups,
                        name => CGName
                    }),
                    {ok, Id} = m_rsc:insert(Props, Context),
                    {Id, [{CGName,Id}|IdsAcc]};
                Id ->
                    {Id, IdsAcc}
            end;
        Id ->
            {Id, IdsAcc}
    end.


menu_to_names(Menu, Context) ->
    lists:reverse(menu_to_names(Menu, [], Context)).

menu_to_names([], Acc, _Context) ->
    lists:reverse(Acc);
menu_to_names([{Id,Sub}|Rest], Acc, Context) ->
    Acc1 = [{m_rsc:p_no_acl(Id, name, Context), menu_to_names(Sub, Context)} | Acc],
    menu_to_names(Rest, Acc1, Context).

menu_from_names(Menu, Context) ->
    lists:reverse(menu_from_names(Menu, [], Context)).

menu_from_names([], Acc, _Context) ->
    lists:reverse(Acc);
menu_from_names([{Name,Sub}|Rest], Acc, Context) ->
    Id = m_rsc:rid(Name, Context),
    true = is_integer(Id),
    Acc1 = [{Id, menu_from_names(Sub, Context)} | Acc],
    menu_from_names(Rest, Acc1, Context).



%% @doc Ensure that all things of a category have an unique name.
ensure_name(Cat, Context) ->
    m_category:foreach(Cat,
                       fun(Id, Ctx) ->
                            m_rsc:ensure_name(Id, Ctx)
                       end,
                       Context).
