%% @doc Exercise ACL export and restore against the sandbox database.
-module(acl_import_transaction_tests).
-include_lib("eunit/include/eunit.hrl").

acl_transaction_test_() ->
    {timeout, 90, fun acl_transaction/0}.

acl_transaction() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    ok = z_module_manager:activate_await(mod_content_groups, C),
    ok = z_module_manager:activate_await(mod_acl_user_groups, C),
    Export = acl_user_groups_export:export(C),
    {ok, Export} = acl_user_groups_export:decode(term_to_binary(Export, [compressed])),
    %% A successful import must participate in the caller's transaction.
    Before = rule_ids(C),
    ?assertEqual({rollback, test_complete}, z_db:transaction(fun(Ctx) ->
        {ok, GroupId} = m_rsc:insert(#{category => acl_collaboration_group, title => <<"Team">>}, Ctx),
        [ {rsc, _, _, #{<<"name">> := ContentGroup}} | _ ] = element(3, Export),
        Targets = [ContentGroup, <<"acl_collaboration_group">>,
                   {id, z_context:site(Ctx), m_rsc:is_a(GroupId, Ctx), GroupId}],
        Rules = [#{<<"actions">> => [{view, true}],
                   <<"acl_user_group_id">> => <<"acl_user_group_members">>,
                   <<"content_group_id">> => T} || T <- Targets],
        Modified = setelement(7, Export, Rules ++ element(7, Export)),
        {ok, Modified} = acl_user_groups_export:decode(term_to_binary(Modified)),
        ok = acl_user_groups_export:import(Modified, Ctx),
        true = length(Rules) + length(element(7, Export)) =:= length(rule_ids(Ctx)),
        {rollback, test_complete}
    end, C)),
    ?assertEqual(Before, rule_ids(C)),
    Missing = setelement(5, Export, [{<<"nonexistent-", (z_ids:id())/binary>>, []}]),
    ?assertEqual({error, badarg}, acl_user_groups_export:import(Missing, C)),
    ?assertEqual(Before, rule_ids(C)),
    %% The content group is inserted before the invalid user group is processed.
    Name = <<"acl_test_", (z_ids:id())/binary>>,
    Group = {rsc, [content_group], Name, #{<<"name">> => Name, <<"title">> => Name}},
    Wrong = {rsc, [text], Name, #{<<"name">> => <<Name/binary, "_user">>}},
    Bad = setelement(4, setelement(3, Export, [Group]), [Wrong]),
    ?assertEqual({error, badarg}, acl_user_groups_export:import(Bad, C)),
    ?assertEqual([], z_db:q("select id from rsc where name = $1", [Name], C)),
    ?assertEqual(Before, rule_ids(C)).

rule_ids(Context) ->
    z_db:q("select id from acl_rule_rsc where is_edit order by id", Context).
