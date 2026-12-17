-module(acl_upload_tests).
-include_lib("eunit/include/eunit.hrl").

decode_test() ->
    Rule = #{<<"actions">> => [{view, true}], <<"acl_user_group_id">> => <<"editors">>},
    Export = {acl_export, 2, [], [], [], [], [Rule], [], [], [{collab_group_link, <<"yes">>}]},
    ?assertEqual({ok, Export}, acl_user_groups_export:decode(term_to_binary(Export, [compressed]))),
    lists:foreach(fun(T) ->
        ?assertEqual({error, badarg}, acl_user_groups_export:decode(term_to_binary(T)))
    end, [setelement(2, Export, 3), setelement(3, Export, [bad]),
          setelement(10, Export, [{other, <<"yes">>}]), setelement(7, Export, [self()]),
          setelement(7, Export, [Rule#{<<"category_id">> => invalid}]),
          setelement(7, Export, [Rule#{<<"actions">> => [{use, true}]}]),
          setelement(7, Export, [Rule#{<<"is_edit">> => false}]),
          setelement(7, Export, [Rule#{<<"other">> => true}]),
          setelement(3, Export, [{rsc, [content_group], undefined,
              #{<<"name">> => <<"grp">>, <<"extra">> => {user_context, 1}}}]),
          setelement(7, Export, [#{<<"other">> => true}])]).
