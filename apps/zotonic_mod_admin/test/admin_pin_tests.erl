%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Test personal and shared pins, ordering and access checks.
%% @end

%% Copyright 2026 Marc Worrell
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

-module(admin_pin_tests).
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([test_scopes/2, test_allowed/2]).

pins_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    Anonymous = z_context:set_csp_nonce(z_context:set_language(en, z_context:new(zotonic_site_testsandbox))),
    ?assertEqual([], lists_for(Anonymous)),
    ?assertEqual({error, eacces}, m_admin_pin:change(<<"site">>, 1, pin, Anonymous)),
    Admin = z_acl:logon(1, Anonymous),
    Result = z_db:transaction(fun(C) ->
        m_admin_pin:install(C),
        Text = m_rsc:rid(text, C),
        Person = m_rsc:rid(person, C),
        Mine = <<"user:1">>,
        Site = <<"site">>,
        ?assertEqual({error, eacces}, m_admin_pin:change(<<"user:2">>, Text, pin, C)),
        ?assertEqual({error, eacces}, m_admin_pin:change(Mine, Text, pin, C#context{acl_is_read_only = true})),
        #context{} = mod_admin:event(#postback{message = {admin_pin, [
            {id, Text}, {scope, Mine}, {action, pin}, {from, edit}
        ]}}, C),
        ok = m_admin_pin:change(Mine, Text, pin, C),
        ok = m_admin_pin:change(Mine, Person, pin, C),
        ok = m_admin_pin:change(Site, Text, pin, C),
        ?assertEqual([Text, Person], pages(Mine, C)),
        ok = m_admin_pin:change(Mine, Person, up, C),
        ?assertEqual([Person, Text], pages(Mine, C)),
        ok = m_admin_pin:change(Mine, Person, down, C),
        ?assertEqual([Text, Person], pages(Mine, C)),
        ?assertEqual([Text], pages(Site, C)),
        Menu = render("_admin_pin_menu.tpl", Text, C),
        ?assertNotEqual(nomatch, binary:match(Menu, <<"aria-checked=\"true\"">>)),
        ?assertNotEqual(nomatch, binary:match(Menu, <<"My pins">>)),
        ?assertNotEqual(nomatch, binary:match(Menu, <<"Editors">>)),
        Panel = render("_admin_dashboard_pins.tpl", Text, C),
        ?assertEqual(3, length(binary:matches(Panel, <<"<time ">>))),
        ?assertNotEqual(nomatch, binary:match(Panel, <<">view</a>">>)),
        ?assertEqual(3, length(binary:matches(Panel, <<">edit</a>">>))),
        ?assertNotEqual(nomatch, binary:match(Panel, <<"Unpin">>)),
        {Prompt, _} = z_template:render_to_iolist("_admin_pin_confirm.tpl",
            [{page, Text}, {list_title, <<"News & events">>}], C),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Prompt), <<"News &amp; events">>)),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Prompt), <<"Text">>)),
        #context{} = mod_admin:event(#postback{message = {admin_pin, [
            {id, Text}, {scope, Mine}, {action, unpin}, {from, dashboard}
        ]}}, C),
        ?assertEqual([Person], pages(Mine, C)),
        Group = m_rsc:rid(acl_user_group_editors, C),
        Team = <<"acl_user_group:", (integer_to_binary(Group))/binary>>,
        ok = m_admin_pin:change(Team, Person, pin, C),
        ?assertEqual([Person], pages(Team, C)),
        ?assertEqual(<<>>, string:trim(render("_admin_pin_menu.tpl", Text, C#context{acl_is_read_only = true}))),
        check_other_acl(Text, Person, C),
        throw({rollback, checked})
    end, Admin),
    ?assertEqual({rollback, checked}, Result).

check_other_acl(Text, Person, C) ->
    ok = z_notifier:observe(acl_admin_pin_scopes, {?MODULE, test_scopes}, -100, C),
    ok = z_notifier:observe(acl_is_allowed, {?MODULE, test_allowed}, -100, C),
    try
        Key = <<"news:desk">>,
        ?assertEqual([], pages(<<"site">>, C)),
        ?assertEqual({error, eacces}, m_admin_pin:change(<<"site">>, Text, pin, C)),
        ok = m_admin_pin:change(Key, Text, pin, C),
        ok = m_admin_pin:change(Key, Person, pin, C),
        Reader = z_context:set(hidden_page, Text, C#context{user_id = Person, acl = undefined}),
        ?assertEqual([Person], pages(Key, Reader)),
        ?assertEqual([], pages(<<"user:1">>, Reader)),
        ?assertEqual({error, eacces}, m_admin_pin:change(Key, Person, unpin, Reader)),
        ?assertEqual({error, eacces}, m_admin_pin:change(<<"user:1">>, Person, pin, Reader)),
        ?assertEqual({error, eacces}, m_admin_pin:change(<<"user:", (integer_to_binary(Person))/binary>>, Text, pin, Reader))
    after
        z_notifier:detach(acl_admin_pin_scopes, C),
        z_notifier:detach(acl_is_allowed, C)
    end.

test_scopes(#acl_admin_pin_scopes{}, C) ->
    [#{key => <<"news:desk">>, title => <<"News">>, editable => z_acl:user(C) =:= 1}].

test_allowed(#acl_is_allowed{action = use, object = mod_admin}, _) -> true;
test_allowed(#acl_is_allowed{action = view, object = Id}, C) -> Id =/= z_context:get(hidden_page, C);
test_allowed(_, _) -> undefined.

lists_for(C) ->
    {ok, {Lists, []}} = m_admin_pin:m_get([<<"lists">>], undefined, C),
    Lists.

pages(Key, C) ->
    lists:append([Ids || #{key := K, pages := Ids} <- lists_for(C), K =:= Key]).

render(Tpl, Id, C) ->
    {Html, _} = z_template:render_to_iolist(Tpl, [{id, Id}], C),
    iolist_to_binary(Html).
