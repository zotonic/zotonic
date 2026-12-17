-module(backup_json_roundtrip_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([allow_edit/2, hide_field/2]).

resource_backup_test_() ->
    {timeout, 60, fun resource_backup/0}.

resource_backup() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    ok = z_module_manager:activate_await(mod_backup, C),
    Props = #{
        <<"category">> => article,
        <<"title">> => #trans{tr=[{en, <<"News & updates">>}, {nl, <<"Nieuws">>}]},
        <<"body">> => <<"<p>Saved text</p>">>,
        <<"is_published">> => false,
        <<"export_fields">> => <<"title">>,
        <<"backup_refs">> => #rsc_list{list=[1, 2]},
        <<"backup_label">> => #trans{tr=[{en, <<"2026-01-01T10:00:00Z">>}]},
        <<"blocks">> => [#{<<"type">> => <<"text">>, <<"body">> => <<"First block">>}]
    },
    {ok, Id} = m_rsc:insert(Props, C),
    try
        ?assert(is_binary(z_dispatcher:url_for(admin_backup_resource, [{id, Id}], C))),
        Original = m_rsc:get(Id, C),
        ?assertEqual(maps:get(<<"backup_refs">>, Props), maps:get(<<"backup_refs">>, Original)),
        ?assertEqual(maps:get(<<"backup_label">>, Props), maps:get(<<"backup_label">>, Original)),
        Req = z_context:set_q(<<"id">>, integer_to_binary(Id), C#context{cowreq=z_test_support:request()}),
        {false, _} = controller_admin_backup_resource:is_authorized(
            z_context:set_q(<<"id">>, integer_to_binary(Id), z_context:new(zotonic_site_testsandbox))),
        {true, Authorized} = controller_admin_backup_resource:is_authorized(Req),
        {Data, Response} = controller_admin_backup_resource:process(<<"GET">>, undefined, undefined, Authorized),
        ?assertMatch(#{<<"zotonic_backup">> := 1, <<"complete">> := true}, z_json:decode(Data)),
        ?assertEqual(<<".json">>, filename:extension(z_context:get_resp_header(<<"content-disposition">>, Response))),
        {ok, Id} = m_rsc:update(Id, #{title => <<"Changed">>, body => <<"Edited">>,
            category => text, is_published => true, blocks => [], is_added_later => true, extra_since_backup => <<"retained">>, backup_refs => undefined, backup_label => undefined}, C),
        ?assertNotEqual(maps:get(<<"body">>, Original), m_rsc:p(Id, body, C)),
        ?assertEqual({ok, Id}, restore(Id, <<"page.json">>, Data, C)),
        Restored = m_rsc:get(Id, C),
        ?assertNot(maps:is_key(<<"extra_since_backup">>, Restored)),
        ?assertNot(maps:is_key(<<"is_added_later">>, Restored)),
        ?assertEqual(maps:get(<<"creator_id">>, Original), maps:get(<<"creator_id">>, Restored)),
        lists:foreach(fun(Key) ->
            ?assertEqual({Key, maps:get(Key, Original)}, {Key, maps:get(Key, Restored)})
        end, [<<"title">>, <<"body">>, <<"category_id">>, <<"blocks">>, <<"is_published">>, <<"export_fields">>,
              <<"backup_refs">>, <<"backup_label">>]),
        %% The ordinary JSON exporter emits a single-row array of full resources.
        {ok, Full} = m_rsc_export:full(Id, C),
        {ok, Id} = m_rsc:update(Id, #{body => <<"Edited again">>, extra_since_backup => <<"keep">>}, C),
        ?assertEqual({ok, Id}, restore(Id, <<"export.json">>, z_json:encode([Full]), C)),
        ?assertEqual(maps:get(<<"body">>, Original), m_rsc:p(Id, body, C)),
        ?assertEqual(<<"keep">>, m_rsc:p(Id, extra_since_backup, C)),
        Unmarked = maps:remove(<<"complete">>, z_deserialize:json(Data, backup)),
        ?assertEqual({ok, Id}, restore(Id, <<"older.json">>, z_json:encode(Unmarked), C)),
        ?assertEqual(<<"keep">>, m_rsc:p(Id, extra_since_backup, C)),
        Old = term_to_binary([Original#{<<"title">> => <<"Legacy">>}]),
        ?assertEqual({error, badarg}, restore(Id, <<"page.bert">>, Old, C)),
        ?assertEqual({error, badarg}, restore(Id, <<"page.json">>, Old, C)),
        ?assertEqual(maps:get(<<"title">>, Original), m_rsc:p(Id, title, C))
    after
        m_rsc:delete(Id, C)
    end.

restore(Id, Filename, Data, C) ->
    {ok, {Pid, File}} = z_upload:monitored_new(),
    try
        ok = file:write_file(File, Data),
        Upload = #upload{filename=Filename, tmpfile=File, tmpmonitor=Pid},
        controller_admin_backup:restore_upload(Id, Upload, C)
    after
        file:delete(File)
    end.

snapshot(Id, Context) ->
    Req = z_context:set_q(<<"id">>, integer_to_binary(Id), Context#context{cowreq=z_test_support:request()}),
    {true, Authorized} = controller_admin_backup_resource:is_authorized(Req),
    {Data, _} = controller_admin_backup_resource:process(<<"GET">>, undefined, undefined, Authorized),
    Data.

restricted_snapshot_test_() ->
    {timeout, 60, fun restricted_snapshot/0}.

restricted_snapshot() ->
    Base = z_context:new(zotonic_site_testsandbox),
    Admin = z_acl:sudo(Base),
    {ok, User} = m_rsc:insert(#{category => person}, Admin),
    {ok, Id} = m_rsc:insert(#{category => article, title => <<"Title">>,
        other_editor_field => <<"Keep me">>}, Admin),
    Editor = z_context:set(restricted_test, true, Base#context{user_id=User}),
    z_notifier:observe(acl_is_allowed, {?MODULE, allow_edit}, 1, Editor),
    z_notifier:observe(acl_is_allowed_prop, {?MODULE, hide_field}, 1, Editor),
    try
        Data = snapshot(Id, Editor),
        #{<<"complete">> := false, <<"resource">> := Resource} = z_json:decode(Data),
        ?assertNot(maps:is_key(<<"other_editor_field">>, Resource)),
        {ok, Id} = m_rsc:update(Id, #{title => <<"Changed">>}, Admin),
        {ok, Id} = restore(Id, <<"filtered.json">>, Data, Admin),
        ?assertEqual(<<"Title">>, m_rsc:p(Id, title, Admin)),
        ?assertEqual(<<"Keep me">>, m_rsc:p(Id, other_editor_field, Admin))
    after
        z_notifier:detach(acl_is_allowed, Editor),
        z_notifier:detach(acl_is_allowed_prop, Editor),
        m_rsc:delete(Id, Admin),
        m_rsc:delete(User, Admin)
    end.

allow_edit(#acl_is_allowed{action=Action, object=Object}, Context) ->
    case z_context:get(restricted_test, Context) of
        true -> {Action, Object} =/= {use, mod_admin_config};
        _ -> undefined
    end.

hide_field(#acl_is_allowed_prop{prop = <<"other_editor_field">>, action=view}, Context) ->
    case z_context:get(restricted_test, Context) of
        true -> false;
        _ -> undefined
    end;
hide_field(_, _) -> undefined.

link_policy_test_() ->
    {timeout, 60, fun link_policy/0}.

link_policy() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Url = <<"https://external.test/">>,
    Html = <<"<p><a href=\"https://external.test/\">Link</a></p>">>,
    {ok, Id} = m_rsc:insert(#{category => article, title => <<"Title">>, body => Html}, C),
    try
        Original = m_rsc:p(Id, body, C),
        ?assertNotEqual(nomatch, binary:match(Original, <<"nofollow">>)),
        Data = snapshot(Id, C),
        {ok, Id} = m_rsc:update(Id, #{link_follow_url_list => [Url]}, C),
        ?assertEqual(nomatch, binary:match(m_rsc:p(Id, body, C), <<"nofollow">>)),
        {ok, Id} = restore(Id, <<"links.json">>, Data, C),
        ?assertEqual(undefined, m_rsc:p(Id, link_follow_url_list, C)),
        ?assertEqual(Original, m_rsc:p(Id, body, C))
    after
        m_rsc:delete(Id, C)
    end.

nested_resource_test_() ->
    {timeout, 60, fun nested_resource/0}.

nested_resource() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    ok = z_module_manager:activate_await(mod_backup, C),
    Nested = lists:foldl(fun(_, Acc) -> #{<<"sub">> => Acc} end, <<"value">>, lists:seq(1, 62)),
    {ok, Id} = m_rsc:insert(#{category => article, title => <<"Nested">>, custom_data => Nested}, C),
    try
        Data = snapshot(Id, C),
        {ok, Id} = m_rsc:update(Id, #{custom_data => undefined}, C),
        ?assertEqual({ok, Id}, restore(Id, <<"nested.json">>, Data, C)),
        ?assertEqual(Nested, m_rsc:p(Id, custom_data, C))
    after
        m_rsc:delete(Id, C)
    end.

editor_restore_test_() ->
    {timeout, 60, fun editor_restore/0}.

editor_restore() ->
    Base = z_context:new(zotonic_site_testsandbox),
    Admin = z_acl:sudo(Base),
    lists:foreach(fun(Mod) -> ok = z_module_manager:activate_await(Mod, Admin) end,
        [mod_content_groups, mod_acl_user_groups, mod_fileuploader, mod_backup]),
    {ok, User} = m_rsc:insert(#{category => person, is_published => true, creator_id => self,
        title => <<"Original">>}, Admin),
    try
        {ok, _} = m_edge:insert(User, hasusergroup, acl_user_group_editors, Admin),
        Editor = z_acl:logon(User, Base),
        Data = snapshot(User, Editor),
        File = <<"backup.json">>,
        %% The worker would reject this file. The dialog must post it directly.
        ?assertEqual({error, file_not_allowed}, m_fileuploader:m_post([<<"validate">>],
            #{payload => #{<<"filename">> => File, <<"size">> => byte_size(Data)}}, Editor)),
        {Html, _} = z_template:render_to_iolist("_dialog_backup_upload.tpl", [{id, User}], Editor),
        ?assertMatch({match, _}, re:run(Html, <<"<form[^>]*class=[^>]*z_cookie_form">>)),
        {ok, User} = m_rsc:update(User, #{title => <<"Changed">>}, Admin),
        ?assertEqual({ok, User}, restore(User, File, Data, Editor)),
        ?assertEqual(<<"Original">>, m_rsc:p(User, title, Admin))
    after
        m_rsc:delete(User, Admin)
    end.
