-module(backup_json_roundtrip_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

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
        <<"blocks">> => [#{<<"type">> => <<"text">>, <<"body">> => <<"First block">>}]
    },
    {ok, Id} = m_rsc:insert(Props, C),
    try
        ?assert(is_binary(z_dispatcher:url_for(admin_backup_resource, [{id, Id}], C))),
        Original = m_rsc:get(Id, C),
        Req = z_context:set_q(<<"id">>, integer_to_binary(Id), C#context{cowreq=#{}}),
        {false, _} = controller_admin_backup_resource:is_authorized(
            z_context:set_q(<<"id">>, integer_to_binary(Id), z_context:new(zotonic_site_testsandbox))),
        {true, Authorized} = controller_admin_backup_resource:is_authorized(Req),
        {Data, Response} = controller_admin_backup_resource:process(<<"GET">>, undefined, undefined, Authorized),
        ?assertMatch(#{<<"zotonic_backup">> := 1}, z_json:decode(Data)),
        ?assertEqual(<<".json">>, filename:extension(z_context:get_resp_header(<<"content-disposition">>, Response))),
        {ok, Id} = m_rsc:update(Id, #{title => <<"Changed">>, body => <<"Edited">>,
            category => text, is_published => true, blocks => []}, C),
        ?assertNotEqual(maps:get(<<"body">>, Original), m_rsc:p(Id, body, C)),
        ?assertEqual({ok, Id}, restore(Id, <<"page.json">>, Data, C)),
        Restored = m_rsc:get(Id, C),
        lists:foreach(fun(Key) ->
            ?assertEqual({Key, maps:get(Key, Original)}, {Key, maps:get(Key, Restored)})
        end, [<<"title">>, <<"body">>, <<"category_id">>, <<"blocks">>, <<"is_published">>, <<"export_fields">>]),
        %% The ordinary JSON exporter emits a single-row array of full resources.
        {ok, Full} = m_rsc_export:full(Id, C),
        {ok, Id} = m_rsc:update(Id, #{body => <<"Edited again">>}, C),
        ?assertEqual({ok, Id}, restore(Id, <<"export.json">>, z_json:encode([Full]), C)),
        ?assertEqual(maps:get(<<"body">>, Original), m_rsc:p(Id, body, C)),
        %% The previous exporter wrote a list of native Erlang maps.
        Old = term_to_binary([Original#{<<"title">> => <<"Legacy">>}]),
        ?assertEqual({ok, Id}, restore(Id, <<"page.bert">>, Old, C)),
        ?assertEqual(<<"Legacy">>, z_trans:lookup_fallback(m_rsc:p(Id, title, C), C)),
        ?assertEqual(maps:get(<<"category_id">>, Original), m_rsc:p(Id, category_id, C)),
        %% Fixture generated with bert 0.1.0.
        Legacy = base64:decode(<<"g2wAAAABaAN3BGJlcnR3BGRpY3RsAAAAAmgCbQAAAAVmbGFnc2wAAAADaAJ3BGJlcnR3"
                                 "BHRydWVoAncEYmVydHcFZmFsc2VoAncEYmVydHcDbmlsamgCbQAAAAV0aXRsZW0AAAAEVGVzdGpq">>),
        ?assertEqual({ok, Id}, restore(Id, <<"older.bert">>, Legacy, C)),
        ?assertEqual(<<"Test">>, z_trans:lookup_fallback(m_rsc:p(Id, title, C), C)),
        ?assertEqual({error, badarg}, restore(Id, <<"unrecognized.dat">>, Old, C))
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
