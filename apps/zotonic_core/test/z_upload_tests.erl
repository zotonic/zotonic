-module(z_upload_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

upload_test() ->
    {ok, _} = application:ensure_all_started(gproc),
    {ok, {Pid, File}} = z_upload:monitored_new(),
    U = #upload{tmpfile=File, tmpmonitor=Pid},
    ok = file:write_file(File, <<"abc">>),
    try
        ?assertEqual({ok, <<"abc">>}, z_upload:read_file(U, 3)),
        ?assertEqual({error, too_large}, z_upload:read_file(U, 2)),
        ?assertMatch({error, _}, z_upload:validate(U#upload{data= <<"abc">>})),
        ?assertMatch({error, _}, z_upload:validate(U#upload{tmpmonitor=self()})),
        ?assertMatch({error, _}, z_upload:validate(#upload{})),
        ?assertEqual(ok, z_upload:validate(#upload{data= <<"abc">>})),
        C = z_context:set_q_all([{<<"file">>, U}, {<<"other">>, <<"abc">>}], #context{}),
        %% Suspend the monitor to inspect the actual messages in order.
        true = erlang:suspend_process(Pid),
        try
            ok = z_context:q_upload_keepalive(true, C),
            ok = z_context:q_upload_keepalive(false, C),
            {messages, Messages} = process_info(Pid, messages),
            ?assertEqual([{attach, self()}, {detach, self()}], Messages)
        after erlang:resume_process(Pid) end
    after file:delete(File) end.

term_test() ->
    %% ETF LIST_EXT with one integer and an upload as the improper tail.
    <<131, Tail/binary>> = term_to_binary(#upload{}),
    Improper = <<131, 108, 1:32, 97, 1, Tail/binary>>,
    T = #{<<"test">> => binary:copy(<<"abc">>, 100)},
    ?assertEqual({ok, T}, z_upload:decode_term(term_to_binary(T, [compressed]))),
    lists:foreach(fun(B) -> ?assertEqual({error, badarg}, z_upload:decode_term(B)) end,
        [term_to_binary(self()), term_to_binary({fun erlang:abs/1}),
         term_to_binary(#{<<"attachments">> => [#upload{}]}),
         Improper,
         <<131,80,16777217:32>>, <<(term_to_binary(T))/binary,0>>,
         <<131,119,24,"not_an_existing_atom_xyz">>]).

batch_test_() ->
    z_test_support:isolated(fun() ->
        meck:new([z_multipart_parse, z_crypto], [no_link]),
        meck:expect(z_multipart_parse, init_config, fun(_) ->
            #{max_files => 2, max_content_length => 10, max_file_length => 8}
        end),
        meck:expect(z_crypto, depickle, fun(<<N>>, _) ->
            {media_upload, 1, 0, 1, <<"source">>, <<"hash">>, N, <<"a">>}
        end),
        V = fun(N) -> #{<<"media_upload_token">> => <<N>>} end,
        C = #context{},
        ?assertEqual(ok, z_media_upload:check_batch([V(5), V(5)], C)),
        ?assertEqual({error, too_large}, z_media_upload:check_batch([V(9)], C)),
        ?assertEqual({error, too_large}, z_media_upload:check_batch([V(1), V(1), V(1)], C)),
        ?assertEqual({error, too_large}, z_media_upload:validate_args(
            [{<<"a">>, V(6)}, {<<"b">>, V(6)}], C))
    end).

validation_log_test_() ->
    z_test_support:isolated(fun() ->
        meck:new([z_notifier, z_media_upload, z_trans, z_render], [no_link]),
        meck:expect(z_trans, trans, fun(T, _) -> T end),
        meck:expect(z_render, growl_error, fun(_, Ctx) -> Ctx end),
        meck:expect(z_media_upload, validate_args, fun(_, _) -> {error, too_large} end),
        meck:expect(z_notifier, foldl, fun(_, Result, _) -> Result end),
        Qs = [{<<"password">>, <<"secret">>}, {<<"file">>, #{<<"media_upload_token">> => <<"private">>}}],
        C = z_context:set_q_all(Qs, #context{}),
        Filter = fun
            (#{msg := {report, #{text := <<"Error validating query args">>} = Report}}, Parent) ->
                Parent ! {validation_log, Report},
                stop;
            (_, _) -> ignore
        end,
        ok = logger:add_primary_filter(upload_validation_test, {Filter, self()}),
        try
            ?assertEqual({error, C}, z_validation:validate_query_args(C)),
            ?assertEqual(1, meck:num_calls(z_render, growl_error, '_')),
            receive
                {validation_log, Report} ->
                    ?assertEqual(#{text => <<"Error validating query args">>, in => zotonic_core,
                        result => error, reason => too_large, argument_count => 2}, Report)
            after 1000 -> error(no_validation_log)
            end
        after
            logger:remove_primary_filter(upload_validation_test)
        end
    end).

attachment_test_() ->
    z_test_support:isolated(fun() ->
        meck:new(m_site, [no_link]),
        meck:expect(m_site, environment, fun(_) -> development end),
        U = #upload{filename= <<"a.txt">>, tmpfile= <<"invalid.mailspool">>, mime= <<"text/plain">>},
        Email = #email{to= <<"nobody@example.test">>, attachments=[U]},
        ?assertEqual({error, invalid_attachment}, z_email_server:send(<<"test">>, Email, #context{})),
        ?assertEqual({error, invalid_attachment}, z_email_server:send_queued(<<"test">>, Email, #context{}))
    end).
