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
    T = #{<<"test">> => binary:copy(<<"abc">>, 100)},
    ?assertEqual({ok, T}, z_upload:decode_term(term_to_binary(T, [compressed]))),
    lists:foreach(fun(B) -> ?assertEqual({error, badarg}, z_upload:decode_term(B)) end,
        [term_to_binary(self()), term_to_binary({fun erlang:abs/1}),
         term_to_binary(#{<<"attachments">> => [#upload{}]}),
         term_to_binary([ok | #upload{}]),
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

-ifdef(TEST).
attachment_test() ->
    U = #upload{filename= <<"a.txt">>, tmpfile= <<"invalid.mailspool">>, mime= <<"text/plain">>},
    ?assertEqual({error, invalid_attachment}, z_email_server:copy_attachments(#email{attachments=[U]})),
    ?assertEqual({error, upload_not_tempfile}, z_email_server:encode_attachment(U, #context{})),
    Data = U#upload{tmpfile=undefined, data= <<"ok">>},
    ?assertMatch({<<"text">>, <<"plain">>, _, _, <<"ok">>}, z_email_server:encode_attachment(Data, #context{})).
-endif.
