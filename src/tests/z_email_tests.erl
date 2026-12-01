-module(z_email_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic.hrl").
-include_lib("zotonic_file.hrl").

address_helpers_test() ->
    ?assertEqual(
        "\"Doe, John\" <john@example.com>",
        z_email:combine_name_email("Doe, John", "john@example.com")
    ),
    ?assertEqual(
        {"Doe, John", "john@example.com"},
        z_email:split_name_email(<<"\"Doe, John\" <john@example.com>">>)
    ),
    ReneUtf8 = binary_to_list(<<"Ren", 195, 169>>),
    ?assertEqual(
        {ReneUtf8, "rene@example.com"},
        z_email:split_name_email(<<"Ren", 195, 169, " <rene@example.com>">>)
    ),
    ?assertEqual(
        {ReneUtf8, "rene@example.com"},
        z_email:split_name_email("=?UTF-8?Q?Ren=C3=A9?= <rene@example.com>")
    ),
    ?assert(is_list(z_email:combine_name_email(ReneUtf8, "rene@example.com"))).

encode_and_decode_email_test_() ->
    {setup,
        fun() ->
            {ok, _} = application:ensure_all_started(eiconv),
            {ok, _} = application:ensure_all_started(gen_smtp),
            meck:new(z_email_dkim, [passthrough]),
            meck:expect(z_email_dkim, mimemail_options, fun(_Ctx) -> [] end),
            meck:new(m_config, [passthrough]),
            meck:expect(m_config, get_value, fun
                (site, email_images_noembed, _Ctx) -> false;
                (site, smtphost, _Ctx) -> "example.com";
                (_, _, _) -> undefined
            end),
            meck:new(z_file_request, [passthrough]),
            meck:expect(z_file_request, lookup_lib, fun("img/test.png", _Ctx) ->
                {ok, #z_file_info{mime = <<"image/png">>, size = 4}}
            end),
            meck:expect(z_file_request, is_visible, fun(_Info, _Ctx) -> true end),
            meck:expect(z_file_request, content_data, fun(_Info, identity) -> <<"PNG!">> end),
            meck:new(erlydtl_dateformat, [passthrough]),
            meck:expect(erlydtl_dateformat, format, fun("r", _Ctx) ->
                <<"Tue, 01 Dec 2026 12:00:00 +0000">>
            end),
            ok
        end,
        fun(_) ->
            meck:unload(erlydtl_dateformat),
            meck:unload(z_file_request),
            meck:unload(m_config),
            meck:unload(z_email_dkim)
        end,
        [
            fun test_encode_plain_and_empty_reply_to/0,
            fun test_encode_html_with_embedded_image_and_attachment/0,
            fun test_encode_tuple_body_and_raw_body/0,
            fun test_receive_server_start_and_callbacks/0
        ]
    }.

test_encode_plain_and_empty_reply_to() ->
    Ctx = #context{language = [en]},
    From = z_email:combine_name_email("Sender, Test", "sender@example.com"),
    Email = #email{
        to = <<"rcpt@example.com">>,
        reply_to = <<>>,
        subject = <<"Hello">>,
        text = <<"Plain body">>
    },
    Encoded = z_email_server:encode_email(<<"id1">>, Email, "<id1@example.com>", From, Ctx),
    {<<"text">>, <<"plain">>, Headers, Params, Body} = mimemail:decode(Encoded),
    ?assertEqual(<<"Hello">>, mimemail:get_header_value(<<"Subject">>, Headers)),
    ?assertEqual(undefined, mimemail:get_header_value(<<"Reply-To">>, Headers)),
    ?assert(is_map(Params)),
    ?assertEqual(<<"Plain body">>, Body).

test_encode_html_with_embedded_image_and_attachment() ->
    Ctx = #context{language = [en]},
    From = z_email:combine_name_email("Sender", "sender@example.com"),
    Att = #upload{
        filename = <<"report.txt">>,
        data = <<"Attachment data">>,
        mime = <<"text/plain">>
    },
    Email = #email{
        to = <<"rcpt@example.com">>,
        subject = <<"Multipart">>,
        text = <<"Alt text">>,
        html = <<"<p>Hi <img src='/lib/img/test.png'/></p>">>,
        attachments = [Att]
    },
    Encoded = z_email_server:encode_email(<<"id2">>, Email, "<id2@example.com>", From, Ctx),
    {Type, Subtype, Headers, Params, Parts} = mimemail:decode(Encoded),
    ?assertEqual({<<"multipart">>, <<"mixed">>}, {Type, Subtype}),
    ?assert(is_map(Params)),
    Parsed = z_email_receive:parse_email({Type, Subtype}, Headers, Params, Parts),
    ?assertEqual(<<"Alt text">>, Parsed#email.text),
    ?assertNotEqual(nomatch, binary:match(Parsed#email.html, <<"cid:">>)),
    ?assertMatch(
        [#upload{filename = <<"test.png">>, data = <<"PNG!">>},
         #upload{filename = <<"report.txt">>, data = <<"Attachment data">>}],
        Parsed#email.attachments
    ).

test_encode_tuple_body_and_raw_body() ->
    Ctx = #context{language = [en]},
    From = z_email:combine_name_email("Sender", "sender@example.com"),
    LegacyTuple = {
        <<"text">>, <<"plain">>,
        [{<<"Subject">>, <<"Tuple body">>}],
        [{<<"content-type-params">>, [{<<"charset">>, <<"utf-8">>}]}],
        <<"From tuple">>
    },
    EncodedTuple = z_email_server:encode_email(
        <<"id3">>, #email{to = <<"rcpt@example.com">>, body = LegacyTuple}, "<id3@example.com>", From, Ctx
    ),
    {<<"text">>, <<"plain">>, _, _, <<"From tuple">>} = mimemail:decode(EncodedTuple),

    EncodedRaw = z_email_server:encode_email(
        <<"id4">>,
        #email{to = <<"rcpt@example.com">>, reply_to = <<"reply@example.com">>, body = <<"Raw body">>},
        "<id4@example.com>",
        From,
        Ctx
    ),
    ?assertNotEqual(nomatch, binary:match(EncodedRaw, <<"Raw body">>)).

test_receive_server_start_and_callbacks() ->
    {ok, Pid} = gen_smtp_server:start(
        test_z_email_receive_srv,
        z_email_receive_server,
        [{domain, "localhost"}, {address, {127,0,0,1}}, {port, 0}]
    ),
    ?assert(is_pid(Pid)),
    ok = gen_smtp_server:stop(test_z_email_receive_srv),
    ?assertEqual(fake_state, z_email_receive_server:handle_STARTTLS(fake_state)).
