%% Exercise the real UBF codec through both HTTP request decoders.
-module(z_ubf_request_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

ubf_request_test_() ->
    z_test_support:isolated(fun requests/0).

requests() ->
    meck:new(cowmachine_req, [no_link]),
    meck:expect(cowmachine_req, req_body, fun(_, Context) ->
        {z_context:get(test_body, Context), Context}
    end),
    try
        lists:foreach(fun check_decoder/1, [
            fun z_controller_helper:decode_request/2,
            fun z_controller_helper:decode_request_noz/2
        ])
    after
        meck:unload(cowmachine_req)
    end.

check_decoder(Decode) ->
    Mime = {<<"text">>, <<"x-ubf">>, []},
    Request = fun(Body) ->
        Decode(Mime, z_context:set(test_body, Body, #context{}))
    end,
    Upload = #upload{filename = <<"test.txt">>, data = <<"text">>},
    lists:foreach(fun(Term) ->
        {ok, Body} = z_ubf:encode(Term),
        ?assertEqual({ok, Term, <<>>}, z_ubf:decode(Body)),
        ?assertThrow({stop_request, 400}, Request(Body))
    end, [
        Upload,
        #email{},
        #user_context{id=1},
        #{#render{template = <<"page.tpl">>} => true},
        [{ok, {unknown_record, <<"value">>}}],
        {postback_notify, <<"ready">>, undefined, undefined, undefined},
        #{<<"file">> => #upload{tmpfile = <<"untrusted">>}},
        #{Upload => true},
        [#{<<"nested">> => {ok, [Upload]}}],
        #email{attachments=[Upload]}
    ]),
    %% Only the MQTT transport endpoint accepts postback envelopes.
    Transport = z_context:set_controller_module(controller_mqtt_transport, #context{}),
    Notify = #postback_notify{message = <<"ready">>},
    {ok, Wire} = z_ubf:encode(Notify),
    ?assertMatch({Notify, _}, Decode(Mime, z_context:set(test_body, Wire, Transport))),
    JsonMime = {<<"application">>, <<"json">>, []},
    Map = #{<<"_type">> => <<"postback_notify">>, <<"message">> => <<"ready">>},
    Json = z_json:encode(Map),
    ?assertMatch({Map, _}, Decode(JsonMime, z_context:set(test_body, Json, #context{}))),
    ?assertMatch({Notify, _}, Decode(JsonMime, z_context:set(test_body, Json, Transport))),
    ?assertThrow({stop_request, 400}, Decode(JsonMime, z_context:set(test_body, <<"{">>, Transport))),
    Safe = #{<<"upload">> => [upload, {ok, <<"ordinary data">>}]},
    {ok, Good} = z_ubf:encode(Safe),
    ?assertMatch({Safe, _}, Request(Good)),
    ?assertMatch({Safe, _}, Request(<<Good/binary, "\r\n">>)),
    lists:foreach(fun(Bad) ->
        ?assertThrow({stop_request, 400}, Request(Bad))
    end, [<<>>, <<"{">>, <<"}">>, <<Good/binary, Good/binary>>]).
