%% @doc Inbound records are independent of the encoder's global registry.
-module(z_deserialize_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

records_test_() ->
    z_test_support:isolated(fun() ->
        {module, _} = z_language_data:make_mod_reload(),
        json_records(),
        database_records(),
        ubf_records(),
        invalid_json()
    end).

json_records() ->
    ok = z_jsxrecord:init(),
    {ok, Encoder} = application:get_env(mqtt_sessions, json_encoder),
    Email = #email{subject = <<"Subject">>},
    ?assertEqual(jsxrecord:encode(Email), Encoder:encode(Email)),
    Encoded = z_json:encode(Email),
    ?assertMatch(#{<<"_type">> := <<"email">>, <<"subject">> := <<"Subject">>},
        z_json:decode(Encoded)),
    ?assertEqual(z_json:decode(Encoded), mqtt(Encoded)),
    lists:foreach(fun(Tag) ->
        Map = #{<<"_type">> => Tag, <<"_list">> => [<<"upload">>, 1]},
        Nested = #{<<"nested">> => [Map]},
        ?assertEqual(Nested, z_json:decode(z_json:encode(Nested))),
        ?assertEqual(Nested, mqtt(z_json:encode(Nested)))
    end, [<<"context">>, <<"render">>, <<"user_context">>, <<"unknown">>, <<"_tuple">>]),
    Stored = #rsc_list{list=[1, 2]},
    ListJson = z_json:encode(Stored),
    ?assertEqual(Stored, z_db_pgsql_codec:decode(<<1, ListJson/binary>>, jsonb, [])),
    ?assertMatch(#{<<"_type">> := <<"rsc_list">>}, z_json:decode(ListJson)),
    ?assertEqual(Stored, z_deserialize:json(ListJson, backup)),
    Invalid = #{<<"_type">> => <<"rsc_list">>, <<"list">> => [<<"bad">>]},
    ?assertException(error, _, z_deserialize:json(z_json:encode(Invalid), backup)),
    ?assertEqual({error, badarg}, ubf(Stored, data)),
    lists:foreach(fun(Text) ->
        Title = #trans{tr=[{en, Text}]},
        TitleJson = z_json:encode(Title),
        ?assertEqual(Title, z_json:decode(TitleJson)),
        ?assertEqual(Title, z_deserialize:json(TitleJson, backup)),
        ?assertEqual(Title, z_db_pgsql_codec:decode(<<1, TitleJson/binary>>, jsonb, []))
    end, [<<>>, <<"2026-01-01T10:00:00Z">>, <<"2026-01-01T10:00:00.123Z">>]),
    ?assertEqual(#trans{}, z_json:decode(z_json:encode(#trans{}))),
    Values = values(),
    Json = z_json:encode(Values),
    ?assertEqual(Values, z_json:decode(Json)),
    %% The application policy can narrow the per-call record allowlist.
    ok = application:set_env(jsxrecord, decode_records, {exclude, [ratio]}),
    try
        ?assertMatch([#trans{}, #rsc_tree{}, #{<<"_type">> := <<"ratio">>}, _],
            z_json:decode(Json))
    after
        application:unset_env(jsxrecord, decode_records)
    end,
    File = #{<<"_type">> => <<"fileuploader">>, <<"name">> => <<"session">>},
    Event = #{<<"_type">> => <<"postback_event">>, <<"postback">> => <<"signed">>,
              <<"data">> => fields(File)},
    ?assertEqual(Event, z_json:decode(z_json:encode(Event))),
    ?assertEqual([Event], mqtt(z_json:encode([Event]))),
    ?assertEqual(File, mqtt(z_json:encode(File))),
    ?assertEqual(event(), mqtt(z_json:encode(Event))),
    Notify = #postback_notify{message = <<"ready">>},
    ?assertEqual(Notify, mqtt(z_json:encode(Notify))).

database_records() ->
    Record = #rsc_list{list=[1, 2]},
    Maps = [#{<<"_type">> => <<"rsc_list">>, <<"list">> => Ids} || Ids <- [[1, 2], [<<"one">>]]],
    Input = z_json:decode(z_json:encode(Maps)),
    ?assertEqual(Maps, Input),
    Nested = #{<<"items">> => [Record, #{<<"_type">> => <<"$zotonic:rsc_list">>} | Input]},
    lists:foreach(fun(Value) ->
        Cell = iolist_to_binary(z_db_pgsql_codec:encode(Value, jsonb, [])),
        ?assertEqual(Nested, z_db_pgsql_codec:decode(Cell, jsonb, []))
    end, [Nested, {term, Nested}, {term_json, Nested}]),
    Bytes = iolist_to_binary(z_db_pgsql_codec:encode({term_json, Nested}, bytea, [])),
    ?assertEqual(Nested, z_json:decode(Bytes, database)),
    ?assertEqual(Nested, z_deserialize:json(z_json:encode_storage(Nested), backup)),
    lists:foreach(fun(Value) ->
        ?assertEqual(hd(Maps), z_json:decode(z_json:encode_storage(Value), database))
    end, [#{'_type' => rsc_list, list => [1, 2]}, [{'_type', rsc_list}, {list, [1, 2]}]]).

mqtt(Json) ->
    Packet = #{type => publish, properties => #{content_type => <<"application/json">>},
               payload => Json},
    maps:get(payload, mqtt_sessions_payload:decode(Packet)).

values() ->
    [#trans{tr=[{en, <<"Hello">>}, {nl, <<"Hallo">>}]},
     #rsc_tree{id=1, tree=[#rsc_tree{id=2}]}, {ratio, 3, 5},
     {{2026, 12, 17}, {10, 30, 0}}].

fields(V) ->
    #{<<"q">> => [#{<<"name">> => <<"file">>, <<"value">> => V}]}.

event() ->
    #postback_event{postback = <<"signed">>, data=fields({fileuploader, <<"session">>})}.

ubf_records() ->
    Values = values(),
    ?assertEqual({ok, Values}, ubf(Values, data)),
    Event = event(),
    ?assertEqual({ok, Event}, ubf(Event, transport)),
    Notify = #postback_notify{message = <<"ready">>, data={q, [{<<"k">>, <<"v">>}]}},
    ?assertEqual({ok, Notify}, ubf(Notify, transport)),
    ?assertEqual({error, badarg}, ubf(Event, data)),
    lists:foreach(fun(T) ->
        ?assertEqual({error, badarg}, ubf(T, transport))
    end, [[Event], {fileuploader, <<"session">>}, Event#postback_event{data=fields(#email{})},
          Event#postback_event{data=fields({fileuploader, 1})},
          Event#postback_event{triggervalue={fileuploader, <<"session">>}},
          {ratio, 1, 0}, {trans, [{en, #email{}}]}, {rsc_tree, undefined, [#email{}]}]).

ubf(T, Policy) ->
    {ok, Body} = z_ubf:encode(T),
    z_deserialize:ubf(Body, Policy).

invalid_json() ->
    lists:foreach(fun(Value) ->
        ?assertException(error, _, z_json:decode(z_json:encode(Value)))
    end, [#{<<"_type">> => <<"trans">>, <<"tr">> => #{<<"bad-language">> => <<"text">>}},
          #{<<"_type">> => <<"ratio">>, <<"numerator">> => 1, <<"denominator">> => 0},
          #{<<"_type">> => <<"rsc_tree">>, <<"tree">> => [1]}]).

depth_test() ->
    Deep = lists:foldl(fun(_, Acc) -> [Acc] end, false, lists:seq(1, 65)),
    ?assertException(error, _, z_json:decode(z_json:encode(Deep))),
    ?assertEqual({error, badarg}, ubf(Deep, data)).

backup_depth_test() ->
    Props = lists:foldl(fun(_, Acc) -> #{<<"sub">> => Acc} end, 1, lists:seq(1, 63)),
    Backup = #{<<"zotonic_backup">> => 1, <<"resource">> => Props},
    ?assertEqual(Props, z_deserialize:json(z_json:encode(Props), database)),
    ?assertEqual(Backup, z_deserialize:json(z_json:encode(Backup), backup)),
    ?assertError(depth_limit, z_deserialize:json(z_json:encode(Backup), data)),
    ?assertError(depth_limit, z_deserialize:json(z_json:encode(Backup#{<<"resource">> => Backup}), backup)),
    ?assertError(depth_limit, z_deserialize:json(z_json:encode(Backup#{<<"extra">> => Props}), backup)).
