-module(backup_upload_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

legacy_rejected_test() ->
    Data = term_to_binary([#{<<"title">> => <<"Old">>}]),
    ?assertEqual({error, badarg}, backup_rsc_upload:rsc_upload(
        #rsc_upload{id=123, format=json, data=Data}, #context{})).

backup_limit_test_() ->
    z_test_support:isolated(fun() ->
        meck:new([m_rsc, cowmachine_req, z_multipart_parse], [no_link]),
        meck:expect(m_rsc, get_with_completeness, fun(_, _) -> {#{<<"body">> => binary:copy(<<"a">>, 5001)}, true} end),
        meck:expect(m_rsc, is_a, fun(_, _) -> [text] end),
        meck:expect(cowmachine_req, set_resp_body, fun(Body, _) -> z_json:decode(Body) end),
        meck:expect(z_multipart_parse, init_config, fun(_) -> #{max_file_length => 5000} end),
        ?assertEqual(5000, m_backup:resource_limit(#context{})),
        ?assertMatch({{halt, 413}, #{<<"max_bytes">> := 5000}},
            controller_admin_backup_resource:process(<<"GET">>, undefined, undefined, #context{})),
        meck:expect(z_multipart_parse, init_config, fun(_) -> #{max_content_length => 65536} end),
        ?assertEqual(57344, m_backup:resource_limit(#context{})),
        meck:expect(cowmachine_req, set_resp_header, fun(_, _, C) -> C end),
        C = z_context:set(backup_id, 123, #context{cowreq=z_test_support:request()}),
        ?assertMatch({Data, C} when is_binary(Data),
            controller_admin_backup_resource:process(<<"GET">>, undefined, undefined, C)),
        meck:expect(z_multipart_parse, init_config, fun(_) -> #{max_content_length => 2097152} end),
        ?assertEqual(2097152 - 131072, m_backup:resource_limit(C)),
        meck:expect(z_multipart_parse, init_config, fun(_) -> #{} end),
        Limit = z_upload:import_limit(),
        Large = binary:copy(<<"a">>, Limit + 1),
        meck:new(z_json, [passthrough, no_link]),
        meck:expect(z_json, encode_storage, fun
            (#{<<"zotonic_backup">> := _}) -> Large;
            (Error) -> meck:passthrough([Error])
        end),
        ?assertMatch({{halt, 413}, #{<<"max_bytes">> := Limit}},
            controller_admin_backup_resource:process(<<"GET">>, undefined, undefined, #context{})),
        ?assertEqual({error, too_large}, z_upload:read_import(#upload{data=Large})),
        ?assertMatch({ok, _}, z_upload:read_import(#upload{data=binary:part(Large, 0, Limit)}))
    end).

invalid_backup_test() ->
    lists:foreach(fun(Data) ->
        ?assertEqual({error, badarg}, backup_rsc_upload:rsc_upload(
            #rsc_upload{id=123, format=json, data=Data}, #context{}))
    end, [#{<<"resource">> => #{<<"file">> => #upload{}}}, <<"{">>, <<"[]">>, <<"[{},{}]">>, <<"{\"zotonic_backup\":2}">>]).
