-module(survey_upload_tests).
-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

fields_test_() ->
    z_test_support:isolated(fun() ->
        C = #context{},
        Q = #{<<"type">> => <<"survey_upload">>, <<"name">> => <<"file">>},
        Blocks = [Q, Q#{<<"name">> => <<"hidden">>, <<"is_editor_only">> => true},
            Q#{<<"name">> => <<"photo">>, <<"is_image">> => true},
            Q#{<<"name">> => <<"text">>, <<"type">> => <<"survey_short_answer">>}],
        Fields = mod_survey:upload_fields(Blocks, false, C),
        ?assertEqual(#{<<"file">> => false, <<"photo">> => true}, Fields),
        meck:new(z_media_identify, [no_link]),
        meck:expect(z_media_identify, identify, fun(_, _) -> {ok, #{<<"mime">> => <<"text/plain">>}} end),
        File = z_tempfile:new(),
        ok = file:write_file(File, <<"abc">>),
        try
            U = #upload{tmpfile=File, mime= <<"image/jpeg">>},
            Files = [{N, U} || N <- [<<"unknown">>, <<"photo">>, <<"file">>, <<"file">>]],
            ?assertEqual([U#upload{mime= <<"text/plain">>}],
                mod_survey:survey_uploads(Files, Fields, #{max_file_length => 3}, C)),
            ?assertEqual([], mod_survey:survey_uploads(Files, Fields, #{max_file_length => 2}, C))
        after file:delete(File) end
    end).
-endif.
