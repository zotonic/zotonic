-module(survey_upload_tests).
%% Capture the build flag before eunit.hrl defines TEST for this module.
-ifdef(TEST).
-define(TEST_EXPORTS, true).
-endif.
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

upload_feedback_test() ->
    Question = #{<<"type">> => <<"survey_thurstone">>, <<"test_correct">> => <<"OK">>},
    Options = #{<<"type">> => <<"survey_page_options">>, <<"is_no_back">> => true},
    Upload = #{<<"type">> => <<"survey_upload">>},
    ?assert(mod_survey:page_has_feedback_view(1, [Question, Options, Upload])),
    ?assert(mod_survey:page_has_feedback_view(1, [Question, Upload#{<<"is_disabled">> => true}, Options])),
    ?assertNot(mod_survey:page_has_feedback_view(1, [Question, Upload, Options])),
    ?assertNot(mod_survey:page_has_feedback_view(2,
        [Question, Options, Upload#{<<"is_required">> => true}, Question, Options])).

reject_before_save_test_() ->
    z_test_support:isolated(fun() ->
        meck:new([z_acl, z_render, z_trans, z_notifier, z_multipart_parse, m_survey], [no_link]),
        meck:expect(z_acl, rsc_editable, fun(_, _) -> false end),
        meck:expect(z_multipart_parse, init_config, fun(_) -> #{max_file_length => 10} end),
        meck:expect(z_trans, trans, fun(T, _) -> T end),
        meck:expect(z_render, growl_error, fun(_, C) -> C end),
        Question = #{<<"type">> => <<"survey_upload">>, <<"name">> => <<"file">>, <<"is_required">> => true},
        C = #context{},
        ?assertEqual({ok, C}, mod_survey:do_submit(1, [Question], [], C)),
        ?assertEqual(1, meck:num_calls(z_render, growl_error, '_')),
        ?assertEqual(0, meck:num_calls(z_notifier, first, '_')),
        ?assertEqual(0, meck:num_calls(m_survey, insert_survey_submission, '_'))
    end).

-ifdef(TEST_EXPORTS).
fields_test_() ->
    z_test_support:isolated(fun() ->
        C = #context{},
        Q = #{<<"type">> => <<"survey_upload">>, <<"name">> => <<"file">>},
        Blocks = [Q, Q#{<<"name">> => <<"hidden">>, <<"is_editor_only">> => true},
            Q#{<<"name">> => <<"disabled">>, <<"is_disabled">> => true, <<"is_required">> => true},
            Q#{<<"name">> => <<"photo">>, <<"is_image">> => true},
            Q#{<<"name">> => <<"text">>, <<"type">> => <<"survey_short_answer">>}],
        Fields = mod_survey:upload_fields(Blocks, false, C),
        ?assertEqual(#{<<"file">> => {false, false}, <<"photo">> => {true, false}}, Fields),
        meck:new([z_media_identify, z_notifier], [no_link]),
        meck:expect(z_notifier, first, fun(#media_upload_preprocess{}, _) -> undefined end),
        meck:expect(z_media_identify, guess_mime, fun(<<"a.txt">>) -> <<"text/plain">> end),
        meck:expect(z_media_identify, identify, fun(_, _) -> {ok, #{<<"mime">> => <<"text/plain">>}} end),
        File = z_tempfile:new(),
        ok = file:write_file(File, <<"abc">>),
        try
            U = #upload{filename = <<"a.txt">>, tmpfile=File, mime= <<"image/jpeg">>},
            Files = [{<<"file">>, U}],
            Required = Fields#{<<"file">> => {false, true}},
            Max = #{max_file_length => 3},
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads([], Required, Max, C)),
            Empty = [{<<"file">>, #upload{filename = <<>>, data = <<>>}}],
            ?assertEqual({ok, []}, mod_survey:survey_uploads(Empty, Fields, Max, C)),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Empty, Required, Max, C)),
            ?assertEqual({ok, []}, mod_survey:survey_uploads([], Fields, Max, C)),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Files ++ Files, Fields, Max, C)),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads([{<<"photo">>, U}], Fields, Max, C)),
            ?assertEqual({ok, [U#upload{mime= <<"text/plain">>}]},
                mod_survey:survey_uploads(Files, Fields, #{max_file_length => 3}, C)),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Files, Fields, #{max_file_length => 2}, C)),
            Limits = #{max_file_length => 10, max_files => 2, max_content_length => 5},
            Both = [{<<"file">>, U}, {<<"other">>, U}],
            Allowed = Fields#{<<"other">> => {false, false}},
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Both, Allowed, Limits, C)),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Both, Allowed,
                Limits#{max_content_length => 6, max_files => 1}, C)),
            meck:expect(z_notifier, first, fun(_, _) -> {error, infected} end),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Files, Fields, Limits, C)),
            meck:expect(z_notifier, first, fun(_, _) -> undefined end),
            meck:expect(z_media_identify, identify, fun(_, _) ->
                {ok, #{<<"mime">> => <<"text/html">>}}
            end),
            meck:expect(z_media_identify, guess_mime, fun(_) -> <<"text/html">> end),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Files, Fields, Limits, C)),
            meck:expect(z_media_identify, identify, fun(_, _) ->
                {ok, #{<<"mime">> => <<"text/csv">>}}
            end),
            meck:expect(z_media_identify, guess_mime, fun(_) -> <<"text/csv">> end),
            CSV = <<"a,b\n1,=2\n">>,
            ok = file:write_file(File, CSV),
            Input = [{<<"file">>, U#upload{filename = <<"a.csv">>}}],
            {ok, [#upload{tmpfile=Safe}]} = mod_survey:survey_uploads(Input, Fields, #{max_file_length => 100}, C),
            ?assertNotEqual(File, Safe),
            {ok, Sanitized} = file:read_file(Safe),
            ?assertNotEqual(nomatch, binary:match(Sanitized, <<"'=2">>)),
            ?assertEqual({error, invalid_upload}, mod_survey:survey_uploads(Input, Fields, #{max_file_length => byte_size(CSV)}, C))
        after file:delete(File) end
    end).
-endif.
