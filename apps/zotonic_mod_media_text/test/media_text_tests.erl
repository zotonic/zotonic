%% Copyright 2026 Marc Worrell. SPDX-License-Identifier: Apache-2.0
-module(media_text_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

backfill_authorization_test() ->
    meck:new(z_db, [passthrough]),
    meck:new(z_pivot_rsc, [passthrough]),
    try
        ?assertEqual({error, eacces}, m_media_text:reindex_all(#context{})),
        ?assertEqual({error, eacces}, m_media_text:reindex_all(
            #context{user_id = 1, acl_is_read_only = true})),
        ?assertEqual(0, meck:num_calls(z_db, q1, '_')),
        ?assertEqual(0, meck:num_calls(z_pivot_rsc, insert_task, '_')),
        meck:expect(z_db, q1, fun(_, _) -> 123 end),
        meck:expect(z_pivot_rsc, insert_task,
            fun(m_media_text, backfill, <<"all">>, [0, 123], _) -> {ok, 1} end),
        ?assertEqual(ok, m_media_text:reindex_all(#context{user_id = 1})),
        meck:expect(z_pivot_rsc, insert_task, fun(_, _, _, _, _) -> {error, unavailable} end),
        ?assertEqual({error, unavailable}, m_media_text:reindex_all(#context{user_id = 1}))
    after meck:unload([z_db, z_pivot_rsc]) end.

backfill_batches_test() ->
    Context = #context{db = {media_text_test_pool, z_db_pgsql}},
    Medium = #{<<"id">> => 42, <<"filename">> => <<"document.pdf">>,
        <<"mime">> => <<"application/pdf">>},
    meck:new(z_db, [passthrough]),
    meck:new(z_pivot_rsc, [passthrough]),
    try
        meck:expect(z_db, qmap_props, fun(Sql, [After, 100, Mimes], [{keys, binary}], _) ->
            ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Sql), <<"limit 100">>)),
            ?assert(lists:all(fun m_media_text:supported/1, Mimes)),
            case After of 0 -> {ok, [Medium]}; 42 -> {ok, []} end
        end),
        meck:expect(z_pivot_rsc, insert_task, fun(m_media_text, run, _, [42, Identity, 0], _) ->
            ?assertEqual(m_media_text:identity(Medium), Identity), {ok, 1}
        end),
        ?assertEqual({delay, 1, [42, 100]}, m_media_text:backfill(0, 100, Context)),
        ?assertEqual(ok, m_media_text:backfill(42, 100, Context)),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_task, '_')),
        meck:expect(z_pivot_rsc, insert_task, fun(_, _, _, _, _) -> {error, unavailable} end),
        ?assertError({badmatch, {error, unavailable}}, m_media_text:backfill(0, 100, Context))
    after meck:unload([z_db, z_pivot_rsc]) end.

%% Render the actual pivot template, then apply its downstream text limit.
page_blocks_precede_document_text_test() ->
    {ok, _} = application:ensure_all_started(template_compiler),
    {ok, _} = application:ensure_all_started(zotonic_notifier),
    File = filename:join(code:priv_dir(zotonic_mod_base), "templates/pivot/_block_text.tpl"),
    {ok, Source} = file:read_file(File),
    Context = #context{},
    {ok, Template} = template_compiler:compile_binary(Source, <<"media_text_pivot_regression.tpl">>,
        [{runtime, z_template_compiler_runtime}], Context),
    Document = <<"<DocumentSentinel> & ", (binary:copy(<<"document ">>, 3500))/binary>>,
    Resource = #{
        <<"blocks">> => [#{<<"body">> => <<"<p>BlockBodySentinel</p>">>,
            <<"header">> => <<"BlockHeaderSentinel">>, <<"prompt">> => <<"BlockPromptSentinel">>}],
        <<"language">> => [en],
        <<"medium">> => #{<<"media_text">> => z_media_xberg:text(Document)}
    },
    Html = iolist_to_binary(Template:render(#{id => Resource}, #{}, Context)),
    ?assertNotEqual(nomatch, binary:match(Html, <<"&lt;DocumentSentinel&gt; &amp;">>)),
    Plain = z_pivot_rsc_job:tsv_plain_text(Html),
    Indexed = z_string:truncate(Plain, 30000, <<>>),
    {DocumentPos, _} = binary:match(Indexed, <<"DocumentSentinel">>),
    lists:foreach(fun(Marker) ->
        {BlockPos, _} = binary:match(Indexed, Marker),
        ?assert(BlockPos < DocumentPos)
    end, [<<"BlockBodySentinel">>, <<"BlockHeaderSentinel">>, <<"BlockPromptSentinel">>]).

utf8_byte_limit_test() ->
    Prefix = binary:copy(<<"a">>, 30719),
    ?assertEqual(Prefix, z_media_xberg:text(<<Prefix/binary, "€more"/utf8>>)),
    ?assertEqual(30720, byte_size(z_media_xberg:text(binary:copy(<<"é"/utf8>>, 20000)))),
    ?assertEqual(<<"a b">>, z_media_xberg:text(<<"a", 0, "b">>)),
    ?assertEqual(<<"a">>, z_media_xberg:text(<<"a", 16#e2, 16#82>>)),
    ?assertEqual(<<"<tag> & café"/utf8>>, z_media_xberg:text(<<"<tag> & café"/utf8>>)).

upload_discards_derived_text_test() ->
    Medium = #{<<"media_text">> => <<"old">>, <<"mime">> => <<"application/pdf">>},
    ?assertEqual(maps:remove(<<"media_text">>, Medium),
        mod_media_text:observe_media_upload_props(#media_upload_props{
            id = insert_rsc, mime = <<"application/pdf">>, options = []
        }, Medium, #context{})).

stale_result_test() ->
    Context = #context{},
    Original = #{<<"filename">> => <<"old.pdf">>, <<"mime">> => <<"application/pdf">>},
    meck:new(z_db, [passthrough]),
    meck:new(z_pivot_rsc, [passthrough]),
    meck:new(z_depcache, [passthrough]),
    try
        meck:expect(z_db, transaction, fun(F, C) -> F(C) end),
        meck:expect(z_db, qmap_props_row, fun(_, [42], _, _) ->
            {ok, Original#{<<"filename">> => <<"replacement.pdf">>}}
        end),
        ?assertEqual(ok, m_media_text:store(42, Original, <<"old result">>, Context)),
        ?assertEqual(0, meck:num_calls(z_db, update, '_')),
        meck:expect(z_db, qmap_props_row, fun(_, [42], _, _) -> {error, enoent} end),
        ?assertEqual(ok, m_media_text:store(42, Original, <<"deleted">>, Context)),
        ?assertEqual(0, meck:num_calls(z_db, update, '_')),
        meck:expect(z_db, qmap_props_row, fun(_, [42], _, _) -> {ok, Original} end),
        meck:expect(z_db, update, fun(medium, 42, Props, _) ->
            ?assertEqual(#{<<"media_text">> => <<"new result">>}, Props), {ok, 1}
        end),
        meck:expect(z_depcache, flush, fun(_, _) -> ok end),
        meck:expect(z_pivot_rsc, insert_queue, fun(42, _) -> ok end),
        ?assertEqual(ok, m_media_text:store(42, Original, <<"new result">>, Context)),
        ?assertEqual(1, meck:num_calls(z_db, update, '_')),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_queue, '_'))
    after
        meck:unload([z_db, z_pivot_rsc, z_depcache])
    end.

queue_lifecycle_test() ->
    Medium = #{<<"filename">> => <<"document.pdf">>, <<"mime">> => <<"application/pdf">>},
    meck:new(z_pivot_rsc, [passthrough]),
    try
        meck:expect(z_pivot_rsc, insert_queue, fun(_, _) -> ok end),
        meck:expect(z_pivot_rsc, insert_task, fun(m_media_text, run, _, [42, Identity, 0], _) ->
            ?assertEqual(Medium, Identity), {ok, 1}
        end),
        Event = #media_update_done{
            id = 42, action = insert, pre_is_a = [], post_is_a = [],
            pre_props = #{}, post_props = Medium
        },
        ?assertEqual(ok, mod_media_text:observe_media_update_done(Event, #context{})),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_task, '_')),
        ?assertEqual(ok, mod_media_text:observe_media_update_done(Event#media_update_done{
            action = update, pre_props = Medium, post_props = Medium#{<<"media_text">> => <<"text">>}}, #context{})),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_task, '_')),
        ?assertEqual(ok, m_media_text:enqueue(42, Medium#{<<"mime">> => <<"image/png">>}, #context{})),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_task, '_'))
    after meck:unload(z_pivot_rsc) end.

%% Xberg must be on PATH and native sandbox setup permitted by the host.
xberg_integration_test_() ->
    case os:getenv("ZOTONIC_XBERG_TESTS") of
        "1" -> {timeout, 60, fun xberg_integration/0};
        _ -> []
    end.

xberg_integration() ->
    {ok, _} = application:ensure_all_started(erlexec),
    {ok, _} = application:ensure_all_started(gproc),
    ?assertMatch({ok, _}, z_exec:sandbox_status()),
    Data = filename:absname("apps/zotonic_mod_media_text/test/data"),
    %% Use the production command, exercising both direct execution and the
    %% runner's file staging without requiring an HTTP runner deployment.
    meck:new(z_media_runner, [passthrough]),
    try
        meck:expect(z_media_runner, run, fun(xberg, Cmd, #{read := [Input]} = Options) ->
            {ok, Text} = z_exec:run_sandbox(xberg, Cmd, Options),
            {ok, Job} = z_media_runner_protocol:pack(xberg, Cmd, Options),
            Result = z_media_runner_protocol:execute(Job, fun(_) -> {ok, {file, Input}} end),
            ?assertEqual({ok, Text}, z_media_runner_protocol:unpack(Result,
                Options#{media_runner_profile => <<"xberg">>})),
            {ok, Text}
        end),
        lists:foreach(fun({Name, Markers}) ->
            Input = filename:join(Data, Name),
            {ok, Text} = z_media_xberg:extract(Input, #context{}),
            [?assertNotEqual(nomatch, binary:match(Text, Marker)) || Marker <- Markers]
        end, [
            {"sample.pdf", [<<"Page1Sentinel">>, <<"Page2Sentinel">>]},
            {"sample.docx", [<<"café naïef €"/utf8>>, <<"<literal> & value">>, <<"TableCellSentinel">>]},
            {"sample.xlsx", [<<"import_xlsx_test_nr1">>, <<"import_xlsx_test_nr2">>]},
            {"sample.pptx", [<<"Slide1Sentinel">>, <<"Slide2Sentinel">>]}
        ])
    after meck:unload(z_media_runner) end.
