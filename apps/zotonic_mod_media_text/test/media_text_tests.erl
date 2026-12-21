%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Tests for document text extraction, maintenance and pivot integration.
%% @end

%% Copyright 2026 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(media_text_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").

%% Keep database and queue call counts separate from testsandbox workers.
backfill_authorization_test_() ->
    z_test_support:isolated(fun backfill_authorization/0).

backfill_authorization() ->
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

backfill_batches_test_() ->
    z_test_support:isolated(fun backfill_batches/0).

backfill_batches() ->
    Context = #context{db = {media_text_test_pool, z_db_pgsql}},
    Medium = #{<<"id">> => 42, <<"filename">> => <<"document.csv">>,
        <<"mime">> => <<"text/csv">>},
    meck:new(z_db, [passthrough]),
    meck:new(z_pivot_rsc, [passthrough]),
    try
        meck:expect(z_db, qmap_props, fun(Sql, [After, 100, Mimes], [{keys, binary}], _) ->
            ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Sql), <<"limit 100">>)),
            ?assert(lists:all(fun m_media_text:supported/1, Mimes)),
            ?assert(lists:member(<<"application/json">>, Mimes)),
            ?assert(lists:member(<<"application/x-ndjson">>, Mimes)),
            ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Sql), <<"mime like 'text/_%'">>)),
            ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Sql), <<"mime like 'application/_%+json'">>)),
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

stale_result_test_() ->
    %% Keep the database mocks and update counts separate from testsandbox workers.
    z_test_support:isolated(fun stale_result/0).

stale_result() ->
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
        ?assertEqual(ok, m_media_text:store(42, Original, <<"new  \nresult">>, Context)),
        ?assertEqual(1, meck:num_calls(z_db, update, '_')),
        ?assertEqual(1, meck:num_calls(z_pivot_rsc, insert_queue, '_'))
    after
        meck:unload([z_db, z_pivot_rsc, z_depcache])
    end.

queue_lifecycle_test_() ->
    z_test_support:isolated(fun queue_lifecycle/0).

queue_lifecycle() ->
    Medium = #{<<"filename">> => <<"document.txt">>, <<"mime">> => <<"text/plain">>},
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

text_mime_selection_test() ->
    lists:foreach(fun(Mime) -> ?assert(m_media_text:supported(Mime)) end,
        [<<"text/plain">>, <<"text/html">>, <<"text/xml">>, <<"text/rtf">>,
         <<"text/markdown">>, <<"text/csv">>, <<"text/x-custom">>,
         <<"application/json">>, <<"application/ld+json">>, <<"application/x-ndjson">>]),
    lists:foreach(fun(Mime) -> ?assertNot(m_media_text:supported(Mime)) end,
        [undefined, <<"text/">>, <<"application/+json">>, <<"application/json-seq">>,
         <<"image/png">>, <<"application/octet-stream">>]).

native_text_content_test() ->
    Text = <<"café €"/utf8>>,
    lists:foreach(fun({Bom, Encoding}) ->
        Bytes = unicode:characters_to_binary(Text, utf8, Encoding),
        ?assertEqual(Text, extract_text(<<Bom/binary, Bytes/binary>>, <<"text/plain">>))
    end, [{<<>>, utf8}, {<<239,187,191>>, utf8},
          {<<255,254>>, {utf16,little}}, {<<254,255>>, {utf16,big}},
          {<<255,254,0,0>>, {utf32,little}}, {<<0,0,254,255>>, {utf32,big}}]),
    ?assertEqual(<<"a b">>, extract_text(<<"a",255,"b">>, <<"text/plain">>)),
    ?assertEqual(<<"a">>, extract_text(<<"a",226,130>>, <<"text/plain">>)),
    ?assertEqual(<<>>, extract_text(<<>>, <<"text/plain">>)),
    ?assertEqual(<<"a b">>, extract_text(<<"a",0,"b">>, <<"text/plain">>)),
    ?assertEqual(<<"a">>, extract_text(<<255,254,97,0,42>>, <<"text/plain">>)),
    ?assertEqual(<<" b">>, extract_text(<<255,254,0,220,98,0>>, <<"text/plain">>)),
    Json = <<"{\"key\":\"<literal> & value\",\"unfinished\":" >>,
    ?assertEqual(Json, extract_text(Json, <<"application/json">>)),
    ?assertEqual(Json, extract_text(Json, <<"application/ld+json">>)),
    ?assertEqual(<<"{\\rtf1 raw}">>, extract_text(<<"{\\rtf1 raw}">>, <<"text/rtf">>)).

native_markup_test() ->
    Html = <<"<P>Visible &amp; readable</P><SCRIPT>SecretScript</SCRIPT>"
             "<style>SecretStyle</style><!-- SecretComment --><p>Second</p>">>,
    Text = extract_text(Html, <<"text/html">>),
    ?assertNotEqual(nomatch, binary:match(Text, <<"Visible & readable">>)),
    ?assertNotEqual(nomatch, binary:match(Text, <<"Second">>)),
    ?assertEqual(nomatch, binary:match(Text, <<"Secret">>)),
    Full = extract_text(<<"<!DOCTYPE html><html><head><style>Hidden</style></head>"
                          "<body><p>DocumentBody</p></body></html>">>, <<"text/html">>),
    ?assertNotEqual(nomatch, binary:match(Full, <<"DocumentBody">>)),
    ?assertEqual(nomatch, binary:match(Full, <<"Hidden">>)),
    Xml = extract_text(<<"<root><name>A &amp; B</name><name>C</name></root>">>, <<"text/xml">>),
    ?assertNotEqual(nomatch, binary:match(Xml, <<"A & B">>)),
    ?assertEqual(nomatch, binary:match(Xml, <<"<name>">>)),
    ?assert(is_binary(extract_text(<<"<p>truncated <b" >>, <<"text/html">>))).

native_limits_test() ->
    Prefix = binary:copy(<<"a">>, 30719),
    ?assertEqual(Prefix, extract_text(<<Prefix/binary,"€tail"/utf8>>, <<"text/plain">>)),
    Padding = binary:copy(<<" ">>, 128 * 1024),
    %% Text beyond the input budget is never parsed, even if output is empty.
    ?assertEqual(nomatch, binary:match(
        extract_text(<<"<!--",Padding/binary,"--><p>OutsideBudget</p>">>, <<"text/html">>),
        <<"OutsideBudget">>)),
    ?assertEqual(30720, byte_size(extract_text(binary:copy(<<"é"/utf8>>, 100000), <<"text/plain">>))).

extract_text(Bytes, Mime) ->
    File = filename:join(z_tempfile:temppath(),
        "media-text-" ++ integer_to_list(erlang:unique_integer([positive, monotonic]))),
    ok = file:write_file(File, Bytes),
    try
        {ok, Text} = media_text_extract:extract(File, Mime),
        Text
    after file:delete(File) end.

native_job_without_xberg_test_() ->
    %% Database mocks must not intercept updates from live testsandbox workers.
    z_test_support:isolated(fun native_job_without_xberg/0).

native_job_without_xberg() ->
    File = z_tempfile:new(),
    ok = file:write_file(File, <<"{\"title\":\"Native text\"}">>),
    Medium = #{<<"filename">> => <<"data.json">>, <<"mime">> => <<"application/json">>},
    Modules = [m_media, z_file_request, z_media_xberg, z_db, z_depcache, z_pivot_rsc],
    lists:foreach(fun(M) -> meck:new(M, [passthrough]) end, Modules),
    try
        meck:expect(m_media, get, fun(42, _) -> Medium end),
        meck:expect(z_file_request, lookup_file, fun(_, _) -> {ok, #z_file_info{modifiedUTC = {{2026, 1, 1}, {0, 0, 0}},
            mime = <<"application/json">>, size = 23, acls = [], encodings = []}} end),
        meck:expect(z_file_request, content_file, fun(_, _) -> {ok, File} end),
        meck:expect(z_media_xberg, extract, fun(_, _) -> error(xberg_must_not_run) end),
        meck:expect(z_db, transaction, fun(F, C) -> F(C) end),
        meck:expect(z_db, qmap_props_row, fun(_, [42], _, _) -> {ok, Medium} end),
        meck:expect(z_db, update, fun(medium, 42, Props, _) ->
            ?assertEqual(<<"{\"title\":\"Native text\"}">>, maps:get(<<"media_text">>, Props)),
            {ok, 1}
        end),
        meck:expect(z_depcache, flush, fun(_, _) -> ok end),
        meck:expect(z_pivot_rsc, insert_queue, fun(42, _) -> ok end),
        ?assertEqual(ok, m_media_text:run(42, Medium, 0, #context{})),
        ?assertEqual(0, meck:num_calls(z_media_xberg, extract, '_')),
        ?assertEqual(1, meck:num_calls(z_db, update, '_')),
        ok = file:delete(File),
        ?assertMatch({delay, 300, _}, m_media_text:run(42, Medium, 0, #context{}))
    after meck:unload(Modules), file:delete(File) end.


whitespace_before_truncation_test() ->
    Input = <<"a \t\r\n", 160/utf8, 16#1680/utf8, 16#2003/utf8, 16#2028/utf8, " b">>,
    ?assertEqual(<<"a b">>, z_media_xberg:text(Input)),
    ?assertEqual(<<"a b">>, extract_text(Input, <<"text/plain">>)),
    ?assertEqual(<<"a b">>, extract_text(Input, <<"application/json">>)),
    Padding = binary:copy(<<" \n\t">>, 12000),
    ?assertEqual(<<"a tail">>, z_media_xberg:text(<<"a",Padding/binary,"tail">>)),
    ?assertEqual(<<"a tail">>, extract_text(<<"a",Padding/binary,"tail">>, <<"text/plain">>)),
    Prefix = binary:copy(<<"x">>, 30718),
    ?assertEqual(<<Prefix/binary," z">>, z_media_xberg:text(<<Prefix/binary,Padding/binary,"zmore">>)),
    ?assertEqual(<<Prefix/binary," ">>, z_media_xberg:text(<<Prefix/binary,Padding/binary,"€"/utf8>>)),
    ?assertEqual(<<" ">>, z_media_xberg:text(Padding)),
    Joined = <<"a",16#200D/utf8,"b">>,
    ?assertEqual(Joined, z_media_xberg:text(Joined)).

xberg_status_test() ->
    Modules = [z_media_runner_pool, z_media_imagemagick, z_media_xberg, z_config],
    [meck:new(M, [passthrough]) || M <- Modules],
    Admin = #context{user_id = 1},
    Status = fun() ->
        {ok, {Value, []}} = m_media_text:m_get([<<"xberg_status">>], undefined, Admin),
        Value
    end,
    Runner = #{url => <<"https://runner.example/jobs">>, token => <<"secret">>},
    try
        ?assertEqual({error, eacces}, m_media_text:m_get([<<"xberg_status">>], undefined, #context{})),
        ?assertEqual(0, meck:num_calls(z_media_runner_pool, runners, [])),
        ?assertEqual({error, unknown_path}, m_media_text:m_get([<<"unknown">>], undefined, Admin)),
        meck:expect(z_media_runner_pool, runners, fun() -> {ok, []} end),
        meck:expect(z_media_xberg, local, fun() -> #{available => false} end),
        ?assertMatch(#{mode := local, available := false}, Status()),
        meck:expect(z_media_xberg, local, fun() -> #{available => true, text_version => 1} end),
        ?assertMatch(#{mode := local, available := true}, Status()),
        meck:expect(z_media_runner_pool, runners, fun() -> {ok, [Runner]} end),
        meck:expect(z_config, get, fun(media_runner_local_fallback, false) -> false end),
        %% A local installation must not hide missing remote capability.
        lists:foreach(fun(Reply) ->
            meck:expect(z_media_imagemagick, installations, fun() -> {ok, [{Runner, Reply}]} end),
            ?assertMatch(#{mode := remote, available := false, local_fallback_available := false}, Status())
        end, [{error, timeout}, {ok, #{}}, {ok, #{xberg => #{available => false}}},
              {ok, #{xberg => #{available => true, text_version => 2}}}]),
        meck:expect(z_config, get, fun(media_runner_local_fallback, false) -> true end),
        ?assertMatch(#{available := false, local_fallback_available := true}, Status()),
        meck:expect(z_media_imagemagick, installations, fun() ->
            {ok, [{Runner, {ok, #{xberg => #{available => true, text_version => 1}}}}]}
        end),
        meck:expect(z_media_xberg, local, fun() -> error(unneeded_local_probe) end),
        ?assertMatch(#{mode := remote, available := true}, Status()),
        meck:expect(z_media_runner_pool, runners, fun() -> {error, media_runner_configuration} end),
        ?assertMatch(#{mode := configuration_error, available := false}, Status())
    after meck:unload(Modules) end.
