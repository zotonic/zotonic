%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Tests for mailing runs, delivery notifications and recipient data retention.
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

-module(m_mailinglist_run_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([equery/4, squery/3]).
-export([
    sender_address_check/0,
    language_check/0,
    back_preserves_draft_check/0,
    immediate_publication_check/0,
    async_review_check/0,
    postgres/1,
    queue_ack/0
]).

%% Meck replaces modules for the entire VM. Keep these mocks away from the
%% running testsandbox site's pivot workers and other background services.
isolated_test_() ->
    {setup,
        fun() ->
            {ok, Peer, _} = peer:start_link(#{
                connection => standard_io,
                args => ["-pa" | code:get_path()]
            }),
            Peer
        end,
        fun peer:stop/1,
        fun(Peer) ->
            Tests = [{atom_to_list(Test), {timeout, 30, fun() ->
                peer:call(Peer, ?MODULE, Test, [], 30000)
            end}} || Test <- [sender_address_check, language_check, back_preserves_draft_check,
                             immediate_publication_check, async_review_check]],
            Tests ++ case os:getenv("MAILINGLIST_TEST_DB") of
                false -> [];
                Db -> [
                    {"postgres", {timeout, 60, fun() ->
                        peer:call(Peer, ?MODULE, postgres, [Db], 60000)
                    end}},
                    {"queue_ack", {timeout, 20, fun() ->
                        peer:call(Peer, ?MODULE, queue_ack, [], 20000)
                    end}}
                ]
            end
        end}.


sender_address_check() ->
    Modules = [m_rsc, m_config],
    Context = #context{},
    try
        lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
        lists:foreach(
            fun({ListAddress, ModuleAddress, SiteAddress, Expected}) ->
                meck:expect(m_rsc, p, fun
                    (_, <<"mailinglist_reply_to">>, _) -> ListAddress;
                    (_, <<"mailinglist_sender_name">>, _) -> <<"Newsletter">>
                end),
                meck:expect(m_config, get_value, fun
                    (mod_mailinglist, email_from, _) -> ModuleAddress;
                    (site, email_from, _) -> SiteAddress
                end),
                From = m_mailinglist:get_email_from(1, Context),
                ?assertEqual({<<"Newsletter">>, Expected}, z_email:split_name_email(From))
            end,
            [
                {<<"list@example.com">>, <<"module@example.com">>, <<"site@example.com">>, <<"list@example.com">>},
                {undefined, <<"module@example.com">>, <<"site@example.com">>, <<"module@example.com">>},
                {<<>>, "module@example.com", <<"site@example.com">>, <<"module@example.com">>},
                {undefined, undefined, <<"site@example.com">>, <<"site@example.com">>},
                {<<>>, <<>>, <<"site@example.com">>, <<"site@example.com">>},
                {[], [], <<"site@example.com">>, <<"site@example.com">>}
            ]
        )
    after
        lists:foreach(fun(M) -> meck:unload(M) end, Modules)
    end.

notification_order_test() ->
    S = fun m_mailinglist_run:next_state/2,
    ?assertEqual(<<"sent">>, S(<<"sent">>, <<"queued">>)),
    ?assertEqual(<<"sent">>, S(<<"sent">>, <<"retrying">>)),
    ?assertEqual(<<"retrying">>, S(<<"retrying">>, <<"queued">>)),
    ?assertEqual(<<"bounced">>, S(<<"sent">>, <<"bounced">>)),
    ?assertEqual(<<"bounced">>, S(<<"bounced">>, <<"sent">>)),
    ?assertEqual(<<"failed">>, S(<<"failed">>, <<"queued">>)),
    ?assertEqual(<<"cancelled">>, S(<<"cancelled">>, <<"submitting">>)).

completion_test() ->
    S = fun m_mailinglist_run:status/3,
    ?assertEqual(<<"sending">>, S(<<"sending">>, false, #{})),
    ?assertEqual(<<"empty">>, S(<<"sending">>, true, #{})),
    ?assertEqual(<<"empty">>, S(<<"sending">>, true, #{<<"skipped">> => 100})),
    ?assertEqual(<<"completed">>, S(<<"interrupted">>, true, #{<<"sent">> => 1})),
    ?assertEqual(<<"interrupted">>, S(<<"interrupted">>, true, #{<<"submitting">> => 1})),
    ?assertEqual(<<"sending">>, S(<<"sending">>, true, #{<<"queued">> => 1})),
    ?assertEqual(<<"retrying">>, S(<<"sending">>, true, #{<<"retrying">> => 1})),
    ?assertEqual(<<"completed_errors">>, S(<<"completed">>, true, #{<<"bounced">> => 1})),
    ?assertEqual(<<"completed">>, S(<<"sending">>, true, #{<<"sent">> => 10, <<"skipped">> => 2})),
    ?assertEqual(<<"cancelled">>, S(<<"cancelled">>, true, #{<<"sent">> => 3})).

back_preserves_draft_check() ->
    Draft = [
        {language, <<"nl">>},
        {fallback_language, <<"en">>},
        {language_policy, <<"matching">>},
        {audience, <<"matching_or_unset">>},
        {send_mode, <<"failed">>}
    ],
    Args = [
        {id, 1},
        {list_id, 2},
        {options, Draft},
        {mail_when, <<"date">>},
        {mailing_date, <<"2027-01-20">>},
        {mailing_time, <<"10:30">>}
    ],
    Modules = [mod_mailinglist, m_rsc, z_render],
    try
        lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
        meck:expect(mod_mailinglist, is_allowed_to_send, fun(_, _, _) -> true end),
        meck:expect(m_rsc, rid, fun(mailinglist_test, _) -> 3 end),
        meck:expect(z_render, dialog, fun(_, _, _, Context) -> Context end),
        #context{} = action_mailinglist_dialog_mailing_page:event(
            #postback{message = {mailing_back, Args}}, #context{language = [en]}
        ),
        Vars = meck:capture(1, z_render, dialog, ['_', "_dialog_mailing_page.tpl", '_', '_'], 3),
        lists:foreach(
            fun({Key, Value}) -> ?assertEqual(Value, proplists:get_value(Key, Vars)) end, Args
        )
    after
        lists:foreach(fun(M) -> try meck:unload(M) catch _:_ -> ok end end, Modules)
    end.

language_check() ->
    {ok, _} = application:ensure_all_started(jobs),
    %% The isolated VM also needs this queue for the optional database checks.
    case jobs:queue_info(zotonic_singular_job) of
        undefined ->
            jobs:add_queue(zotonic_singular_job, [{regulators, [{counter, [{limit, 1}]}]}]);
        {queue, _} ->
            ok
    end,
    L = fun m_mailinglist_run:language/4,
    ?assertEqual({ok, <<"nl">>}, L(<<>>, nl, <<"en">>, [en, nl])),
    ?assertEqual({ok, <<"nl">>}, L(<<>>, <<"nl-be">>, <<"en">>, [en, nl])),
    ?assertEqual({ok, <<"en">>}, L(<<>>, undefined, <<"en">>, [en, nl])),
    ?assertEqual({ok, <<"nl">>}, L(<<"nl">>, en, <<"en">>, [en, nl])),
    ?assertMatch({skip, _}, L(<<>>, fr, <<"en">>, [en, nl])),
    ?assertMatch({skip, _}, L(<<"fr">>, nl, <<"en">>, [en, nl])).

%% Opt-in integration suite. Uses only a transaction-local schema in the named
%% database, rolled back even on failure. No emails or existing site data touched.

equery(C, Sql, Args, _) -> epgsql:equery(C, Sql, Args).
squery(C, Sql, _) -> epgsql:squery(C, Sql).

postgres(Db) ->
    {ok, C} = epgsql:connect(#{
        host => "localhost",
        username => os:getenv("USER"),
        database => Db,
        codecs => [{z_db_pgsql_codec, []}],
        nulls => [undefined, null]
    }),
    Context = #context{
        site = mailinglist_run_test,
        db = {mailinglist_run_test, ?MODULE},
        dbc = C,
        language = [en],
        user_id = 1,
        acl = admin
    },
    Modules = [
        z_context,
        z_stats,
        z_db,
        z_mqtt,
        m_rsc,
        m_config,
        mod_mailinglist,
        m_email_status,
        z_mailinglist_recipients,
        z_email_server,
        m_edge,
        m_mailinglist,
        z_template
    ],
    try
        lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
        meck:expect(z_context, logger_md, fun(_) -> ok end),
        meck:expect(z_context, ensure_logger_md, fun(_) -> ok end),
        meck:expect(z_context, depickle, fun(_) -> Context end),
        meck:expect(z_stats, record_event, fun(_, _, _) -> ok end),
        meck:expect(z_stats, record_duration, fun(_, _, _, _) -> ok end),
        meck:expect(z_mqtt, publish, fun(_, _, _) -> ok end),
        meck:expect(z_db, flush, fun(_) -> ok end),
        meck:expect(z_db, table_exists, fun(Table, Ctx) ->
            z_db:q1("select to_regclass($1) is not null", [atom_to_binary(Table)], Ctx)
        end),
        meck:expect(z_db, column_exists, fun(Table, Col, Ctx) ->
            z_db:q1(
                "select exists(select 1 from information_schema.columns
                where table_schema=current_schema() and table_name=$1 and column_name=$2)",
                [atom_to_binary(Table), atom_to_binary(Col)],
                Ctx
            )
        end),
        meck:expect(m_rsc, rid, fun
            (mailinglist_test, _) -> 3;
            (I, _) -> I
        end),
        meck:expect(m_rsc, p, fun
            (_, language, _) -> [en, nl];
            (_, _, _) -> undefined
        end),
        meck:expect(m_rsc, p_no_acl, fun(_, pref_language, _) -> en end),
        meck:expect(m_config, get_boolean, fun(_, _, _, _) -> false end),
        meck:expect(mod_mailinglist, is_allowed_to_send, fun(_, _, _) -> true end),
        meck:expect(mod_mailinglist, ensure_scheduled_task, fun(_) -> ok end),
        meck:expect(m_email_status, is_ok_to_send, fun(_, _) -> true end),
        meck:expect(m_mailinglist, get_email_from, fun(_, _) -> <<"test@example.com">> end),
        meck:expect(m_edge, objects, fun(_, _, _) -> [] end),
        meck:expect(z_template, render_to_iolist, fun(_, Vars, _) ->
            ?assertEqual(undefined, proplists:get_value(email, Vars)),
            ?assertEqual(undefined, proplists:get_value(recipient_key, Vars)),
            {
                [
                    <<"<html><title>Original</title><body>">>,
                    proplists:get_value(email_language, Vars),
                    <<"</body></html>">>
                ],
                undefined
            }
        end),
        meck:expect(z_mailinglist_recipients, recipient_key_encode, fun(_, _, _) ->
            {ok, <<"test">>}
        end),
        meck:expect(z_mailinglist_recipients, list_candidates, fun(_, _) ->
            #{
                <<"one@example.com">> => 1,
                <<"two@example.com">> => #{<<"pref_language">> => nl}
            }
        end),
        {ok, [], []} = epgsql:squery(C, "begin"),
        Schema = "mailinglist_test_" ++ integer_to_list(erlang:unique_integer([positive])),
        z_db:q("create schema " ++ Schema, Context),
        z_db:q("set local search_path to " ++ Schema, Context),
        z_db:q(
            "create table rsc(id integer primary key,is_published boolean default true,
            publication_start timestamptz default now(), publication_end timestamptz default '9999-01-01')",
            Context
        ),
        z_db:q("insert into rsc(id) values (1),(2),(3)", Context),
        _ = z_mailinglist_schema:manage_schema(install, Context),
        FreshColumns = schema_columns(Context),
        schema_migration(Context),
        ?assertEqual(FreshColumns, schema_columns(Context)),
        language_policies(Context),
        recovery_regressions(Context),
        history_pagination(Context),
        recipient_pagination(Context),
        delivery(Context),
        worker(Context),
        lifecycle(Context),
        editorial_outcomes(Context),
        recent_mailings(Context),
        access(Context),
        retention(Context),
        subscription_counts_and_retention(Context),
        recipient_filters(Context),
        email_lookups(Context)
    after
        epgsql:squery(C, "rollback"),
        epgsql:close(C),
        lists:foreach(fun(M) -> try meck:unload(M) catch _:_ -> ok end end, Modules)
    end.

%% Fresh installs and repaired/upgraded tables must have identical column definitions.
schema_columns(Context) ->
    z_db:q("select table_name, column_name, data_type, character_maximum_length,
                   is_nullable, column_default
            from information_schema.columns
            where table_schema=current_schema() and table_name like 'mailinglist_%'
            order by table_name, column_name", Context).

schema_migration(Context) ->
    %% Reproduce a site recorded at version 8 with only the legacy tables.
    %% These tables belong to this test's transaction-local schema.
    RunTables = [mailinglist_run, mailinglist_run_content, mailinglist_run_recipient,
        mailinglist_run_message, mailinglist_run_stats],
    z_db:q("drop table mailinglist_run_stats, mailinglist_run_message,
        mailinglist_run_recipient, mailinglist_run_content, mailinglist_run", Context),
    ?assertNot(z_db:table_exists(mailinglist_run, Context)),
    z_db:q(
        "insert into mailinglist_scheduled(page_id,mailinglist_id,props) values (1,2,$1)",
        [
            ?DB_PROPS([
                {options, [{is_send_all, true}]}, {pickled_context, z_context:pickle(Context)}
            ])
        ],
        Context
    ),
    _ = z_mailinglist_schema:manage_schema({upgrade, 9}, Context),
    lists:foreach(fun(Table) -> ?assert(z_db:table_exists(Table, Context)) end, RunTables),
    ?assertEqual(ok, m_mailinglist_run:recover(Context)),
    ?assertEqual(0, z_db:q1("select count(*) from mailinglist_scheduled", Context)),
    ?assertEqual(1, z_db:q1("select count(*) from mailinglist_run", Context)),
    ?assertEqual(<<"all">>, z_db:q1("select send_mode from mailinglist_run", Context)),
    Runs = z_db:q("select * from mailinglist_run", Context),
    _ = z_mailinglist_schema:manage_schema({upgrade, 9}, Context),
    ?assertEqual(1, z_db:q1("select count(*) from mailinglist_run", Context)),
    ?assertEqual(Runs, z_db:q("select * from mailinglist_run", Context)),
    z_db:q(
        "alter table mailinglist_run drop column details_expired, drop column first_submitted",
        Context
    ),
    _ = z_mailinglist_schema:manage_schema({upgrade, 6}, Context),
    ?assertEqual(
        [{undefined, undefined}],
        z_db:q("select details_expired,first_submitted from mailinglist_run", Context)
    ),
    z_db:q("delete from mailinglist_run", Context).

new_run(Options, Ctx) ->
    %% PostgreSQL now() is fixed at the start of this suite's outer transaction.
    %% Use the same clock so runs stay due even when the suite crosses a second.
    Due = z_db:q1("select now()", Ctx),
    {ok, Id} = m_mailinglist_run:create(2, 1, <<"date">>, Due, Options, Ctx),
    Id.

delivery(Ctx) ->
    Id = new_run([{request_key, <<"once">>}], Ctx),
    ?assertEqual(Id, new_run([{request_key, <<"once">>}], Ctx)),
    {ok, #{<<"id">> := Id}} = m_mailinglist_run:claim(Ctx),
    ?assertEqual({error, enoent}, m_mailinglist_run:claim(Ctx)),
    ok = m_mailinglist_run:add_recipient(
        Id, <<"a@example.com">>, undefined, <<"en">>, <<"pending">>, undefined, Ctx
    ),
    ok = m_mailinglist_run:add_recipient(
        Id, <<"a@example.com">>, undefined, <<"en">>, <<"pending">>, undefined, Ctx
    ),
    Rid = z_db:q1("select id from mailinglist_run_recipient where run_id=$1", [Id], Ctx),
    z_db:q(
        "insert into mailinglist_run_message(message_nr,recipient_id) values ('test-message',$1)",
        [Rid],
        Ctx
    ),
    z_db:q(
        "update mailinglist_run_message set created='2026-01-01 10:00:00+00' where message_nr='test-message'",
        Ctx
    ),
    {ok, {Timeline, []}} = m_mailinglist_run:m_get([<<"run">>, Id], undefined, Ctx),
    ?assertEqual({{2026, 1, 1}, {10, 0, 0}}, maps:get(<<"first_submitted">>, Timeline)),
    m_mailinglist_run:prepared(Id, Ctx),
    m_mailinglist_run:message(<<"test-message">>, <<"retrying">>, false, 2, <<"Try again">>, Ctx),
    m_mailinglist_run:message(<<"test-message">>, <<"sent">>, false, 0, undefined, Ctx),
    m_mailinglist_run:message(<<"test-message">>, <<"sent">>, true, 0, undefined, Ctx),
    m_mailinglist_run:message(<<"test-message">>, <<"queued">>, false, 0, undefined, Ctx),
    Stats = m_mailinglist_run:stats(Id, Ctx),
    ?assertEqual(1, maps:get(<<"sent">>, Stats)),
    ?assertEqual(1, maps:get(<<"total">>, Stats)),
    ?assertEqual(
        <<"completed">>, z_db:q1("select status from mailinglist_run where id=$1", [Id], Ctx)
    ),
    m_mailinglist_run:message(<<"test-message">>, <<"bounced">>, true, 0, undefined, Ctx),
    m_mailinglist_run:message(<<"test-message">>, <<"sent">>, true, 0, undefined, Ctx),
    ?assertEqual(0, maps:get(<<"sent">>, m_mailinglist_run:stats(Id, Ctx))),
    ?assertEqual(1, maps:get(<<"bounced">>, m_mailinglist_run:stats(Id, Ctx))),
    ?assertEqual(
        <<"completed_errors">>, z_db:q1("select status from mailinglist_run where id=$1", [Id], Ctx)
    ),
    ?assertEqual(
        ok, m_mailinglist_run:message(<<"unrelated">>, <<"sent">>, true, 0, undefined, Ctx)
    ).

worker(Ctx) ->
    %% Notification can arrive before the submission call returns.
    meck:expect(z_email_server, send_queued, fun(Msg, _Email, C) ->
        m_mailinglist_run:message(Msg, <<"sent">>, false, 0, undefined, C),
        {ok, Msg}
    end),
    Id = new_run([{language, <<"nl">>}, {send_mode, <<"all">>}], Ctx),
    {ok, _} = m_mailinglist_run:claim(Ctx),
    ok = z_mailinglist_run:send(Id, Ctx),
    {ok, NlCopy} = m_mailinglist_run:content(Id, <<"nl">>, Ctx),
    ?assertEqual(
        <<"<html><title>Original</title><body>nl</body></html>">>, maps:get(<<"html">>, NlCopy)
    ),
    ?assertEqual(
        1, z_db:q1("select count(*) from mailinglist_run_content where run_id=$1", [Id], Ctx)
    ),
    S = m_mailinglist_run:stats(Id, Ctx),
    ?assertEqual(1, maps:get(<<"sent">>, S)),
    ?assertEqual(1, maps:get(<<"skipped">>, S)),
    ?assertEqual(100, maps:get(<<"percent">>, S)),
    ?assertEqual(
        <<"completed">>, z_db:q1("select status from mailinglist_run where id=$1", [Id], Ctx)
    ),
    ?assert(meck:validate(z_email_server)),
    NewNl = new_run([{language, <<"nl">>}], Ctx),
    {ok, _} = m_mailinglist_run:claim(Ctx),
    ok = z_mailinglist_run:send(NewNl, Ctx),
    ?assertEqual(2, maps:get(<<"skipped">>, m_mailinglist_run:stats(NewNl, Ctx))),
    NewEn = new_run([{language, <<"en">>}], Ctx),
    {ok, _} = m_mailinglist_run:claim(Ctx),
    ok = z_mailinglist_run:send(NewEn, Ctx),
    ?assertEqual(1, maps:get(<<"sent">>, m_mailinglist_run:stats(NewEn, Ctx))),
    Cancel = new_run([{send_mode, <<"all">>}], Ctx),
    {ok, _} = m_mailinglist_run:claim(Ctx),
    meck:expect(z_email_server, send_queued, fun(Msg, _Email, C) ->
        m_mailinglist_run:cancel(Cancel, C),
        m_mailinglist_run:message(Msg, <<"sent">>, false, 0, undefined, C),
        {ok, Msg}
    end),
    ok = z_mailinglist_run:send(Cancel, Ctx),
    ?assertEqual(1, maps:get(<<"sent">>, m_mailinglist_run:stats(Cancel, Ctx))),
    ?assertEqual(1, maps:get(<<"cancelled">>, m_mailinglist_run:stats(Cancel, Ctx))),
    ?assertEqual(
        <<"cancelled">>, z_db:q1("select status from mailinglist_run where id=$1", [Cancel], Ctx)
    ).

lifecycle(Ctx) ->
    Nl = new_run([{language, <<"nl">>}], Ctx),
    En = new_run([{language, <<"en">>}], Ctx),
    ?assertNotEqual(Nl, En),
    ?assertMatch({{_, _, _}, {_, _, _}}, m_mailinglist_run:next_due(Ctx)),
    ok = m_mailinglist_run:add_recipient(
        Nl, <<"waiting@example.com">>, undefined, <<"nl">>, <<"pending">>, undefined, Ctx
    ),
    ok = m_mailinglist_run:cancel(Nl, Ctx),
    ?assertEqual(1, maps:get(<<"cancelled">>, m_mailinglist_run:stats(Nl, Ctx))),
    z_db:q(
        "update mailinglist_run set status='preparing', modified=now()-interval '11 minutes' where id=$1",
        [En],
        Ctx
    ),
    ok = m_mailinglist_run:recover(Ctx),
    ?assertEqual(
        <<"interrupted">>, z_db:q1("select status from mailinglist_run where id=$1", [En], Ctx)
    ),
    ok = m_mailinglist_run:resume(En, Ctx),
    ?assertEqual(
        <<"scheduled">>, z_db:q1("select status from mailinglist_run where id=$1", [En], Ctx)
    ),
    {ok, #{<<"id">> := En}} = m_mailinglist_run:claim(Ctx),
    ok = m_mailinglist_run:release(En, Ctx),
    ok = m_mailinglist_run:rebuild_stats(Nl, Ctx),
    ?assertEqual(1, maps:get(<<"total">>, m_mailinglist_run:stats(Nl, Ctx))),
    {ok, {Rows, []}} = m_mailinglist_run:m_get(
        [], #{payload => #{<<"status">> => <<"cancelled">>, <<"language">> => <<"nl">>}}, Ctx
    ),
    ?assert(lists:any(fun(R) -> maps:get(<<"id">>, R) =:= Nl end, Rows)),
    {ok, Child} = m_mailinglist_run:resend(Nl, <<"failed">>, Ctx),
    ?assertEqual(Nl, z_db:q1("select parent_id from mailinglist_run where id=$1", [Child], Ctx)),
    ?assertEqual(
        {error, invalid_options},
        m_mailinglist_run:create(
            2, 1, <<"date">>, calendar:universal_time(), [{language, <<"fr">>}], Ctx
        )
    ).

editorial_outcomes(Ctx) ->
    %% Resending a single-address test must never expand to the test list.
    meck:expect(z_email_server, send_queued, fun(Msg, _Mail, C) ->
        m_mailinglist_run:message(Msg, <<"sent">>, false, 0, undefined, C),
        {ok, Msg}
    end),
    {ok, Test} = m_mailinglist_run:create(
        3,
        1,
        <<"date">>,
        calendar:universal_time(),
        [{single_test_address, <<"editor@example.com">>}, {send_mode, <<"all">>}],
        Ctx
    ),
    ?assertEqual(
        #{{<<"en">>, <<"pending">>} => 1},
        z_mailinglist_run:preview(
            3,
            1,
            [{single_test_address, <<"editor@example.com">>}, {send_mode, <<"all">>}],
            Ctx
        )
    ),
    claim_test_run(Test, Ctx),
    ok = z_mailinglist_run:send(Test, Ctx),
    {ok, Again} = m_mailinglist_run:resend(Test, <<"all">>, Ctx),
    claim_test_run(Again, Ctx),
    ok = z_mailinglist_run:send(Again, Ctx),
    ?assertEqual(
        [{<<"editor@example.com">>}],
        z_db:q(
            "select email from mailinglist_run_recipient where run_id=$1", [Again], Ctx
        )
    ),
    {ok, Retry} = m_mailinglist_run:resend(Test, <<"failed">>, Ctx),
    claim_test_run(Retry, Ctx),
    ok = z_mailinglist_run:send(Retry, Ctx),
    ?assertEqual(
        <<"empty">>, z_db:q1("select status from mailinglist_run where id=$1", [Retry], Ctx)
    ),
    ?assertEqual(0, maps:get(<<"selected">>, m_mailinglist_run:stats(Retry, Ctx))),
    %% Cancellation cannot label an entirely queued mailing as stopped.
    Queued = new_run([], Ctx),
    ok = m_mailinglist_run:add_recipient(
        Queued, <<"queued@example.com">>, undefined, <<"en">>, <<"queued">>, undefined, Ctx
    ),
    claim_test_run(Queued, Ctx),
    ok = m_mailinglist_run:prepared(Queued, Ctx),
    ok = m_mailinglist_run:cancel(Queued, Ctx),
    ?assertEqual(
        <<"sending">>, z_db:q1("select status from mailinglist_run where id=$1", [Queued], Ctx)
    ),
    %% Uncertain delivery without pending work cannot be resumed by an editor.
    Uncertain = new_run([], Ctx),
    ok = m_mailinglist_run:add_recipient(
        Uncertain,
        <<"uncertain@example.com">>,
        undefined,
        <<"en">>,
        <<"submitting">>,
        undefined,
        Ctx
    ),
    z_db:q(
        "update mailinglist_run set status='interrupted',prepared=true where id=$1",
        [Uncertain],
        Ctx
    ),
    ?assertEqual({error, eacces}, m_mailinglist_run:resume(Uncertain, Ctx)).

recent_mailings(Ctx) ->
    Ids = [new_run([], Ctx) || _ <- lists:seq(1, 6)],
    %% Older active runs must not displace newer mailings on the dashboard.
    z_db:q("update mailinglist_run set status='sending' where id=$1", [hd(Ids)], Ctx),
    {ok, {Recent, []}} = m_mailinglist_run:m_get([<<"recent">>], undefined, Ctx),
    ?assertEqual(lists:sublist(lists:reverse(Ids), 5), [maps:get(<<"id">>, R) || R <- Recent]).

access(Ctx) ->
    Id = new_run([], Ctx),
    {ok, {Public, []}} = m_mailinglist_run:m_get([<<"run">>, Id], undefined, Ctx),
    ?assertNot(maps:is_key(<<"pickled_context">>, Public)),
    ?assertNot(maps:is_key(<<"options">>, Public)),
    ?assertEqual(
        {error, eacces},
        m_mailinglist_run:cancel(Id, Ctx#context{acl = undefined, acl_is_read_only = true})
    ),
    %% Denied reads return no run data, even with a valid known run number.
    meck:new(z_acl, [passthrough, no_link]),
    try
        meck:expect(z_acl, is_allowed, fun(_, _, _) -> false end),
        ?assertEqual({error, eacces}, m_mailinglist_run:m_get([<<"run">>, Id], undefined, Ctx)),
        ?assertEqual(
            {error, eacces}, m_mailinglist_run:m_get([<<"recipients">>, Id], undefined, Ctx)
        ),
        ?assertEqual({error, eacces}, m_mailinglist_run:content(Id, <<"en">>, Ctx)),
        ?assertEqual([], m_mailinglist_run:list(all, Ctx))
    after
        meck:unload(z_acl)
    end.

retention(Ctx) ->
    %% Expire both copied test addresses and per-recipient/message diagnostics.
    {ok, Old} = m_mailinglist_run:create(
        3,
        1,
        <<"date">>,
        calendar:universal_time(),
        [{single_test_address, <<"private@example.com">>}, {send_mode, <<"all">>}],
        Ctx
    ),
    ok = m_mailinglist_run:add_recipient(
        Old, <<"private@example.com">>, undefined, <<"en">>, <<"sent">>, undefined, Ctx
    ),
    Rid = z_db:q1("select id from mailinglist_run_recipient where run_id=$1", [Old], Ctx),
    z_db:q(
        "insert into mailinglist_run_message(message_nr,recipient_id,detail) values ('expired-message',$1,'private details')",
        [Rid],
        Ctx
    ),
    claim_test_run(Old, Ctx),
    ok = m_mailinglist_run:prepared(Old, Ctx),
    z_db:q(
        "insert into mailinglist_run_content(run_id,language,html) values ($1,'en','<html>Archived content</html>')",
        [Old],
        Ctx
    ),
    Before = m_mailinglist_run:stats(Old, Ctx),
    z_db:q(
        "update mailinglist_run set created=now()-interval '4 months',finished=now()-interval '4 months',error='private details' where id=$1",
        [Old],
        Ctx
    ),
    %% Keep an old but still scheduled test: its address is needed for delivery.
    {ok, Scheduled} = m_mailinglist_run:create(
        3,
        1,
        <<"date">>,
        {{2099, 1, 1}, {0, 0, 0}},
        [{single_test_address, <<"future@example.com">>}, {send_mode, <<"all">>}],
        Ctx
    ),
    z_db:q(
        "update mailinglist_run set created=now()-interval '1 year',modified=now()-interval '1 year' where id=$1",
        [Scheduled],
        Ctx
    ),
    Bulk = new_run([{send_mode, <<"all">>}], Ctx),
    z_db:q(
        "insert into mailinglist_run_recipient(run_id,email,language,status)
        select $1, 'person-' || n || '@example.com', 'en', 'sent' from generate_series(1,10001) n",
        [Bulk],
        Ctx
    ),
    ok = m_mailinglist_run:rebuild_stats(Bulk, Ctx),
    z_db:q(
        "update mailinglist_run set status='completed',prepared=true,finished=now()-interval '4 months' where id=$1",
        [Bulk],
        Ctx
    ),
    ok = m_mailinglist_run:periodic_cleanup(Ctx),
    ?assertEqual(
        2,
        z_db:q1(
            "select count(*) from mailinglist_run_recipient where run_id=any($1::bigint[])",
            [[Old, Bulk]],
            Ctx
        )
    ),
    ?assertEqual(
        0,
        z_db:q1(
            "select count(*) from mailinglist_run_message where message_nr='expired-message'", Ctx
        )
    ),
    ?assertEqual(
        [{undefined, undefined, undefined}],
        z_db:q("select props,error,request_key from mailinglist_run where id=$1", [Old], Ctx)
    ),
    ?assertEqual(Before, m_mailinglist_run:stats(Old, Ctx)),
    {ok, SavedCopy} = m_mailinglist_run:content(Old, <<"en">>, Ctx),
    ?assertEqual(<<"<html>Archived content</html>">>, maps:get(<<"html">>, SavedCopy)),
    ok = m_mailinglist_run:rebuild_stats(Old, Ctx),
    ?assertEqual(Before, m_mailinglist_run:stats(Old, Ctx)),
    ?assertEqual({ok, {[], []}}, m_mailinglist_run:m_get([<<"recipients">>, Bulk], undefined, Ctx)),
    ?assertEqual({error, history_expired}, m_mailinglist_run:resend(Old, <<"all">>, Ctx)),
    ?assertEqual(
        {error, history_expired},
        m_mailinglist_run:check_history(2, 1, [{send_mode, <<"new">>}], Ctx)
    ),
    ?assertEqual(
        {error, history_expired},
        m_mailinglist_run:check_history(2, 1, [{send_mode, <<"failed">>}], Ctx)
    ),
    ?assertEqual(ok, m_mailinglist_run:check_history(2, 1, [{send_mode, <<"all">>}], Ctx)),
    {ok, Future} = m_mailinglist_run:get(Scheduled, Ctx),
    ?assertEqual(undefined, maps:get(<<"details_expired">>, Future)),
    ?assertEqual(
        <<"future@example.com">>,
        proplists:get_value(single_test_address, maps:get(<<"options">>, Future))
    ),
    ok = m_mailinglist_run:message(
        <<"expired-message">>, <<"bounced">>, true, 0, <<"private details">>, Ctx
    ),
    ?assertEqual(Before, m_mailinglist_run:stats(Old, Ctx)),
    ok = m_mailinglist_run:periodic_cleanup(Ctx),
    ?assertEqual(
        0,
        z_db:q1(
            "select count(*) from mailinglist_run_recipient where run_id=any($1::bigint[])",
            [[Old, Bulk]],
            Ctx
        )
    ),
    ?assertEqual(10001, maps:get(<<"sent">>, m_mailinglist_run:stats(Bulk, Ctx))).


queue_ack() ->
    %% This opt-in standalone suite must not run in a live Zotonic node.
    ?assertEqual(undefined, whereis(z_email_server)),
    Dir = filename:join(
        "/tmp", "mailing_queue_test_" ++ integer_to_list(erlang:unique_integer([positive]))
    ),
    application:load(mnesia),
    application:set_env(mnesia, dir, Dir),
    ok = mnesia:create_schema([node()]),
    {ok, _} = application:ensure_all_started(mnesia),
    try
        {atomic, ok} = mnesia:create_table(email_queue, [
            {disc_copies, [node()]},
            {attributes, [id, retry_on, retry, recipient, email, created, sent, pickled_context, last_error]}
        ]),
        ok = mnesia:wait_for_tables([email_queue], 5000),
        Email = #email{to = <<"nobody@example.com">>, queue = true},
        ?assertEqual(
            {reply, {ok, <<"queue-test">>}, test_state},
            z_email_server:handle_call(
                {enqueue, <<"queue-test">>, Email, undefined}, self(), test_state
            )
        ),
        [Original] = mnesia:dirty_read(email_queue, <<"queue-test">>),
        Sent = setelement(8, Original, os:timestamp()),
        mnesia:dirty_write(Sent),
        ?assertEqual(
            {reply, {ok, <<"queue-test">>}, test_state},
            z_email_server:handle_call(
                {enqueue, <<"queue-test">>, Email, undefined}, self(), test_state
            )
        ),
        ?assertEqual([Sent], mnesia:dirty_read(email_queue, <<"queue-test">>))
    after
        application:stop(mnesia),
        mnesia:delete_schema([node()]),
        file:del_dir_r(Dir)
    end.


%% Fixtures which target a specific run must model the scheduler's claim before
%% invoking worker APIs; other fixtures can still have scheduled work pending.
claim_test_run(Id, Ctx) ->
    1 = z_db:q(
        "update mailinglist_run set status='preparing',started=now() where id=$1 and status='scheduled'",
        [Id],
        Ctx
    ),
    ok.

recovery_regressions(Ctx) ->
    Id = new_run([{send_mode, <<"all">>}], Ctx),
    {ok, #{<<"id">> := Id}} = m_mailinglist_run:claim(Ctx),
    ok = m_mailinglist_run:add_recipient(
        Id, <<"pending@example.com">>, undefined, <<"en">>, <<"pending">>, undefined, Ctx
    ),
    ok = m_mailinglist_run:prepared(Id, Ctx),
    %% A recent worker must not be interrupted.
    ok = m_mailinglist_run:recover(Ctx),
    ?assertEqual(
        <<"sending">>, z_db:q1("select status from mailinglist_run where id=$1", [Id], Ctx)
    ),
    %% Simulate a worker lost after preparation, between submissions.
    z_db:q(
        "update mailinglist_run set modified=now()-interval '20 minutes' where id=$1", [Id], Ctx
    ),
    ok = m_mailinglist_run:recover(Ctx),
    ?assertEqual(
        <<"interrupted">>, z_db:q1("select status from mailinglist_run where id=$1", [Id], Ctx)
    ),
    ok = m_mailinglist_run:add_recipient(
        Id, <<"queued@example.com">>, undefined, <<"en">>, <<"queued">>, undefined, Ctx
    ),
    Rid = z_db:q1(
        "select id from mailinglist_run_recipient where run_id=$1 and status='queued'", [Id], Ctx
    ),
    z_db:q(
        "insert into mailinglist_run_message(message_nr,recipient_id) values ('resume-queued',$1)",
        [Rid],
        Ctx
    ),
    ok = m_mailinglist_run:resume(Id, Ctx),
    %% An old delivery result must leave the resumed run claimable.
    ok = m_mailinglist_run:message(<<"resume-queued">>, <<"sent">>, false, 0, undefined, Ctx),
    ?assertEqual(
        <<"scheduled">>, z_db:q1("select status from mailinglist_run where id=$1", [Id], Ctx)
    ),
    {ok, #{<<"id">> := Id}} = m_mailinglist_run:claim(Ctx),
    meck:expect(z_email_server, send_queued, fun(Msg, Mail, C) ->
        ?assertEqual(<<"pending@example.com">>, Mail#email.to),
        m_mailinglist_run:message(Msg, <<"sent">>, false, 0, undefined, C),
        {ok, Msg}
    end),
    ok = z_mailinglist_run:send(Id, Ctx),
    ?assertEqual(2, maps:get(<<"sent">>, m_mailinglist_run:stats(Id, Ctx))),
    ?assertEqual(
        <<"completed">>, z_db:q1("select status from mailinglist_run where id=$1", [Id], Ctx)
    ),
    z_db:q("delete from mailinglist_run where id=$1", [Id], Ctx),
    %% A prepared run awaiting SMTP alone must remain in progress.
    Waiting = new_run([], Ctx),
    claim_test_run(Waiting, Ctx),
    ok = m_mailinglist_run:add_recipient(
        Waiting, <<"waiting@example.com">>, undefined, <<"en">>, <<"queued">>, undefined, Ctx
    ),
    ok = m_mailinglist_run:prepared(Waiting, Ctx),
    z_db:q(
        "update mailinglist_run set modified=now()-interval '20 minutes' where id=$1",
        [Waiting],
        Ctx
    ),
    ok = m_mailinglist_run:recover(Ctx),
    ?assertEqual(
        <<"sending">>, z_db:q1("select status from mailinglist_run where id=$1", [Waiting], Ctx)
    ),
    z_db:q("delete from mailinglist_run where id=$1", [Waiting], Ctx).

recipient_pagination(Ctx) ->
    Run = new_run([{send_mode, <<"all">>}], Ctx),
    z_db:q(
        "insert into mailinglist_run_recipient(run_id,email,language,status)
         select $1, 'person-' || n || '@Example.com', 'en',
                case when n <= 200 then 'sent' else 'failed' end
         from generate_series(1,201) n",
        [Run], Ctx
    ),
    Fetch = fun(Payload) ->
        {ok, {Result, []}} = m_mailinglist_run:m_get(
            [<<"recipients_page">>, Run], #{payload => Payload}, Ctx
        ),
        Result
    end,
    First = Fetch(#{}),
    Second = Fetch(#{<<"page">> => 2}),
    Last = Fetch(#{<<"page">> => 3}),
    ?assertEqual(201, maps:get(<<"total">>, First)),
    ?assertEqual(3, maps:get(<<"pages">>, First)),
    ?assertEqual(100, length(maps:get(<<"result">>, First))),
    ?assertEqual(100, length(maps:get(<<"result">>, Second))),
    ?assertEqual(1, length(maps:get(<<"result">>, Last))),
    Ids = [maps:get(<<"id">>, R) || P <- [First, Second, Last],
                                  R <- maps:get(<<"result">>, P)],
    ?assertEqual(201, length(lists:usort(Ids))),
    ?assertEqual(lists:sort(Ids), Ids),
    ?assertEqual(First, Fetch(#{<<"page">> => <<"invalid">>})),
    ?assertEqual(First, Fetch(#{<<"page">> => -1})),
    ?assertEqual(Last, Fetch(#{<<"page">> => <<"999">>})),
    ?assertEqual(First, Fetch(#{<<"email">> => <<"  @EXAMPLE.COM  ">>})),
    Sent = Fetch(#{<<"status">> => <<"sent">>, <<"email">> => <<"person-">>, <<"page">> => 3}),
    ?assertEqual(200, maps:get(<<"total">>, Sent)),
    ?assertEqual(2, maps:get(<<"page">>, Sent)),
    ?assertEqual(2, maps:get(<<"pages">>, Sent)),
    lists:foreach(fun(Email) ->
        ?assertMatch(#{<<"result">> := [], <<"total">> := 0,
                       <<"page">> := 1, <<"pages">> := 1},
                     Fetch(#{<<"email">> => Email, <<"page">> => 2}))
    end, [<<"missing">>, <<"%">>, <<"_">>, <<"' OR true --">>]),
    meck:new(z_acl, [passthrough, no_link]),
    try
        meck:expect(z_acl, is_allowed, fun(_, _, _) -> false end),
        ?assertEqual({error, eacces}, m_mailinglist_run:m_get(
            [<<"recipients_page">>, Run], undefined, Ctx
        ))
    after
        meck:unload(z_acl)
    end,
    z_db:q("update mailinglist_run set details_expired=now() where id=$1", [Run], Ctx),
    ?assertMatch(#{<<"result">> := [], <<"total">> := 0}, Fetch(#{})),
    z_db:q("delete from mailinglist_run where id=$1", [Run], Ctx).

history_pagination(Ctx) ->
    %% One hidden run must not remove the link to the remaining accessible run.
    z_db:q(
        "insert into mailinglist_run(page_id,mailinglist_id,status,created)\n"
        "        select case when n=201 then 3 else 1 end,2,'completed',now()+n*interval '1 second'\n"
        "        from generate_series(1,201) n",
        Ctx
    ),
    meck:new(z_acl, [passthrough, no_link]),
    try
        meck:expect(z_acl, rsc_visible, fun
            (3, _) -> false;
            (_, _) -> true
        end),
        {ok, {First, []}} = m_mailinglist_run:m_get([<<"history">>], undefined, Ctx),
        ?assertEqual(199, length(maps:get(<<"runs">>, First))),
        ?assertEqual(200, maps:get(<<"next_offset">>, First)),
        ?assertEqual(maps:get(<<"runs">>, First), m_mailinglist_run:list(all, Ctx)),
        {ok, {Second, []}} = m_mailinglist_run:m_get(
            [<<"history">>], #{payload => #{<<"offset">> => 200}}, Ctx
        ),
        ?assertEqual(1, length(maps:get(<<"runs">>, Second))),
        ?assertEqual(undefined, maps:get(<<"next_offset">>, Second)),
        %% An entirely hidden page must still allow navigation through history.
        z_db:q(
            "update mailinglist_run set page_id=3 where id in (select id from mailinglist_run order by created desc limit 200)",
            Ctx
        ),
        {ok, {Hidden, []}} = m_mailinglist_run:m_get([<<"history">>], undefined, Ctx),
        ?assertEqual([], maps:get(<<"runs">>, Hidden)),
        ?assertEqual(200, maps:get(<<"next_offset">>, Hidden)),
        meck:expect(z_acl, is_allowed, fun(_, _, _) -> false end),
        ?assertEqual(
            {ok, {#{<<"runs">> => [], <<"next_offset">> => undefined}, []}},
            m_mailinglist_run:m_get([<<"history">>], undefined, Ctx)
        )
    after
        meck:unload(z_acl),
        z_db:q("delete from mailinglist_run", Ctx)
    end.


language_policies(Ctx) ->
    Candidates = #{
        <<"resource@example.com">> => 1,
        <<"english@example.com">> => #{<<"pref_language">> => en},
        <<"dutch@example.com">> => #{<<"pref_language">> => <<"nl-be">>},
        <<"french@example.com">> => #{<<"pref_language">> => fr},
        <<"unknown@example.com">> => #{<<"pref_language">> => <<"not-a-language">>},
        <<"unset@example.com">> => #{}
    },
    Base = [{fallback_language, <<"en">>}, {send_mode, <<"all">>}],
    meck:expect(z_mailinglist_recipients, list_candidates, fun(_, _) -> Candidates end),
    try
        All = [{language_policy, <<"all">>} | Base],
        Matching = [{language_policy, <<"matching">>} | Base],
        EnglishOnly = [{language, <<"en">>}, {audience, <<"matching">>} | Base],
        EnglishWithUnset = [{language, <<"en">>}, {audience, <<"matching_or_unset">>} | Base],
        DutchWithUnset = [{language, <<"nl">>}, {audience, <<"matching_or_unset">>} | Base],
        lists:foreach(
            fun({Options, Language, Count}) ->
                ?assertEqual(
                    #{{Language, <<"pending">>} => Count, {Language, <<"skipped">>} => 6 - Count},
                    z_mailinglist_run:preview(2, 1, Options, Ctx)
                )
            end,
            [{EnglishOnly, <<"en">>, 2}, {EnglishWithUnset, <<"en">>, 3},
             {DutchWithUnset, <<"nl">>, 2}]
        ),
        ?assertEqual(
            #{{<<"en">>, <<"pending">>} => 5, {<<"nl">>, <<"pending">>} => 1},
            z_mailinglist_run:preview(2, 1, All, Ctx)
        ),
        Review = z_mailinglist_run:review(2, 1, Matching, Ctx),
        ?assertEqual(
            #{
                {<<"en">>, <<"pending">>} => 2,
                {<<"nl">>, <<"pending">>} => 1,
                {<<"en">>, <<"skipped">>} => 3
            },
            maps:get(counts, Review)
        ),
        ?assertEqual(
            #{
                <<"Missing translation">> => 1,
                <<"Unknown recipient language">> => 1,
                <<"No preferred language">> => 1
            },
            maps:get(reasons, Review)
        ),
        %% Existing schedules without a policy retain the old language behavior.
        ?assertEqual(
            #{
                {<<"en">>, <<"pending">>} => 3,
                {<<"nl">>, <<"pending">>} => 1,
                {<<"en">>, <<"skipped">>} => 2
            },
            z_mailinglist_run:preview(2, 1, Base, Ctx)
        ),
        %% Choosing one language for everyone is independent of the automatic policy.
        ?assertEqual(
            #{{<<"en">>, <<"pending">>} => 6},
            z_mailinglist_run:preview(
                2, 1, [{language, <<"en">>}, {audience, <<"all">>} | Matching], Ctx
            )
        ),
        lists:foreach(
            fun({Options, Count}) ->
                Id = new_run(Options, Ctx),
                {ok, #{<<"id">> := Id}} = m_mailinglist_run:claim(Ctx),
                meck:expect(z_email_server, send_queued, fun(Msg, Mail, C) ->
                    ExpectedLanguage =
                        case proplists:get_value(language, Options) of
                            undefined ->
                                case Mail#email.to of
                                    <<"dutch@example.com">> -> <<"nl">>;
                                    _ -> <<"en">>
                                end;
                            SelectedLanguage -> SelectedLanguage
                        end,
                    ?assertEqual(
                        ExpectedLanguage, proplists:get_value(email_language, Mail#email.vars)
                    ),
                    m_mailinglist_run:message(Msg, <<"sent">>, false, 0, undefined, C),
                    {ok, Msg}
                end),
                ok = z_mailinglist_run:send(Id, Ctx),
                ?assertEqual(Count, maps:get(<<"sent">>, m_mailinglist_run:stats(Id, Ctx))),
                {ok, {Public, []}} = m_mailinglist_run:m_get([<<"run">>, Id], undefined, Ctx),
                ?assertEqual(
                    proplists:get_value(language_policy, Options),
                    maps:get(<<"language_policy">>, Public)
                ),
                {ok, Again} = m_mailinglist_run:resend(Id, <<"all">>, Ctx),
                {ok, Resend} = m_mailinglist_run:get(Again, Ctx),
                ?assertEqual(proplists:get_value(audience, Options, <<"matching">>),
                    maps:get(<<"audience">>, Resend)),
                ?assertEqual(
                    proplists:get_value(language_policy, Options),
                    proplists:get_value(language_policy, maps:get(<<"options">>, Resend))
                ),
                z_db:q("delete from mailinglist_run where id=any($1::bigint[])", [[Id, Again]], Ctx)
            end,
            [{All, 6}, {Matching, 3}, {EnglishOnly, 2}, {EnglishWithUnset, 3}, {DutchWithUnset, 2}]
        ),
        ?assertEqual(
            {error, invalid_options},
            m_mailinglist_run:create(
                2, 1, <<"date">>, calendar:universal_time(), [{language_policy, <<"invalid">>}], Ctx
            )
        )
    after
        meck:expect(z_mailinglist_recipients, list_candidates, fun(_, _) ->
            #{<<"one@example.com">> => 1, <<"two@example.com">> => #{<<"pref_language">> => nl}}
        end)
    end.

immediate_publication_check() ->
    Modules = [m_mailinglist_run, z_mailinglist_run, m_rsc, z_render, z_sidejob],
    Context = #context{language = [en]},
    Future = {{2099, 1, 1}, {10, 0, 0}},
    try
        lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
        meck:expect(z_sidejob, start, fun(_, _, _, _) -> {ok, self()} end),
        meck:expect(m_mailinglist_run, allowed, fun(_, _) -> true end),
        meck:expect(z_mailinglist_run, review, fun(_, _, _, _) ->
            #{counts => #{{<<"en">>, <<"pending">>} => 1}, reasons => #{}}
        end),
        meck:expect(m_rsc, rid, fun(mailinglist_test, _) -> 3 end),
        meck:expect(z_render, dialog, fun(_, _, _, C) -> C end),
        lists:foreach(
            fun({List, Start, Type}) ->
                Run = #{
                    <<"id">> => 1, <<"page_id">> => 1, <<"mailinglist_id">> => List,
                    <<"language">> => <<>>, <<"fallback_language">> => <<"en">>,
                    <<"audience">> => <<"all">>, <<"options">> => []
                },
                meck:expect(m_mailinglist_run, get, fun(_, _) -> {ok, Run} end),
                meck:expect(m_rsc, p, fun(1, publication_start, _) -> Start end),
                meck:reset(z_render),
                #context{} = action_mailinglist_dialog_mailing_page:event(
                    #postback{message = {mailing_resend_review, [{run_id, 1}, {mode, <<"all">>}]}},
                    Context
                ),
                Vars = meck:capture(1, z_render, dialog, ['_', "_dialog_mailing_count.tpl", '_', '_'], 3),
                ?assertEqual(Type, proplists:get_value(type, Vars)),
                Due = proplists:get_value(due, Vars),
                case {List, Start} of
                    {2, Future} -> ?assertEqual(Future, Due);
                    _ -> ?assert(Due =< calendar:universal_time())
                end
            end,
            [{2, Future, <<"publication">>},
             {2, {{2020, 1, 1}, {0, 0, 0}}, <<"publication">>},
             {2, undefined, <<"publication">>},
             {3, Future, <<"date">>}]
        ),
        meck:expect(z_sidejob, start, fun(_, _, _, _) -> {error, overload} end),
        #context{} = action_mailinglist_dialog_mailing_page:event(
            #postback{message = {mailing_resend_review, [{run_id, 1}, {mode, <<"all">>}]}},
            Context
        ),
        Busy = meck:capture(1, z_render, dialog, ['_', "_dialog_mailing_count_error.tpl", '_', '_'], 3),
        ?assertEqual(overload, proplists:get_value(error, Busy))
    after
        lists:foreach(fun(M) -> try meck:unload(M) catch _:_ -> ok end end, Modules)
    end.

%% A blocked count must not block its postback or offer a send button early.
async_review_check() ->
    Modules = [z_mailinglist_run, mod_mailinglist, m_rsc, z_render, z_transport],
    Context = #context{language = [en]},
    Parent = self(),
    Vars = [{id, 1}, {list_id, 2}, {options, []}],
    Start = fun() ->
        spawn_monitor(fun() ->
            action_mailinglist_dialog_mailing_page:await_review(Vars, Context)
        end)
    end,
    Event = fun(Pid) ->
        #postback{
            message =
                {mailing_review_count, [{target, <<"draft-1">>}, {draft, Vars}, {count_pid, Pid}]}
        }
    end,
    Back = fun(Pid) ->
        #postback{message = {mailing_back, [{count_pid, Pid} | Vars]}}
    end,
    try
        lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
        meck:expect(mod_mailinglist, is_allowed_to_send, fun(_, _, _) -> true end),
        meck:expect(m_rsc, rid, fun(mailinglist_test, _) -> 3 end),
        meck:expect(z_render, dialog, fun(_, _, _, C) -> C end),
        meck:expect(z_render, update, fun(Target, Render, C) ->
            Parent ! {updated, Target, Render},
            C
        end),
        meck:expect(z_transport, reply_actions, fun(_) -> ok end),
        meck:expect(z_mailinglist_run, review, fun(_, _, _, _) ->
            Parent ! {counting, self()},
            receive
                finish_count ->
                    #{counts => #{{<<"en">>, <<"pending">>} => 7}, reasons => #{}}
            after 2000 -> error(test_count_not_released)
            end
        end),
        {Worker, Ref} = Start(),
        ?assertEqual(Context, action_mailinglist_dialog_mailing_page:event(Event(Worker), Context)),
        receive
            {counting, Worker} -> ok
        after 1000 -> error(no_count_worker)
        end,
        ?assertEqual(0, meck:num_calls(z_render, update, '_')),
        Worker ! finish_count,
        receive
            {updated, <<"draft-1">>, #render{
                template = "_dialog_mailing_review.tpl", vars = Review
            }} ->
                ?assertEqual(7, proplists:get_value(eligible, Review))
        after 1000 -> error(no_review)
        end,
        receive
            {'DOWN', Ref, process, Worker, normal} -> ok
        after 1000 -> error(worker_not_done)
        end,
        %% Back terminates both an active count and a not-yet-started count.
        lists:foreach(
            fun(IsStarted) ->
                {Pid, Monitor} = Start(),
                case IsStarted of
                    true ->
                        action_mailinglist_dialog_mailing_page:event(Event(Pid), Context),
                        receive
                            {counting, Pid} -> ok
                        after 1000 -> error(no_count_worker)
                        end;
                    false ->
                        ok
                end,
                ?assertEqual(
                    Context, action_mailinglist_dialog_mailing_page:event(Back(Pid), Context)
                ),
                receive
                    {'DOWN', Monitor, process, Pid, shutdown} -> ok
                after 1000 -> error(count_not_cancelled)
                end
            end,
            [true, false]
        ),
        ?assertEqual(1, meck:num_calls(z_render, update, '_')),
        %% Timeout exceptions and gen_server timeout exits must all preserve
        %% the draft and provide a retry path without logging an error stack.
        lists:foreach(
            fun(Fail) ->
                meck:expect(z_mailinglist_run, review, fun(_, _, _, _) -> Fail() end),
                ?assertEqual(ok,
                    action_mailinglist_dialog_mailing_page:review_async(<<"draft-2">>, Vars, Context)),
                receive
                    {updated, <<"draft-2">>, #render{
                        template = "_dialog_mailing_count_error.tpl", vars = ErrorVars
                    }} ->
                        ?assertEqual(count_failed, proplists:get_value(error, ErrorVars)),
                        ?assertEqual([], proplists:get_value(options, ErrorVars))
                after 1000 -> error(no_count_error)
                end
            end,
            [
                fun() -> error(timeout) end,
                fun() -> exit(timeout) end,
                fun() -> exit({timeout, {gen_server, call, [self(), count]}}) end,
                fun() -> error({badmatch, {error, timeout}}) end
            ]),
        meck:expect(mod_mailinglist, is_allowed_to_send, fun(_, _, _) -> false end),
        %% Permissions can change after admission but before the worker runs.
        CallsBeforeDenied = meck:num_calls(z_mailinglist_run, review, '_'),
        ?assertEqual(ok,
            action_mailinglist_dialog_mailing_page:review_async(<<"draft-denied">>, Vars, Context)),
        ?assertEqual(CallsBeforeDenied, meck:num_calls(z_mailinglist_run, review, '_')),
        receive
            {updated, <<"draft-denied">>, #render{
                template = "_dialog_mailing_count_error.tpl", vars = WorkerDeniedVars
            }} ->
                ?assertEqual(eacces, proplists:get_value(error, WorkerDeniedVars))
        after 1000 -> error(no_worker_permission_error)
        end,
        {Denied, DeniedRef} = Start(),
        ?assertEqual(Context, action_mailinglist_dialog_mailing_page:event(Event(Denied), Context)),
        receive
            {'DOWN', DeniedRef, process, Denied, shutdown} -> ok
        after 1000 -> error(denied_worker_not_cancelled)
        end,
        receive
            {updated, <<"draft-1">>, #render{vars = DeniedVars}} ->
                ?assertEqual(eacces, proplists:get_value(error, DeniedVars))
        after 1000 -> error(no_permission_error)
        end
    after
        lists:foreach(fun(M) -> try meck:unload(M) catch _:_ -> ok end end, Modules)
    end.

%% Disabled subscriptions do not inflate counts, and disabling an old entry
%% starts a fresh three-month retention period. Everything uses the test schema.
subscription_counts_and_retention(Context) ->
    meck:expect(m_edge, subjects, fun(_, subscriberof, _) -> [] end),
    z_db:q("create table email_status (
        email varchar(200), modified timestamptz, is_valid boolean,
        is_blocked boolean, bounce timestamptz, error timestamptz)", Context),
    z_db:q("insert into mailinglist_recipient
        (mailinglist_id, email, confirm_key, is_enabled, timestamp) values
        (2, 'enabled@example.com', 'enabled', true, now() - interval '1 year'),
        (2, 'toggle@example.com', 'toggle', true, now() - interval '1 year'),
        (2, 'expired@example.com', 'expired', false, now() - interval '4 months'),
        (2, 'recent@example.com', 'recent', false, now() - interval '1 month'),
        (2, 'boundary@example.com', 'boundary', false, now() - interval '3 months'),
        (3, 'other@example.com', 'other', true, now())", Context),
    ?assertEqual(#{enabled => 2, disabled => 3}, m_mailinglist:recipient_counts(2, Context)),
    ?assertEqual(2, m_mailinglist:count_recipients(2, Context)),
    #{total := 2, recipients := 2, disabled := 3} = m_mailinglist:get_stats(2, Context),
    Id = z_db:q1("select id from mailinglist_recipient where confirm_key='toggle'", Context),
    ok = m_mailinglist:recipient_is_enabled_toggle(Id, Context),
    ?assertEqual(#{enabled => 1, disabled => 4}, m_mailinglist:recipient_counts(2, Context)),
    ok = m_mailinglist:periodic_cleanup(Context),
    ?assertEqual(#{enabled => 1, disabled => 3}, m_mailinglist:recipient_counts(2, Context)),
    ?assertEqual(undefined, z_db:q1(
        "select id from mailinglist_recipient where confirm_key='expired'", Context)),
    ?assertEqual(false, z_db:q1("select is_enabled from mailinglist_recipient where id=$1", [Id], Context)),
    ok = m_mailinglist:recipient_is_enabled_toggle(Id, Context),
    ok = m_mailinglist:periodic_cleanup(Context),
    ?assertEqual(#{enabled => 2, disabled => 2}, m_mailinglist:recipient_counts(2, Context)),
    ?assertEqual(#{enabled => 0, disabled => 0}, m_mailinglist:recipient_counts(1, Context)).

recipient_filters(Context) ->
    z_db:q("delete from mailinglist_recipient", Context),
    %% Exercise the upgrade from serialized language properties, including
    %% preserving unrelated fields and running the migration a second time.
    z_db:q("alter table mailinglist_recipient drop column pref_language", Context),
    z_db:q("insert into mailinglist_recipient
        (mailinglist_id,email,confirm_key,is_enabled,props) values
        (2,'z@example.com','z',true,$1),
        (2,'a@example.com','a',false,$2),
        (2,'b@example.com','b',true,null),
        (3,'other@example.com','other-filter',true,null)",
        [?DB_PROPS([{pref_language, en}, {name_first, <<"Test">>}]),
         ?DB_PROPS(#{<<"pref_language">> => <<"nl">>})], Context),
    _ = z_mailinglist_schema:manage_schema({upgrade, 7}, Context),
    _ = z_mailinglist_schema:manage_schema({upgrade, 7}, Context),
    {ok, Migrated} = m_mailinglist:list_recipients(2, Context),
    [English] = [R || #{<<"email">> := <<"z@example.com">>} = R <- Migrated],
    ?assertEqual(<<"en">>, maps:get(<<"pref_language">>, English)),
    ?assertEqual(<<"Test">>, maps:get(<<"name_first">>, English)),
    Search = fun(Args) ->
        Sql = z_mailinglist_recipients:search([{id, 2} | Args], Context),
        z_db:q(iolist_to_binary(["select ", Sql#search_sql.select,
            " from ", Sql#search_sql.from, " where ", Sql#search_sql.where,
            " order by ", Sql#search_sql.order]), Sql#search_sql.args, Context)
    end,
    Emails = fun(Rows) -> [Email || {_, Email, _, _} <- Rows] end,
    ?assertEqual([<<"a@example.com">>, <<"b@example.com">>, <<"z@example.com">>], Emails(Search([]))),
    ?assertEqual([<<"b@example.com">>, <<"a@example.com">>, <<"z@example.com">>],
        Emails(Search([{qsort, <<"newest">>}]))),
    ?assertEqual([<<"z@example.com">>, <<"a@example.com">>, <<"b@example.com">>],
        Emails(Search([{qsort, <<"oldest">>}]))),
    ?assertEqual([<<"b@example.com">>, <<"z@example.com">>],
        Emails(Search([{qstatus, <<"enabled">>}]))),
    ?assertEqual([<<"a@example.com">>], Emails(Search([{qstatus, <<"disabled">>}]))),
    ?assertEqual([<<"b@example.com">>], Emails(Search([{qlanguage, <<"none">>}]))),
    ?assertEqual([<<"z@example.com">>],
        Emails(Search([{qstatus, <<"enabled">>}, {qlanguage, <<"en">>}]))),
    ?assertEqual([], Search([{qlanguage, <<"en' OR true --">>}])),
    ?assertEqual(Search([]), Search([{qsort, <<"invalid">>}, {qstatus, <<"invalid">>}, {qlanguage, <<"all">>}])).


%% Exact-email administrative lookups must include disabled/direct subscriptions
%% and resource edges without requiring an identity, while respecting ACLs.
email_lookups(Ctx) ->
    z_db:q("alter table email_status add column recent_error timestamptz,
        add column recent_error_ct integer default 0, add column error_is_final boolean default false", Ctx),
    z_db:q("insert into email_status(email,is_valid,is_blocked) values ('lookup@example.org',false,true)", Ctx),
    z_db:q("insert into rsc(id) values (5),(6),(10),(11),(12),(13),(14),(15),(16)", Ctx),
    %% 14 and 15 have email identities but no subscriptions; 16 is invisible.
    z_db:q("create table edge(subject_id int, object_id int, predicate_id int)", Ctx),
    z_db:q("insert into edge values (10,5,901),(11,5,902),(12,5,901),(13,5,901),(10,6,901),(10,5,999)", Ctx),
    z_db:q("insert into mailinglist_recipient(mailinglist_id,email,confirm_key,is_enabled) values
        (2,'lookup@example.org','lookup-on',true),
        (3,'lookup@example.org','lookup-off',false),
        (6,'lookup@example.org','lookup-hidden',true)", Ctx),
    meck:expect(m_rsc, rid, fun
        (subscriberof, _) -> 901;
        (exsubscriberof, _) -> 902;
        (mailinglist_test, _) -> 3;
        (I, _) -> I
    end),
    meck:expect(m_rsc, p_no_acl, fun
        (20, <<"email_raw">>, _) -> <<"editor@example.org">>;
        (21, <<"email_raw">>, _) -> <<"status-editor@example.org">>;
        (22, <<"email_raw">>, _) -> <<"resource-editor@example.org">>;
        (12, <<"email_raw">>, _) -> <<"secondary-only@example.org">>;
        (Id, <<"email_raw">>, _) when Id >= 10, Id =< 16 -> <<"LOOKUP@example.org">>;
        (Id, <<"is_mailing_opt_out">>, _) when Id =:= 11; Id =:= 14 -> true;
        (_, _, _) -> undefined
    end),
    %% Model boundary fixture: p/3 hides properties denied by the ACL, while
    %% p_no_acl/3 above deliberately still contains the private email.
    meck:expect(m_rsc, p, fun(Id, Property, Context) ->
        AclProperty = case Property of <<"email_raw">> -> <<"email">>; _ -> Property end,
        case z_acl:rsc_visible(Id, Context) andalso z_acl:rsc_prop_visible(Id, AclProperty, Context) of
            true -> m_rsc:p_no_acl(Id, Property, Context);
            false -> undefined
        end
    end),
    ExtraModules = [z_acl, z_depcache, m_identity],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, ExtraModules),
    try
        meck:expect(z_depcache, memo, fun(Fun, _, _, _) -> Fun() end),
        meck:expect(m_identity, lookup_by_type_and_key_multi, fun
            (email, <<"lookup@example.org">>, _) ->
                [[{rsc_id, Id}] || Id <- [10,12,14,15,16]];
            (email, _, _) -> []
        end),
        meck:expect(z_acl, rsc_visible, fun(Id, _) -> Id =/= 13 andalso Id =/= 16 end),
        meck:expect(z_acl, rsc_editable, fun(Id, _) -> Id =/= 6 end),
        {ok, {Lookup, []}} = m_mailinglist:m_get(
            [<<"email_subscriptions">>, <<" LOOKUP@example.org ">>], undefined, Ctx),
        ?assertMatch(#{<<"email">> := <<"lookup@example.org">>,
                       <<"email_status">> := #{<<"is_valid">> := false,
                           <<"is_ok_to_send">> := false, <<"is_blocked">> := true}}, Lookup),
        ?assertEqual([
            #{<<"rsc_id">> => 10, <<"is_opt_out">> => false},
            #{<<"rsc_id">> => 11, <<"is_opt_out">> => true},
            #{<<"rsc_id">> => 14, <<"is_opt_out">> => true},
            #{<<"rsc_id">> => 15, <<"is_opt_out">> => false}
        ], maps:get(<<"resources">>, Lookup)),
        %% A resource subscribed to multiple lists appears only once above them.
        z_db:q("insert into edge values (10,2,901)", Ctx),
        {ok, {MultipleLists, []}} = m_mailinglist:m_get(
            [<<"email_subscriptions">>, <<"lookup@example.org">>], undefined, Ctx),
        ?assertEqual(maps:get(<<"resources">>, Lookup), maps:get(<<"resources">>, MultipleLists)),
        z_db:q("delete from edge where subject_id=10 and object_id=2", Ctx),
        Subs = maps:get(<<"subscriptions">>, Lookup),
        ?assertEqual(4, length(Subs)),
        ?assertEqual([false, true], lists:sort([maps:get(<<"is_enabled">>, R) || R <- Subs,
            maps:is_key(<<"recipient_id">>, R)])),
        ?assertEqual([10,11], lists:sort([Id || #{<<"rsc_id">> := Id} <- Subs])),
        [Unsubscribed] = [R || #{<<"rsc_id">> := 11} = R <- Subs],
        ?assertMatch(#{<<"is_enabled">> := false, <<"is_opt_out">> := true}, Unsubscribed),
        ?assertEqual({error, badarg}, m_mailinglist:m_get([<<"email_subscriptions">>, <<>>], undefined, Ctx)),
        {ok, {NoSubs, []}} = m_mailinglist:m_get([<<"email_subscriptions">>, <<"lookup+other@example.org">>], undefined, Ctx),
        ?assertEqual([], maps:get(<<"subscriptions">>, NoSubs)),
        ?assertEqual([], maps:get(<<"resources">>, NoSubs)),
        email_history_lookup(Ctx),
        email_lookup_permissions(Ctx),
        meck:expect(z_acl, is_allowed, fun(_, _, _) -> false end),
        ?assertEqual({error, eacces}, m_mailinglist:m_get([<<"email_subscriptions">>, <<"lookup@example.org">>], undefined, Ctx)),
        ?assertEqual({error, eacces}, m_mailinglist_run:m_get([<<"email_history">>, <<"lookup@example.org">>], undefined, Ctx))
    after
        lists:foreach(fun meck:unload/1, ExtraModules)
    end.

email_history_lookup(Ctx) ->
    %% Hidden newest result must not hide navigation to the remaining matches.
    z_db:q("with runs as (
        insert into mailinglist_run(page_id,mailinglist_id,status,created)
        select case when n=201 then 13 else 1 end,2,'completed',now()+n*interval '1 second'
        from generate_series(1,201) n returning id,created
    ) insert into mailinglist_run_recipient(run_id,email,language,status,reason,modified)
        select id,'lookup@example.org','en','bounced','550 An RBL has blocked the sender IP',created from runs", Ctx),
    Fetch = fun(Offset) ->
        {ok, {Result, []}} = m_mailinglist_run:m_get([<<"email_history">>, <<" LOOKUP@example.org ">>],
            #{payload => #{<<"offset">> => Offset}}, Ctx),
        Result
    end,
    First = Fetch(0),
    ?assertEqual(199, length(maps:get(<<"results">>, First))),
    ?assertEqual(200, maps:get(<<"next_offset">>, First)),
    Second = Fetch(200),
    ?assertEqual(1, length(maps:get(<<"results">>, Second))),
    ?assertEqual(undefined, maps:get(<<"next_offset">>, Second)),
    [Row] = maps:get(<<"results">>, Second),
    ?assertMatch(#{<<"status">> := <<"bounced">>, <<"reason">> := <<"550 An RBL has blocked the sender IP">>}, Row),
    ?assertEqual(First, Fetch(<<"invalid">>)),
    ?assertEqual({error, badarg}, m_mailinglist_run:m_get([<<"email_history">>, <<"not-an-email">>], undefined, Ctx)),
    {ok, {Other, []}} = m_mailinglist_run:m_get([<<"email_history">>, <<"lookup+other@example.org">>], undefined, Ctx),
    ?assertEqual([], maps:get(<<"results">>, Other)),
    Id = maps:get(<<"id">>, Row),
    z_db:q("update mailinglist_run set details_expired=now() where id=$1", [Id], Ctx),
    ?assertEqual(First#{<<"next_offset">> => undefined}, Fetch(0)),
    z_db:q("update mailinglist_run_recipient set modified=now()-interval '4 months' where email='lookup@example.org'", Ctx),
    ?assertEqual([], maps:get(<<"results">>, Fetch(0))).


email_lookup_permissions(AdminCtx) ->
    %% These users are explicitly non-admin and do not inherit the fixture's
    %% admin ACL. Module access, list editing and property visibility differ.
    Editor = AdminCtx#context{user_id=20, acl=undefined},
    StatusEditor = Editor#context{user_id=21},
    ResourceEditor = Editor#context{user_id=22},
    meck:expect(z_acl, is_admin, fun
        (#context{acl=admin}) -> true;
        (#context{user_id=1}) -> true;
        (_) -> false
    end),
    meck:expect(z_acl, is_allowed, fun
        (use, mod_mailinglist, _) -> true;
        (use, mod_email_status, #context{user_id=21}) -> true;
        (_, _, _) -> false
    end),
    meck:expect(z_acl, rsc_editable, fun
        (10, #context{user_id=22}) -> true;
        (Id, _) -> lists:member(Id, [2,3,5])
    end),
    meck:expect(z_acl, rsc_prop_visible, fun
        (10, <<"email">>, #context{user_id=22}) -> true;
        (Id, <<"email">>, _) when Id =:= 10; Id =:= 15 -> false;
        (_, _, _) -> true
    end),
    lists:foreach(fun(Context) -> ?assertNot(z_acl:is_admin(Context)) end,
        [Editor, StatusEditor, ResourceEditor]),
    Lookup = fun(Email, Context) ->
        {ok, {Result, []}} = m_mailinglist:m_get([<<"email_subscriptions">>, Email], undefined, Context),
        Result
    end,
    Private = Lookup(<<"lookup@example.org">>, Editor),
    %% Resource 10 is visible and its list editable, but its email is private.
    ?assert(z_acl:rsc_visible(10, Editor)),
    ?assert(z_acl:rsc_editable(5, Editor)),
    ?assertNot(z_acl:rsc_prop_visible(10, <<"email">>, Editor)),
    ?assertEqual([11], [Id || #{<<"rsc_id">> := Id} <- maps:get(<<"subscriptions">>, Private)]),
    ?assertEqual([
        #{<<"rsc_id">> => 11, <<"is_opt_out">> => true},
        #{<<"rsc_id">> => 14, <<"is_opt_out">> => true}
    ], maps:get(<<"resources">>, Private)),
    ?assertEqual(undefined, maps:get(<<"email_status">>, Private)),
    ?assertNot(maps:is_key(<<"is_blocked">>, Private)),
    ?assertNot(maps:is_key(<<"is_ok_to_send">>, Private)),
    ?assertNot(maps:is_key(<<"is_valid">>, Private)),
    ?assertEqual({error, eacces}, m_email_status:m_get([<<"lookup@example.org">>], undefined, Editor)),
    %% A denied summary must not read status data, including unknown addresses.
    lists:foreach(fun(Email) ->
        Calls = meck:num_calls(z_db, q, '_'),
        ?assertEqual({error, eacces}, m_email_status:summary(Email, Editor)),
        ?assertEqual({error, eacces}, m_email_status:m_get([<<"summary">>, Email], undefined, Editor)),
        ?assertEqual(Calls, meck:num_calls(z_db, q, '_'))
    end, [<<"lookup@example.org">>, <<"unrelated@example.org">>]),
    Unknown = Lookup(<<"unrelated@example.org">>, Editor),
    ?assertEqual([], maps:get(<<"subscriptions">>, Unknown)),
    ?assertEqual(undefined, maps:get(<<"email_status">>, Unknown)),
    %% Email-status permission does not grant access to private resource emails.
    WithStatus = Lookup(<<"lookup@example.org">>, StatusEditor),
    ?assertEqual([11], [Id || #{<<"rsc_id">> := Id} <- maps:get(<<"subscriptions">>, WithStatus)]),
    ?assertMatch(#{<<"is_blocked">> := true, <<"is_ok_to_send">> := false}, maps:get(<<"email_status">>, WithStatus)),
    {ok, {Summary, []}} = m_email_status:m_get([<<"summary">>, <<" LOOKUP@example.org ">>], undefined, StatusEditor),
    ?assertEqual(maps:get(<<"email_status">>, WithStatus), Summary),
    %% Existing authorization for one's own email and an editable email identity
    %% remains available without global email-status permission.
    Own = Lookup(<<"editor@example.org">>, Editor),
    ?assertMatch(#{<<"is_valid">> := true, <<"is_ok_to_send">> := true, <<"is_blocked">> := false},
        maps:get(<<"email_status">>, Own)),
    Editable = Lookup(<<"lookup@example.org">>, ResourceEditor),
    ?assertEqual([10,11], lists:sort([Id || #{<<"rsc_id">> := Id} <- maps:get(<<"subscriptions">>, Editable)])),
    ?assertMatch(#{<<"is_blocked">> := true}, maps:get(<<"email_status">>, Editable)).

backup_post_restore_test() ->
    Context = z_context:new(zotonic_site_testsandbox),
    Result = z_db:transaction(fun(C) ->
        z_db:q("set local search_path to pg_temp", C),
        Same = #backup_post_restore{source_environment = production, destination_environment = production},
        Copy = Same#backup_post_restore{destination_environment = acceptance},
        ok = mod_mailinglist:observe_backup_post_restore(Copy, C),
        z_db:q("create temp table mailinglist_scheduled (id int)", C),
        z_db:q("insert into mailinglist_scheduled values (1)", C),
        z_db:q("create temp table mailinglist_run (id serial, status text, error text,
                finished timestamptz, modified timestamptz)", C),
        z_db:q("insert into mailinglist_run (status) values ('scheduled'), ('preparing'),
                ('sending'), ('retrying'), ('completed'), ('failed')", C),
        Runs = fun() -> z_db:q1("select string_agg(status, ',' order by id) from mailinglist_run", C) end,
        ok = mod_mailinglist:observe_backup_post_restore(Same, C),
        ?assertEqual(1, z_db:q1("select count(*) from mailinglist_scheduled", C)),
        ?assertEqual(<<"scheduled,preparing,sending,retrying,completed,failed">>, Runs()),
        ok = mod_mailinglist:observe_backup_post_restore(Copy, C),
        ?assertEqual(0, z_db:q1("select count(*) from mailinglist_scheduled", C)),
        ?assertEqual(<<"cancelled,interrupted,interrupted,interrupted,completed,failed">>, Runs()),
        {rollback, checked}
    end, Context),
    ?assertEqual({rollback, checked}, Result).
