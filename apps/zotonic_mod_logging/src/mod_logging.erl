%% @author Arjan Scherpenisse <arjan@scherpenisse.net>
%% @copyright 2010-2026 Arjan Scherpenisse
%% @doc Simple database logging.
%% @end

%% Copyright 2010-2026 Arjan Scherpenisse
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

-module(mod_logging).
-moduledoc(#{
    zotonic_keywords => ["reference", "operator", "module", "logging_and_monitoring", "monitor"]
}).
-moduledoc("
Logs messages to the database and adds log views to the admin.

During site maintenance, the logging worker skips incoming log messages for
the site. Check the server logs when diagnosing an interrupted transfer.


Logging messages to the database
--------------------------------

To persist a log message in the database, enable mod_logging in your Zotonic site. Then, in your code, send the
`#zlog{}` notification:


```erlang
-include_lib(\"zotonic_core/include/zotonic.hrl\").

some_function() ->
    %% do some things

    z_notifier:notify(
        #zlog{
            user_id = z_acl:user(Context),
            props=#log_email{
                severity = ?LOG_LEVEL_ERROR,
                message_nr = MsgId,
                mailer_status = bounce,
                mailer_host = z_convert:ip_to_list(Peer),
                envelop_to = BounceEmail,
                envelop_from = \"<>\",
                to_id = z_acl:user(Context),
                props = []
        }},
        Context
    );
```



E-mail log
----------

The e-mail log is a separate view, which lists which email messages have been sent to which recipients. Any mail that
gets sent gets logged here.

This module stores selected log events in the site database and provides admin views and APIs to inspect those logs, including e-mail delivery log entries.

Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_acl_is_allowed`: Allow access to log resources only for users with the required log-view permissions.
- `observe_admin_dashboard_attention`: Warn about elevated outgoing email failures.
- `observe_admin_menu`: Add log viewers and log configuration entries to the admin menu.
- `observe_search_query`: Provide module-specific search query handlers with ACL-aware filtering.
- `observe_tick_1h`: Delete expired log records during hourly maintenance.
- `observe_tick_1m`: Cleanup UI log de-duplication hashes and check the database pool health.
- `observe_tick_1s`: Fetch UI log messages from the circular buffer.

Content-Security-Policy Log
---------------------------

The `mod_logging` module observes incoming Content-Security-Policy violation reports sent by browsers to the `controller_csp_report`
controller, and logs them in the database with de-duplication based on the report content. Recent CSP violation reports can be viewed
in the admin interface.

The most recent CSP violation reports are kept in memory and can be retrieved via the `csp_reports/1` API function, which is used by the
admin interface to display recent CSP violations without needing to query the database.

Only the most recent 100 unique CSP violation reports are kept in memory to prevent unbounded growth in memory usage. When the limit is
exceeded, the oldest report is dropped. For each unique CSP violation, the number of occurrences and the most recent occurrence timestamp
are tracked, along with the original policy, the document URL, the source file and line number, and up to ten distinct report samples
when available.


UI Log
------

Browser-side UI errors can be posted to this module and are stored in the `log_ui`
table for later inspection in the admin.

To keep a sudden flood of client-side errors from overloading the site, incoming UI
events are first written to an in-memory ringbuffer with a fixed size. This means
the logging path stays bounded during overload: when the buffer fills up, older
buffered messages are overwritten instead of allowing unbounded growth in work or
memory usage.

To reduce noise, near-simultaneous duplicate UI errors are also dropped for a short
period. The duplicate detection key is based on the error `type`, `message`, `file`,
and `line`, specifically so that the same site problem reported by many different
users is coalesced into a single logged event even when user ids, user agents, or
other request-specific values differ.
").
-author("Arjan Scherpenisse <arjan@scherpenisse.net>").
-behaviour(gen_server).

-mod_title("Logging to the database").
-mod_description("Logs debug/info/warning messages into the site's database.").
-mod_prio(1000).
-mod_schema(2).
-mod_depends([ cron ]).
-mod_config([
        #{
            key => ui_log_disabled,
            type => boolean,
            default => false,
            description => "Disable the logging of errors in the browser UI. This is useful for performance reasons."
        }
    ]).

%% gen_server exports
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).
-export([start_link/1]).
-export([
    event/2,
    observe_acl_is_allowed/2,
    observe_search_query/2,
    pid_observe_tick_1s/3,
    pid_observe_tick_1m/3,
    observe_tick_1h/2,
    pid_observe_zlog/3,
    pid_observe_content_security_report/3,
    csp_reports/1,
    clear_csp_reports/1,
    observe_admin_menu/3,
    observe_admin_dashboard_attention/3,
    is_ui_ratelimit_check/1,
    is_log_client_allowed/1,
    is_log_client_session/1,
    is_log_client_active/1,
    log_ui_event/2,
    log_client_start/1,
    log_client_stop/1,
    log_client_ping/4,
    drain_ui_log/1,
    manage_schema/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").

-record(state, {
    site :: atom() | undefined,
    dedup :: map(),
    ui_dedup :: ets:tid(),
    ui_dedup_timestamp = 0 :: integer(),
    last_ui_event = 0 :: integer(),
    log_event_timestamp = 0 :: integer(),
    log_event_count = 0 :: integer(),
    log_client_id = undefined,
    log_client_topic = undefined,
    log_client_pong = 0,
    csp_reports = #{}
}).

-define(DEDUP_SECS, 600).
-define(UI_LOG_BUFFER_SIZE, 1000).
-define(UI_LOG_DRAIN_BATCH_SIZE, 100).
-define(UI_LOG_DEDUP_SECS, 5).

% Max number of published log events per second.
-define(LOG_EVENT_RATE, 20).
-define(LOG_CLIENT_TIMEOUT, 900).
-define(LOG_CLIENT_PONG_RECENT, 120).

%% interface functions

event(#postback{ message = {admin_log_csp_clear, _Args} }, Context) ->
    case z_acl:is_admin(Context) orelse z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            clear_csp_reports(Context),
            z_render:growl(?__("Cleared the CSP reports.", Context), Context);
        false ->
            z_render:growl(?__("You don't have permission to clear the CSP reports.", Context), Context)
    end.

observe_acl_is_allowed(#acl_is_allowed{
        action = subscribe,
        object = #acl_mqtt{
            topic = [ <<"model">>,<<"log">>,<<"event">>, <<"console">> ]
        }
    }, Context) ->
    is_log_client_allowed(Context);
observe_acl_is_allowed(#acl_is_allowed{
        action = subscribe,
        object = #acl_mqtt{
            topic = [ <<"model">>,<<"log_email">>,<<"event">>, <<"email_send_status">>, _MsgId ],
            is_wildcard = false
        }
    }, _Context) ->
    true;
observe_acl_is_allowed(_AclIsAllowed, _Context) ->
    undefined.

observe_search_query(#search_query{ name = <<"log">>, args = Args }, Context) ->
    case z_acl:is_allowed(use, mod_logging, Context) of
        true -> m_log:search_query(Args, Context);
        false -> []
    end;
observe_search_query(#search_query{ name = <<"log_email">>, args = Args }, Context) ->
    case z_acl:is_allowed(use, mod_logging, Context) of
        true -> m_log_email:search(Args, Context);
        false -> []
    end;
observe_search_query(#search_query{ name = <<"log_ui">>, args = Args }, Context) ->
    case z_acl:is_allowed(use, mod_logging, Context) of
        true -> m_log_ui:search_query(Args, Context);
        false -> []
    end;
observe_search_query(_Query, _Context) ->
    undefined.

pid_observe_zlog(Pid, #zlog{ user_id = LogUser, props = #log_message{ props = MsgProps } = Msg }, Context) ->
    case proplists:lookup(user_id, MsgProps) of
        {user_id, UserId} when LogUser =:= undefined ->
            gen_server:cast(Pid, {log, Msg#log_message{ user_id = UserId }});
        _ when LogUser =:= undefined ->
            gen_server:cast(Pid, {log, Msg#log_message{ user_id = z_acl:user(Context) }});
        _ ->
            gen_server:cast(Pid, {log, Msg})
    end;
pid_observe_zlog(Pid, #zlog{ props = #log_email{} = Msg }, _Context) ->
    gen_server:cast(Pid, {log, Msg});
pid_observe_zlog(_Pid, #zlog{}, _Context) ->
    undefined.

%% @doc Check the db_pool_health every minute
pid_observe_tick_1m(Pid, tick_1m, _Context) ->
    gen_server:cast(Pid, check_db_pool_health),
    gen_server:cast(Pid, log_client_check).

pid_observe_tick_1s(Pid, tick_1s, _Context) ->
    gen_server:cast(Pid, drain_ui_log).

observe_tick_1h(tick_1h, Context) ->
    m_log:periodic_cleanup(Context),
    m_log_email:periodic_cleanup(Context),
    m_log_ui:periodic_cleanup(Context).

pid_observe_content_security_report(Pid, #content_security_report{ type = <<"csp-violation">>, url = Url, body = Report, user_agent = UA }, Context) ->
    BlockedUrl = sanitize_uri(trim(maps:get(<<"blockedURL">>, Report, <<>>))),
    EffectiveDirective = trim(maps:get(<<"effectiveDirective">>, Report, <<>>)),
    OriginalPolicy = trim(maps:get(<<"originalPolicy">>, Report, <<>>)),
    Sample = trim(maps:get(<<"sample">>, Report, <<>>)),
    DocumentUrl = sanitize_uri(trim(maps:get(<<"documentURL">>, Report, <<>>))),
    SourceFile = case trim(maps:get(<<"sourceFile">>, Report, <<>>)) of
        <<>> -> DocumentUrl;
        SF -> SF
    end,
    LineNumber = maps:get(<<"lineNumber">>, Report, 0),
    ColumnNumber = maps:get(<<"columnNumber">>, Report, 0),
    {LineNumber1, ColumnNumber1} = linecol(LineNumber, ColumnNumber),
    case is_valid_site_url(DocumentUrl, Context) of
        true ->
            if
                is_integer(LineNumber1), is_integer(ColumnNumber1),
                size(EffectiveDirective) > 0 ->
                    CspReport = #{
                        effective_directive => EffectiveDirective,
                        blocked_url => BlockedUrl,
                        original_policy => OriginalPolicy,
                        sample => Sample,
                        reporting_url => trim(Url),
                        document_url => DocumentUrl,
                        source_file => SourceFile,
                        line_number => LineNumber1,
                        column_number => ColumnNumber1,
                        user_agent => trim(UA)
                    },
                    ?LOG_INFO(CspReport#{
                        in => zotonic_mod_logging,
                        text => <<"Received CSP violation report">>,
                        result => error,
                        reason => csp_violation
                    }),
                    gen_server:call(Pid, {csp_report, CspReport}, infinity);
                true ->
                    ok
            end;
        false ->
            ok
    end.

-define(MAX_REPORT_STRING_LENGTH, 300).

trim(S) when size(S) > ?MAX_REPORT_STRING_LENGTH ->
    S1 = z_string:sanitize_utf8(S),
    z_string:trim(S1, ?MAX_REPORT_STRING_LENGTH);
trim(Url) when is_binary(Url) -> z_string:sanitize_utf8(Url);
trim(_) -> <<>>.

linecol(undefined, _) -> {0,0};
linecol(0, _) -> {0,0};
linecol(Line, undefined) -> {Line, 0};
linecol(Line, Col) -> {Line, Col}.

sanitize_uri(<<>>) -> <<>>;
sanitize_uri(<<"http://", _/binary>> = Url) -> z_html:sanitize_uri(Url);
sanitize_uri(<<"https://", _/binary>> = Url) -> z_html:sanitize_uri(Url);
sanitize_uri(_Url) -> <<>>.

is_valid_site_url(<<"http://", _/binary>> = Url, Context) -> z_context:is_site_url(Url, Context);
is_valid_site_url(<<"https://", _/binary>> = Url, Context) -> z_context:is_site_url(Url, Context);
is_valid_site_url(_, _Context) -> false.

%% @doc Return the recent list of CSP reports.
-spec csp_reports(Context) -> {ok, Reports} when
    Context :: z:context(),
    Reports :: list(map()).
csp_reports(Context) ->
    case z_module_manager:whereis(?MODULE, Context) of
        {ok, Pid} -> gen_server:call(Pid, csp_reports);
        {error, _} -> {error, ignored}
    end.

%% @doc Clear the CSP reports
-spec clear_csp_reports(Context) -> ok | {error, ignored} when
    Context :: z:context().
clear_csp_reports(Context) ->
    case z_module_manager:whereis(?MODULE, Context) of
        {ok, Pid} -> gen_server:call(Pid, clear_csp_reports);
        {error, _} -> {error, ignored}
    end.

-spec observe_admin_dashboard_attention(#admin_dashboard_attention{}, list(), z:context()) -> list().
observe_admin_dashboard_attention(#admin_dashboard_attention{}, Acc, Context) ->
    case m_log_email:delivery_alert(Context) of
        0 -> Acc;
        Count ->
            [#{sort => 50, group => failed,
               title => ?__("Email delivery problems in the last hour", Context),
               count => Count, dispatch => admin_log_email,
               args => [{status, delivery_issues}, {severity, 4}]} | Acc]
    end.

observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
     #menu_item{id=admin_log_group,
                parent=admin_system,
                sort=100,
                label=?__("Logs", Context)},
     #menu_item{id=admin_log,
                parent=admin_log_group,
                label=?__("Message Log", Context),
                url={admin_log},
                visiblecheck={acl, use, mod_logging}},
     #menu_item{id=admin_log_email,
                parent=admin_log_group,
                label=?__("Email log", Context),
                url={admin_log_email},
                visiblecheck={acl, use, mod_logging}},
     #menu_item{id=admin_log_csp,
                parent=admin_log_group,
                label=?__("Content-Security log", Context),
                url={admin_log_csp},
                visiblecheck={acl, use, mod_logging}},
     #menu_item{id=admin_log_ui,
                parent=admin_log_group,
                label=?__("User interface log", Context),
                url={admin_log_ui},
                visiblecheck={acl, use, mod_logging}}
     |Acc].

drain_ui_log(Context) ->
    case z_module_manager:whereis(?MODULE, Context) of
        {ok, Pid} -> gen_server:cast(Pid, drain_ui_log);
        {error, _} -> {error, ignored}
    end.

manage_schema(_, Context) ->
    m_log:install(Context),
    m_log_email:install(Context),
    m_log_ui:install(Context),
    ok.

%% @doc Return true if ok to insert an UI log entry (max 1 per second)
-spec is_ui_ratelimit_check(z:context()) -> boolean().
is_ui_ratelimit_check(Context) ->
    case m_config:get_boolean(mod_logging, ui_log_disabled, Context) of
        true ->
            false;
        false ->
            case z_module_manager:whereis(?MODULE, Context) of
                {ok, Pid} ->
                    gen_server:call(Pid, is_ui_ratelimit_check);
                {error, _} ->
                    % Edge case - can happen when (re)starting or shutting down.
                    false
            end
    end.

-spec log_ui_event(map(), z:context()) -> ok | {error, ignored}.
log_ui_event(Event, Context) ->
    case z_module_manager:whereis(?MODULE, Context) of
        {ok, Pid} ->
            UserId = z_acl:user(Context),
            Peer = m_req:get(peer, Context),
            gen_server:call(Pid, {log_ui_event, Event, UserId, Peer});
        {error, _} ->
            {error, ignored}
    end.

%% @doc Subscribe to event logs. The user subscribing must be an admin, or the
%% environment must be development.
-spec log_client_start(Context) -> ok | {error, eacces | no_client} when
    Context :: z:context().
log_client_start(#context{ client_id = undefined }) ->
    {error, no_client};
log_client_start(#context{ client_topic = undefined }) ->
    {error, no_client};
log_client_start(Context) ->
    case is_log_client_allowed(Context) of
        true ->
            ClientId = Context#context.client_id,
            ClientTopic = Context#context.client_topic,
            {ok, Pid} = z_module_manager:whereis(mod_logging, Context),
            ok = gen_server:call(Pid, {log_client_start, ClientId, ClientTopic}),
            ?LOG_INFO(#{
                in => zotonic_mod_logging,
                text => <<"Enabled logging to client console log">>,
                result => ok
            }),
            ok;
        false ->
            {error, eacces}
    end.

%% @doc Unsubscribe from event logs. The user unsubscribing must be an admin, or the
%% environment must be development.
-spec log_client_stop(Context) -> ok | {error, eacces} when
    Context :: z:context().
log_client_stop(Context) ->
    case is_log_client_allowed(Context) of
        true ->
            {ok, Pid} = z_module_manager:whereis(mod_logging, Context),
            ?LOG_INFO(#{
                in => zotonic_mod_logging,
                text => <<"Disabled logging to client console log">>,
                result => ok
            }),
            gen_server:cast(Pid, log_client_stop);
        false ->
            {error, eacces}
    end.

%% @doc Check if the client is allowed to subscribe to the erlang console log.
%% Only the admin or a development site is allowed to subscribe.
-spec is_log_client_allowed(Context) -> boolean() when
    Context :: z:context().
is_log_client_allowed(Context) ->
    case z_acl:user(Context) of
        ?ACL_ADMIN_USER_ID -> true;
        _ ->
            ZotonicEnv = z_config:get(environment),
            SiteEnv = m_site:environment(Context),
            SiteEnv =:= development andalso ZotonicEnv =:= development
    end.

%% @doc Check if this session (clientId) is receiving the logs.
-spec is_log_client_session(Context) -> boolean() when
    Context :: z:context().
is_log_client_session(Context) ->
    case z_context:client_id(Context) of
        {ok, ClientId} ->
            case z_module_manager:whereis(mod_logging, Context) of
                {ok, Pid} ->
                    {ok, #{
                        log_client_id := LogClientId
                    }} = gen_server:call(Pid, log_client_status),
                    ClientId =:= LogClientId;
                {error, _} ->
                    false
            end;
        {error, _} ->
            false
    end.

%% @doc Check if any session (clientId) is receiving the logs.
-spec is_log_client_active(Context) -> boolean() when
    Context :: z:context().
is_log_client_active(Context) ->
    case z_module_manager:whereis(mod_logging, Context) of
        {ok, Pid} ->
            {ok, #{
                log_client_id := ClientId,
                is_pong_recent := IsRecent
            }} = gen_server:call(Pid, log_client_status),
            is_binary(ClientId) andalso IsRecent;
        {error, _} ->
            false
    end.

%%====================================================================
%% API
%%====================================================================

-spec start_link(list()) -> {ok, pid()} | ignore | {error, term()}.
%% @doc Starts the server
start_link(Args) when is_list(Args) ->
    gen_server:start_link(?MODULE, Args, []).

%%====================================================================
%% gen_server callbacks
%%====================================================================

-spec init(term()) -> {ok, term()} | {ok, term(), timeout() | hibernate} | ignore | {stop, term()}.
%% @doc Initiates the server.
init(Args) ->
    {context, Context} = proplists:lookup(context, Args),
    Context1 = z_acl:sudo(z_context:new(Context)),
    Site = z_context:site(Context1),
    UiDedup = ets:new(?MODULE, [ set, private ]),
    z_context:logger_md(Context1),
    ok = ensure_ui_log_ringbuffer(Site),
    case m_site:environment(Context1) of
        development -> z_logging_logger_handler:install(Site, self());
        _ -> ok
    end,
    {ok, #state{ site = Site, dedup = #{}, ui_dedup = UiDedup }}.

%% @doc Handling call messages
handle_call(is_ui_ratelimit_check, _From, #state{ last_ui_event = LastUI } = State ) ->
    Now = z_datetime:timestamp(),
    {reply, Now > LastUI, State#state{ last_ui_event = Now }};

handle_call({log_ui_event, Event, UserId, Peer}, _From, State) ->
    {Reply, State1} = maybe_log_ui_event(Event, UserId, Peer, State),
    {reply, Reply, State1};
handle_call({log_client_start, ClientId, ClientTopic}, _From, #state{ site = Site } = State) ->
    z_logging_logger_handler:install(Site, self()),
    State1 = State#state{
        log_client_id = ClientId,
        log_client_topic = ClientTopic,
        log_client_pong = z_datetime:timestamp()
    },
    {reply, ok, State1};
handle_call(log_client_status, _From, State) ->
    Now = z_datetime:timestamp(),
    Status = #{
        log_client_id => State#state.log_client_id,
        log_client_topic => State#state.log_client_topic,
        log_client_pong => State#state.log_client_pong,
        is_pong_recent => (Now - State#state.log_client_pong) < ?LOG_CLIENT_PONG_RECENT
    },
    {reply, {ok, Status}, State};
handle_call({csp_report, Report}, _From, State) ->
    State1 = log_csp_report(Report, State),
    {reply, ok, State1};
handle_call(csp_reports, _From, #state{ csp_reports = Rs } = State) ->
    Rs1 = lists:map(
        fun({{EffectiveDirective, BlockedUrl}, R}) ->
            {maps:get(timestamp, R), R#{
                effective_directive => EffectiveDirective,
                blocked_url => BlockedUrl,
                date => z_datetime:timestamp_to_datetime(maps:get(timestamp, R)),
                source => lists:map(
                    fun({File, Line, Col}) ->
                        #{ file => File, line => Line, column => Col }
                    end,
                    maps:get(source, R, []))
            }}
        end,
        maps:to_list(Rs)),
    Rs2 = lists:reverse(lists:sort(Rs1)),
    Rs3 = [ R || {_, R} <- Rs2 ],
    {reply, {ok, Rs3}, State};
handle_call(clear_csp_reports, _From, State) ->
    {reply, ok, State#state{ csp_reports = #{} }};
handle_call(Message, _From, State) ->
    {stop, {unknown_call, Message}, State}.

handle_cast({log, #log_message{} = Log}, State) ->
    z_maintenance:run(logging, fun() -> handle_simple_log(Log, State) end, State#state.site),
    {noreply, State};
handle_cast({log, OtherLog}, State) ->
    z_maintenance:run(logging, fun() -> handle_other_log(OtherLog, State) end, State#state.site),
    {noreply, State};

handle_cast(check_db_pool_health, #state{ site = Site, dedup = Dedup } = State) ->
    Dedup1 = check_db_pool_health(Dedup, Site),
    {noreply, State#state{ dedup = Dedup1 }};

handle_cast(log_client_stop, State) ->
    State1 = State#state{
        log_client_id = undefined,
        log_client_topic = undefined
    },
    {noreply, State1};
handle_cast(log_client_check, #state{ log_client_id = undefined } = State) ->
    {noreply, State};
handle_cast(log_client_check, #state{ log_client_pong = LastPong } = State) ->
    Now = z_datetime:timestamp(),
    State1 = if
        LastPong + ?LOG_CLIENT_TIMEOUT < Now ->
            State#state{ log_client_id = undefined, log_client_topic = undefined };
        true ->
            Context = z_acl:sudo(z_context:new(State#state.site)),
            ClientId = State#state.log_client_id,
            ClientTopic = State#state.log_client_topic,
            z_sidejob:start(?MODULE, log_client_ping, [ ClientId, ClientTopic, self() ], Context),
            State
    end,
    {noreply, State1};
handle_cast({log_client_pong, PongClientId, true}, #state{ log_client_id = ClientId } = State) when PongClientId =:= ClientId ->
    {noreply, State#state{ log_client_pong = z_datetime:timestamp() }};
handle_cast({log_client_pong, PongClientId, false}, #state{ log_client_id = ClientId } = State) when PongClientId =:= ClientId ->
    {noreply, State#state{ log_client_id = undefined, log_client_topic = undefined }};
handle_cast({log_client_pong, _, _}, State) ->
    {noreply, State};

handle_cast(drain_ui_log, #state{ site = Site } = State) ->
    {_Count, State1} = do_drain_ui_log(Site, State),
    drop_pending_drain_ui_log_messages(),
    {noreply, State1};

handle_cast(Message, State) ->
    % Trap unknown casts
    {stop, {unknown_cast, Message}, State}.

-spec handle_info(term(), term()) -> {noreply, term()} | {noreply, term(), timeout() | hibernate} | {stop, term(), term()}.
handle_info(drain_ui_log, #state{ site = Site } = State) ->
    % Handle drain_ui_log messages delivered as plain info messages (e.g. sent
    % before the process was ready to receive casts, or via erlang:send/2).
    {_Count, State1} = do_drain_ui_log(Site, State),
    drop_pending_drain_ui_log_messages(),
    {noreply, State1};
handle_info({logger, Data}, #state{ site = Site, log_client_topic = ClientTopic } = State) ->
    Context = z_acl:sudo(z_context:new(Site)),
    case log_event_ratelimit(State) of
        {true, State1} ->
            ZotonicEnv = z_config:get(environment),
            SiteEnv = m_site:environment(Context),
            if
                ZotonicEnv =:= development andalso SiteEnv =:= development ->
                    z_mqtt:publish(<<"model/log/event/console">>, Data, Context);
                ClientTopic =/= undefined ->
                    z_mqtt:publish(
                        ClientTopic ++ [ <<"model">>, <<"console">>, <<"post">>, <<"log">> ],
                        Data, Context);
                true ->
                    ok
            end,
            {noreply, State1};
        {false, State1} ->
            {noreply, State1}
    end;
handle_info(_Info, State) ->
    {noreply, State}.

-spec terminate(term(), term()) -> ok.
%% @doc This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any necessary
%% cleaning up. When it returns, the gen_server terminates with Reason.
%% The return value is ignored.
terminate(_Reason, #state{ site = Site }) ->
    _ = ringbuffer:delete(ui_log_ringbuffer(Site)),
    ok.


-spec code_change(term(), term(), term()) -> {ok, term()}.
%% @doc Convert process state when code is changed
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.


%%====================================================================
%% support functions
%%====================================================================

%% @doc Log a CSP report, with de-duplication based on the report content.
log_csp_report(Report, #state{ csp_reports = Reports } = State) ->
    #{
        effective_directive := EffectiveDirective,
        blocked_url := BlockedUrl,
        original_policy := OriginalPolicy,
        sample := Sample,
        reporting_url := ReportingUrl,
        document_url := DocumentUrl,
        source_file := SourceFile,
        line_number := LineNumber,
        column_number := ColumnNumber,
        user_agent := UA
    } = Report,
    CspKey = {EffectiveDirective, BlockedUrl},
    Reports1 = case maps:get(CspKey, Reports, undefined) of
        undefined ->
            Reports#{
                CspKey => #{
                    timestamp => z_datetime:timestamp(),
                    original_policy => OriginalPolicy,
                    document_url => DocumentUrl,
                    count => 1,
                    samples => add_csp_sample(Sample, []),
                    source => [ {SourceFile, LineNumber, ColumnNumber} ],
                    user_agent => [ UA ],
                    reporting_url => [ ReportingUrl ]
                }
            };
        #{
            count := Count,
            source := Sources,
            reporting_url := Urls,
            user_agent := UAs
        } = R ->
            S = {SourceFile, LineNumber, ColumnNumber},
            Sources1 = case lists:member(S, Sources) of
                true -> Sources;
                false -> [ S | lists:sublist(Sources, 9) ]
            end,
            UAs1 = case lists:member(UA, UAs) of
                true -> UAs;
                false -> [ UA | lists:sublist(UAs, 9) ]
            end,
            Urls1 = case lists:member(ReportingUrl, Urls) of
                true -> Urls;
                false -> [ ReportingUrl | lists:sublist(Urls, 9) ]
            end,
            Samples1 = add_csp_sample(Sample, maps:get(samples, R, [])),
            Reports#{
                CspKey => R#{
                    timestamp => z_datetime:timestamp(),
                    count => Count + 1,
                    original_policy => OriginalPolicy,
                    samples => Samples1,
                    source => Sources1,
                    reporting_url => Urls1,
                    user_agent => UAs1
                }
            }
    end,
    Reports2 = case maps:size(Reports1) of
        N when N > 100 ->
            % Drop the oldest report to prevent unbounded growth in memory usage.
            {OldestKey, _OldestTs} = maps:fold(
                fun
                    (Key, #{ timestamp := Ts }, undefined) ->
                        {Key, Ts};
                    (Key, #{ timestamp := Ts }, {_OldestKey, OldestTs}) when Ts < OldestTs ->
                        {Key, Ts};
                    (_Key, _R, Acc) ->
                        Acc
                end, undefined, Reports1),
            maps:remove(OldestKey, Reports1);
        _N ->
            Reports1
    end,
    State#state{ csp_reports = Reports2 }.

-spec add_csp_sample(binary(), [binary()]) -> [binary()].
add_csp_sample(<<>>, Samples) ->
    Samples;
add_csp_sample(Sample, Samples) ->
    case lists:member(Sample, Samples) of
        true -> Samples;
        false -> [ Sample | lists:sublist(Samples, 9) ]
    end.


%% @doc Check if the log client is still Active.
log_client_ping(ClientId, ClientTopic, Pid, Context) ->
    Topic = ClientTopic ++ [ <<"model">>, <<"console">>, <<"post">>, <<"ping">> ],
    case z_mqtt:call(Topic, <<"ping">>, Context) of
        {ok, <<"pong">>} ->
            gen_server:cast(Pid, {log_client_pong, ClientId, true});
        {error, _} ->
            % Retry in a minute
            ok
    end.

%% @doc Check if we are rate limiting publishing log events to MQTT. Simple limiting
%% of max number of messages in the current second window.
log_event_ratelimit(#state{ log_event_count = Count, log_event_timestamp = Tm } = State) ->
    Now = z_datetime:timestamp(),
    if
        Now =:= Tm, Count =< ?LOG_EVENT_RATE ->
            {true, State#state{ log_event_count = Count + 1 }};
        Now =:= Tm ->
            {false, State};
        true ->
            {true, State#state{ log_event_count = 1, log_event_timestamp = Now }}
    end.

ui_log_ringbuffer(Site) ->
    z_utils:name_for_site(ui_log_buffer, Site).

ensure_ui_log_ringbuffer(Site) ->
    Name = ui_log_ringbuffer(Site),
    case ringbuffer:whereis(Name) of
        undefined ->
            case ringbuffer:new(Name, ?UI_LOG_BUFFER_SIZE) of
                {ok, _Pid} -> ok;
                {error, {already_started, _Pid}} -> ok
            end;
        _Pid ->
            ok
    end.

do_drain_ui_log(Site, State) ->
    Context = z_acl:sudo(z_context:new(Site)),
    State1 = maybe_reset_ui_dedup(State),
    {do_drain_ui_log(ui_log_ringbuffer(Site), Context, ?UI_LOG_DRAIN_BATCH_SIZE, 0), State1}.

do_drain_ui_log(_Buffer, _Context, 0, Count) ->
    Count;
do_drain_ui_log(Buffer, Context, N, Count) ->
    case ringbuffer:read(Buffer) of
        {ok, {_Skipped, LogEvent}} ->
            _ = m_log_ui:insert_event(LogEvent, Context),
            do_drain_ui_log(Buffer, Context, N - 1, Count + 1);
        {error, empty} ->
            Count
    end.

maybe_log_ui_event(Event, UserId, Peer, State) ->
    State1 = maybe_reset_ui_dedup(State),
    IsDedupEmpty = ets:first(State1#state.ui_dedup) =:= '$end_of_table',
    LogEvent = #{
        event => Event,
        user_id => UserId,
        peer => Peer,
        timestamp => z_datetime:timestamp()
    },
    case is_ui_duplicate(Event, State1#state.ui_dedup) of
        true ->
            {ok, State1};
        false ->
            case ringbuffer:whereis(ui_log_ringbuffer(State1#state.site)) of
                undefined ->
                    {{error, ignored}, State1};
                _Pid ->
                    ok = ringbuffer:write(ui_log_ringbuffer(State1#state.site), LogEvent),
                    maybe_request_immediate_ui_log_drain(IsDedupEmpty, State1#state.site),
                    {ok, State1}
            end
    end.

maybe_reset_ui_dedup(#state{ ui_dedup = Tab, ui_dedup_timestamp = Ts } = State) ->
    Now = z_datetime:timestamp(),
    case Ts =:= 0 orelse Ts + ?UI_LOG_DEDUP_SECS =< Now of
        true ->
            ets:delete_all_objects(Tab),
            State#state{ ui_dedup_timestamp = Now };
        false ->
            State
    end.

is_ui_duplicate(Event, Tab) ->
    Key = ui_dedup_key(Event),
    case ets:member(Tab, Key) of
        true ->
            true;
        false ->
            true = ets:insert(Tab, {Key}),
            false
    end.

ui_dedup_key(Event) ->
    {
        maps:get(<<"type">>, Event, undefined),
        maps:get(<<"message">>, Event, undefined),
        maps:get(<<"file">>, Event, undefined),
        maps:get(<<"line">>, Event, undefined)
    }.

drop_pending_drain_ui_log_messages() ->
    receive
        {'$gen_cast', drain_ui_log} ->
            drop_pending_drain_ui_log_messages();
        drain_ui_log ->
            drop_pending_drain_ui_log_messages()
    after 0 ->
        ok
    end.

maybe_request_immediate_ui_log_drain(true, Site) ->
    Context = z_acl:sudo(z_context:new(Site)),
    case m_site:environment(Context) of
        development ->
            gen_server:cast(self(), drain_ui_log);
        _ ->
            ok
    end;
maybe_request_immediate_ui_log_drain(false, _Site) ->
    ok.

%% @private Check the health of the db pool. When usage is to high a warning will be
%% put in the log. The warning is deduplicated every hour.
check_db_pool_health(Dedup, Site) ->
    Dedup1 = case exometer:get_value([site, Site, db, pool_full], one) of
        {ok, [{one, FullCounts}]} when FullCounts > 0 ->
            case is_dup(pool_full, Dedup) of
                {true, D1} ->
                    D1;
                {false, D1} ->
                    ?LOG_WARNING(#{
                        in => zotonic_core,
                        text => <<"Database pool is busy, all connections used. Increase site.db_max_connections">>,
                        result => error,
                        reason => database_pool,
                        count => FullCounts,
                        site => Site
                    }),
                    D1
            end;
        {ok, _} ->
            Dedup;
        {error, not_found} ->
            Dedup
    end,
    case exometer:get_value([site, Site, db, pool_high_usage], one) of
        {ok, [{one, HighCounts}]} when HighCounts > 0 ->
            case is_dup(pool_high_usage, Dedup1) of
                {true, D2} ->
                    D2;
                {false, D2} ->
                    ?LOG_INFO(#{
                        in => zotonic_core,
                        text => <<"Database pool usage is high. Increase site.db_max_connections">>,
                        result => warning,
                        reason => database_pool,
                        count => HighCounts,
                        site => Site
                    }),
                    D2
            end;
        {ok, _} ->
            Dedup1;
        {error, not_found} ->
            Dedup1
    end.

is_dup(Event, Dup) ->
    Now = z_datetime:timestamp(),
    case maps:get(Event, Dup, undefined) of
        undefined ->
            {false, Dup#{ Event => Now }};
        T ->
            case T < Now - ?DEDUP_SECS of
                true ->
                    {false, Dup#{ Event => Now }};
                false ->
                    {true, Dup}
            end
    end.

handle_simple_log(#log_message{ user_id = UserId, type = Type, message = Msg, props = Props }, State) ->
    Context = z_acl:sudo(z_context:new(State#state.site)),
    Message = [
        {user_id, UserId},
        {type, Type},
        {message, Msg}
    ] ++ proplists:delete(user_id, Props),
    MsgUserProps = maybe_add_user_props(Message, Context),
    {ok, Id} = z_db:insert(log, MsgUserProps, Context),
    SeverityB = z_convert:to_binary(Type),
    LogTypeB = z_convert:to_binary( proplists:get_value(log_type, Props, log) ),
    PubMsg = #{
        type => publish,
        topic => [ <<"model">>, <<"logging">>, <<"event">>, LogTypeB, SeverityB ],
        payload => #{
            <<"log_id">> => Id,
            <<"user_id">> => UserId
        },
        qos => 0
    },
    z_mqtt:publish(PubMsg, Context),
    ok.

% All non #log_message{} logs are sent to their own log table. If the severity of the log entry is high enough then
% it is also sent to the main log.
handle_other_log(Record, State) ->
    Context = z_acl:sudo(z_context:new(State#state.site)),
    LogType = element(1, Record),
    Fields = record_to_proplist(Record),
    case z_db:table_exists(LogType, Context) of
        true ->
            {ok, Id} = z_db:insert(LogType, flatten(Fields), Context),
            maybe_mqtt_publish(LogType, Fields, Context),
            Log = record_to_log_message(Record, Fields, LogType, Id),
            Severity = proplists:get_value(severity, Fields),
            case Severity of
                ?LOG_LEVEL_FATAL ->
                    handle_simple_log(Log#log_message{type=fatal}, State);
                ?LOG_LEVEL_ERROR ->
                    handle_simple_log(Log#log_message{type=error}, State);
                _Other ->
                    nop
            end,
            ok;
        false ->
            Log = #log_message{
                message=z_convert:to_binary(proplists:get_value(message, Fields, LogType)),
                props=[ {log_type, LogType} | Fields ]
            },
            handle_simple_log(Log, State)
    end.

%% @doc For certain log types, also publish a message to MQTT with some of the log details. This allows
%% external monitoring of important events without needing to poll the database. Retained messages are
%% used so that the current status is available immediately upon subscription.
maybe_mqtt_publish(log_email, Fields, Context) ->
    MessageNr = proplists:get_value(message_nr, Fields),
    Severity = proplists:get_value(severity, Fields),
    MailerStatus = proplists:get_value(mailer_status, Fields),
    PubMsg = #{
        type => publish,
        topic => [ <<"model">>, <<"log_email">>, <<"event">>, <<"email_send_status">>, MessageNr ],
        payload => #{
            <<"message_nr">> => MessageNr,
            <<"severity">> => Severity,
            <<"mailer_status">> => MailerStatus
        },
        qos => 0,
        retain => true,
        properties => #{
            message_expiry_interval => 600
        }
    },
    z_mqtt:publish(PubMsg, Context);
maybe_mqtt_publish(_LogType, _Fields, _Context) ->
    ok.


flatten(Fields) ->
     lists:map( fun flatten_prop/1, Fields ).

flatten_prop({message_nr, MessageNr}) when is_binary(MessageNr) ->
    {message_nr, z_string:truncatechars(MessageNr, 32, <<>>)};
flatten_prop({envelop_from, undefined}) ->
    {envelop_from, <<>>};
flatten_prop({_, undefined} = Prop) ->
    Prop;
flatten_prop({_, V} = Prop) when is_binary(V); is_list(V); is_number(V); is_boolean(V); is_atom(V) ->
    Prop;
flatten_prop({_, {term, _}} = Prop) ->
    Prop;
flatten_prop({props, _} = Prop) ->
    Prop;
flatten_prop({K, {cat, T}}) when is_list(T); is_binary(T) ->
    {K, iolist_to_binary([ "cat:", T ])};
flatten_prop({K, V} = Prop) ->
    case is_date(V) of
        true -> Prop;
        false -> {K, z_convert:to_binary(V)}
    end.

is_date({{_, _, _}, {_, _, _}}) -> true;
is_date({Y, M, D}) when is_integer(Y); is_integer(M); is_integer(D) -> true;
is_date(_) -> false.

record_to_proplist(#log_email{} = Rec) ->
    lists:zip(record_info(fields, log_email), tl(tuple_to_list(Rec))).

record_to_log_message(#log_email{} = R, _Fields, LogType, Id) ->
    #log_message{
        message=iolist_to_binary(["SMTP: ",
                    z_convert:to_list(R#log_email.mailer_status), ": ", to_list(R#log_email.mailer_message), $\n,
                    "To: ", z_convert:to_list(R#log_email.envelop_to), opt_user(R#log_email.to_id), $\n,
                    "From: ", z_convert:to_list(R#log_email.envelop_from), opt_user(R#log_email.from_id)
                ]),
        props=[
            {log_type, LogType},
            {log_id, Id}
        ]
    }.

maybe_add_user_props(Props, Context) ->
    case proplists:get_value(user_id, Props) of
        undefined ->
            Props;
        UserId ->
            [
                {user_name_first, m_rsc:p_no_acl(UserId, name_first, Context)},
                {user_name_surname, m_rsc:p_no_acl(UserId, name_surname, Context)},
                {user_email_raw, m_rsc:p_no_acl(UserId, email_raw, Context)}
                | Props
            ]
    end.

to_list({error, timeout}) ->
    "timeout";
to_list(R) when is_tuple(R) ->
    io_lib:format("~p", [R]);
to_list(V) ->
    z_convert:to_list(V).

opt_user(undefined) -> [];
opt_user(Id) -> [" (", integer_to_list(Id), ")"].
