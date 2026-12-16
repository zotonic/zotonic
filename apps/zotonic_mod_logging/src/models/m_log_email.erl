%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2011-2026 Marc Worrell
%% @doc Model for email log messages.
%% @end

%% Copyright 2011-2026 Marc Worrell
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

-module(m_log_email).
-moduledoc(#{
    zotonic_keywords => ["reference", "operator", "model", "logging_and_monitoring", "monitor"]
}).
-moduledoc("
Model for email log lookups used by logging/admin views.

The dashboard flags delivery problems over the last hour when at least
5 messages are affected and the rate reaches 20%, or at least 50 messages
are affected and the rate reaches 5%. The delivery_issues status filter
lists each affected message once, including pending retries.
").
-author("Marc Worrell <marc@worrell.nl>").

-export([
    m_get/3,

    email_status/2,
    delivery_alert/1,

    search/2,
    periodic_cleanup/1,
    install/1
]).

-include_lib("zotonic_core/include/zotonic.hrl").

m_get([<<"email_status">>, MessageId | Rest ], _MqttMsg, Context) ->
    case email_status(MessageId, Context) of
        {ok, Status} ->
            {ok, {Status, Rest}};
        {error, enoent} ->
            {error, enoent}
    end;
m_get(_Path, _MqttMsg, _Context) ->
    {error, unknown_path}.

%% @doc Get the latest mailer_status for a given message id.
-spec email_status(MessageId, Context) -> {ok, map()} | {error, enoent} when
    MessageId :: binary(),
    Context :: z:context().
email_status(MessageId, Context) ->
    case z_db:q_row("
            select severity, mailer_status
            from log_email
            where message_nr = $1
            order by id desc
            limit 1
        ", [MessageId], Context)
    of
        {Severity, MailerStatus} ->
            SeverityText = case Severity of
                0 -> <<"fatal">>;
                1 -> <<"error">>;
                2 -> <<"warning">>;
                3 -> <<"info">>;
                4 -> <<"debug">>
            end,
            {ok, #{
                <<"mailer_status">> => MailerStatus,
                <<"severity">> => Severity,
                <<"severity_text">> => SeverityText
            }};
        undefined ->
            {error, enoent}
    end.

%% Use the latest outcome per outgoing message. A successful retry clears an
%% earlier failure. Ignore inbound mail, local suppression and in-flight attempts.
-define(RECENT_OUTCOMES, "
    select distinct on (message_nr) id, mailer_status
    from log_email
    where created >= now() - interval '1 hour'
      and message_nr <> ''
      and (mailer_status in ('sent', 'relayed', 'bounce', 'failed', 'retry')
           or (mailer_status = 'error' and severity <= 1))
    order by message_nr, created desc, id desc").
-define(DELIVERY_ISSUE, "mailer_status in ('bounce', 'failed', 'retry', 'error')").

%% @doc Return the number of affected messages only when the failure rate is high.
-spec delivery_alert(z:context()) -> non_neg_integer().
delivery_alert(Context) ->
    case z_acl:is_allowed(use, mod_logging, Context) of
        false -> 0;
        true ->
            {Affected, Total} = z_db:q_row(
                "select count(*) filter (where " ?DELIVERY_ISSUE "), count(*)
                 from (" ?RECENT_OUTCOMES ") outcomes", [], Context),
            case (Affected >= 5 andalso Affected * 5 >= Total) orelse
                 (Affected >= 50 andalso Affected * 20 >= Total) of
                true -> Affected;
                false -> 0
            end
    end.

search(Query, Context) ->
    Terms = maps:get(<<"q">>, Query, []),
    {Where, Args} = lists:foldl(
        fun
            (#{ <<"term">> := F, <<"value">> := V }, Acc) ->
                map_search(F, V, Acc, Context);
            (_, Acc) ->
                Acc
        end,
        {[], []},
        Terms),
    #search_sql{
        select="*",
        from="log_email",
        where=lists:flatten(string:join(Where, " and ")),
        order="id desc",
        args=lists:reverse(Args),
        assoc=true
    }.

map_search(<<"severity">>, Status, {Ws,As}, _Context) ->
    case try z_convert:to_integer(Status)
    catch
        throw:CatchReason -> CatchReason;
        exit:CatchReason -> {'EXIT', CatchReason};
        error:CatchReason:CatchStack -> {'EXIT', {CatchReason, CatchStack}}
    end of
        StatusNr when is_integer(StatusNr) ->
            {As1,N} = arg(StatusNr, As),
            {[["severity <= $",N]|Ws], As1};
        _ ->
            {["severity <= 1"|Ws], As}
    end;
map_search(_, "", Acc, _Context) -> Acc;
map_search(_, <<>>, Acc, _Context) -> Acc;
map_search(_, undefined, Acc, _Context) -> Acc;
map_search(<<"status">>, <<"delivery_issues">>, {Ws, As}, _Context) ->
    Where = "id in (select id from (" ?RECENT_OUTCOMES ") outcomes where " ?DELIVERY_ISSUE ")",
    {[Where | Ws], As};
map_search(<<"status">>, Status, {Ws,As}, _Context) ->
    {As1,N} = arg(Status, As),
    {[["mailer_status = $",N]|Ws], As1};
map_search(<<"message_nr">>, MsgNr, {Ws,As}, _Context) ->
    {As1,N} = arg(z_convert:to_binary(MsgNr), As),
    {[["message_nr like ($",N," || '%')"]|Ws], As1};
map_search(<<"template">>, Tpl, {Ws,As}, _Context) ->
    {As1,N} = arg(Tpl, As),
    {[["message_template like ($",N," || '%')"]|Ws], As1};
map_search(<<"to">>, To, {Ws,As}, _Context) ->
    case z_utils:only_digits(To) of
        true ->
            {As1,N} = arg(list_to_integer(To), As),
            {[["to_id = $",N]|Ws], As1};
        false ->
            {As1,N} = arg(To, As),
            {[["envelop_to like ($",N," || '%')"]|Ws], As1}
    end;
map_search(<<"from">>, From, {Ws,As}, _Context) ->
    case z_utils:only_digits(From) of
        true ->
            {As1,N} = arg(z_convert:to_integer(From), As),
            {[["from_id = $",N]|Ws], As1};
        false ->
            {As1,N} = arg(z_convert:to_binary(From), As),
            {[["envelop_from like ($",N," || '%')"]|Ws], As1}
    end;
map_search(<<"content">>, RscId, {Ws,As}, Context) ->
    case m_rsc:rid(RscId, Context) of
        undefined ->
            {["content_id = -1"|Ws], As};
        Id ->
            {As1,N} = arg(Id, As),
            {[["content_id = $",N]|Ws], As1}
    end;
map_search(<<"other">>, RscId, {Ws,As}, Context) ->
    case m_rsc:rid(RscId, Context) of
        undefined -> {["other_id = -1"|Ws], As};
        Id ->
            {As1,N} = arg(Id, As),
            {[["other_id = $",N]|Ws], As1}
    end.


arg(V, As) ->
    As1 = [V|As],
    N = integer_to_list(length(As1)),
    {As1, N}.

%% @doc Periodic cleanup of max 10K items older than 3 months
periodic_cleanup(Context) ->
    z_db:q("
        delete from log_email
        where id in (
            select id
            from log_email
            where created < now() - interval '3 months'
            limit 10000
        )",
        Context,
        300000).

install(Context) ->
    case z_db:table_exists(log_email, Context) of
        true ->
            ok;
        false ->
            z_db:q("
                create table log_email (
                    id bigserial not null,
                    severity int not null default 1,
                    message_nr character varying(32),
                    mailer_status character varying(32),
                    mailer_message bytea,
                    mailer_host character varying(128),
                    envelop_to character varying(128) not null,
                    envelop_from character varying(128) not null,
                    to_id int,
                    from_id int,
                    content_id int,
                    other_id int,
                    message_template character varying(64),
                    props bytea,
                    created timestamp with time zone not null default now(),

                    constraint log_email_pkey primary key (id)
                )
            ", Context),
            Indices = [
                       {"log_email_severity", "severity, created"},
                       {"log_email_envelop_to", "envelop_to, created"},
                       {"log_email_to_id", "to_id, created"},
                       {"log_email_from_id", "from_id, created"},
                       {"log_email_content_id", "content_id, created"},
                       {"log_email_other_id", "other_id, created"},
                       {"log_email_created", "created"}
                      ],
            [ z_db:q("create index "++Name++" on log_email ("++Cols++")", Context) || {Name, Cols} <- Indices ]
    end.
