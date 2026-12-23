%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Check and optionally repair stored previews in resumable site-wide batches.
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

-module(z_media_preview_check).
-export([run/6, status/1]).

-include_lib("zotonic.hrl").

%% A single repair may download a video and run FFmpeg. Yield between small
%% batches so other site maintenance can run, and keep only counters in the task.
-define(BATCH_SIZE, 10).

-spec run(UserId, Mode, After, Last, Counts, Context) -> ok | {delay, pos_integer(), list()}
    when UserId :: m_rsc:resource_id(), Mode :: dry_run | repair,
         After :: non_neg_integer(), Last :: non_neg_integer(), Counts :: map(), Context :: z:context().
run(UserId, Mode, After, Last, Counts, Context) ->
    UserContext = z_acl:logon(UserId, Context),
    case z_acl:is_allowed(use, mod_admin_config, UserContext) of
        false ->
            ?LOG_WARNING(#{text => <<"Stored preview check stopped">>, in => zotonic_core,
                user_id => UserId, result => error, reason => eacces}),
            report(Mode, Counts, stopped, Context);
        true ->
            batch(UserId, Mode, After, Last, Counts, UserContext)
    end.

batch(UserId, Mode, After, Last, Counts, Context) ->
    %% Include missing posters even when no preview filename was ever recorded.
    Rows = z_db:q("select id from medium where id > $1 and id <= $2
        and (preview_filename <> '' or mime in ('video/mp4','text/html-video-embed','text/html-oembed'))
        order by id limit $3", [After, Last, ?BATCH_SIZE], Context),
    Totals = lists:foldl(fun({Id}, Acc) ->
        check(Id, Mode, increment(checked, Acc), Context)
    end, Counts, Rows),
    case length(Rows) of
        ?BATCH_SIZE ->
            {Cursor} = lists:last(Rows),
            report(Mode, Totals, running, Context),
            {delay, 1, [UserId, Mode, Cursor, Last, Totals]};
        _ ->
            ?LOG_NOTICE(#{text => <<"Stored preview check completed">>, in => zotonic_core,
                mode => Mode, counts => Totals}),
            report(Mode, Totals, completed, Context)
    end.

check(Id, Mode, Counts, Context) ->
    try
        case m_media:check_preview(Id, Context) of
            ok -> increment(valid, Counts);
            {ok, _} -> increment(skipped, Counts);
            {error, Reason} when Reason =:= no_preview; Reason =:= enoent;
                                 Reason =:= invalid_image; Reason =:= placeholder ->
                Key = case Reason of
                    no_preview -> missing;
                    enoent -> missing;
                    _ -> Reason
                end,
                handle_problem(Id, Mode, Reason, increment(Key, Counts), Context);
            {error, Reason} -> failed(Id, Reason, Counts)
        end
    catch
        Class:Error -> failed(Id, {Class, Error}, Counts)
    end.

handle_problem(Id, dry_run, Reason, Counts, _Context) ->
    ?LOG_NOTICE(#{text => <<"Stored preview needs repair">>, in => zotonic_core,
        rsc_id => Id, reason => Reason}),
    Counts;
handle_problem(Id, repair, _Reason, Counts, Context) ->
    %% Recheck before writing: another process may have replaced the preview.
    case m_media:ensure_preview(Id, Context) of
        {ok, repaired} ->
            ?LOG_INFO(#{text => <<"Stored preview repaired">>, in => zotonic_core, rsc_id => Id}),
            increment(repaired, Counts);
        {ok, unchanged} -> increment(skipped, Counts);
        {error, Reason} -> failed(Id, Reason, Counts)
    end.

failed(Id, Reason, Counts) ->
    ?LOG_WARNING(#{text => <<"Stored preview check or repair failed">>, in => zotonic_core,
        rsc_id => Id, result => error, reason => Reason}),
    increment(failed, Counts).

increment(Key, Counts) ->
    maps:update_with(Key, fun(N) -> N + 1 end, 1, Counts).

%% The durable task owns the cursor and counters. Keep a short-lived display
%% copy for the admin pages, including the result after the task is removed.
report(Mode, Counts, State, Context) ->
    z_depcache:set(?MODULE, Counts#{mode => Mode, state => State,
        updated => calendar:universal_time()}, ?DAY, Context).

-spec status(Context) -> map() | undefined when Context :: z:context().
status(Context) ->
    case z_depcache:get(?MODULE, Context) of
        {ok, Report} -> Report;
        undefined -> undefined
    end.
