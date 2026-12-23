%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Preview, apply and undo the latest scoring revision of a survey.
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

-module(survey_regrade).

-export([has_revision/2, preview/3, confirm/4, confirm/5]).

-include_lib("zotonic_core/include/zotonic.hrl").

-type operation() :: recalculate | undo.
-define(SETTINGS, [<<"max_points">>, <<"pass_percentage">>]).
-define(SCORING, [<<"points">>, <<"answers">> | ?SETTINGS]).

-spec has_revision(Id, Context) -> boolean() when
    Id :: m_rsc:resource_id() | undefined, Context :: z:context().
has_revision(Id, Context) ->
    allowed(Id, Context) andalso z_db:q1("
        select exists(
            select 1
            from survey_score_revision r
                 join survey_answers a
                 on a.id = r.answer_id
            where a.survey_id = $1)",
        [Id], Context).

allowed(Id, Context) ->
    is_integer(Id) andalso z_acl:rsc_editable(Id, Context)
        andalso z_acl:is_allowed(use, mod_survey, Context).

%% @doc Only aggregate counts and a digest leave the server.
-spec preview(Id, Operation, Context) -> {ok, map()} | {error, atom()} when
    Id :: m_rsc:resource_id(), Operation :: operation(), Context :: z:context().
preview(Id, Operation, Context) ->
    case allowed(Id, Context) of
        true ->
            {ok, Survey} = m_rsc:get_raw(Id, Context),
            case plan(Id, Survey, Operation, false, Context) of
                {ok, Summary, _} -> {ok, Summary};
                {error, _} = Error -> Error
            end;
        false ->
            {error, eacces}
    end.

%% @doc Serialize with survey edits and submissions, then verify the exact
%% preview again before writing any rows. No submission hooks or mail.
-spec confirm(Id, Operation, Token, Context) -> ok | {error, term()} | {rollback, term()} when
    Id :: m_rsc:resource_id(), Operation :: operation(), Token :: binary(), Context :: z:context().
confirm(Id, Operation, Token, Context) ->
    case confirm(Id, Operation, Token, fun(_, _) -> ok end, Context) of
        {ok, _} -> ok;
        Error -> Error
    end.

%% @doc Report provisional progress while writing. Only the transaction's
%% successful return signals completion, including for a one-row operation.
-spec confirm(Id, Operation, Token, Progress, Context) ->
    {ok, map()} | {error, term()} | {rollback, term()} when
    Id :: m_rsc:resource_id(),
    Operation :: operation(),
    Token :: binary(),
    Progress :: fun((pos_integer(), pos_integer()) -> term()),
    Context :: z:context().
confirm(Id, Operation, Token, Progress, Context) ->
    case allowed(Id, Context) of
        true ->
            z_db:transaction(fun(C) ->
                {ok, Survey} = m_rsc:get_raw_lock(Id, C),
                case plan(Id, Survey, Operation, true, C) of
                    {ok, #{token := Token, changed := Changed, total := Total} = Summary, Changes}
                            when Changed > 0 ->
                        %% Discard the previous batch, including revisions for rows
                        %% which no longer change. Undo consumes the same batch.
                        _ = z_db:q("
                            delete from survey_score_revision r using survey_answers a
                            where r.answer_id = a.id
                              and a.survey_id = $1", [Id], C),
                        save_changes(Changes, Operation, Progress, Total, C),
                        {ok, Summary};
                    {error, _} = Error ->
                        Error;
                    _ ->
                        {error, stale}
                end
            end, Context);
        false ->
            {error, eacces}
    end.

%% Send the first count immediately, then at most ten updates per second.
%% Keep the last step for the commit, which can still fail.
save_changes(Changes, Operation, Progress, Total, Context) ->
    lists:foldl(
        fun(Change, {Done, Next}) ->
            save(Operation, Change, Context),
            N = Done + 1,
            Now = erlang:monotonic_time(millisecond),
            case N < Total andalso Now >= Next of
                true ->
                    Progress(N, Total),
                    {N, Now + 100};
                false ->
                    {N, Next}
            end
        end,
        {0, erlang:monotonic_time(millisecond)},
        Changes).

plan(Id, Survey, Operation, Lock, Context) ->
    Rules = survey_test_results:rules(maps:get(<<"blocks">>, Survey, []),
                                     maps:get(<<"survey_test_percentage">>, Survey, undefined)),
    Join = case Operation of recalculate -> "left join"; undo -> "join" end,
    Suffix = case Lock of true -> " for update of a"; false -> "" end,
    Rows = z_db:q("
        select a.id, a.modified, a.points, a.props, a.language, r.previous
        from survey_answers a " ++ Join ++ " survey_score_revision r on r.answer_id = a.id
        where a.survey_id = $1
        order by a.id" ++ Suffix, [Id], Context),
    Changes = [ change(Operation, Row, Rules, Context) || Row <- Rows ],
    case lists:member(conflict, Changes) of
        true ->
            {error, edited};
        false ->
            #{max_points := Max, pass_percentage := Pass} = Rules,
            Summary = #{
                token => digest({Id, Operation, Rules, [ digest(Row) || Row <- Rows ]}),
                total => length(Rows), changed => 0,
                max_points => Max, pass_percentage => Pass,
                is_graded => Max > 0 andalso is_integer(Pass),
                higher => 0, lower => 0, same => 0, graded => 0, ungraded => 0,
                passed => 0, failed => 0
            },
            {ok, lists:foldl(fun summarize/2, Summary, Changes), Changes}
    end.

change(Operation, {Id, Modified, Points, Props0, Language, Previous}, Rules, Context) ->
    Props = case Props0 of
        M when is_map(M) -> M;
        undefined -> #{};
        L when is_list(L) -> maps:from_list([{z_convert:to_binary(K), V} || {K, V} <- L])
    end,
    Old = (maps:with(?SETTINGS, Props))#{
        <<"points">> => Points,
        <<"answers">> => case maps:get(<<"answers">>, Props, []) of
            <<>> -> [];
            Answers0 -> Answers0
        end
    },
    case Operation of
        recalculate ->
            New = survey_test_results:submission(Rules, maps:get(<<"answers">>, Old),
                grading_context(Language, Context)),
            {Id, Modified, Props, Old, New};
        undo ->
            {Guard, Settings, Annotations} = Previous,
            case digest({Modified, Old}) of
                Guard ->
                    Answers = lists:zipwith(fun restore/2, maps:get(<<"answers">>, Old), Annotations),
                    {Id, Modified, Props, Old, Settings#{<<"answers">> => Answers}};
                _ ->
                    conflict
            end
    end.

%% Matching options can have identical labels in only one translation.
%% Keep the editor's language out of the fallback chain, also for legacy rows.
grading_context(Language, Context) ->
    case z_language:to_language_atom(Language) of
        {ok, Lang} -> Context#context{language = [Lang]};
        {error, _} -> Context#context{language = [z_language:default_language(Context)]}
    end.

%% Store only scoring metadata. Bind it to the exact answers we graded so an
%% undo cannot overwrite subsequent answers or apply annotations out of order.
save(recalculate, {_, _, _, Same, Same}, _Context) ->
    ok;
save(Operation, {Id, Modified, Props, Old, New}, Context) ->
    case Operation of
        recalculate ->
            Annotations = [
                [ P || {K, _} = P <- A, K =:= points orelse K =:= answer_points ]
                || {_, A} <- maps:get(<<"answers">>, Old)
            ],
            Previous = {digest({Modified, New}), maps:remove(<<"answers">>, Old), Annotations},
            1 = z_db:q("
                insert into survey_score_revision (answer_id, previous, modifier_id)
                values ($1, $2, $3)",
                [Id, ?DB_PROPS(Previous), z_acl:user(Context)], Context);
        undo ->
            ok
    end,
    Updated = maps:merge(maps:without(?SCORING, Props), maps:remove(<<"points">>, New)),
    1 = z_db:q("update survey_answers
                set points = $2,
                    props = $3
                where id = $1",
               [Id, maps:get(<<"points">>, New), ?DB_PROPS(Updated)], Context).

restore({Name, A}, Annotations) ->
    {Name, Annotations ++ proplists:delete(points, proplists:delete(answer_points, A))}.

digest(Value) ->
    binary:encode_hex(crypto:hash(sha256, term_to_binary(Value, [deterministic]))).

summarize({_, _, _, Old, New}, Acc) ->
    Before = score(Old, Acc),
    After = score(New, Acc),
    Acc1 = case Old =:= New of
        true -> Acc;
        false -> increment(changed, Acc)
    end,
    Acc2 = increment(direction(Before, After), Acc1),
    case {Before, After} of
        {#{<<"is_passed">> := true}, #{<<"is_passed">> := false}} -> increment(failed, Acc2);
        {#{<<"is_passed">> := false}, #{<<"is_passed">> := true}} -> increment(passed, Acc2);
        _ -> Acc2
    end.

score(Row, #{max_points := Max, pass_percentage := Pass}) ->
    survey_test_results:score(
        maps:get(<<"points">>, Row),
        maps:get(<<"max_points">>, Row, Max),
        maps:get(<<"pass_percentage">>, Row, Pass)).

direction(undefined, undefined) -> same;
direction(undefined, _) -> graded;
direction(_, undefined) -> ungraded;
direction(#{<<"percentage">> := A}, #{<<"percentage">> := B}) when A < B -> higher;
direction(#{<<"percentage">> := A}, #{<<"percentage">> := B}) when A > B -> lower;
direction(_, _) -> same.

increment(Key, Counts) ->
    Counts#{Key := maps:get(Key, Counts) + 1}.
