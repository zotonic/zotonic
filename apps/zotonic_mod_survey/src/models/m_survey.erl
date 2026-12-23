%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2026 Marc Worrell
%% @doc Model for accessing survey information.
%% @end

%% Copyright 2010-2026 Marc Worrell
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

-module(m_survey).
-moduledoc(#{
    zotonic_keywords => ["reference", "backend_developer", "model", "surveys", "forms", "query", "export"]
}).
-moduledoc("
Model for survey reporting and participant state, including results, totals, per-user answers, exports, and result handlers.

Available Model API Paths
-------------------------

| Method | Path pattern | Description |
| --- | --- | --- |
| `get` | `/results/+id/...` | Return prepared public result summary for survey `+id` when `survey_show_results` is enabled or caller may download results; otherwise `eacces`. |
| `get` | `/all_results/+list/...` | Return editable-only full result matrix for survey id `+list[1]`, sorted by column `+list[2]`, with captions row followed by answer rows. |
| `get` | `/all_results/+id/...` | Return editable-only full result matrix for survey `+id` (`[captions | answers]`) from stored submissions. |
| `get` | `/has_score_revision/+id/...` | Return whether an editor has a saved scoring revision for this survey. |
| `get` | `/list_results/+id/...` | Return editable-only list view of survey submissions for `+id` via `list_results/2`. |
| `get` | `/list_results_page/+id/+page/...` | Return editable-only page `+page` of the survey submissions for `+id`, as a search result for the pager. |
| `get` | `/has_points/+id/...` | Return if any submission of `+id` has points, editable-only. |
| `get` | `/is_results_public/+id/...` | Return if all visitors can see the aggregated results of `+id`. |
| `get` | `/get_result/+surveyid/+answerid/...` | Return one submission (`+answerid`) for survey `+surveyid`; requires `view_result` ACL when a row exists. The result includes `answers_edit` for form prefilling and `answered_blocks` for compact result views. Status metadata is included only when the survey is editable. |
| `get` | `/captions/+surveyid/...` | Return survey result/export captions for `+surveyid` from question block metadata. |
| `get` | `/totals/+surveyid/...` | Return editable-only aggregate totals/statistics for survey `+surveyid`. |
| `get` | `/results_count/+surveyid/...` | Return editable-only number of submissions for survey `+surveyid`. |
| `get` | `/did_survey/+surveyid/...` | Return whether the current user (or anonymous session id) already has a submission for survey `+surveyid`. |
| `get` | `/did_survey_answers/+surveyid/...` | Return current user/session submitted answers for survey `+surveyid` as `{question_name, answer}` pairs, or empty list when none. |
| `get` | `/did_survey_results/+surveyid/...` | Return full stored submission row for current user/session on survey `+surveyid` (or none). |
| `get` | `/did_survey_results_readable/+surveyid/...` | Return human-readable rendering of current user/session submission for survey `+surveyid` via `survey_answer_prep:readable_stored_result/3`. |
| `get` | `/is_allowed_results_download/+surveyid/...` | Return whether caller may export/download results for survey `+surveyid` (resource editable or notifier grant). |
| `get` | `/is_max_results_reached/+surveyid/...` | Return whether survey `+surveyid` reached its configured submission limit. |
| `get` | `/handlers/...` | Return registered survey handler modules from `#survey_get_handlers{}` notifier. |
| `get` | `/result_columns/+surveyid/+format/...` | Return extra export columns for `+surveyid` in `text`/`html` format (download-permission checked); returns `unknown_format` for other formats. |

`/+name` marks a variable path segment. A trailing `/...` means extra path segments are accepted for further lookups.
").
-author("Marc Worrell <marc@worrell.nl").

-behaviour(zotonic_model).

%% interface functions
-export([
    m_get/3,

    result_columns/3,

    is_persistent_id_needed/2,
    is_answers_editable/2,
    is_save_intermediate/2,
    is_allowed_results_download/2,

    get_handlers/1,
    insert_survey_submission/3,
    insert_survey_submission/5,
    replace_survey_submission/4,
    replace_editor_only_submission/4,
    survey_stats/2,
    survey_results/3,
    survey_results_prompts/3,
    survey_results_prompts/4,
    survey_results_sorted/3,
    prepare_results/2,

    survey_emails/2,
    is_max_results_reached/2,
    survey_results_count/2,

    is_answer_user/2,
    is_answer_user/3,
    answer_user/2,
    set_answer_user/4,
    set_answer_status/5,
    status_color/1,

    did_survey/2,
    find_answer_id/4,

    list_results/2,
    list_results_page/3,
    result_page_nr/3,
    single_result/3,
    single_result/4,
    delete_result/3,
    delete_result/4,
    delete_results/2,
    get_questions/2,

    rsc_merge/3
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_survey/include/survey.hrl").

%% Number of answers on a page of the results editor.
-define(RESULTS_PAGELEN, 50).

%% Keep in sync with the status note textarea maxlength.
-define(STATUS_NOTE_MAX_LENGTH, 64 * 1024).


%% @doc Fetch the value for the key from a model source
-spec m_get( list(), zotonic_model:opt_msg(), z:context() ) -> zotonic_model:return().
m_get([ <<"results">>, Id | Rest ], _Msg, Context) ->
    case m_rsc:rid(Id, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case is_allowed_results_download(RId, Context) of
                true ->
                    {ok, {prepare_results(RId, Context), Rest}};
                false ->
                    case is_results_public(RId, Context) of
                        true -> {ok, {prepare_public_results(RId, Context), Rest}};
                        false -> {error, eacces}
                    end
            end
    end;
m_get([ <<"is_results_public">>, Id | Rest ], _Msg, Context) ->
    {ok, {is_results_public(m_rsc:rid(Id, Context), Context), Rest}};
m_get([ <<"all_results">>, [Id, SortColumn] | Rest ], _Msg, Context) ->
    case m_rsc:rid(Id, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case z_acl:rsc_editable(RId, Context) of
                true ->
                    {Hs, Data} = survey_results_sorted(RId, SortColumn, Context),
                    {ok, {[Hs|Data], Rest}};
                false ->
                    {error, eacces}
            end
    end;
m_get([ <<"all_results">>, Id | Rest ], _Msg, Context) ->
    case m_rsc:rid(Id, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case z_acl:rsc_editable(RId, Context) of
                true ->
                    {Hs, Data} = survey_results(RId, true, Context),
                    {ok, {[Hs|Data], Rest}};
                false ->
                    {error, eacces}
            end
    end;
m_get([ <<"has_score_revision">>, Id | Rest ], _Msg, Context) ->
    {ok, {survey_regrade:has_revision(m_rsc:rid(Id, Context), Context), Rest}};
m_get([ <<"list_results">>, Id | Rest ], _Msg, Context) ->
    case m_rsc:rid(Id, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case z_acl:rsc_editable(RId, Context) of
                true ->
                    {ok, {list_results(RId, Context), Rest}};
                false ->
                    {error, eacces}
            end
    end;
m_get([ <<"list_results_page">>, Id, Page | Rest ], _Msg, Context) ->
    case m_rsc:rid(Id, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case z_acl:rsc_editable(RId, Context) of
                true ->
                    PageNr = try z_convert:to_integer(Page) catch _:_ -> 1 end,
                    {ok, {list_results_page(RId, PageNr, Context), Rest}};
                false ->
                    {error, eacces}
            end
    end;
m_get([ <<"has_points">>, Id | Rest ], _Msg, Context) ->
    case m_rsc:rid(Id, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case z_acl:rsc_editable(RId, Context) of
                true ->
                    HasPoints = z_db:q1("
                        select exists(
                            select 1
                            from survey_answers
                            where survey_id = $1
                              and points > 0)",
                        [RId],
                        Context),
                    {ok, {HasPoints, Rest}};
                false ->
                    {error, eacces}
            end
    end;
m_get([ <<"get_result">>, SurveyId, AnswerId | Rest ], _Msg, Context) ->
    case m_rsc:rid(SurveyId, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case single_result(RId, AnswerId, Context) of
                [] ->
                    {ok, {[], Rest}};
                Result ->
                    case z_acl:is_allowed(view_result, #acl_survey{id=RId, answer_id=AnswerId}, Context) of
                        true -> {ok, {prepare_result_view(Result), Rest}};
                        false -> {error, eacces}
                    end
            end
    end;
m_get([ <<"captions">>, SurveyId | Rest ], _Msg, Context) ->
    case m_rsc:rid(SurveyId, Context) of
        undefined ->
            {error, enoent};
        RId ->
            {ok, {survey_captions(RId, Context), Rest}}
    end;
m_get([ <<"totals">>, SurveyId | Rest ], _Msg, Context) ->
    case m_rsc:rid(SurveyId, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case z_acl:rsc_editable(RId, Context) of
                true ->
                    {ok, {survey_totals(RId, Context), Rest}};
                false ->
                    {error, eacces}
            end
    end;
m_get([ <<"results_count">>, SurveyId | Rest ], _Msg, Context) ->
    case m_rsc:rid(SurveyId, Context) of
        undefined ->
            {error, enoent};
        RId ->
            case z_acl:rsc_editable(RId, Context) of
                true ->
                    {ok, {survey_results_count(RId, Context), Rest}};
                false ->
                    {error, eacces}
            end
    end;
m_get([ <<"did_survey">>, SurveyId | Rest ], _Msg, Context) ->
    {ok, {did_survey(m_rsc:rid(SurveyId, Context), Context), Rest}};
m_get([ <<"did_survey_answers">>, SurveyId | Rest ], _Msg, Context) ->
    {UserId, PersistentId} = case z_acl:user(Context) of
        undefined ->
            case z_context:session_id(Context) of
                {ok, SessionId} -> {undefined, SessionId};
                {error, _} -> {undefined, undefined}
            end;
        UId ->
            {UId, undefined}
    end,
    As = case single_result(m_rsc:rid(SurveyId, Context), UserId, PersistentId, Context) of
        None when None =:= undefined; None =:= [] ->
            [];
        Result ->
            Answers = proplists:get_value(answers, Result, []),
            lists:map(
                fun({QName, Ans}) ->
                    Answer = proplists:get_value(answer, Ans),
                    {QName, Answer}
                end,
                Answers)
    end,
    {ok, {As, Rest}};
m_get([ <<"did_survey_results">>, SurveyId | Rest ], _Msg, Context) ->
    {UserId, PersistentId} = case z_acl:user(Context) of
        undefined ->
            case z_context:session_id(Context) of
                {ok, SessionId} -> {undefined, SessionId};
                {error, _} -> {undefined, undefined}
            end;
        UId ->
            {UId, undefined}
    end,
    {ok, {single_result(SurveyId, UserId, PersistentId, Context), Rest}};
m_get([ <<"did_survey_results_readable">>, SurveyId | Rest ], _Msg, Context) ->
    {UserId, PersistentId} = case z_acl:user(Context) of
        undefined ->
            case z_context:session_id(Context) of
                {ok, SessionId} -> {undefined, SessionId};
                {error, _} -> {undefined, undefined}
            end;
        UId ->
            {UId, undefined}
    end,
    RId = m_rsc:rid(SurveyId, Context),
    SurveyAnswer = single_result(RId, UserId, PersistentId, Context),
    {ok, {survey_answer_prep:readable_stored_result(RId, SurveyAnswer, Context), Rest}};
m_get([ <<"is_allowed_results_download">>, SurveyId | Rest ], _Msg, Context) ->
    {ok, {is_allowed_results_download(m_rsc:rid(SurveyId, Context), Context), Rest}};
m_get([ <<"is_max_results_reached">>, SurveyId | Rest ], _Msg, Context) ->
    {ok, {is_max_results_reached(SurveyId, Context), Rest}};
m_get([ <<"handlers">> | Rest ], _Msg, Context) ->
    {ok, {get_handlers(Context), Rest}};
m_get([ <<"result_columns">>, SurveyId, Format | Rest ], _Msg, Context) ->
    case result_columns(SurveyId, Format, Context) of
        {ok, Cols} ->
            {ok, {Cols, Rest}};
        {error, _} = Error ->
            Error
    end;
m_get(_Vs, _Msg, _Context) ->
    {error, unknown_path}.


%% @doc Return the extra columns for the view.
-spec result_columns(SurveyId, Format, Context) -> {ok, Columns} | {error, Reason} when
    SurveyId :: m_rsc:resource(),
    Format :: binary() | text | html,
    Context :: z:context(),
    Columns :: [ {Property, Title} ],
    Property :: binary(),
    Title :: binary() | #trans{},
    Reason :: term().
result_columns(SurveyId, Format, Context) when is_atom(Format) ->
    case m_rsc:rid(SurveyId, Context) of
        undefined ->
            {error, enoent};
        Id ->
            case is_allowed_results_download(Id, Context) of
                true ->
                    Msg = #survey_result_columns{
                        id = Id,
                        handler = m_rsc:p_no_acl(Id, <<"survey_handler">>, Context),
                        format = Format
                    },
                    {ok, z_notifier:foldl(Msg, [], Context)};
                false ->
                    {error, eacces}
            end
    end;
result_columns(SurveyId, <<"text">>, Context) ->
    result_columns(SurveyId, text, Context);
result_columns(SurveyId, <<"html">>, Context) ->
    result_columns(SurveyId, html, Context);
result_columns(SurveyId, Format, _Context) ->
    ?LOG_INFO(#{
        in => zotonic_mod_survey,
        text => <<"Unknown format for survey result columns">>,
        result => error,
        reason => unknown_format,
        format => Format,
        survey_id => SurveyId
    }),
    {error, unknown_format}.

%% @doc Check if filling in the survey needs a persistent session id for anonymous users.
%% A session id is never needed for logged in users. This uses the cotonic-sid, which is
%% also stored in the localStorage of the browser and stays stable.
is_persistent_id_needed(SurveyId, Context) ->
    case z_auth:is_auth(Context) of
        true -> false;
        false ->
            not is_survey_multiple(SurveyId, Context)
            orelse is_save_intermediate(SurveyId, Context)
    end.

%% @doc Check if a survey can be submitted multiple times for the same user/persistent.
is_survey_multiple(SurveyId, Context) ->
    case m_rsc:p_no_acl(SurveyId, <<"survey_multiple">>, Context) of
        1 -> true;
        <<"1">> -> true;
        _ -> false
    end.

%% @doc Check if the survey is configured to save intermediate results
-spec is_save_intermediate(SurveyId, Context) -> boolean() when
    SurveyId :: m_rsc:resource_id(),
    Context :: z:context().
is_save_intermediate(SurveyId, Context) ->
    z_convert:to_bool(m_rsc:p(SurveyId, <<"is_survey_save_intermediate">>, Context)).

%% @doc Check if the survey is configured to allow users to edit their
%% previous answers.
-spec is_answers_editable(SurveyId, Context) -> boolean() when
    SurveyId :: m_rsc:resource_id(),
    Context :: z:context().
is_answers_editable(SurveyId, Context) ->
    case m_rsc:p(SurveyId, <<"survey_multiple">>, Context) of
        2 -> true;
        <<"2">> -> true;
        _ -> false
    end.

-spec is_allowed_results_download(m_rsc:resource_id(), z:context()) -> boolean().
is_allowed_results_download(SurveyId, Context) ->
    z_acl:rsc_editable(SurveyId, Context)
    orelse z_notifier:first(#survey_is_allowed_results_download{id=SurveyId}, Context) =:= true.

%% @doc Return the list of known survey handlers
-spec get_handlers(z:context()) -> list({atom(), binary()}).
get_handlers(Context) ->
    z_notifier:foldr(#survey_get_handlers{}, [], Context).


%% @doc Check if the current user/browser did the survey.
-spec did_survey(m_rsc:resource_id(), z:context()) -> boolean().
did_survey(SurveyId, Context) ->
    case z_acl:user(Context) of
        undefined ->
            case z_context:session_id(Context) of
                {ok, SessionId} -> find_answer_id(SurveyId, undefined, SessionId, Context) /= undefined;
                {error, _} -> false
            end;
        UserId ->
            find_answer_id(SurveyId, UserId, undefined, Context) /= undefined
    end.

%% @doc Replace a survey answer for a user or a specific answer.
-spec replace_survey_submission(SurveyId, AnswerRef, Answers, Context) -> {ok, AnswerId} | {error, Reason} when
    SurveyId :: m_rsc:resource_id(),
    AnswerRef :: {user, m_rsc:resource_id()} | pos_integer(),
    Answers :: list(),
    Context :: z:context(),
    AnswerId :: pos_integer(),
    Reason :: term().
replace_survey_submission(SurveyId, {user, UserId}, Answers, Context) ->
    case z_db:q1("
        select id
        from survey_answers
        where survey_id = $1
          and user_id = $2",
        [SurveyId, UserId],
        Context)
    of
        undefined when is_integer(UserId) ->
            insert_survey_submission(SurveyId, UserId, undefined, Answers, Context);
        AnswerId when is_integer(AnswerId) ->
            replace_survey_submission(SurveyId, AnswerId, Answers, Context)
    end;
replace_survey_submission(SurveyId, AnswerId, Answers, Context) when is_integer(AnswerId) ->
    case replace_survey_submission_1(SurveyId, AnswerId, Answers, [], Context) of
        {ok, AnswerId} = Ok ->
            replaced(SurveyId, AnswerId, Context),
            Ok;
        {error, _} = Error ->
            Error
    end.

%% @private Tell the browsers of the respondent, after the answer has been stored.
replaced(SurveyId, AnswerId, Context) ->
    flush_stats(SurveyId, Context),
    {UserId, Persistent} = z_db:q_row("
        select user_id, persistent
        from survey_answers
        where id = $1",
        [AnswerId],
        Context),
    publish(SurveyId, UserId, Persistent, Context).

replace_survey_submission_1(SurveyId, AnswerId, Answers, ProtectedFlags, Context) ->
    case single_result(SurveyId, AnswerId, Context) of
        [] ->
            %% Never overwrite the answer of another survey.
            {error, enoent};
        Result ->
            ExistingAnswers = proplists:get_value(answers, Result, []),
            replace_survey_submission_2(SurveyId, AnswerId, Answers, ExistingAnswers, ProtectedFlags, Context)
    end.

replace_survey_submission_2(SurveyId, AnswerId, Answers, ExistingAnswers, ProtectedFlags, Context) ->
    Answers1 = protect_uneditable_answers(SurveyId, Answers, ExistingAnswers, ProtectedFlags, Context),
    Submission = survey_test_results:submission(SurveyId, Answers1, Context),
    Update = Submission#{
        <<"modified">> => erlang:universaltime(),
        <<"modifier_id">> => z_acl:user(Context)
    },
    case z_db:update(
        survey_answers,
        AnswerId,
        maybe_set_submitted(AnswerId, Update, Context),
        Context)
    of
        {ok, 1} ->
            {ok, AnswerId};
        {error, Reason} ->
            ?LOG_ERROR(#{
                text => <<"Error updating survey submission">>,
                in => zotonic_mod_survey,
                result => error,
                reason => Reason,
                rsc_id => SurveyId,
                answer_id => AnswerId
            }),
            {error, enoent}
    end.

%% @doc Replace only the answers belonging to editor-only blocks. Existing
%% respondent answers are retained exactly as stored.
-spec replace_editor_only_submission(SurveyId, AnswerId, Answers, Context) ->
    {ok, AnswerId} | {error, eacces | enoent} when
    SurveyId :: m_rsc:resource_id(),
    AnswerId :: pos_integer(),
    Answers :: list(),
    Context :: z:context().
replace_editor_only_submission(SurveyId, AnswerId, Answers, Context) ->
    case z_acl:rsc_editable(SurveyId, Context) of
        true ->
            case single_result(SurveyId, AnswerId, Context) of
                [] ->
                    {error, enoent};
                Result ->
                    ExistingAnswers = proplists:get_value(answers, Result, []),
                    EditorOnlyBlocks = editor_only_block_names(SurveyId, Context),
                    SubmittedEditorAnswers = [
                        Answer
                        || Answer <- Answers,
                           is_block_answer(Answer, EditorOnlyBlocks)
                    ],
                    RespondentAnswers = [
                        Answer
                        || Answer <- ExistingAnswers,
                           not is_block_answer(Answer, EditorOnlyBlocks)
                    ],
                    MergedAnswers = RespondentAnswers ++ SubmittedEditorAnswers,
                    case lists:sort(MergedAnswers) =:= lists:sort(ExistingAnswers) of
                        true -> {ok, AnswerId};
                        false -> replace_survey_submission(SurveyId, AnswerId, MergedAnswers, Context)
                    end
            end;
        false ->
            {error, eacces}
    end.

publish(_SurveyId, undefined, _Persistent, _Context) ->
    ok;
publish(SurveyId, UserId, _Persistent, Context) ->
    Topic = [
        <<"user">>,
        z_convert:to_binary(UserId),
        <<"survey-submission">>,
        z_convert:to_binary(SurveyId)
    ],
    z_mqtt:publish(
        Topic,
        [
            {survey_id,SurveyId},
            {user_id, UserId}
        ],
        Context).

%% @doc Save a survey, connect to the current user (if any) or persistent id.
-spec insert_survey_submission(SurveyId, Answers, Context) -> {ok, AnswerId} | {error, Reason} when
    SurveyId :: m_rsc:resource_id(),
    Answers :: list(),
    Context :: z:context(),
    AnswerId :: pos_integer(),
    Reason :: term().
insert_survey_submission(SurveyId, Answers, Context) ->
    case z_acl:user(Context) of
        undefined ->
            case is_persistent_id_needed(SurveyId, Context) of
                true ->
                    case z_context:session_id(Context) of
                        {ok, PersistentId} ->
                            insert_survey_submission(SurveyId, undefined, PersistentId, Answers, Context);
                        {error, _} ->
                            {error, session_needed}
                    end;
                false ->
                    case z_context:session_id(Context) of
                        {ok, PersistentId} ->
                            insert_survey_submission(SurveyId, undefined, PersistentId, Answers, Context);
                        {error, _} ->
                            insert_survey_submission(SurveyId, undefined, undefined, Answers, Context)
                    end
            end;
        UserId ->
            insert_survey_submission(SurveyId, UserId, undefined, Answers, Context)
    end.

%% @doc Save or replace a survey, resetting the created if needed.
-spec insert_survey_submission(SurveyId, UserId, PersistentId, Answers, Context) -> {ok, AnswerId} | {error, Reason} when
    SurveyId :: m_rsc:resource_id(),
    UserId :: m_rsc:resource_id() | undefined,
    PersistentId :: binary() | undefined,
    Answers :: list(),
    Context :: z:context(),
    AnswerId :: pos_integer(),
    Reason :: term().
insert_survey_submission(SurveyId, UserId, PersistentId, Answers, Context) ->
    Result = case is_survey_multiple(SurveyId, Context) of
        true ->
            insert_survey_submission_1(SurveyId, UserId, PersistentId, Answers, Context);
        false ->
            % Check if answer exists, if so update the answer. Lock the respondent, otherwise
            % two submissions at the same moment are both inserted.
            with_lock(
                [ SurveyId, respondent(UserId, PersistentId) ],
                fun(Ctx) ->
                    case find_answer_id(SurveyId, UserId, PersistentId, Ctx) of
                        undefined ->
                            insert_survey_submission_1(SurveyId, UserId, PersistentId, Answers, Ctx);
                        AnsId ->
                            %% Taking the survey never submits disabled questions, even for editors.
                            case replace_survey_submission_1(SurveyId, AnsId, Answers, [<<"is_disabled">>], Ctx) of
                                {ok, AnsId} -> {replaced, AnsId};
                                {error, _} = Error -> Error
                            end
                    end
                end,
                Context)
    end,
    %% Publish and mail after the transaction, when others can see the answer.
    case Result of
        {ok, AnswerId} = Ok ->
            {UserId1, PersistentId1} = answer_owner(UserId, PersistentId),
            flush_stats(SurveyId, Context),
            ?LOG_INFO(#{
                in => zotonic_mod_survey,
                text => <<"Inserted survey submission">>,
                result => ok,
                survey_id => SurveyId,
                answer_id => AnswerId,
                user_id => UserId1,
                persistent_id => PersistentId1
            }),
            publish(SurveyId, UserId1, PersistentId1, Context),
            maybe_mail_max_results_reached(SurveyId, Context),
            Ok;
        {replaced, AnswerId} ->
            replaced(SurveyId, AnswerId, Context),
            {ok, AnswerId};
        {rollback, {Reason, _Trace}} ->
            {error, Reason};
        {error, _} = Error1 ->
            Error1
    end.

respondent(UserId, _PersistentId) when is_integer(UserId) -> UserId;
respondent(_UserId, PersistentId) when is_binary(PersistentId) -> PersistentId;
respondent(_UserId, _PersistentId) -> undefined.

answer_owner(UserId, _PersistentId) when is_integer(UserId) -> {UserId, undefined};
answer_owner(_UserId, PersistentId) -> {undefined, PersistentId}.

%% @private Run the function in a transaction, one at a time for the given key. The lock
%% is released at the end of the transaction. An unknown respondent needs no lock.
with_lock([ _SurveyId, undefined ], Fun, Context) ->
    Fun(Context);
with_lock(Key, Fun, Context) ->
    LockName = iolist_to_binary([ <<"survey_answers">>, [ [$-, z_convert:to_binary(K)] || K <- Key ] ]),
    z_db:transaction(
        fun(Ctx) ->
            _ = z_db:q("select pg_advisory_xact_lock(hashtextextended($1, 0))::text", [ LockName ], Ctx),
            Fun(Ctx)
        end,
        Context).

find_answer_id(_SurveyId, undefined, undefined, _Context) ->
    undefined;
find_answer_id(SurveyId, undefined, PersistentId, Context) ->
    z_db:q1("select id
             from survey_answers
             where survey_id = $1
               and persistent = $2",
            [SurveyId, PersistentId],
            Context);
find_answer_id(SurveyId, UserId, _PersistendId, Context) ->
    z_db:q1("select id
             from survey_answers
             where survey_id = $1
               and user_id = $2",
            [SurveyId, UserId],
            Context).

-spec insert_survey_submission_1(SurveyId, UserId, PersistentId, Answers, Context) -> {ok, AnswerId} | {error, Reason} when
    SurveyId :: m_rsc:resource_id(),
    UserId :: m_rsc:resource_id() | undefined,
    PersistentId :: binary() | undefined,
    Answers :: list(),
    Context :: z:context(),
    AnswerId :: pos_integer(),
    Reason :: term().
insert_survey_submission_1(SurveyId, UserId, PersistentId, Answers, Context) ->
    {UserId1, PersistentId1} = answer_owner(UserId, PersistentId),
    case is_persistent_id_needed(SurveyId, Context) of
        true when PersistentId1 =:= undefined ->
            {error, persistent_id_needed};
        _ ->
            do_insert_checked(SurveyId, UserId1, PersistentId1, Answers, Context)
    end.

%% @private
%% @doc If max results is set, check the amount of submissions before
%% inserting the new result. Lock the survey till the result has been stored, so
%% that the maximum is exact and other surveys don't have to wait.
do_insert_checked(SurveyId, UserId, PersistentId, Answers, Context) ->
    case m_rsc:p_no_acl(SurveyId, <<"survey_max_results_int">>, Context) of
        Max when is_integer(Max), Max =< 0 ->
            {error, full};
        Max when is_integer(Max) ->
            with_lock(
                [ SurveyId, <<"max">> ],
                fun(Ctx) ->
                    case is_max_results_reached(SurveyId, Ctx) of
                        false ->
                            do_insert_unchecked(SurveyId, UserId, PersistentId, Answers, Ctx);
                        true ->
                            {error, full}
                    end
                end,
                Context);
        undefined ->
            do_insert_unchecked(SurveyId, UserId, PersistentId, Answers, Context)
    end.

%% @private
do_insert_unchecked(SurveyId, UserId, PersistentId, Answers, Context) ->
    Answers1 = protect_uneditable_answers(SurveyId, Answers, [], [], Context),
    Submission = survey_test_results:submission(SurveyId, Answers1, Context),
    z_db:insert(
        survey_answers,
        Submission#{
            <<"survey_id">> => SurveyId,
            <<"user_id">> => UserId,
            <<"persistent">> => PersistentId,
            <<"is_anonymous">> => z_convert:to_bool(m_rsc:p_no_acl(SurveyId, survey_anonymous, Context)),
            <<"language">> => z_context:language(Context),
            <<"submitted">> => erlang:universaltime()
        },
        Context).

%% @private Respondents cannot supply values for disabled or editor-only questions.
%% Retain these answers from the stored row, including compound question answers.
%% Survey editors can still change them through the result editor.
protect_uneditable_answers(SurveyId, Answers, ExistingAnswers, ProtectedFlags, Context) ->
    Flags = case z_acl:rsc_editable(SurveyId, Context) of
        true -> ProtectedFlags;
        false -> [<<"is_editor_only">>, <<"is_disabled">> | ProtectedFlags]
    end,
    case Flags of
        [] ->
            Answers;
        _ ->
            ProtectedBlocks = block_names_with_flags(SurveyId, Flags, Context),
            ExistingProtected = [
                Answer
                || Answer <- ExistingAnswers,
                   is_block_answer(Answer, ProtectedBlocks)
            ],
            ExistingProtectedNames = [ Name || {Name, _} <- ExistingProtected ],
            SubmittedUnprotected = [
                Answer
                || {Name, _} = Answer <- Answers,
                   not is_block_answer(Answer, ProtectedBlocks),
                   not lists:member(Name, ExistingProtectedNames)
            ],
            SubmittedUnprotected ++ ExistingProtected
    end.

editor_only_block_names(SurveyId, Context) ->
    block_names_with_flags(SurveyId, [<<"is_editor_only">>], Context).

block_names_with_flags(SurveyId, Flags, Context) ->
    case m_rsc:p_no_acl(SurveyId, <<"blocks">>, Context) of
        Questions when is_list(Questions) ->
            [
                maps:get(<<"name">>, Question)
                || Question <- Questions,
                   maps:is_key(<<"name">>, Question),
                   lists:any(
                       fun(Flag) -> z_convert:to_bool(maps:get(Flag, Question, false)) end,
                       Flags)
            ];
        _ ->
            []
    end.

is_block_answer({Name, Props}, BlockNames) when is_list(Props) ->
    BlockName = proplists:get_value(
        block,
        Props,
        proplists:get_value(<<"block">>, Props, Name)),
    lists:member(BlockName, BlockNames) orelse lists:member(Name, BlockNames);
is_block_answer(_Answer, _BlockNames) ->
    false.

%% @private Set the submission date only when a participant edits their own answer.
-spec maybe_set_submitted(AnswerId, Update, Context) -> Update1 when
    AnswerId :: pos_integer(),
    Update :: map(),
    Context :: z:context(),
    Update1 :: map().
maybe_set_submitted(AnswerId, Update, Context) ->
    case is_answer_user(AnswerId, Context) of
        true ->
            Update#{ <<"submitted">> => erlang:universaltime() };
        false ->
            Update
    end.


maybe_mail_max_results_reached(SurveyId, Context) ->
    case is_max_results_reached(SurveyId, Context) of
        true ->
            Vars = [
                {id, SurveyId},
                {results_count, survey_results_count(SurveyId, Context)},
                {max_results, m_rsc:p_no_acl(SurveyId, <<"survey_max_results_int">>, Context)}
            ],
            lists:foreach(
                fun(E) ->
                    EmailRec = #email{
                        to = E,
                        html_tpl = "email_survey_full.tpl",
                        vars = Vars
                    },
                    z_email:send(EmailRec, z_acl:sudo(Context))
                end,
                survey_emails(SurveyId, Context));
        false ->
            ok
    end.

-spec survey_emails(SurveyId, Context) -> [ EmailAddress ] when
    SurveyId :: m_rsc:resource(),
    Context :: z:context(),
    EmailAddress :: binary().
survey_emails(SurveyId, Context) ->
    case m_rsc:p_no_acl(SurveyId, <<"survey_email">>, Context) of
        undefined -> [];
        <<>> -> [];
        Email ->
            Es = z_email_utils:extract_emails(Email),
            lists:filter(fun z_email_utils:is_email/1, Es)
    end.

%% @doc Check if the aggregated results can be seen by everybody who can see the survey.
%% The values 2 and 3 only show respondents their own result.
-spec is_results_public(SurveyId, Context) -> boolean() when
    SurveyId :: m_rsc:resource_id() | undefined,
    Context :: z:context().
is_results_public(undefined, _Context) ->
    false;
is_results_public(SurveyId, Context) ->
    Show = m_rsc:p(SurveyId, <<"survey_show_results">>, Context),
    z_convert:to_bool(Show) andalso not lists:member(z_convert:to_binary(Show), [ <<"2">>, <<"3">> ]).

%% @private The charts of the questions that respondents can see. Never the answers
%% to open questions, nor the settings of the questions (like the correct answers).
prepare_public_results(SurveyId, Context) ->
    case prepare_results(SurveyId, Context) of
        Results when is_list(Results) ->
            [
                {true, Chart, maps:with([ <<"name">>, <<"type">>, <<"prompt">> ], Block)}
                || {_Stats, #{} = Chart, #{} = Block} <- Results,
                   not is_hidden_for_respondents(Block)
            ];
        undefined ->
            undefined
    end.

is_hidden_for_respondents(Block) ->
    lists:any(
        fun(Flag) -> z_convert:to_bool(maps:get(Flag, Block, false)) end,
        [ <<"is_hide_result">>, <<"is_editor_only">>, <<"is_disabled">> ]).

%% @private
prepare_results(SurveyId, Context) ->
    case m_rsc:p(SurveyId, blocks, Context) of
        Blocks when is_list(Blocks) ->
            Stats = survey_stats(SurveyId, Context),
            [
                begin
                    Name = maps:get(<<"name">>, Block, undefined),
                    prepare_result(Block, proplists:get_value(Name, Stats), Context)
                end
                || Block <- Blocks
            ];
        _ ->
            undefined
    end.

%% @private
prepare_result(Block, undefined, _Context) ->
    Type = maps:get(<<"type">>, Block, undefined),
    case mod_survey:module_name(Type) of
        undefined -> {undefined, undefined, Block};
        _ -> {undefined, undefined, undefined}
    end;
prepare_result(Block, Stats, Context) ->
    Type = maps:get(<<"type">>, Block, undefined),
    {
      Stats,
      prep_chart(Type, Block, Stats, Context),
      Block
    }.

%% @private
prep_chart(_Type, _Block, undefined, _Context) ->
    undefined;
prep_chart(Type, Block, Stats, Context) ->
    case mod_survey:module_name(Type) of
        undefined ->
            ?LOG_WARNING(#{
                text => <<"Not preparing chart because there is no known question handler">>,
                in => zotonic_mod_survey,
                result => error,
                reason => handler,
                type => Type,
                stats => Stats
            }),
            undefined;
        M ->
            M:prep_chart(Block, Stats, Context)
    end.

-spec is_max_results_reached(SurveyId, Context) -> boolean() when
    SurveyId :: m_rsc:resource(),
    Context :: z:context().
is_max_results_reached(SurveyId, Context) ->
    case m_rsc:p_no_acl(SurveyId, <<"survey_max_results_int">>, Context) of
        Max when is_integer(Max), Max =< 0 ->
            true;
        Max when is_integer(Max) ->
            Count = survey_results_count(SurveyId, Context),
            Count >= Max;
        _ ->
            false
    end.

%% @doc Fetch the number of answers to a survey.
-spec survey_results_count(Id, Context) -> Count when
    Id :: m_rsc:resource(),
    Context :: z:context(),
    Count :: non_neg_integer().
survey_results_count(Id, Context) ->
    case m_rsc:rid(Id, Context) of
        undefined ->
            0;
        RId ->
            z_db:q1("
                select count(*)
                from survey_answers
                where survey_id = $1",
                [RId],
                Context)
    end.

%% @doc Fetch the aggregate answers of a survey.
-spec survey_stats(m_rsc:resource_id(), z:context()) ->
    list({Block::binary(), [{QName::binary(),[{Answer::binary(),Count::integer()}]}]}).
survey_stats(SurveyId, Context) ->
    %% Counting reads all answers, so remember the counts till the answers change. The
    %% version also covers changes that were made outside of this module.
    Version = z_db:q_row("
            select count(*), max(id), max(modified)
            from survey_answers
            where survey_id = $1",
            [SurveyId],
            Context),
    z_depcache:memo(
        fun() -> count_survey_stats(SurveyId, Context) end,
        {survey_stats, SurveyId, Version},
        ?HOUR,
        [ {survey_stats, SurveyId} ],
        Context).

flush_stats(SurveyId, Context) ->
    z_depcache:flush({survey_stats, SurveyId}, Context).

count_survey_stats(SurveyId, Context) ->
    Rows = z_db:q("
            select props
            from survey_answers
            where survey_id = $1",
            [SurveyId],
            Context),
    QDict = count_answers(Rows, dict:new()),
    BDict = dict:fold(
        fun({Block,QName,Ans}, Count, Acc) ->
            dict:append({Block,QName}, {Ans,Count}, Acc)
        end,
        dict:new(),
        QDict),
    FinalDict = dict:fold(
        fun({Block,QName}, AnsCt, Acc) ->
            dict:append(Block, {QName,AnsCt}, Acc)
        end,
        dict:new(),
        BDict),
    dict:to_list(FinalDict).

count_answers([], Dict) ->
    Dict;
count_answers([ {Row} | Rows ], Dict) when is_list(Row) ->
    Map = z_props:from_props(Row),
    count_answers([ {Map} | Rows ], Dict);
count_answers([ {Row} | Rows ], Dict) when is_map(Row)->
    Answers = case maps:get(<<"answers">>, Row, []) of
        <<>> -> [];
        L -> L
    end,
    Dict1 = lists:foldl(
        fun
            ({QName, QAnswer}, Acc) ->
                As = proplists:get_value(answer, QAnswer, []),
                Block = proplists:get_value(block, QAnswer),
                lists:foldr(
                    fun(Ans, QAcc) ->
                        dict:update_counter({Block, QName, Ans}, 1, QAcc)
                    end,
                    Acc,
                    make_list(As));
            (_Error, Acc) ->
                Acc
        end,
        Dict,
        Answers),
    count_answers(Rows, Dict1).

make_list(undefined) -> [];
make_list(L) when is_list(L) -> L;
make_list(V) -> [V].


%% @doc Get survey results, sorted by the given sort column.
-spec survey_results_sorted(SurveyId, SortColumn, Context) -> {Headers, Data} when
    SurveyId :: m_rsc:resource() | undefined,
    SortColumn :: binary(),
    Context :: z:context(),
    Headers :: [ binary() ],
    Data :: [ {AnswerId, [ RowValue ]} ],
    AnswerId :: integer(),
    RowValue :: binary() | number() | boolean() | calendar:datetime() | #trans{} | undefined.
survey_results_sorted(SurveyId, SortColumn, Context) ->
    {Headers, Data} = survey_results(SurveyId, true, Context),
    case indexof(Headers, SortColumn, 1) of
        0 ->
            %% column not found, do not sort
            {Headers, Data};
        N ->
            %% Sort on nth row
            Data1 = [{z_string:to_lower(z_convert:to_binary(lists:nth(N, Vs))), Row} || {_, Vs} = Row <- Data],
            Data2 = [Row1 || {_, Row1} <- lists:sort(Data1)],
            {Headers, Data2}
    end.

indexof([], _Col, _N) -> 0;
indexof([ Col | _ ], Col, N) -> N;
indexof([ _ | Cols ], Col, N) -> indexof(Cols, Col, N+1).


%% @doc get prepared questions from the blocks
-spec get_questions(m_rsc:resource_id(), z:context()) -> [{BlockName::binary(),map()}] | undefined.
get_questions(SurveyId, Context) ->
    case m_rsc:p(SurveyId, blocks, Context) of
        Blocks when is_list(Blocks) ->
            [ {maps:get(<<"name">>, B, undefined), question_prepare(B, Context)} || B <- Blocks];
        _ ->
            undefined
    end.

%% @doc Return all results of a survey
-spec survey_results(SurveyId, IsForceAnonymous, Context) -> {Headers, Data} when
    SurveyId :: m_rsc:resource() | undefined,
    IsForceAnonymous :: boolean(),
    Context :: z:context(),
    Headers :: [ binary() ],
    Data :: [ {AnswerId, [ RowValue ]} ],
    AnswerId :: integer(),
    RowValue :: binary() | number() | boolean() | calendar:datetime() | #trans{} | undefined.
survey_results(SurveyId, IsAnonymous, Context) ->
    {Hs, _Prompts, Data} = survey_results_prompts(SurveyId, IsAnonymous, Context),
    {Hs, Data}.

%% @doc Return all results of a survey with separate names, prompts and data
-spec survey_results_prompts(SurveyId, IsForceAnonymous, Context) -> {Headers, Prompts, Data} when
    SurveyId :: m_rsc:resource() | undefined,
    IsForceAnonymous :: boolean(),
    Context :: z:context(),
    Headers :: [ binary() ],
    Prompts :: [ binary() ],
    Data :: [ {AnswerId, [ RowValue ]} ],
    AnswerId :: integer(),
    RowValue :: binary() | number() | boolean() | calendar:datetime() | #trans{} | undefined.
survey_results_prompts(undefined, _IsForceAnonymous, _Context) ->
    {[], [], []};
survey_results_prompts(SurveyId, IsForceAnonymous, Context) when is_integer(SurveyId) ->
    survey_results_prompts(SurveyId, IsForceAnonymous, false, Context);
survey_results_prompts(SurveyId, IsForceAnonymous, Context) ->
    survey_results_prompts(m_rsc:rid(SurveyId, Context), IsForceAnonymous, false, Context).

%% @doc Return all results, optionally including the answer status fields.
%% Status information is only included for users who can edit the survey.
-spec survey_results_prompts(SurveyId, IsForceAnonymous, IsIncludeStatus, Context) -> {Headers, Prompts, Data} when
    SurveyId :: m_rsc:resource() | undefined,
    IsForceAnonymous :: boolean(),
    IsIncludeStatus :: boolean(),
    Context :: z:context(),
    Headers :: [ binary() ],
    Prompts :: [ binary() ],
    Data :: [ {AnswerId, [ RowValue ]} ],
    AnswerId :: integer(),
    RowValue :: binary() | number() | boolean() | calendar:datetime() | #trans{} | export_encoder:cell() | undefined.
survey_results_prompts(undefined, _IsForceAnonymous, _IsIncludeStatus, _Context) ->
    {[], [], []};
survey_results_prompts(SurveyId, IsForceAnonymous, IsIncludeStatus, Context) when is_integer(SurveyId) ->
    case get_questions(SurveyId, Context) of
        NQs0 when is_list(NQs0) ->
            NQs = drop_hidden_results(NQs0),
            IsAnonymous = IsForceAnonymous orelse z_convert:to_bool(m_rsc:p_no_acl(SurveyId, survey_anonymous, Context)),
            IsStatusAllowed = IsIncludeStatus andalso z_acl:rsc_editable(SurveyId, Context),
            {ok, ExtraColumns} = result_columns(SurveyId, text, Context),
            Rows0 = z_db:assoc_props("
                        select *
                        from survey_answers
                        where survey_id = $1
                        order by created asc",
                        [SurveyId],
                        Context),
            Rows = with_scores(SurveyId, Rows0, Context),
            HasScores = lists:any(fun(Row) -> proplists:is_defined(score, Row) end, Rows),
            Answers = [
                user_answer_row(
                    SurveyId,
                    Row,
                    NQs,
                    HasScores,
                    IsAnonymous,
                    IsStatusAllowed,
                    ExtraColumns,
                    Context)
                || Row <- Rows
            ],
            Hs = [ {B, answer_header(B, HasScores, Context)} || {_,B} <- NQs ],
            Prompts = [ {B, z_trans:lookup_fallback(answer_prompt(B), Context)} || {_,B} <- NQs ],
            Hs1 = lists:flatten([
                case IsAnonymous of
                    true -> [ ?__(<<"Date">>, Context) ];
                    false ->
                        [
                            ?__(<<"Date">>, Context),
                            ?__(<<"User Id">>, Context),
                            ?__(<<"Name">>, Context)
                        ]
                end,
                status_headers(IsStatusAllowed, IsAnonymous, Context),
                case HasScores of
                    false -> [];
                    _ -> [
                            ?__(<<"Passed">>, Context),
                            ?__(<<"Score">>, Context),
                            ?__(<<"Percent">>, Context)
                        ]
                end,
                [ H || {_,H} <- Hs ],
                [ H || {_,H} <- ExtraColumns ]
            ]),
            Prompts1 = lists:flatten([
                case IsAnonymous of
                    true -> [ <<>> ];
                    false -> [ <<>>, <<>>, <<>> ]
                end,
                [ <<>> || _ <- status_headers(IsStatusAllowed, IsAnonymous, Context) ],
                case HasScores of
                    false -> [];
                    _ -> [ <<>>, <<>>, <<>> ]
                end,
                lists:map(
                    fun({B, P}) ->
                        case proplists:get_value(B, Hs, []) of
                            [] ->
                                % Not a question
                                [];
                            BHs ->
                                % Question with maybe additional columns
                                [ P, repeat(<<>>, maybe_length(BHs)-1) ]
                        end
                    end,
                    Prompts),
                [ <<>> || _ <- ExtraColumns ]
            ]),
            {Hs1, Prompts1, Answers};
        undefined ->
            {[], [], []}
    end;
survey_results_prompts(SurveyId, IsForceAnonymous, IsIncludeStatus, Context) ->
    survey_results_prompts(m_rsc:rid(SurveyId, Context), IsForceAnonymous, IsIncludeStatus, Context).

drop_hidden_results(NQs) ->
    lists:filter(
        fun ({_, Block}) ->
            not z_convert:to_bool(maps:get(<<"is_hide_result">>, Block, false))
        end,
        NQs).

maybe_length(L) when is_list(L) -> length(L);
maybe_length(_) -> 1.

repeat(_B, N) when N =< 0 -> [];
repeat(B, N) -> [ B | repeat(B,N-1) ].

%% Legacy submissions have no snapshot. Resolve their defaults once per batch.
with_scores(SurveyId, Rows, Context) ->
    Settings = [ score_settings(Row) || Row <- Rows ],
    NeedsDefaults = fun({Max, Pass}) -> Max =:= undefined orelse Pass =:= undefined end,
    {DefaultMax, DefaultPass} = case lists:any(NeedsDefaults, Settings) of
        true ->
            {survey_test_results:max_points(SurveyId, Context),
             survey_test_results:pass_percentage(SurveyId, Context)};
        false ->
            {0, false}
    end,
    lists:zipwith(
        fun(Row, {Max, Pass}) ->
            with_score(Row, z_utils:coalesce([Max, DefaultMax]), z_utils:coalesce([Pass, DefaultPass]))
        end,
        Rows,
        Settings).

%% list_results keeps props nested. Single results and exports merge them into the row.
score_settings(Row) ->
    case proplists:get_value(props, Row) of
        Props when is_map(Props) ->
            {maps:get(<<"max_points">>, Props, undefined),
             maps:get(<<"pass_percentage">>, Props, undefined)};
        _ ->
            {proplists:get_value(max_points, Row), proplists:get_value(pass_percentage, Row)}
    end.

with_score(Row, Max, Pass) ->
    case survey_test_results:score(proplists:get_value(points, Row, 0), Max, Pass) of
        undefined -> Row;
        Score -> [{score, Score} | Row]
    end.

user_answer_row(SurveyId, Row, Questions, HasScores, IsAnonymous, IsIncludeStatus, ExtraColumns, Context) ->
    Answers = proplists:get_value(answers, Row, []),
    Scoring = case HasScores andalso not proplists:is_defined(score, Row) of
        true -> ungraded;
        false -> HasScores
    end,
    ByBlock = [
        {proplists:get_value(block, Ans), {Name, Ans}}
        || {Name, Ans} <- Answers
    ],
    ColumnValues = filter_survey_result_column_values:survey_result_column_values(SurveyId, Row, ExtraColumns, text, Context),
    {proplists:get_value(id, Row),
     lists:flatten([
        opt_userinfo(IsAnonymous, Row, Context),
        opt_status(IsIncludeStatus, IsAnonymous, Row, Context),
        opt_totals(HasScores, Row),
        [
            answer_row_question(proplists:get_all_values(QId, ByBlock),
                                Question,
                                Scoring,
                                Context)
            || {QId, Question} <- Questions
        ],
        [
            z_convert:to_binary(maps:get(ExtraCol, ColumnValues, <<>>))
            || {ExtraCol, _} <- ExtraColumns
        ]
     ])}.

opt_userinfo(true, Row, _Context) ->
    [
        submitted(Row)
    ];
opt_userinfo(false, Row, Context) ->
    IsAnonymous = proplists:get_value(is_anonymous, Row),
    UserId = proplists:get_value(user_id, Row),
    case {IsAnonymous, UserId} of
        {true, _} ->
            [
                submitted(Row),
                <<>>,
                <<>>
            ];
        {_, undefined} ->
            [
                submitted(Row),
                <<>>,
                <<>>
            ];
        _ ->
            {Name, _Context} = z_template:render_to_iolist("_name.tpl", [{id, UserId}], z_acl:sudo(Context)),
            [
                submitted(Row),
                UserId,
                iolist_to_binary(Name)
            ]
    end.

submitted(Row) ->
    case proplists:get_value(submitted, Row) of
        undefined -> proplists:get_value(created, Row);
        Submitted -> Submitted
    end.

status_headers(false, _IsAnonymous, _Context) ->
    [];
status_headers(true, true, Context) ->
    [
        ?__(<<"Status">>, Context),
        ?__(<<"Status date">>, Context),
        ?__(<<"Status note">>, Context)
    ];
status_headers(true, false, Context) ->
    [
        ?__(<<"Status">>, Context),
        ?__(<<"Status date">>, Context),
        ?__(<<"Status note">>, Context),
        ?__(<<"Status modifier id">>, Context),
        ?__(<<"Status modifier">>, Context)
    ].

opt_status(false, _IsAnonymous, _Row, _Context) ->
    [];
opt_status(true, true, Row, _Context) ->
    [
        export_status(proplists:get_value(status, Row)),
        proplists:get_value(status_date, Row),
        proplists:get_value(status_note, Row)
    ];
opt_status(true, false, Row, Context) ->
    ModifierId = proplists:get_value(status_modifier_id, Row),
    [
        export_status(proplists:get_value(status, Row)),
        proplists:get_value(status_date, Row),
        proplists:get_value(status_note, Row),
        ModifierId,
        status_modifier_name(ModifierId, Context)
    ].

export_status(Status) ->
    case status_color(Status) of
        undefined -> Status;
        Color -> export_encoder:cell(Status, #{ background_color => Color })
    end.

%% @doc Return the background color for a survey status index.
%% Keep this palette in sync with priv/lib-src/css/_survey_status.scss.
-spec status_color(term()) -> binary() | undefined.
status_color(0) -> <<"#E2E8F0">>;
status_color(1) -> <<"#B8E9C0">>;
status_color(2) -> <<"#E2C6FF">>;
status_color(3) -> <<"#F9F749">>;
status_color(4) -> <<"#FAC112">>;
status_color(5) -> <<"#F87171">>;
status_color(_Status) -> undefined.

status_modifier_name(undefined, _Context) ->
    <<>>;
status_modifier_name(ModifierId, Context) ->
    {Name, _Context} = z_template:render_to_iolist(
        "_name.tpl",
        [{id, ModifierId}],
        z_acl:sudo(Context)),
    iolist_to_binary(Name).

opt_totals(false, _Row) -> [];
opt_totals(true, Row) ->
    case proplists:get_value(score, Row) of
        undefined -> [<<>>, <<>>, <<>>];
        #{<<"is_passed">> := Passed, <<"percentage">> := Percent} ->
            [
                case Passed of true -> <<"+">>; false -> <<"-">> end,
                z_convert:to_binary(proplists:get_value(points, Row)),
                z_convert:to_binary(Percent)
            ]
    end.

%% @doc private
answer_row_question(QAnswers, #{ <<"type">> := Type } = Q, false, Context) ->
    case mod_survey:module_name(Type) of
        undefined -> [];
        M ->
            Answers = [
                {Name, proplists:get_value(answer, Ans)}
                || {Name,Ans} <- QAnswers
            ],
            M:prep_answer(Q, Answers, Context)
    end;
%% Mixed exports need the same column count, but an ungraded answer
%% must not be reported as having earned zero points.
answer_row_question(QAnswers, Q, ungraded, Context) ->
    Values = answer_row_question(QAnswers, Q, false, Context),
    case has_score_column(Q) of
        true -> [ [V, <<>>] || V <- ensure_list(Values) ];
        false -> Values
    end;
answer_row_question(QAnswers, Q, true, Context) ->
    case has_score_column(Q) of
        false ->
            answer_row_question(QAnswers, Q, false, Context);
        true ->
            Type = maps:get(<<"type">>, Q, undefined),
            case mod_survey:module_name(Type) of
                undefined -> [];
                M -> M:prep_answer_score(Q, QAnswers, Context)
            end
    end.

%% Questions without points per answer (e.g. matching) have no points column.
has_score_column(#{ <<"is_test">> := true, <<"type">> := Type }) ->
    Module = mod_survey:module_name(Type),
    erlang:function_exported(Module, prep_answer_score, 3);
has_score_column(_) ->
    false.

%% @doc private
question_prepare(B, Context) ->
    case mod_survey:module_name(maps:get(<<"type">>, B, undefined)) of
        undefined -> B;
        M -> M:prep_block(B, Context)
    end.

%% @doc private
answer_header(Block, HasScores, Context) ->
    Type = maps:get(<<"type">>, Block, undefined),
    case mod_survey:module_name(Type) of
        undefined -> [];
        M ->
            Hs = M:prep_answer_header(Block, Context),
            case HasScores andalso has_score_column(Block) of
                true ->
                    lists:flatten([
                            [H,<<"#">>]
                            || H <- ensure_list(Hs)
                        ]);
                _ ->
                    Hs
            end
    end.

ensure_list(L) when is_list(L) -> L;
ensure_list(V) -> [V].

answer_prompt(Block) ->
    Type = maps:get(<<"type">>, Block, undefined),
    case mod_survey:module_name(Type) of
        undefined -> [];
        _M -> maps:get(<<"prompt">>, Block, <<>>)
    end.

-spec is_answer_user(integer(), z:context()) -> boolean().
is_answer_user(AnsId, Context) ->
    is_answer_user(AnsId, z_acl:user(Context), Context).

-spec is_answer_user(integer(), m_rsc:resource_id(), z:context()) -> boolean().
is_answer_user(AnsId, UserId, Context) when is_integer(UserId) ->
    AnsUserId = z_db:q1("
        select user_id
        from survey_answers
        where id = $1",
        [AnsId],
        Context),
    AnsUserId =:= UserId;
is_answer_user(_AnsId, _UserId, _Context) ->
    false.

-spec answer_user(integer(), z:context()) -> integer() | undefined.
answer_user(AnsId, Context) ->
    z_db:q1("
        select user_id
        from survey_answers
        where id = $1",
        [AnsId],
        Context).

-spec set_answer_user(SurveyId, AnswerId, UserId, Context) -> ok | {error, enoent} when
    SurveyId :: m_rsc:resource_id(),
    AnswerId :: integer(),
    UserId :: m_rsc:resource_id() | undefined,
    Context :: z:context().
set_answer_user(SurveyId, AnswerId, UserId, Context) ->
    case z_db:q1("
        update survey_answers
        set user_id = $1
        where id = $2
          and survey_id = $3",
        [UserId, AnswerId, SurveyId],
        Context)
    of
        1 ->
            {UserId, Persistent} = z_db:q_row("
                select user_id, persistent
                from survey_answers
                where id = $1",
                [AnswerId],
                Context),
            publish(SurveyId, UserId, Persistent, Context),
            ok;
        0 -> {error, enoent}
    end.

%% @doc Set all status fields of an answer and record who changed the status.
-spec set_answer_status(SurveyId, AnswerId, Status, Note, Context) -> Result when
    SurveyId :: m_rsc:resource_id(),
    AnswerId :: pos_integer(),
    Status :: integer() | undefined,
    Note :: binary() | undefined,
    Context :: z:context(),
    Result :: ok | {error, badarg | eacces | enoent}.
set_answer_status(SurveyId, AnswerId, Status, Note, Context) ->
    case z_acl:rsc_editable(SurveyId, Context) of
        true ->
            set_answer_status_1(SurveyId, AnswerId, Status, Note, Context);
        false ->
            {error, eacces}
    end.

set_answer_status_1(SurveyId, AnswerId, Status, undefined, Context) ->
    set_answer_status_2(SurveyId, AnswerId, Status, undefined, Context);
set_answer_status_1(SurveyId, AnswerId, Status, Note, Context) when is_binary(Note) ->
    TruncatedNote = z_string:truncatechars(Note, ?STATUS_NOTE_MAX_LENGTH),
    set_answer_status_2(SurveyId, AnswerId, Status, TruncatedNote, Context);
set_answer_status_1(_SurveyId, _AnswerId, _Status, _Note, _Context) ->
    {error, badarg}.

set_answer_status_2(SurveyId, AnswerId, Status, Note, Context) ->
    case z_db:q1("
        update survey_answers
        set status = $1,
            status_date = $2,
            status_note = $3,
            status_modifier_id = $4
        where id = $5
          and survey_id = $6",
        [
            Status,
            erlang:universaltime(),
            Note,
            z_acl:user(Context),
            AnswerId,
            SurveyId
        ],
        Context)
    of
        1 ->
            {UserId, Persistent} = z_db:q_row("
                select user_id, persistent
                from survey_answers
                where id = $1",
                [AnswerId],
                Context),
            publish(SurveyId, UserId, Persistent, Context),
            ok;
        0 -> {error, enoent}
    end.


%% @private Add the two derived answer representations used by the result
%% dialog. Keep the original stored answers for read-only question rendering.
prepare_result_view(Result) ->
    StoredAnswers = proplists:get_value(answers, Result, []),
    EditAnswers = [
        {Name, proplists:get_value(answer, Props)}
        || {Name, Props} <- StoredAnswers,
           is_list(Props)
    ],
    AnsweredBlocks = lists:usort([
        proplists:get_value(block, Props, proplists:get_value(<<"block">>, Props, Name))
        || {Name, Props} <- StoredAnswers,
           is_list(Props),
           not z_utils:is_empty(proplists:get_value(answer, Props))
    ]),
    [
        {answers_edit, EditAnswers},
        {answered_blocks, AnsweredBlocks}
        | Result
    ].


-spec list_results(m_rsc:resource_id(), z:context()) -> list().
list_results(SurveyId, Context) when is_integer(SurveyId) ->
    Rows = z_db:assoc("
        select *
        from survey_answers
        where survey_id = $1
        order by created
        ",
        [SurveyId],
        Context),
    with_scores(SurveyId, Rows, Context).

%% @doc List one page of the results, in the order of list_results/2. The property nr
%% is the number of the answer in the complete list.
-spec list_results_page(SurveyId, Page, Context) -> #search_result{} when
    SurveyId :: m_rsc:resource_id(),
    Page :: integer() | undefined,
    Context :: z:context().
list_results_page(SurveyId, Page0, Context) when is_integer(SurveyId) ->
    Total = survey_results_count(SurveyId, Context),
    Pages = max(1, (Total + ?RESULTS_PAGELEN - 1) div ?RESULTS_PAGELEN),
    Page = case is_integer(Page0) of
        true -> min(Pages, max(1, Page0));
        false -> 1
    end,
    Offset = (Page - 1) * ?RESULTS_PAGELEN,
    Rows = z_db:assoc("
        select *
        from survey_answers
        where survey_id = $1
        order by created, id
        offset $2
        limit $3",
        [SurveyId, Offset, ?RESULTS_PAGELEN],
        Context),
    Scored = with_scores(SurveyId, Rows, Context),
    Numbered = [
        [ {nr, Nr} | Row ]
        || {Nr, Row} <- lists:zip(lists:seq(Offset + 1, Offset + length(Scored)), Scored)
    ],
    #search_result{
        result = Numbered,
        page = Page,
        pagelen = ?RESULTS_PAGELEN,
        pages = Pages,
        total = Total,
        prev = max(1, Page - 1),
        next = case Page < Pages of
            true -> Page + 1;
            false -> false
        end
    }.

%% @doc The page in the results editor with the given answer.
-spec result_page_nr(SurveyId, AnswerId, Context) -> pos_integer() when
    SurveyId :: m_rsc:resource_id(),
    AnswerId :: integer(),
    Context :: z:context().
result_page_nr(SurveyId, AnswerId, Context) ->
    Before = z_db:q1("
        select count(*)
        from survey_answers a
        join survey_answers b
          on b.id = $2
         and b.survey_id = a.survey_id
        where a.survey_id = $1
          and (a.created, a.id) < (b.created, b.id)",
        [SurveyId, AnswerId],
        Context),
    Before div ?RESULTS_PAGELEN + 1.

-spec single_result(m_rsc:resource_id(), integer(), z:context()) -> list().
single_result(SurveyId, AnswerId, Context) when is_integer(SurveyId), is_integer(AnswerId) ->
    case z_db:assoc_props_row("
            select *
            from survey_answers
            where survey_id = $1 and id = $2",
            [SurveyId, AnswerId],
            Context)
    of
        undefined -> [];
        Row -> filter_single_result(SurveyId, Row, Context)
    end.

%% @doc Retrieve the latest survey result for a user or persistent id.
-spec single_result(SurveyId, UserId, PersistentId, Context ) -> proplists:proplist()
    when SurveyId :: m_rsc:resource_id(),
         UserId :: m_rsc:resource_id() | undefined,
         PersistentId :: binary() | undefined,
         Context :: z:context().
single_result(SurveyId, UserId, PersistentId, Context) ->
    {Clause, Arg} = case z_utils:is_empty(UserId) of
                        true -> {"persistent = $2", PersistentId};
                        false -> {"user_id = $2", UserId}
                    end,
    case z_db:assoc_props_row("
            select *
            from survey_answers
            where survey_id = $1
              and "++Clause++"
            order by id desc
            limit 1",
            [ SurveyId, Arg ],
            Context)
    of
        undefined -> [];
        Row -> filter_single_result(SurveyId, Row, Context)
    end.

%% @private Hide all internal status fields from people who cannot set them.
-spec filter_single_result(SurveyId, Row, Context) -> Row1 when
    SurveyId :: m_rsc:resource_id(),
    Row :: proplists:proplist(),
    Context :: z:context(),
    Row1 :: proplists:proplist().
filter_single_result(SurveyId, Row0, Context) ->
    [Row] = with_scores(SurveyId, [Row0], Context),
    case z_acl:rsc_editable(SurveyId, Context) of
        true ->
            Row;
        false ->
            lists:foldl(
                fun proplists:delete/2,
                Row,
                [status, status_date, status_note, status_modifier_id])
    end.

%% @doc Delete all survey results
-spec delete_results( m_rsc:resource_id(), z:context() ) -> ResultsDeleted:: non_neg_integer().
delete_results(SurveyId, Context) ->
    Result = z_db:q1("
        DELETE FROM survey_answers
        WHERE survey_id = $1",
        [SurveyId],
        Context),
    flush_stats(SurveyId, Context),
    Result.

%% @doc Delete a specific survey results
-spec delete_result( m_rsc:resource_id(), integer(), z:context() ) -> ResultsDeleted:: non_neg_integer().
delete_result(SurveyId, ResultId, Context) ->
    case z_db:q_row("
        select user_id, persistent
        from survey_answers
        where id = $1
          and survey_id = $2",
        [ResultId, SurveyId],
        Context)
    of
        {UserId, Persistent} ->
            Result = z_db:q1("
                DELETE FROM survey_answers
                WHERE id = $2
                  AND survey_id = $1",
                [SurveyId, ResultId],
                Context),
            flush_stats(SurveyId, Context),
            publish(SurveyId, UserId, Persistent, Context),
            Result;
        undefined ->
            0
    end.

%% @doc Delete all survey results for a user or persistent id.
-spec delete_result( SurveyId, UserId, PersistentId, Context ) -> ResultsDeleted
    when SurveyId :: m_rsc:resource_id(),
         UserId :: m_rsc:resource_id() | undefined,
         PersistentId :: binary() | undefined,
         Context :: z:context(),
         ResultsDeleted:: non_neg_integer().
delete_result(SurveyId, UserId, PersistentId, Context) ->
    {Clause, Arg} = case z_utils:is_empty(UserId) of
                        true -> {"persistent = $2", PersistentId};
                        false -> {"user_id = $2", UserId}
                    end,
    Result = z_db:q1("
        DELETE FROM survey_answers
        WHERE " ++ Clause ++ "
          AND survey_id = $1",
        [SurveyId, Arg],
        Context),
    flush_stats(SurveyId, Context),
    publish(SurveyId, UserId, PersistentId, Context),
    Result.


%% @doc Move all answers of a to-be-deleted user to another user.
rsc_merge(WinnerId, LoserId, Context) ->
    z_db:q1("
        update survey_answers
        set user_id = $1
        where user_id = $2",
        [WinnerId, LoserId],
        Context).

%% @private
survey_captions(Id, Context) ->
    case m_rsc:p(Id, blocks, Context) of
        Blocks when is_list(Blocks) ->
            IsAll = is_allowed_results_download(Id, Context),
            [
                {<<"created">>, ?__("Created", Context)} |
                [
                    {maps:get(<<"name">>, Block, undefined), maps:get(<<"prompt">>, Block, undefined)}
                    || Block <- Blocks,
                       IsAll orelse not is_hidden_for_respondents(Block)
                ]
            ];
        _ ->
            []
    end.


%% @private
survey_totals(Id, Context) ->
    Stats = survey_stats(Id, Context),
    case m_rsc:p(Id, <<"blocks">>, Context) of
        Blocks when is_list(Blocks) ->
            All = lists:map(
                fun(Block) ->
                    Name = maps:get(<<"name">>, Block, undefined),
                    Type = maps:get(<<"type">>, Block, undefined),
                    case mod_survey:module_name(Type) of
                        undefined -> undefined;
                        M ->
                            Value = case proplists:get_value(prep_totals, erlang:get_module_info(M, exports)) of
                                3 ->
                                    Vals = proplists:get_value(Name, Stats),
                                    M:prep_totals(Block, Vals, Context);
                                undefined ->
                                    undefined
                            end,
                            {Name, Value}
                    end
                end,
                Blocks),
            AllEmpty = lists:foldl(
                fun(Total, Acc) ->
                    Acc andalso z_utils:is_empty(Total)
                end,
                true,
                All),
            case AllEmpty of
                true -> undefined;
                false -> [ A || A <- All, A =/= undefined ]
            end;
        _ ->
            []
    end.
