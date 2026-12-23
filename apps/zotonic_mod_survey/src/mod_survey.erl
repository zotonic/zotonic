%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2026 Marc Worrell
%% @doc Survey module. Define surveys and generic forms and let people fill them in.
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

-module(mod_survey).
-moduledoc(#{
    zotonic_keywords => ["reference", "content_editor", "module", "surveys", "forms", "export"]
}).
-moduledoc(<<"
Adds survey [resources](/id/doc_glossary#term-resource): user-defined forms that
can be created in the admin interface and filled in by site visitors. The module
renders multi-page forms, validates and stores answers, supports quizzes, and
reports or exports the collected results.


Survey question types
---------------------

| Type | Description |
| ---- | ----------- |
| likert | A scale from completely disagree (1) to completely agree (2 to 10 points, default 5). |
| short answer | A single-line text field with optional validation such as email, date, or numeric. |
| long answer | A multi-line text field. |
| matching | Match each item to one of the supplied options. |
| thurstone | Translatable single or multiple choice, optionally submitting immediately after a choice. |
| multiple choice | Simple choices. Numeric choice values can also be totaled in printable and chart results. Use thurstone for translatable choices. |
| true or false | A boolean question with configurable option text. |
| yes or no | A boolean question with configurable option text. |
| narrative | Inline questions embedded in narrative text. |
| category | Select one resource from a category. |
| country | Select a country. |
| hidden | A hidden value, for example to record that a page was submitted. |
| upload | A file upload for the final page. The upload question has no stored result. Submissions accept JPEG, PNG, GIF, WebP, PDF, plain text and CSV files with matching extensions. Rejected files must be corrected before saving. Image fields accept only the listed images. |
| header | A subheading between questions. |
| prompt | An additional prompt block. |
| text block | Explanatory text between questions. |


Tests and quizzes
-----------------

Thurstone, matching, short answer and long answer questions can be marked as test questions with
`is_test`. This selects their test rendering and makes the configured correct
answers available to the feedback templates. `is_test_direct` shows feedback
while filling in the question.

Scoring is implemented for these questions. In a thurstone
question each choice can have
an `is_correct` flag and `points_int`; the default is one point. A single-choice
question awards the selected correct answer. A multiple-choice question can
award correct selections and correctly omitted wrong selections. With
`is_test_neg`, wrong selections and omitted correct answers subtract their
configured points. The score for an individual question never goes below zero.

A matching question is correct if at least `test_matches_needed` items have
their own option. Without this number all matches are needed. The question
awards one point if it is correct. With `test_points_mode` set to `match` it
awards one point for each correct match, and the number of matches needed only
selects the feedback. The `survey_matching_result` filter returns the checked
matches for use in templates.

A short or long answer question has `test_answers`, each with `words` and
`points_int`; the default is one point. The words are translated, and separated
by commas. A field matches if the answer contains one of its words or phrases,
in any language. Case is ignored and only whole words match. The points of all
matching fields are added. The answer is correct if at least
`test_matches_needed` fields match: a number, or `all`. The default is one field.
The `survey_words_result` filter returns the checked answer for use in templates.

`survey_test_results` stores the calculated total in the answer's `points`
field and annotates the stored answers with their points. Set the survey
property `survey_test_percentage` to the percentage needed to pass.

Saving or replacing answers stores `max_points` and `pass_percentage` with
the submission. Editing the survey leaves saved scores unchanged. Results
without a snapshot use the current maximum and pass mark. The result's
`score` contains the maximum, pass mark, rounded percentage and `is_passed`
based on the unrounded score. It is absent for ungraded submissions.

The `survey_show_results` setting controls whether the final page shows only the
thank-you text, the respondent's result, the respondent's result only after a
pass, or aggregated results.

In the Results editor, choose **Recalculate scores…** to preview the effect
of grading stored answers against the saved survey. Confirmation replaces
points, per-answer scoring annotations and the snapshots. This does not submit
answers, change submission dates or send email. Disabled and removed questions
do not count. New questions increase the maximum even for older submissions.
The dialog reports progress over MQTT to the initiating browser. A full bar
means the transaction committed. If an update fails, all changes roll back.
Only the latest recalculation can be undone. Undo leaves new submissions alone
and refuses to overwrite results edited since recalculation. Deleting a result
also deletes its scoring revision.

Templates can use `survey_test_max_points` to retrieve the maximum score and
the `survey_any_correct_answer` and `survey_any_wrong_answer` filters when
rendering answer feedback.


Editing submitted answers
-------------------------

The `survey_multiple` resource property controls repeat submissions and edits:

* `0` means one final submission; it cannot be edited by the respondent.
* `1` allows multiple submissions, each stored as a new answer.
* `2` allows one submission and lets a logged-in respondent edit their own
  stored answer.

People who can edit the survey resource can edit any of its saved answers by
answer id. A participant can update only their own answer, and only in mode `2`.
Anonymous respondents cannot edit a final submission in this mode. These checks
are made server-side with the `update_result` ACL action; hiding an edit button
is not the access control.

`m_survey:replace_survey_submission/4` recalculates the test score and updates
the answer's `modified` and `modifier_id` fields. The `submitted` date is set
when a new answer is stored. On an edit it is refreshed only when the current
user owns the saved answer; an editor changing somebody else's answer leaves
the original submitted date intact.

Saving intermediate progress is separate from editing a submitted answer. Also
note that edit-after-submit and submission-count limits depend on the selected
survey handler storing results in `survey_answers`.


Disabled questions
------------------

Set `is_disabled` on a question block to omit it when taking the survey.
Disabled questions are excluded from submission, required-answer validation
and the maximum test score. Their blocks and existing answers remain available in results
editing and exports (subject to the existing hide-from-results setting).
When respondents change a submission, disabled answers are carried forward from
the stored row, never from submitted form values. Survey editors can still
correct disabled answers through the result editor.
Question page numbers and named jump destinations are preserved.

Editor-only questions
---------------------

Set `is_editor_only` on a question block when only people with edit permission
on the survey should supply that answer. Editors see the normal input and can
change it. A non-editor sees the question in read-only form, including its
prompt and explanation, and also sees the stored answer when one is present.

This restriction is enforced in both the form flow and the storage layer.
Submitted values for editor-only questions are discarded for non-editors,
including the expanded input names used by narrative and matching questions.
When a non-editor updates an answer, any existing editor-only values are copied
from the stored answer instead of being overwritten. An editor-only question
marked required is not considered missing for a non-editor. When an editor uses
**Save & Email**, editor-only answers are included in the respondent email even
if the survey's normal confirmation settings omit open or all answers.


Answer status
-------------

Every saved answer has optional workflow metadata, separate from the answer
audit fields:

* `status` - a non-negative numeric status index, or `undefined` for no status.
  The bundled interface presents status values 0 through 5 as color swatches.
* `status_date` - UTC date and time of the last status change.
* `status_note` - an optional internal note. It is trimmed and limited to
  65,536 Unicode characters; longer input is truncated safely.
* `status_modifier_id` - the user who last changed the status.

Use `m_survey:set_answer_status/5` to replace all four status fields together.
The answer id must belong to the supplied survey, and the current user must be
allowed to edit that survey. Changing status does not update `modified` or
`modifier_id`, because those fields describe changes to the submitted answers.

Status is internal editor information. `m_survey:single_result/3` and
`single_result/4` remove all status fields when the current user cannot edit the
survey. The read-only `_survey_answer_status.tpl` and the editable
`_survey_answer_status_edit.tpl` apply the same editor check. The latter is
included by `_dialog_survey_answer_status.tpl`, which handles saving through
the `survey_answer_status` submit event.

`_dialog_survey_result_view.tpl` shows an entire saved result without paging.
For editors it combines the status fields with editable editor-only questions;
all respondent answers are read-only and unanswered respondent questions are
omitted. Its `survey_result_view_save` event accepts only status and
editor-only values. Both this view and the final page of the full paged editor
offer **Save & Email**; the extra mail is sent only after the same server-side
answer-edit permission check as a normal save. Post-submit content such as the
reserved `survey_feedback` block, and resultless survey flow-control blocks,
are omitted from the saved-answer view.

Both status templates accept an optional `status_labels` list for values 0
through 5. Without labels they show only the color swatches. For example:

```django
{% include \"_survey_answer_status.tpl\"
    id=id
    answer_id=answer_id
    status_labels=[_\"New\", _\"Accepted\", _\"Rejected\"]
%}
```


Intercepting survey submissions
-------------------------------

When a survey is submitted, the module sends a first `#survey_submit{}`
notification with these fields:

* `id` - id of the submitted survey.
* `handler` - selected handler name, described below.
* `answers` - normalized answers.
* `missing` - names of required answers that were missing.
* `answers_raw` - unprocessed submitted values.

An observer can handle a submission by returning `ok`:

```erlang
observe_survey_submit(#survey_submit{id = SurveyId}, Context) ->
    ?DEBUG(SurveyId),
    ok.
```


Creating a custom survey handler
--------------------------------

The survey edit page has a dropdown of survey handlers. A handler is a survey
resource property that selects how a submission is processed. Handlers are
collected with the `#survey_get_handlers{}` fold notification:

```erlang
observe_survey_get_handlers(#survey_get_handlers{}, All, Context) ->
    [
        {<<\"email_me\">>,
            ?__(<<\"E-mail me when the survey is submitted\">>, Context)}
        | All
    ].
```

The selected value is passed in the `handler` field of `#survey_submit{}`. An
observer should match its handler and return `undefined` for the others:

```erlang
observe_survey_submit(
        #survey_submit{handler = <<\"email_me\">>, id = SurveyId},
        Context) ->
    %% Handle and, if desired, store this submission.
    ok;
observe_survey_submit(#survey_submit{}, _Context) ->
    undefined.
```


Configuration keys
------------------

The result editor can link an answer to a newly created person. Its category
and content group are configured with:

* `mod_survey.person_category`, default `person`.
* `mod_survey.person_content_group`, default `default_content_group`. If empty,
  the active ACL module selects the default content group.


Accepted events
---------------

This module handles the following notifier callbacks:

* `observe_acl_is_allowed/2` checks view, update, delete, and MQTT access for
  survey answers.
* `observe_acl_is_allowed_prop/2` keeps the questions and email addresses out of the
  API and exports for people who cannot edit the survey.
* `observe_admin_edit_blocks/3` adds the survey question blocks to the editor.
* `observe_admin_rscform/3` normalizes page jumps into page-break blocks.
* `observe_export_resource_filename/2`, `observe_export_resource_header/2`, and
  `observe_export_resource_data/2` provide the survey results download.
* `observe_rsc_merge/2` moves answers from a merged resource to the winner.
* `observe_survey_get_handlers/3` adds built-in survey handlers.
* `observe_survey_is_submit/2` checks whether a block submits the survey.
* `observe_survey_submit/2` processes submissions for built-in handlers.
* `observe_tick_24h/2` removes expired intermediate survey results.

Delegate callbacks handled by `event/2` include the `survey_start`,
`survey_back`, `survey_remove_result`, and `survey_remove_result_confirm`
postbacks, and the `survey_next`, `survey_answer_status`, and
`survey_result_view_save` submit events.
">>).
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Survey").
-mod_description("Create and publish questionnaires.").
-mod_prio(400).
-mod_schema(9).
-mod_depends([ admin, mod_wires ]).
-mod_provides([ survey, poll ]).
-mod_config([
        #{
            key => person_category,
            type => string,
            default => "person",
            description => "The category used for the person resource when creating a user from a survey result."
        },
        #{
            key => person_content_group,
            type => string,
            default => "default_content_group",
            description => "The content group used for the person resource when creating a user from a survey result. "
                           "If empty the default group for the current ACL module is used."
        }
    ]).

%% interface functions
-export([
    manage_schema/2,
    event/2,
    observe_admin_edit_blocks/3,
    observe_admin_rscform/3,
    observe_survey_is_submit/2,

    observe_rsc_merge/2,

    observe_export_resource_filename/2,
    observe_export_resource_header/2,
    observe_export_resource_data/2,

    observe_acl_is_allowed/2,
    observe_acl_is_allowed_prop/2,

    observe_tick_24h/2,

    get_page/3,

    register_nonce/1,
    unregister_nonce/1,
    do_submit/4,
    save_submit/2,
    survey_start/2,

    is_page_back_allowed/3,

    enabled_questions/2,
    collect_answers/4,
    render_next_page/8,
    go_button_target/4,
    module_name/1
]).

%% Testing
-export([
    drop_till_page/2,
    go_page/5,
    page_has_feedback_view/2,
    filter_disabled_answers/3
]).

-ifdef(TEST).
-export([upload_fields/3, survey_uploads/4]).
-endif.

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_survey/include/survey.hrl").

% Used for the timeout of the nonce set when starting to fill in
% a survey. After this the nonce is not valid anymore. As this nonce
% is only used to catch quick successions of the submitting the same
% form we can set it to a very long validity.
-define(SURVEY_FILL_NONCE_TIMEOUT, ?WEEK).

%% @doc Schema for mod_survey lives in separate module
manage_schema(What, Context) ->
    survey_schema:manage_schema(What, Context).

event(#postback{message={survey_start, Args}}, Context) ->
    Update = survey_start(Args, Context),
    render_update(Update, Args, Context);

event(#submit{message={survey_next, Args}}, Context) ->
    {id, SurveyId} = proplists:lookup(id, Args),
    {answers, Answers} = proplists:lookup(answers, Args),
    {history, History} = proplists:lookup(history, Args),
    Editing = proplists:get_value(editing, Args),
    SubmitButton = z_context:get_q(<<"z_submitter">>, Context),
    IsValidated = not z_convert:to_bool(z_context:get_q(<<"z_formnovalidate">>, Context)),
    if
        SubmitButton =:= <<"z_survey_back">> ->
            % Back on a form with validation, go to the previous page in the history
            case History of
                [_,PageNr|History1] ->
                    case is_page_back_allowed(SurveyId, PageNr, Context) of
                        true ->
                            render_update(
                                render_next_page(SurveyId, PageNr, exact, Answers, History1, Editing, Args, Context),
                                Args, Context);
                        false ->
                            Context
                    end;
                _History ->
                    render_update(
                        render_next_page(SurveyId, 0, exact, Answers, [], Editing, Args, Context),
                        Args, Context)
            end;
        SubmitButton =:= <<"z_survey_start">> ->
            % Jump to start on a non-linear form - clear history.
            render_update(
                render_next_page(SurveyId, 1, exact, Answers, [], Editing, Args, Context),
                Args, Context);
        SubmitButton =:= <<"z_survey_goto">> ->
            % The side panel of the editor opens the page with the question being edited.
            goto_question(SurveyId, Answers, History, Editing, Args, Context);
        SubmitButton =:= <<"z_survey_save">> ->
            % Save intermediate results, show confirm to stop.
            if
                Editing =:= undefined -> save_page(SurveyId, Answers, Args, Context);
                true -> ok
            end,
            z_render:wire({script, [ {script, <<"z_event('survey-stop-confirm');">>} ]}, Context);
        IsValidated ->
            % Validated submit, query args are assumed to be validated, go to the next page.
            {page_nr, PageNr} = proplists:lookup(page_nr, Args),
            render_update(
                render_next_page(SurveyId, PageNr+1, forward, Answers, History, Editing, Args, Context),
                Args, Context);
        not IsValidated ->
            % Non-validated submit, handle this as a back button and go to the previous page in the history.
            case History of
                [_,PageNr|History1] ->
                    case is_page_back_allowed(SurveyId, PageNr, Context) of
                        true ->
                            render_update(
                                render_next_page(SurveyId, PageNr, exact, Answers, History1, Editing, Args, Context),
                                Args, Context);
                        false ->
                            Context
                    end;
                _History ->
                    render_update(
                        render_next_page(SurveyId, 0, exact, Answers, [], Editing, Args, Context),
                        Args, Context)
            end
    end;

event(#postback{message={survey_back, Args}}, Context) ->
    {id, SurveyId} = proplists:lookup(id, Args),
    {answers, Answers} = proplists:lookup(answers, Args),
    {history, History} = proplists:lookup(history, Args),
    Editing = proplists:get_value(editing, Args),
    case History of
        [_,PageNr|History1] ->
            render_update(
                render_next_page(SurveyId, PageNr, exact, Answers, History1, Editing, Args, Context),
                Args, Context);
        _History ->
            render_update(
                render_next_page(SurveyId, 0, exact, Answers, [], Editing, Args, Context),
                Args, Context)
    end;

event(#postback{message={survey_remove_result_confirm, Args}}, Context) ->
    {id, SurveyId} = proplists:lookup(id, Args),
    {answer_id, AnswerId} = proplists:lookup(answer_id, Args),

    case z_acl:is_allowed(delete_result, #acl_survey{id=SurveyId, answer_id=AnswerId}, Context) of
        true ->
            z_render:wire({confirm, [
                    {is_dangerous_action, true},
                    {text, ?__("Are you sure you want to delete this result?", Context)},
                    {ok, ?__("Delete", Context)},
                    {postback, {survey_remove_result, Args}},
                    {delegate, ?MODULE}
                ]},
                Context);
        false ->
            z_render:growl(?__("You are not allowed to change these results.", Context), Context)
    end;

event(#submit{message={survey_answer_status, Args}}, Context) ->
    {id, SurveyId0} = proplists:lookup(id, Args),
    {answer_id, AnswerId0} = proplists:lookup(answer_id, Args),
    SurveyId = m_rsc:rid(SurveyId0, Context),
    AnswerId = z_convert:to_integer(AnswerId0),
    Status = survey_answer_status(z_context:get_q(<<"status">>, Context)),
    Note = survey_answer_status_note(z_context:get_q(<<"status_note">>, Context, <<>>)),
    case {Status, Note} of
        {{ok, StatusIndex}, {ok, StatusNote}} when is_integer(SurveyId), is_integer(AnswerId) ->
            case m_survey:set_answer_status(SurveyId, AnswerId, StatusIndex, StatusNote, Context) of
                ok ->
                    OnSuccess = proplists:get_all_values(on_success, Args),
                    z_render:wire([
                        {dialog_close, []},
                        {growl, [{text, ?__("Status saved.", Context)}]}
                        | OnSuccess
                    ], Context);
                {error, enoent} ->
                    z_render:growl_error(?__("Sorry, that answer is unknown.", Context), Context);
                {error, eacces} ->
                    z_render:growl_error(?__("You are not allowed to change the status.", Context), Context);
                {error, badarg} ->
                    z_render:growl_error(?__("Sorry, the status could not be saved.", Context), Context)
            end;
        _ ->
            z_render:growl_error(?__("Sorry, the status could not be saved.", Context), Context)
    end;

event(#submit{message={survey_result_view_save, Args}}, Context) ->
    {id, SurveyId0} = proplists:lookup(id, Args),
    {answer_id, AnswerId0} = proplists:lookup(answer_id, Args),
    SurveyId = m_rsc:rid(SurveyId0, Context),
    AnswerId = z_convert:to_integer(AnswerId0),
    Status = survey_answer_status(z_context:get_q(<<"status">>, Context)),
    Note = survey_answer_status_note(z_context:get_q(<<"status_note">>, Context, <<>>)),
    case {Status, Note} of
        {{ok, StatusIndex}, {ok, StatusNote}} when is_integer(SurveyId), is_integer(AnswerId) ->
            save_survey_result_view(SurveyId, AnswerId, StatusIndex, StatusNote, Args, Context);
        _ ->
            z_render:growl_error(?__("Sorry, the survey result could not be saved.", Context), Context)
    end;

event(#postback{message={survey_remove_result, Args}}, Context) ->
    {id, SurveyId} = proplists:lookup(id, Args),
    {answer_id, AnswerId} = proplists:lookup(answer_id, Args),
    case z_acl:is_allowed(delete_result, #acl_survey{id=SurveyId, answer_id=AnswerId}, Context) of
        true ->
            m_survey:delete_result(SurveyId, AnswerId, Context),
            Target = "survey-result-"++z_convert:to_list(AnswerId),
            z_render:wire([
                    {growl, [{text, ?__("Result deleted.", Context)}]},
                    {slide_fade_out, [{target, Target}]}
                ], Context);
        false ->
            z_render:growl(?__("You are not allowed to change these results.", Context), Context)
    end.

%% @private Convert the optional status index without accepting other values.
-spec survey_answer_status(term()) -> {ok, non_neg_integer() | undefined} | error.
survey_answer_status(undefined) ->
    {ok, undefined};
survey_answer_status(<<>>) ->
    {ok, undefined};
survey_answer_status(Status) when is_binary(Status) ->
    try
        survey_answer_status(binary_to_integer(Status))
    catch
        error:badarg -> error
    end;
survey_answer_status(Status) when is_integer(Status), Status >= 0, Status =< 5 ->
    {ok, Status};
survey_answer_status(_) ->
    error.

%% @private Normalize the status note without trusting the submitted value type.
-spec survey_answer_status_note(term()) -> {ok, binary() | undefined} | error.
survey_answer_status_note(undefined) ->
    {ok, undefined};
survey_answer_status_note(Note) when is_binary(Note) ->
    case z_string:trim(Note) of
        <<>> -> {ok, undefined};
        Text -> {ok, Text}
    end;
survey_answer_status_note(_) ->
    error.

%% @private Save the fields exposed by the result view dialog. Respondent
%% answers are not accepted by this endpoint.
save_survey_result_view(SurveyId, AnswerId, Status, Note, Args, Context) ->
    case z_acl:rsc_editable(SurveyId, Context) of
        false ->
            z_render:growl_error(?__("You are not allowed to change these results.", Context), Context);
        true ->
            Questions = case m_rsc:p_no_acl(SurveyId, <<"blocks">>, Context) of
                Blocks when is_list(Blocks) -> Blocks;
                _ -> []
            end,
            EditorQuestions = [
                Question
                || Question <- Questions,
                   z_convert:to_bool(maps:get(<<"is_editor_only">>, Question, false))
            ],
            EditorInputNames = editor_only_input_names(Questions, Context),
            {SubmittedAnswers, _Submitter} = get_args(Context),
            EditorAnswers = [
                Answer
                || {Name, _} = Answer <- group_multiselect(SubmittedAnswers),
                   lists:member(Name, EditorInputNames)
            ],
            {FoundAnswers, Missing} = collect_answers(
                SurveyId,
                EditorQuestions,
                EditorAnswers,
                Context),
            case Missing of
                [] ->
                    StorageAnswers = survey_answers_to_storage(FoundAnswers),
                    save_survey_result_view_1(
                        SurveyId,
                        AnswerId,
                        StorageAnswers,
                        Status,
                        Note,
                        Args,
                        Context);
                _ ->
                    z_render:growl_error(?__("Please fill in all the required fields.", Context), Context)
            end
    end.

save_survey_result_view_1(SurveyId, AnswerId, Answers, Status, Note, Args, Context) ->
    case m_survey:single_result(SurveyId, AnswerId, Context) of
        [] ->
            z_render:growl_error(?__("Sorry, that answer is unknown.", Context), Context);
        Result ->
            case m_survey:replace_editor_only_submission(
                SurveyId,
                AnswerId,
                Answers,
                Context)
            of
                {ok, AnswerId} ->
                    StatusResult = case {
                        proplists:get_value(status, Result),
                        proplists:get_value(status_note, Result)
                    } of
                        {Status, Note} -> ok;
                        _ -> m_survey:set_answer_status(SurveyId, AnswerId, Status, Note, Context)
                    end,
                    maybe_mail_saved_result(StatusResult, SurveyId, AnswerId, Context),
                    render_saved_survey_result_view(
                        StatusResult,
                        SurveyId,
                        AnswerId,
                        Args,
                        Context);
                {error, enoent} ->
                    z_render:growl_error(?__("Sorry, that answer is unknown.", Context), Context);
                {error, eacces} ->
                    z_render:growl_error(?__("You are not allowed to change these results.", Context), Context)
            end
    end.

%% @private Send the complete updated result when the editor used the
%% "Save & Email" submit button. The result is fetched again so that the mail
%% contains respondent answers as well as the fields exposed by this dialog.
-spec maybe_mail_saved_result(StatusResult, SurveyId, AnswerId, Context) -> Result
    when
        StatusResult :: ok | {error, term()},
        SurveyId :: m_rsc:resource_id(),
        AnswerId :: pos_integer(),
        Context :: z:context(),
        Result :: ok | skip | nop.
maybe_mail_saved_result(ok, SurveyId, AnswerId, Context) ->
    case z_context:get_q(<<"submit-email">>, Context) of
        undefined ->
            ok;
        _ ->
            case m_survey:single_result(SurveyId, AnswerId, Context) of
                [] ->
                    ok;
                Result ->
                    Answers = [
                        {Name, proplists:get_value(answer, Answer)}
                        || {Name, Answer} <- proplists:get_value(answers, Result, [])
                    ],
                    maybe_mail(SurveyId, Answers, AnswerId, true, Context)
            end
    end;
maybe_mail_saved_result(_Error, _SurveyId, _AnswerId, _Context) ->
    ok.

render_saved_survey_result_view(ok, _SurveyId, _AnswerId, Args, Context) ->
    OnSuccess = case proplists:get_value(on_success, Args) of
        undefined -> [];
        Actions when is_list(Actions) -> Actions;
        Action1 -> [Action1]
    end,
    z_render:wire([
        {dialog_close, []},
        {growl, [{text, ?__("Survey result saved.", Context)}]}
        | OnSuccess
    ], Context);
render_saved_survey_result_view({error, enoent}, _SurveyId, _AnswerId, _Args, Context) ->
    z_render:growl_error(?__("Sorry, that answer is unknown.", Context), Context);
render_saved_survey_result_view({error, eacces}, _SurveyId, _AnswerId, _Args, Context) ->
    z_render:growl_error(?__("You are not allowed to change these results.", Context), Context);
render_saved_survey_result_view({error, badarg}, _SurveyId, _AnswerId, _Args, Context) ->
    z_render:growl_error(?__("Sorry, the survey result could not be saved.", Context), Context).

%% @doc Append the possible blocks for a survey's edit page.
observe_admin_edit_blocks(#admin_edit_blocks{id=Id}, Menu, Context) ->
    case m_rsc:is_a(Id, survey, Context) of
        true ->
            [
                {100, ?__("Questions", Context), [
                    {survey_truefalse, ?__("True/False", Context)},
                    {survey_yesno, ?__("Yes/No", Context)},
                    {survey_likert, ?__("Likert", Context)},
                    {survey_thurstone, ?__("Thurstone", Context)},
                    {survey_category, ?__("Category", Context)},
                    {survey_matching, ?__("Matching question", Context)},
                    {survey_narrative, ?__("Narrative", Context)},
                    {survey_short_answer, ?__("Short answer", Context)},
                    {survey_long_answer, ?__("Long answer", Context)},
                    {survey_country, ?__("Country select", Context)},
                    {survey_button, ?__("Button", Context)},
                    {survey_page_break, ?__("Page break", Context)},
                    {survey_page_options, ?__("Page options", Context)},
                    {survey_stop, ?__("Stop", Context)},
                    {survey_upload, ?__("File upload", Context)},
                    {survey_multiple_choice, ?__("Multiple choice", Context)}
                ]}
                | Menu
            ];
        false ->
            Menu
    end.

%% @doc Redo the page jumps into correct page break blocks
observe_admin_rscform(#admin_rscform{is_a=IsA}, Post, _Context) ->
    case lists:member(survey, IsA) of
        true -> survey_admin:admin_rscform(Post);
        false -> Post
    end.


%% @doc Check if the given block is a survey question with submit button
observe_survey_is_submit(#survey_is_submit{block=Q}, _Context) ->
    case maps:get(<<"type">>, Q, undefined) of
        <<"survey_page_options">> -> undefined;
        <<"survey_page_break">> -> undefined;
        <<"survey_button">> -> true;
        <<"survey_", _/binary>> -> maps:get(<<"input_type">>, Q, undefined) =:= <<"submit">>;
        _ -> undefined
    end.

%% @doc Rename the answers of the loser to the winner
observe_rsc_merge(#rsc_merge{winner_id=WinnerId, loser_id=LoserId}, Context) ->
    m_survey:rsc_merge(WinnerId, LoserId, Context).

%% @doc Fetch the filename for the export
observe_export_resource_filename(#export_resource_filename{dispatch=survey_results_download, id=Id}, Context) ->
    case m_survey:is_allowed_results_download(Id, Context) of
        true ->
            Filename = lists:flatten([
                            "survey-",
                            integer_to_list(Id),
                            case m_rsc:p(Id, <<"slug">>, Context) of
                                undefined -> "";
                                <<>> -> "";
                                Slug -> [$-|z_convert:to_list(Slug)]
                            end]),
            {ok, Filename};
        false ->
            throw({stop_request, 403})
    end;
observe_export_resource_filename(#export_resource_filename{}, _Context) ->
    undefined.

%% @doc Fetch the header for the survey download
observe_export_resource_header(#export_resource_header{
        dispatch = survey_results_download,
        id = Id,
        content_type = ContentType
    }, Context) ->
    case m_survey:is_allowed_results_download(Id, Context) of
        true ->
            IsAnonymous = z_convert:to_bool(z_context:get_q(<<"anonymous">>, Context)),
            IsIncludeStatus = z_convert:to_bool(z_context:get_q(<<"status">>, Context)),
            {Hs, Prompts, Data} = m_survey:survey_results_prompts(
                Id,
                IsAnonymous,
                IsIncludeStatus,
                Context),
            Data1 = [ Row || {_Id, Row} <- Data ],
            ExportData = case is_include_prompts(ContentType, Context) of
                true -> [ Prompts | Data1 ];
                false -> Data1
            end,
            {ok, Hs, ExportData};
        false ->
            throw({stop_request, 403})
    end;
observe_export_resource_header(#export_resource_header{}, _Context) ->
    undefined.

%% @doc Fetch all ids making up the export, handles collections and search queries.
observe_export_resource_data(#export_resource_data{dispatch=survey_results_download, state=Data}, _Context) ->
    {ok, Data, undefined};
observe_export_resource_data(#export_resource_data{}, _Context) ->
    undefined.

is_include_prompts(ContentType, Context) ->
    case z_context:get_q(<<"prompts">>, Context) of
        undefined ->
            not is_json_content_type(ContentType);
        Value ->
            z_convert:to_bool(Value)
    end.

is_json_content_type({<<"application">>, <<"json">>, _Options}) ->
    true;
is_json_content_type(<<"application/json", _/binary>>) ->
    true;
is_json_content_type(_ContentType) ->
    false.

%% @doc Check access to the survey answers.
observe_acl_is_allowed(#acl_is_allowed{
        action = view_result,
        object = #acl_survey{
            id = SurveyId,
            answer_id = AnswerId
        }}, Context) ->
    z_acl:rsc_editable(SurveyId, Context) orelse m_survey:is_answer_user(AnswerId, Context);
observe_acl_is_allowed(#acl_is_allowed{
        action = update_result,
        object = #acl_survey{
            id = SurveyId,
            answer_id = AnswerId
        }}, Context) ->
    z_acl:rsc_editable(SurveyId, Context)
    orelse (        z_convert:to_integer(m_rsc:p_no_acl(SurveyId, <<"survey_multiple">>, Context)) =:= 2
            andalso m_survey:is_answer_user(AnswerId, Context));
observe_acl_is_allowed(#acl_is_allowed{
        action = delete_result,
        object = #acl_survey{ id = SurveyId }}, Context) ->
    z_acl:rsc_editable(SurveyId, Context);
observe_acl_is_allowed(#acl_is_allowed{
    action = Action,
    object = #acl_mqtt{
        topic = [ <<"user">>, UserId, <<"survey-submission">>, SurveyId | _ ]
    }}, Context) when Action =:= subscribe; Action =:= publish ->
    CurrentUser = z_acl:user(Context),
    UserId1 = m_rsc:rid(UserId, Context),
    SurveyId1 = m_rsc:rid(SurveyId, Context),
    if
        UserId1 =:= CurrentUser ->
            z_acl:rsc_visible(SurveyId1, Context);
        true ->
            z_acl:rsc_editable(SurveyId1, Context)
    end;
observe_acl_is_allowed(#acl_is_allowed{}, _Context) ->
    undefined.

%% @doc The questions contain the correct answers, the feedback and the editor-only questions,
%% and the email addresses are internal. Pages can use them, but only editors can fetch them as
%% raw data with the API or an export.
observe_acl_is_allowed_prop(#acl_is_allowed_prop{
        action = export,
        object = Id,
        prop = Prop
    }, Context) when is_integer(Id), (Prop =:= <<"blocks">> orelse Prop =:= <<"survey_email">>) ->
    case m_rsc:is_a(Id, survey, Context) andalso not z_acl:rsc_editable(Id, Context) of
        true -> false;
        false -> undefined
    end;
observe_acl_is_allowed_prop(#acl_is_allowed_prop{}, _Context) ->
    undefined.

%% @doc Every day prune old saved intermediate survey results.
observe_tick_24h(tick_24h, Context) ->
    m_survey_saved:prune_saved(Context).


-spec survey_start(Args, Context) -> Update when
    Args :: proplists:proplist(),
    Context :: z:context(),
    Update :: z:context() | #render{}.
survey_start(Args, Context) ->
    {id, SurveyId} = proplists:lookup(id, Args),
    AnswerId = z_convert:to_integer(proplists:get_value(answer_id, Args)),
    case is_integer(AnswerId) andalso z_acl:rsc_editable(SurveyId, Context) of
        true ->
            {Answers, ResultUserId} = case m_survey:single_result(SurveyId, AnswerId, Context) of
                [] ->
                    {[], undefined};
                Result ->
                    As = proplists:get_value(answers, Result, []),
                    As1 = lists:map(
                        fun({QName, Ans}) ->
                            Answer = proplists:get_value(answer, Ans),
                            {QName, Answer}
                        end,
                        As),
                    {As1, proplists:get_value(user_id, Result)}
            end,
            Editing = {editing, AnswerId, undefined},
            Args1 = [
                {answer_user_id, ResultUserId},
                {survey_session_nonce, z_nonce:nonce(?SURVEY_FILL_NONCE_TIMEOUT)},
                {viewer, proplists:get_value(viewer, Args)},
                {element_id, proplists:get_value(element_id, Args)}
                | proplists:delete(answer_user_id,
                    proplists:delete(survey_session_nonce,
                        proplists:delete(viewer,
                            proplists:delete(element_id, Args))))
            ],
            render_next_page(SurveyId, 1, exact, Answers, [], Editing, Args1, Context);
        false ->
            Editing = proplists:get_value(editing, Args),
            MaybePrevArgs = case m_survey:is_save_intermediate(SurveyId, Context) of
                true when Editing =:= undefined ->
                    m_survey_saved:get_saved(SurveyId, Context);
                _ ->
                    {error, enoent}
            end,
            case MaybePrevArgs of
                {ok, #{
                    <<"page_nr">> := PageNr,
                    <<"saved_args">> := PrevArgs
                }} ->
                    {answers, Answers} = proplists:lookup(answers, PrevArgs),
                    History = proplists:get_value(history, PrevArgs, []),
                    PrevArgs1 = [
                        {survey_session_nonce, z_nonce:nonce(?SURVEY_FILL_NONCE_TIMEOUT)},
                        {viewer, proplists:get_value(viewer, Args)},
                        {element_id, proplists:get_value(element_id, Args)}
                        | proplists:delete(survey_session_nonce,
                            proplists:delete(viewer,
                                proplists:delete(element_id, PrevArgs)))
                    ],
                    render_next_page(SurveyId, PageNr, exact, Answers, History, undefined, PrevArgs1, Context);
                {error, _} ->
                    Answers = normalize_answers(proplists:get_value(answers, Args)),
                    Args1 = [
                        {answer_user_id, z_acl:user(Context)},
                        {survey_session_nonce, z_nonce:nonce(?SURVEY_FILL_NONCE_TIMEOUT)}
                        | proplists:delete(answer_user_id,
                            proplists:delete(survey_session_nonce, Args))
                    ],
                    render_next_page(SurveyId, 1, exact, Answers, [], Editing, Args1, Context)
            end
    end.

%% @doc Fetch enabled blocks for a survey page, preserving its page number.
get_page(Id, Nr, #context{} = Context) when is_integer(Nr) ->
    case m_rsc:p(Id, <<"blocks">>, Context) of
        Qs when is_list(Qs) ->
            case go_page(Nr, Qs, [], exact, Context) of
                {Page, PageNr} -> {enabled_questions(Page, undefined), PageNr};
                Other -> Other
            end;
        _ ->
            []
    end.

%% @doc Register a nonce to prevent duplicate form submits by people
%% clicking multiple times on the submit button.
-spec register_nonce(SessionNonce) -> ok | {error, Reason} when
    SessionNonce :: binary() | undefined,
    Reason :: duplicate | overload | key | expired.
register_nonce(undefined) ->
    ok;
register_nonce(<<>>) ->
    ok;
register_nonce(SessionNonce) when is_binary(SessionNonce) ->
    z_nonce:register(SessionNonce).

-spec unregister_nonce(SessionNonce) -> ok | {error, key} when
    SessionNonce :: binary() | undefined.
unregister_nonce(undefined) ->
    ok;
unregister_nonce(<<>>) ->
    ok;
unregister_nonce(SessionNonce) when is_binary(SessionNonce) ->
    z_nonce:unregister(SessionNonce).


%%====================================================================
%% support functions
%%====================================================================


%% @doc Show the page with the question named in the "z_survey_goto" argument. Only for editors
%% testing the survey, as this passes the page jumps and the validation of the current page.
goto_question(SurveyId, Answers, History, undefined, Args, Context) ->
    Name = z_convert:to_binary(z_context:get_q(<<"z_survey_goto">>, Context)),
    Blocks = m_rsc:p(SurveyId, <<"blocks">>, Context),
    case z_acl:rsc_editable(SurveyId, Context) andalso is_list(Blocks) of
        true ->
            case fetch_question_name(Blocks, Name, 1, in_q) of
                {[_|_], PageNr} ->
                    render_update(
                        render_next_page(SurveyId, PageNr, exact, Answers, History, undefined, Args, Context),
                        Args, Context);
                _NotFound ->
                    Context
            end;
        false ->
            Context
    end;
goto_question(_SurveyId, _Answers, _History, _Editing, _Args, Context) ->
    Context.

%% @doc Check if the given page is configured to allow to go back to that page
%% from a later page.
-spec is_page_back_allowed(SurveyId, PageNr, Context) -> boolean() when
    SurveyId :: m_rsc:resource_id(),
    PageNr :: integer(),
    Context :: z:context().
is_page_back_allowed(SurveyId, PageNr, Context) ->
    case m_rsc:p(SurveyId, <<"blocks">>, Context) of
        Questions when is_list(Questions) ->
            case drop_till_page(PageNr, Questions) of
                {[], _} ->
                    false;
                {L, _} ->
                    is_page_back_allowed(takepage(L))
            end;
        _ ->
            false
    end.

is_page_back_allowed(L) ->
    not lists:any(fun has_no_page_back_option/1, L).

has_no_page_back_option(#{ <<"type">> := <<"survey_page_options">>, <<"is_no_back">> := IsHideBack }) ->
    IsHideBack;
has_no_page_back_option(_) ->
    false.


%% @doc If the survey is set to save intermediate results then those are saved to the
%% survey_saved model.
-spec maybe_save_intermediate_results(Editing, SurveyId, PageNr, SubmitArgs, Context) -> ok | {error, Reason} when
    Editing :: term() | undefined,
    SurveyId :: m_rsc:resource_id(),
    PageNr :: non_neg_integer(),
    SubmitArgs :: proplists:proplist(),
    Context :: z:context(),
    Reason :: term().
maybe_save_intermediate_results(undefined, SurveyId, PageNr, SubmitArgs, Context) ->
    case m_survey:is_save_intermediate(SurveyId, Context) of
        true -> m_survey_saved:put_saved(SurveyId, PageNr, SubmitArgs, Context);
        _ -> ok
    end;
maybe_save_intermediate_results(_Editing, _SurveyId, _PageNr, _SubmitArgs, _Context) ->
    ok.

normalize_answers(undefined) -> [];
normalize_answers(L) -> lists:map(fun normalize_answer/1, L).

normalize_answer(A) when is_binary(A) -> {A, <<"1">>};
normalize_answer(A) when is_atom(A) -> {z_convert:to_binary(A), <<"1">>};
normalize_answer({A, undefined}) -> {z_convert:to_binary(A), <<>>};
normalize_answer({A, true}) -> {z_convert:to_binary(A), <<"1">>};
normalize_answer({A, false}) -> {z_convert:to_binary(A), <<"0">>};
normalize_answer({A, [B|_] = V}) when is_binary(B) -> {z_convert:to_binary(A), V};
normalize_answer({A, [L|_] = V}) when is_list(L) ->
    V1 = [ z_convert:to_binary(X) || X <- V ],
    {z_convert:to_binary(A), V1};
normalize_answer({A, V}) -> {z_convert:to_binary(A), z_convert:to_binary(V)};
normalize_answer([A, V]) -> normalize_answer({A,V}).


render_update(#context{} = RenderContext, _Args, _Context) ->
    RenderContext;
render_update(#render{} = Render, Args, Context) ->
    TargetId = proplists:get_value(element_id, Args, <<"survey-question">>),
    z_render:update(TargetId, Render, Context).

%% @doc Merge the current submit with the known answers and save the intermediate results.
save_page(SurveyId, Answers, Args, Context) when is_integer(SurveyId) ->
    case m_survey:is_save_intermediate(SurveyId, Context) of
        true ->
            AnswersNoValidate = z_convert:to_list(proplists:get_value(answers_novalidate, Args, [])),
            {SubmittedAnswers, _Submitter0} = get_args(Context),
            SubmittedAnswers1 = filter_disabled_answers(
                m_rsc:p(SurveyId, <<"blocks">>, Context),
                filter_editor_only_answers(SurveyId, group_multiselect(SubmittedAnswers), Context),
                Context),
            % Remove the newly submitted question answers from both the validated and the unvalidated lists.
            % The user could be backing through multiple pages, effectively removing the answers from the validated answers.
            Answers1 = lists:foldl(fun({Arg,_Val}, Acc) -> proplists:delete(Arg, Acc) end, Answers, SubmittedAnswers1),
            AnswersNoValidate1 = lists:foldl(fun({Arg,_Val}, Acc) -> proplists:delete(Arg, Acc) end, AnswersNoValidate, SubmittedAnswers1),
            AnswersNoValidate2 = AnswersNoValidate1 ++ SubmittedAnswers1,
            SavedArgs = [
                {answers, Answers1},
                {answers_novalidate, AnswersNoValidate2}
                | proplists:delete(answers,
                    proplists:delete(answers_novalidate, Args))
            ],
            PageNr = proplists:get_value(page_nr, Args, 1),
            m_survey_saved:put_saved(SurveyId, PageNr, SavedArgs, Context);
        false ->
            ok
    end.

%% @doc Fetch the next page from the survey, update the page view
-spec render_next_page(SurveyId, PageNr, Direction, Answers, History, Editing, Args, Context) -> Result
    when SurveyId :: m_rsc:resource_id(),
         PageNr :: non_neg_integer(),
         Direction :: exact|forward,
         Answers :: list(),
         History :: list(),
         Editing :: term()|undefined,
         Args :: proplists:proplist(),
         Context :: z:context(),
         Result :: #render{} | z:context().
render_next_page(SurveyId, 0, _Direction, _Answers, _History, _Editing, Args, Context) when is_integer(SurveyId) ->
    case z_convert:to_binary(proplists:get_value(viewer, Args)) of
        <<"overlay">> ->
            z_render:overlay_close(Context);
        <<"dialog">> ->
            z_render:dialog_close(Context);
        _ ->
            z_render:wire({redirect, [{id, SurveyId}]}, Context)
    end;
render_next_page(SurveyId, PageNr, Direction, Answers, History, Editing, Args, Context) when is_integer(SurveyId) ->
    IsNonLinear = z_convert:to_bool(m_rsc:p(SurveyId, <<"is_survey_non_lineair">>, Context)),
    Viewer = z_convert:to_binary(proplists:get_value(viewer, Args)),
    AnswersNoValidate = z_convert:to_list(proplists:get_value(answers_novalidate, Args, [])),
    {Answers2, AnswersNoValidate2, Submitter} = case proplists:get_value(is_feedback_view, Args) of
        true ->
            {Answers, AnswersNoValidate, proplists:get_value(feedback_submitter, Args)};
        _ ->
            {SubmittedAnswers, Submitter0} = get_args(Context),
            SubmittedAnswers0 = filter_editor_only_answers(
                SurveyId,
                group_multiselect(SubmittedAnswers),
                Context),
            SubmittedAnswers1 = case Editing of
                undefined -> filter_disabled_answers(
                    m_rsc:p(SurveyId, <<"blocks">>, Context), SubmittedAnswers0, Context);
                _ -> SubmittedAnswers0
            end,
            % Remove the newly submitted question answers from both the validated and the unvalidated lists.
            % The user could be backing through multiple pages, effectively removing the answers from the validated answers.
            AnswersWithoutSubmitted = lists:foldl(fun({Arg,_Val}, Acc) -> proplists:delete(Arg, Acc) end, Answers, SubmittedAnswers1),
            AnswersNoValidateWithoutSubmitted = lists:foldl(fun({Arg,_Val}, Acc) -> proplists:delete(Arg, Acc) end, AnswersNoValidate, SubmittedAnswers1),
            IsValidated = not z_convert:to_bool(z_context:get_q(<<"z_formnovalidate">>, Context)),
            if
                IsValidated ->
                    % Forward or back - form was validated.
                    % The answers are added to the set of validated answers and removed from the set
                    % of non validated answers.
                    {AnswersWithoutSubmitted ++ SubmittedAnswers1, AnswersNoValidateWithoutSubmitted, Submitter0};
                not IsValidated, Direction =:= exact, not IsNonLinear ->
                    % Back or jump on normal linear form - form was not validated.
                    % The submitted answers are removed from the set of validated answers and added to the
                    % set of non validated answers.
                    {AnswersWithoutSubmitted, AnswersNoValidateWithoutSubmitted ++ SubmittedAnswers1, Submitter0};
                not IsValidated, Direction =:= exact, IsNonLinear ->
                    % Back or jump on non-linear form - form was not validated.
                    % Do not update the set of validated answers as-is, no answers are removed when going back
                    % in a non-lineair form.
                    {Answers, AnswersNoValidateWithoutSubmitted ++ SubmittedAnswers1, Submitter0}
            end
    end,
    case m_rsc:p(SurveyId, <<"blocks">>, Context) of
        Questions when is_list(Questions) ->

            IsFeedbackNeeded = Direction =:= forward
                        andalso proplists:get_value(is_feedback_view, Args) =/= true
                        andalso page_has_feedback_view(PageNr - 1, Questions),

            {Next, IsFeedbackView} = if
                Submitter =:= <<"z_survey_back">>;
                Submitter =:= <<"z_survey_start">> ->
                    % Direct navigation requested, do not show the feedback
                    {go_page(PageNr, Questions, Answers2, Direction, Context), false};
                IsFeedbackNeeded ->
                    % Show the answers feedback for the current page.
                    {go_page(PageNr-1, Questions, Answers2, exact, Context), true};
                Submitter =:= undefined ->
                    {go_page(PageNr, Questions, Answers2, Direction, Context), false};
                true ->
                    DisabledSubmitter = case lists:search(fun(Q) ->
                        maps:get(<<"name">>, Q, undefined) =:= Submitter
                    end, Questions) of
                        {value, Button} -> is_question_disabled(Button);
                        false -> false
                    end,
                    case DisabledSubmitter andalso Editing =:= undefined of
                        true -> {go_page(PageNr, Questions, Answers2, Direction, Context), false};
                        false -> {go_button_target(Submitter, Questions, Answers2, Context), false}
                    end
            end,

            case Next of
                {L, NewPageNr} when is_list(L) ->

                    % Maybe save the intermediate results.
                    SavedArgs = [
                        {answers, Answers2},
                        {answers_novalidate, AnswersNoValidate2},
                        {page_nr, NewPageNr},
                        {is_feedback_view, false}
                        | proplists:delete(answers,
                            proplists:delete(answers_novalidate,
                                proplists:delete(page_nr,
                                    proplists:delete(is_feedback_view, Args))))
                    ],
                    maybe_save_intermediate_results(Editing, SurveyId, PageNr, SavedArgs, Context),

                    AnswersFeedback = if
                        IsFeedbackView ->
                            {CollectFoundAnswers, _CollectMissing} = collect_answers(SurveyId, Questions, Answers2, Context),
                            survey_answers_to_storage(CollectFoundAnswers);
                        true ->
                            undefined
                    end,

                    {ReadOnlyFoundAnswers, _ReadOnlyMissing} = collect_answers(
                        SurveyId,
                        Questions,
                        Answers2 ++ AnswersNoValidate2,
                        Context),
                    ReadOnlyAnswerBlocks = [ Name || {Name, _} <- ReadOnlyFoundAnswers ],
                    ReadOnlyAnswers = survey_answers_to_storage(ReadOnlyFoundAnswers),

                    % A new list of questions, PageNr might be another than expected
                    TargetId = proplists:get_value(element_id, Args, <<"survey-question">>),
                    SurveySessionNonce = proplists:get_value(survey_session_nonce, Args),
                    Vars = [
                        {id, SurveyId},
                        {element_id, TargetId},
                        {page_nr, NewPageNr},
                        {questions, enabled_questions(L, Editing)},
                        {pages, count_pages(Questions)},
                        {answers, Answers2},
                        {answers_novalidate, AnswersNoValidate2},
                        {answer_user_id, answer_user_id(Editing, Args, Context)},
                        {history, push_history(NewPageNr, History)},
                        {editing, Editing},
                        {viewer, Viewer},
                        {survey_session_nonce, SurveySessionNonce},
                        {is_feedback_view, IsFeedbackView},
                        {feedback_result, #{ <<"answers">> => AnswersFeedback}},
                        {readonly_result, #{ <<"answers">> => ReadOnlyAnswers}},
                        {readonly_answer_blocks, ReadOnlyAnswerBlocks},
                        {feedback_submitter, Submitter}
                    ],
                    #render{template="_survey_question_page.tpl", vars=Vars};

                {error, {not_found, Name}} ->
                    ?LOG_ERROR(#{
                        text => <<"Survey error, page not found">>,
                        in => zotonic_mod_survey,
                        result => error,
                        reason => page_not_found,
                        survey_id => SurveyId,
                        page_name => Name
                    }),
                    NameSafe = z_html:escape(Name),
                    #context{} = z_render:growl_error(<<"Error in survey, could not find page ", NameSafe/binary>>, Context);

                {error, Reason} ->
                    ?LOG_ERROR(#{
                        text => <<"Survey error evaluating submit">>,
                        in => zotonic_mod_survey,
                        result => error,
                        reason => Reason,
                        page_nr => PageNr,
                        survey_id => SurveyId
                    }),
                    z_render:growl_error("Error evaluating submit.", Context);

                stop ->
                    render_next_page(SurveyId, 0, Direction, Answers, History, Editing, Args, Context);

                submit ->
                    %% That was the last page. Show a thank you and save the result.
                    case do_submit(SurveyId, Questions, Answers2, Editing, Args, Context) of
                        ok ->
                            IsShowResults = z_convert:to_bool(m_rsc:p(SurveyId, <<"survey_show_results">>, Context)),
                            render_result_page(SurveyId, Editing, IsShowResults, History, Viewer, Args, Context);
                        {ok, #context{} = SubmitContext} ->
                            SubmitContext;
                        {ok, #render{} = SubmitRender} ->
                            SubmitRender;
                        {error, Reason} ->
                            ?LOG_WARNING(#{
                                in => zotonic_mod_survey,
                                text => <<"Survey submission error">>,
                                result => error,
                                reason => Reason,
                                survey_id => SurveyId
                            }),
                            #render{
                                template="_survey_error.tpl",
                                vars=[
                                    {id, SurveyId},
                                    {history, History},
                                    {viewer, Viewer}
                                ]}
                    end
            end;
        _NoBlocks ->
            % No survey defined, show an error page.
            #render{
                template="_survey_error.tpl",
                vars=[
                    {id, SurveyId},
                    {viewer, Viewer}
                ]}
    end.

%% Only a new response can default to the current user. An existing
%% response without a user must never pick up the editor's profile.
answer_user_id(Editing, Args, Context) ->
    case proplists:get_value(answer_user_id, Args) of
        undefined when Editing =:= undefined -> z_acl:user(Context);
        UserId -> UserId
    end.

push_history(PageNr, []) -> [ PageNr ];             % first page
push_history(PageNr, [PageNr|_] = H) -> H;          % stay
push_history(PageNr, [_,PageNr|H]) -> [PageNr|H];   % back
push_history(PageNr, H) -> [ PageNr | H ].          % forward

page_has_feedback_view(0, _Qs) ->
    false;
page_has_feedback_view(Nr, Qs) ->
    case drop_till_page(Nr, Qs) of
        {[], _Nr} -> false;
        {L, _Nr1} ->
            %% The read-only feedback form cannot resubmit a browser file input.
            Page = takepage(L),
            has_feedback(Page)
                andalso not is_page_back_allowed(Page)
                andalso not lists:any(fun
                    (#{<<"type">> := <<"survey_upload">>} = Q) -> not is_question_disabled(Q);
                    (_) -> false
                end, Page)
    end.

has_feedback([]) -> false;
has_feedback([B|Bs]) ->
    case is_page_end(B) of
        true -> false;
        false ->
            case not is_question_disabled(B) andalso has_feedback_1(B) of
                true -> true;
                false -> has_feedback(Bs)
            end
    end.

has_feedback_1(#{ <<"is_test_direct">> := true }) ->
    false;
has_feedback_1(B) ->
    not z_utils:is_empty(maps:get(<<"test_correct">>, B, undefined))
    orelse not z_utils:is_empty(maps:get(<<"test_wrong">>, B, undefined)).


-spec render_result_page(SurveyId, Editing, IsShowResults, History, Viewer, Args, Context) -> Result when
    SurveyId :: m_rsc:resource_id(),
    Editing :: undefined | {editing, AnswerId, list()},
    AnswerId :: integer(),
    IsShowResults :: boolean(),
    History :: list(),
    Viewer :: binary(),
    Args :: list(),
    Context :: z:context(),
    Result :: z:context() | #render{}.
render_result_page(SurveyId, undefined, true, History, Viewer, _Args, _Context) ->
    #render{
        template="_survey_results.tpl",
        vars=[
            {id, SurveyId},
            {inline, true},
            {history, History},
            {viewer, Viewer}
        ]
    };
render_result_page(SurveyId, undefined, false, History, Viewer, _Args, _Context) ->
    #render{
        template="_survey_end.tpl",
        vars=[
            {id, SurveyId},
            {history, History},
            {viewer, Viewer}
        ]
    };
render_result_page(SurveyId, {editing, AnswerId, []}, _IsShowResults, _History, Viewer, _Args, Context) ->
    Context1 = z_render:update(
            "survey-results",
            #render{
                template="_admin_survey_editor_results.tpl",
                vars=[
                    {id, SurveyId},
                    {page, m_survey:result_page_nr(SurveyId, AnswerId, Context)},
                    {viewer, Viewer}
                ]
            },
            Context),
    viewer_close(Viewer, Context1);
render_result_page(SurveyId, {editing, _AnswerId, undefined}, true, History, Viewer, _Args, _Context) ->
    #render{
        template="_survey_results.tpl",
        vars=[
            {id, SurveyId},
            {inline, true},
            {history, History},
            {viewer, Viewer}
        ]
    };
render_result_page(SurveyId, {editing, _AnswerId, undefined}, false, _History, Viewer, _Args, _Context) ->
    #render{
        template="_survey_end_edit.tpl",
        vars=[
            {id, SurveyId},
            {inline, true},
            {is_editing, true},
            {viewer, Viewer}
        ]
    };
render_result_page(SurveyId, {editing, _AnswerId, Actions}, true, History, Viewer, Args, Context) ->
    ContextActions = z_render:wire(Actions, Context),
    TargetId = proplists:get_value(element_id, Args, <<"survey-question">>),
    z_render:update(
        TargetId,
        #render{
            template="_survey_results.tpl",
            vars=[
                {id, SurveyId},
                {inline, true},
                {history, History},
                {viewer, Viewer}
            ]
        },
        ContextActions);
render_result_page(_SurveyId, {editing, _AnswerId, Actions}, false, _History, Viewer, _Args, Context) ->
    ContextActions = z_render:wire(Actions, Context),
    viewer_close(Viewer, ContextActions).

viewer_close(<<"dialog">>, Context) ->
    z_render:dialog_close(Context);
viewer_close(<<"overlay">>, Context) ->
    z_render:overlay_close(Context);
viewer_close(_, Context) ->
    Context.


get_args(Context) ->
    Args = [ {K,V} || {K,V} <- z_context:get_q_all_noz(Context), is_binary(V), K =/= <<"*">> ],
    Submitter = z_context:get_q(<<"z_submitter">>, Context),
    Buttons = proplists:get_all_values(<<"survey$button">>, Args),
    WithButtons = lists:foldl(
        fun
            (B, Acc) when B =:= Submitter ->
                [ {B,<<"yes">>} | proplists:delete(B, Acc) ];
            (B, Acc) ->
                [ {B, <<"no">>} | Acc ]
        end,
        Args,
        Buttons),
    Args1 = lists:filter(
        fun
            ({<<"survey$button">>, _}) -> false;
            ({_, _}) -> true
        end,
        WithButtons),
    Submitter1 = case lists:member(Submitter, Buttons) of
        true -> Submitter;
        false -> undefined
    end,
    {Args1, Submitter1}.

group_multiselect([]) ->
    [];
group_multiselect(As) ->
    group_multiselect(lists:sort(As), undefined, [], []).

group_multiselect([], K, [V], Acc) -> [{K,V}|Acc];
group_multiselect([], K, Vs, Acc) -> [{K,Vs}|Acc];
group_multiselect([{K,V}|KVs], undefined, [], Acc) -> group_multiselect(KVs, K, [V], Acc);
group_multiselect([{K,V}|KVs], K, Vs, Acc) -> group_multiselect(KVs, K, [V|Vs], Acc);
group_multiselect([{K,V}|KVs], K1, [V1], Acc) -> group_multiselect(KVs, K, [V], [{K1,V1}|Acc]);
group_multiselect([{K,V}|KVs], K1, V1s, Acc) -> group_multiselect(KVs, K, [V], [{K1,V1s}|Acc]).


%% @doc Omit disabled questions for respondents and maximum score calculation.
%% Keep all questions when editing results.
-spec enabled_questions([map()], term()) -> [map()].
enabled_questions(Questions, undefined) ->
    [ Q || Q <- Questions, not is_question_disabled(Q) ];
enabled_questions(Questions, _Editing) ->
    Questions.

is_question_disabled(Question) ->
    z_convert:to_bool(maps:get(<<"is_disabled">>, Question, false)).

%% @doc Ignore respondent input for disabled questions, including compound inputs.
-spec filter_disabled_answers([map()] | undefined, list(), z:context()) -> list().
filter_disabled_answers(Questions, Answers, Context) when is_list(Questions) ->
    Names = lists:append([
        question_input_names(Q, Context) || Q <- Questions, is_question_disabled(Q)
    ]),
    [ Answer || {Name, _} = Answer <- Answers, not lists:member(Name, Names) ];
filter_disabled_answers(_Questions, Answers, _Context) ->
    Answers.


%% @doc Ignore submitted values for editor-only questions when the current user
%% cannot edit the survey. Existing values remain in the accumulated answers.
filter_editor_only_answers(SurveyId, SubmittedAnswers, Context) ->
    case z_acl:rsc_editable(SurveyId, Context) of
        true ->
            SubmittedAnswers;
        false ->
            Questions = m_rsc:p(SurveyId, <<"blocks">>, Context),
            EditorOnlyNames = editor_only_input_names(Questions, Context),
            [
                Answer
                || {Name, _} = Answer <- SubmittedAnswers,
                   not lists:member(Name, EditorOnlyNames)
            ]
    end.

editor_only_input_names(Questions, Context) when is_list(Questions) ->
    lists:usort(lists:append([
        question_input_names(Question, Context)
        || Question <- Questions,
           z_convert:to_bool(maps:get(<<"is_editor_only">>, Question, false))
    ]));
editor_only_input_names(_Questions, _Context) ->
    [].

question_input_names(#{ <<"type">> := <<"survey_narrative">> } = Question, Context) ->
    Narrative = z_trans:lookup_fallback(maps:get(<<"narrative">>, Question, <<>>), Context),
    {_Parts, Inputs} = filter_survey_prepare_narrative:parse(Narrative),
    [ z_convert:to_binary(Name) || {_IsSelect, Name} <- Inputs ];
question_input_names(#{ <<"type">> := <<"survey_matching">>, <<"name">> := Name } = Question, Context) ->
    Prepared = filter_survey_prepare_matching:survey_prepare_matching(Question, Context),
    [ iolist_to_binary([Name, $_, ItemName]) || {ItemName, _} <- maps:get(<<"items">>, Prepared, []) ];
question_input_names(Question, _Context) ->
    case maps:get(<<"name">>, Question, undefined) of
        undefined -> [];
        Name -> [Name]
    end.


%% @doc Count the number of pages in the survey
count_pages([]) ->
    0;
count_pages(L) ->
    count_pages(L, 1).

count_pages([], N) ->
    N;
count_pages([Q|L], N) ->
    case is_page_end(Q) of
        true ->
            case lists:dropwhile(fun is_page_end/1, L) of
                [] -> N;
                L1 -> count_pages(L1, N+1)
            end;
        false ->
            count_pages(L, N)
    end.


go_button_target(Submitter, Questions, Answers, Context) ->
    [Button|_] = lists:dropwhile(
        fun
            (#{ <<"name">> := NS }) when NS =:= Submitter -> false;
            (_) -> true
        end,
        Questions),
    TargetName = button_target(Button),
    % The target might be a jump block, evaluate any jump conditions at
    % the block, or just skip if the jump target is a normal question block.
    case resolve_jump(TargetName, Questions, Answers, [], Context) of
        stop -> stop;
        submit -> submit;
        {error, _} = Error -> Error;
        {L1, Nr1} ->
            L2 = takepage(L1),
            {L2, Nr1}
    end.

go_page(Nr, Qs, _Answers, exact, _Context) ->
    case drop_till_page(Nr, Qs) of
        {[], _Nr} -> submit;
        {PageStart, Nr1} ->
            Page = takepage(PageStart),
            {Page, Nr1}
    end;
go_page(Nr, Qs, Answers, forward, Context) ->
    {PrevPageStart, _Nr1} = drop_till_page(Nr - 1, Qs),
    PrevPageEnd = lists:dropwhile(fun(B) -> not is_page_end(B) end, PrevPageStart),
    case eval_page_jumps({PrevPageEnd, Nr}, Qs, Answers, [], Context) of
        stop -> stop;
        submit -> submit;
        {error, _} = Error -> Error;
        {NextPageStart, NextNr} ->
            NextPage = takepage(NextPageStart),
            {NextPage, NextNr}
    end.


%% Both button and page jumps resolve the first matching name in the complete
%% survey. Track destinations within this evaluation, allowing backward jumps
%% to questions but rejecting cycles through page-break rules.
resolve_jump(Name, Questions, Answers, Visited, Context) ->
    Target = z_convert:to_binary(Name),
    case lists:member(Target, Visited) of
        true ->
            {error, {jump_cycle, Target}};
        false ->
            case fetch_question_name(Questions, Target, 1, in_q) of
                {[], _Nr} -> {error, {not_found, Name}};
                NextQsNr -> eval_page_jumps(NextQsNr, Questions, Answers, [Target | Visited], Context)
            end
    end.

eval_page_jumps(stop, _Questions, _Answers, _Visited, _Context) ->
    stop;
eval_page_jumps(submit, _Questions, _Answers, _Visited, _Context) ->
    submit;
eval_page_jumps({[], _Nr}, _Questions, _Answers, _Visited, _Context) ->
    submit;
eval_page_jumps({[Q|L], Nr} = QsNr, Questions, Answers, Visited, Context) ->
    case is_page_end(Q) of
        true ->
            case test(Q, Answers, Context) of
                ok ->
                    eval_page_jumps({L, Nr}, Questions, Answers, Visited, Context);
                {jump, Name} ->
                    resolve_jump(Name, Questions, Answers, Visited, Context);
                {error, Reason} ->
                    {error, Reason}
            end;
        false ->
            QsNr
    end.

test(Q, Answers, Context) ->
    case maps:get(<<"type">>, Q, undefined) of
        <<"survey_stop">> ->
            ok;
        <<"survey_page_options">> ->
            ok;
        <<"survey_page_break">> ->
            survey_q_page_break:test(Q, Answers, Context);
        <<"survey_button">> ->
            % Assume button
            Name = maps:get(<<"name">>, Q, undefined),
            case proplists:get_value(Name, Answers) of
                <<"yes">> ->
                    Target = button_target(Q),
                    case z_utils:is_empty(Target) of
                        true -> ok;
                        false -> {jump, Target}
                    end;
                _ ->
                    ok
            end
    end.

%% @doc Where a button goes. Its behavior, "submit" or "stop", wins over its destination.
%% Without a behavior ("jump", or a button from before behaviors) the destination is used;
%% the destination "submit" or "stop" (legacy) also submits or stops the survey.
button_target(Button) ->
    case maps:get(<<"behavior">>, Button, undefined) of
        <<"submit">> -> <<"submit">>;
        <<"stop">> -> <<"stop">>;
        _ ->
            Target = z_string:trim(z_convert:to_binary(maps:get(<<"target">>, Button, <<>>))),
            case z_string:to_lower(Target) of
                <<"submit">> -> <<"submit">>;
                <<"stop">> -> <<"stop">>;
                _ -> Target
            end
    end.

fetch_question_name(_, <<"stop">>, _Nr, _State) ->
    stop;
fetch_question_name(_, <<"submit">>, _Nr, _State) ->
    submit;
fetch_question_name([], _Name, Nr, _State) ->
    % Page not found - maybe show error/warning here
    {[], Nr};
fetch_question_name([Q|Qs] = QQs, Name, Nr, State) ->
    case maps:get(<<"name">>, Q, undefined) of
        QName when QName =:= Name ->
            {QQs, Nr};
        _QName ->
            case is_page_end(Q) of
                true ->
                    % Keep counting page numbers
                    Nr1 = case State of
                        in_q -> Nr + 1;
                        in_pagebreak -> Nr
                    end,
                    fetch_question_name(Qs, Name, Nr1, in_pagebreak);
                false ->
                    fetch_question_name(Qs, Name, Nr, in_q)
            end
    end.

%% @doc Fetch the Nth page. Multiple page breaks in a row count as a single page break.
%% Returns the position after the page jumps of the previous page.
drop_till_page(Nr, []) ->
    {[], Nr};
drop_till_page(Nr, L) ->
    L1 = lists:filter(
        fun
            (#{ <<"name">> := <<"survey_feedback">> }) -> false;
            (_) -> true
         end, L),
    drop_till_page(1, Nr, L1).

drop_till_page(_, Nr, []) ->
    {[], Nr};
drop_till_page(N, Nr, L) when N >= Nr ->
    {L, N};
drop_till_page(N, Nr, L) when N =:= Nr - 1 ->
    L1 = lists:dropwhile(fun(B) -> not is_page_end(B) end, L),
    L2 = lists:dropwhile(fun(B) -> is_page_end(B) end, L1),
    {L2, Nr};
drop_till_page(N, Nr, [B|Bs]) when N < Nr ->
    case is_page_end(B) of
        true ->
            L1 = lists:dropwhile(fun is_page_end/1, Bs),
            drop_till_page(N+1, Nr, L1);
        false ->
            drop_till_page(N, Nr, Bs)
    end;
drop_till_page(N, Nr, [_|Bs]) ->
    drop_till_page(N, Nr, Bs).


takepage(L) ->
    takepage(L, []).

takepage([], Acc) ->
    lists:reverse(Acc);
takepage([Q|L], Acc) ->
    case is_page_end(Q) of
        true ->
            % Always add the page-ends to the list of questions, so that
            % the template can decide to show a Next button or not.
            Ends = lists:takewhile(fun is_page_end/1, L),
            lists:reverse([ Q | Acc ], Ends);
        _ ->
            case maps:get(<<"name">>, Q, undefined) of
                <<"survey_feedback">> -> takepage(L, Acc);
                _ -> takepage(L, [Q|Acc])
            end
    end.

is_page_end(#{ <<"type">> := <<"survey_page_break">> }) -> true;
is_page_end(#{ <<"type">> := <<"survey_stop">> }) -> true;
is_page_end(#{ <<"type">> := <<"survey_page_options">> }) -> true;
is_page_end(_) -> false.


%% @doc Collect all answers per question, save to the database. External entry point
%% in use by some websites. Keep this for backwards compatibility.
-spec do_submit(m_rsc:resource_id(), Questions, Answers, z:context()) ->
          ok
        | {ok, z:context()}
        | {error, term()}
        when Questions :: list(map()),
             Answers :: list().
do_submit(SurveyId, Questions, Answers, Context) ->
    do_submit(SurveyId, Questions, Answers, undefined, [], Context).


%% @todo Check if we are missing any answers
-spec do_submit(m_rsc:resource_id(), Questions, Answers, Editing, SubmitArgs, Context) ->
          ok
        | {ok, ContextOrRender}
        | {error, term()}
    when Questions :: list(map()),
         Answers :: list(),
         Editing :: undefined | {editing, AnswerId, Actions},
         AnswerId :: integer(),
         Actions :: list() | tuple() | undefined,
         SubmitArgs :: proplists:proplist(),
         Context :: z:context(),
         ContextOrRender :: z:context() | #render{}.
do_submit(SurveyId, Questions, Answers, Editing, SubmitArgs, Context) ->
    SurveySessionNonce = proplists:get_value(survey_session_nonce, SubmitArgs),
    case register_nonce(SurveySessionNonce) of
        ok ->
            case submit_checked(SurveyId, Questions, Answers, Editing, SubmitArgs, Context) of
                ok -> ok;
                {ok, #context{}} = OK -> OK;
                {ok, #render{}} = OK -> OK;
                {error, invalid_upload} ->
                    unregister_nonce(SurveySessionNonce),
                    {ok, z_render:growl_error(?__(
                        "Please check your uploads. Include all required files and use a supported file type and size.",
                        Context), Context)};
                {error, missing_required} ->
                    unregister_nonce(SurveySessionNonce),
                    {ok, z_render:growl_error(?__("Please fill in all the required fields.", Context), Context)};
                {error, full} ->
                    unregister_nonce(SurveySessionNonce),
                    Context1 = z_render:wire(
                            {alert, [
                                {title, ?__("Sorry", Context)},
                                {text, ?__(
                                    "Sorry, the maximum number of submissions has been reached. You can no longer submit this form.",
                                    Context)}
                            ]}, Context),
                    {ok, Context1};
                {error, _} = Error ->
                    unregister_nonce(SurveySessionNonce),
                    Error
            end;
        {error, duplicate} ->
            Context1 = z_render:wire(
                    {alert, [
                        {title, ?__("Already submitted", Context)},
                        {text, ?__(
                            "Sorry, you already submitted your answers. Reload the page if "
                            "you want to fill in the form again.", Context)}
                    ]}, Context),
            {ok, Context1};
        {error, overload} ->
            Context1 = z_render:wire(
                    {alert, [
                        {title, ?__("Sorry", Context)},
                        {text, ?__("We are experiencing an overload, please try again in 10 minutes.", Context)}
                    ]}, Context),
            {ok, Context1};
        {error, _} ->
            % Could be expired or an invalid nonce key
            Context1 = z_render:wire(
                    {alert, [
                        {title, ?__("Sorry", Context)},
                        {text, ?__("Your session was expired, please restart and try again.", Context)}
                    ]}, Context),
            {ok, Context1}
    end.

%% Validate before notifying handlers or writing answers. Only the submitted
%% page can contain files, as earlier pages may have been skipped.
submit_checked(SurveyId, Questions, Answers, Editing, SubmitArgs, Context) ->
    Page = case proplists:get_value(page_nr, SubmitArgs) of
        Nr when is_integer(Nr), Nr > 0 ->
            {Start, _} = drop_till_page(Nr, Questions),
            takepage(Start);
        _ -> Questions
    end,
    case is_required_missing(SurveyId, Questions, Answers, Editing, SubmitArgs, Context) of
        true ->
            {error, missing_required};
        false ->
            case prepare_uploads(SurveyId, Page, Context) of
                {ok, Ctx} -> do_submit_1(SurveyId, Questions, Answers, Editing, SubmitArgs, Ctx);
                Error -> Error
            end
    end.

%% @private The browser checks the required questions before a page is submitted. Check this
%% again for the pages that the respondent passed: pages skipped by a jump are not in the history.
%% People who can edit the survey may pass required questions when they try it.
is_required_missing(SurveyId, Questions, Answers, undefined, SubmitArgs, Context) ->
    case proplists:get_value(history, SubmitArgs) of
        [_|_] = History ->
            case z_acl:rsc_editable(SurveyId, Context) of
                true ->
                    false;
                false ->
                    Visited = lists:flatmap(
                        fun(Nr) ->
                            {Start, _} = drop_till_page(Nr, Questions),
                            takepage(Start)
                        end,
                        lists:usort([ Nr || Nr <- History, is_integer(Nr), Nr > 0 ])),
                    Enabled = enabled_questions(Visited, undefined),
                    {_Found, Missing} = collect_answers(SurveyId, Enabled, Answers, Context),
                    Missing =/= []
            end;
        _ ->
            false
    end;
is_required_missing(_SurveyId, _Questions, _Answers, _Editing, _SubmitArgs, _Context) ->
    false.

do_submit_1(SurveyId, Questions, Answers0, undefined, SubmitArgs, Context) ->
    Answers = filter_disabled_answers(Questions, Answers0, Context),
    {FoundAnswers, Missing} = collect_answers(SurveyId, enabled_questions(Questions, undefined), Answers, Context),
    case z_notifier:first(
        #survey_submit{
            id = SurveyId,
            handler = m_rsc:p_no_acl(SurveyId, <<"survey_handler">>, Context),
            answers = FoundAnswers,
            missing = Missing,
            answers_raw = Answers,
            submit_args = SubmitArgs
        },
        Context)
    of
        undefined ->
            case save_submit(SurveyId, FoundAnswers, Answers, Context) of
                {ok, _} -> ok;
                {error, _} = Error -> Error
            end;
        ok ->
            m_survey_saved:delete_saved(SurveyId, Context),
            maybe_mail(SurveyId, Answers, undefined, false, Context),
            ok;
        {save, #context{} = SaveContext} ->
            %% Use the passed context to save the answers.
            CheckedContext = z_context:set(survey_attachments, z_context:get(survey_attachments, Context), SaveContext),
            case save_submit(SurveyId, FoundAnswers, Answers, CheckedContext) of
                {ok, _} -> {ok, SaveContext};
                {error, _} = Error -> Error
            end;
        {save, #render{} = Render} ->
            case save_submit(SurveyId, FoundAnswers, Answers, Context) of
                {ok, _} -> {ok, Render};
                {error, _} = Error -> Error
            end;
        {ok, _ContextOrRender} = Handled ->
            m_survey_saved:delete_saved(SurveyId, Context),
            Handled;
        {error, _Reason} = Error ->
            Error
    end;
do_submit_1(SurveyId, Questions, Answers, {editing, AnswerId, _Actions}, _SubmitArgs, Context) ->
    % Save the modified survey results
    case z_acl:is_allowed(update_result, #acl_survey{id=SurveyId, answer_id=AnswerId}, Context) of
        true ->
            {FoundAnswers, _Missing} = collect_answers(SurveyId, Questions, Answers, Context),
            StorageAnswers = survey_answers_to_storage(FoundAnswers),
            case m_survey:replace_survey_submission(SurveyId, AnswerId, StorageAnswers, Context) of
                {ok, AnswerId} ->
                    maybe_mail_saved_result(ok, SurveyId, AnswerId, Context),
                    ok;
                {error, _} = Error ->
                    Error
            end;
        false ->
            {ok, z_render:growl(?__("You are not allowed to change these results.", Context), Context)}
    end.

%% @doc Save the form in the submit. Can be called from survey_submit observers if they
%% need the answer id.
-spec save_submit(SurveySubmit, Context) -> {ok, AnswerId} | {error, Reason} when
    SurveySubmit :: #survey_submit{},
    Context :: z:context(),
    AnswerId :: integer(),
    Reason :: full | term().
save_submit(#survey_submit{
        id = SurveyId,
        answers = FoundAnswers,
        answers_raw = Answers
    }, Context) ->
    case z_context:get(survey_attachments, Context) of
        {SurveyId, _} -> save_submit(SurveyId, FoundAnswers, Answers, Context);
        _ ->
            case prepare_uploads(SurveyId, m_rsc:p(SurveyId, <<"blocks">>, Context), Context) of
                {ok, Ctx} -> save_submit(SurveyId, FoundAnswers, Answers, Ctx);
                Error -> Error
            end
    end.

-spec save_submit(SurveyId, FoundAnswers, Answers, Context) -> {ok, AnswerId} | {error, Reason} when
    SurveyId :: m_rsc:resource_id(),
    FoundAnswers :: list(),
    Answers :: list(),
    Context :: z:context(),
    AnswerId :: integer(),
    Reason :: full | term().
save_submit(SurveyId, FoundAnswers, Answers, Context) ->
    StorageAnswers = survey_answers_to_storage(FoundAnswers),
    case m_survey:insert_survey_submission(SurveyId, StorageAnswers, Context) of
        {ok, ResultId} ->
            m_survey_saved:delete_saved(SurveyId, Context),
            maybe_mail(SurveyId, Answers, ResultId, false, Context),
            {ok, ResultId};
        {error, _} = Error ->
            Error
    end.

maybe_mail(SurveyId, Answers, ResultId, IsEditing, Context) ->
    case IsEditing orelse probably_email(SurveyId, Context) of
        true ->
            PrepAnswers = survey_answer_prep:readable(SurveyId, Answers, Context),
            Attachments = case z_context:get(survey_attachments, Context) of
                {SurveyId, Files} -> Files;
                _ -> []
            end,
            SurveyResult = case ResultId of
                undefined -> undefined;
                _ -> m_survey:single_result(SurveyId, ResultId, Context)
            end,
            mail_respondent(SurveyId, Answers, ResultId, PrepAnswers, SurveyResult, IsEditing, Context),
            mail_result(SurveyId, ResultId, PrepAnswers, SurveyResult, IsEditing, Attachments, Context);
        false ->
            nop
    end.

prepare_uploads(SurveyId, Blocks, Context) ->
    Fields = upload_fields(Blocks, z_acl:rsc_editable(SurveyId, Context), Context),
    Files = [Pair || {Name, #upload{}} = Pair <- z_context:get_q_all_noz(Context),
                     is_map_key(Name, Fields)],
    case map_size(Fields) of
        0 -> {ok, z_context:set(survey_attachments, {SurveyId, []}, Context)};
        _ ->
            case survey_uploads(Files, Fields, z_multipart_parse:init_config(Context), Context) of
                {ok, Checked} -> {ok, z_context:set(survey_attachments, {SurveyId, Checked}, Context)};
                Error -> Error
            end
    end.

upload_fields(Blocks, Editable, Context) when is_list(Blocks) ->
    Hidden = case Editable of
        true -> [];
        false -> editor_only_input_names(Blocks, Context)
    end,
    maps:from_list([
        {Name, {z_convert:to_bool(maps:get(<<"is_image">>, Block, false)),
                z_convert:to_bool(maps:get(<<"is_required">>, Block, false))}}
        || #{<<"type">> := <<"survey_upload">>, <<"name">> := Name} = Block <- Blocks,
           is_binary(Name), Name =/= <<>>, not is_question_disabled(Block),
           not lists:member(Name, Hidden)
    ]);
upload_fields(_, _, _) -> #{}.

%% Reject the whole submission on failure, including when sanitization
%% increases a file beyond the limit. Each input accepts only one file.
survey_uploads(Files0, Allowed, Limits, Context) ->
    %% An unselected multipart file input can arrive as an empty file part.
    Files = [Pair || {_, Upload} = Pair <- Files0, not empty_input(Upload)],
    case z_media_upload:check_batch([U || {_, U} <- Files], Limits, Context) of
        ok -> checked_attachments(Files, Allowed, [], Limits, Context);
        {error, _} -> {error, invalid_upload}
    end.

empty_input(#upload{filename = <<>>} = Upload) -> z_upload:size(Upload) =:= {ok, 0};
empty_input(_) -> false.

checked_attachments([], Remaining, Acc, Limits, Context) ->
    case lists:keymember(true, 2, maps:values(Remaining))
        orelse z_media_upload:check_batch(Acc, Limits, Context) =/= ok of
        true -> {error, invalid_upload};
        false -> {ok, lists:reverse(Acc)}
    end;
checked_attachments([{Name, File}|Files], Fields, Acc, Limits, Context) ->
    case maps:take(Name, Fields) of
        {{ImageOnly, _}, Rest} ->
            case survey_attachment(File, ImageOnly, Context) of
                {ok, Safe} -> checked_attachments(Files, Rest, [Safe|Acc], Limits, Context);
                Error -> Error
            end;
        error -> {error, invalid_upload}
    end.

%% Never attach active web content or a file with a misleading extension.
%% A scanner error, including its size limit, must not trigger an unscanned retry.
survey_attachment(#upload{tmpfile=File, filename=Name} = Upload, ImageOnly, Context)
        when is_binary(File), is_binary(Name) ->
    try
        {ok, Size} = z_upload:size(Upload),
        true = Size > 0,
        {ok, #{<<"mime">> := Mime} = Info} = z_media_identify:identify(Upload, Context),
        true = attachment_allowed(Mime, ImageOnly, Info),
        Mime = z_media_identify:guess_mime(Name),
        true = z_media_sanitize:is_file_acceptable(File, Info),
        Pre = #media_upload_preprocess{file=File, mime=Mime, medium=Info, original_filename=Name},
        case z_notifier:first(Pre, Context) of
            undefined -> ok;
            Pre -> ok
        end,
        #media_upload_preprocess{file=Safe, mime=Mime} = z_media_sanitize:sanitize(Pre, Context),
        case Safe of
            File -> {ok, Upload#upload{mime=Mime}};
            _ -> {ok, #upload{tmpfile=Safe, mime=Mime, filename=Name}}
        end
    catch
        error:_ -> {error, invalid_upload}
    end;
survey_attachment(_, _, _) -> {error, invalid_upload}.

attachment_allowed(<<"image/", _/binary>> = Mime, _, Info) ->
    lists:member(Mime, [<<"image/jpeg">>, <<"image/png">>, <<"image/gif">>, <<"image/webp">>])
        andalso identified_image(Info);
attachment_allowed(Mime, false, _) ->
    lists:member(Mime, [<<"application/pdf">>, <<"text/plain">>, <<"text/csv">>]);
attachment_allowed(_, true, _) -> false.

identified_image(#{<<"mime">> := <<"image/", _/binary>>, <<"width">> := W, <<"height">> := H}) ->
    is_integer(W) andalso W > 0 andalso is_integer(H) andalso H > 0;
identified_image(_) -> false.

probably_email(SurveyId, Context) ->
    not z_utils:is_empty(m_rsc:p_no_acl(SurveyId, <<"survey_email">>, Context))
    orelse z_convert:to_bool(m_rsc:p_no_acl(SurveyId, <<"survey_email_respondent">>, Context)).

%% @doc mail the survey result to an e-mail address
mail_result(SurveyId, ResultId, PrepAnswers, SurveyResult, IsEditing, Attachments, Context) ->
    case m_survey:survey_emails(SurveyId, Context) of
        [] -> skip;
        Es ->
            % We use a sudo for the mailing, as the survey might be filled in
            % using a special access link, so there is no user or ACL context available.
            RespondentId = case IsEditing of
                false -> z_acl:user(Context);
                true -> m_survey:answer_user(ResultId, Context)
            end,
            lists:foreach(
                fun(E) ->
                    Vars = [
                        {is_result_email, true},
                        {id, SurveyId},
                        {respondent_id, RespondentId},
                        {user_id, z_acl:user(Context)},
                        {answers, PrepAnswers},
                        {result, SurveyResult}
                    ],
                    EmailRec = #email{
                        to=E,
                        html_tpl="email_survey_result.tpl",
                        vars=Vars,
                        attachments=Attachments
                    },
                    z_email:send(EmailRec, z_acl:sudo(Context))
                end,
                Es)
    end.

mail_respondent(SurveyId, Answers, ResultId, PrepAnswers, SurveyResult, IsEditing, Context) ->
    case IsEditing orelse z_convert:to_bool(m_rsc:p_no_acl(SurveyId, <<"survey_email_respondent">>, Context)) of
        true ->
            EmailUser = case IsEditing of
                false ->
                    m_rsc:p_no_acl(z_acl:user(Context), <<"email_raw">>, Context);
                true ->
                    AnsUserId = m_survey:answer_user(ResultId, Context),
                    m_rsc:p_no_acl(AnsUserId, <<"email_raw">>, Context)
            end,
            case find_email_respondent(Answers, EmailUser) of
                <<>> ->
                    skip;
                undefined ->
                    skip;
                Email ->
                    % We use a sudo for the mailing, as the survey might be filled in
                    % using a special access link, so there is no user or ACL context available.
                    % Set the 'recipient_id' in case there is a user logged in. This is used
                    % by the mailer and the email logger.
                    Vars = [
                        {id, SurveyId},
                        {answers, PrepAnswers},
                        {result, SurveyResult},
                        {include_editor_only_answers, IsEditing},
                        {recipient_id, z_acl:user(Context)}
                    ],
                    z_email:send_render(Email, "email_survey_result.tpl", Vars, z_acl:sudo(Context)),
                    ok
            end;
        false ->
            skip
    end.

find_email_respondent([], Default) ->
    Default;
find_email_respondent([{<<"email">>, Ans}|As], Default) ->
    Ans1 = z_string:trim(Ans),
    case z_utils:is_empty(Ans1) of
        true -> find_email_respondent(As, Default);
        false -> Ans1
    end;
find_email_respondent([_Ans|As], Default) ->
    find_email_respondent(As, Default).


%% @doc Collect all answers, report any missing answers.
-spec collect_answers(SurveyId, Qs, Answers, Context) -> {AnswerList, MissingNames} when
    SurveyId :: m_rsc:resource_id(),
    Qs :: [ map() ],
    Answers :: list(),
    Context :: z:context(),
    AnswerList :: list(),
    MissingNames :: [ binary() ].
collect_answers(SurveyId, Qs, Answers, Context) ->
    collect_answers(SurveyId, Qs, Answers, [], [], Context).


collect_answers(_SurveyId, [], _Answers, FoundAnswers, Missing, _Context) ->
    {FoundAnswers, Missing};
collect_answers(SurveyId, [Q|Qs], Answers, FoundAnswers, Missing, Context) ->
    Type = maps:get(<<"type">>, Q, undefined),
    case module_name(Type) of
        Module when Module =/= undefined ->
            QName = maps:get(<<"name">>, Q, undefined),
            case Module:answer(SurveyId, Q, Answers, Context) of
                {ok, none} ->
                    collect_answers(SurveyId, Qs, Answers, FoundAnswers, Missing, Context);
                {ok, AnswerList} ->
                    collect_answers(SurveyId, Qs, Answers, [{QName, AnswerList}|FoundAnswers], Missing, Context);
                {error, missing} ->
                    IsRequired = z_convert:to_bool(maps:get(<<"is_required">>, Q, false)),
                    IsEditorOnly = z_convert:to_bool(maps:get(<<"is_editor_only">>, Q, false)),
                    case IsRequired andalso not (IsEditorOnly andalso not z_acl:rsc_editable(SurveyId, Context)) of
                        true ->
                            collect_answers(SurveyId, Qs, Answers, FoundAnswers, [QName|Missing], Context);
                        false ->
                            collect_answers(SurveyId, Qs, Answers, FoundAnswers, Missing, Context)
                    end
            end;
        undefined ->
            collect_answers(SurveyId, Qs, Answers, FoundAnswers, Missing, Context)
    end.

survey_answers_to_storage(AnsPerBlock) ->
    lists:flatten(
        lists:map(
            fun({BlockName, Ans}) ->
                [
                    {Name, [
                        {block, BlockName},
                        {answer, Vs}
                    ]}
                    ||
                    {Name, Vs} <- Ans
                ]
            end,
            AnsPerBlock)).


%% @doc The Erlang module handling a question type, undefined if there is none. The type
%% is stored data, so never make an atom before we know that the module exists.
-spec module_name(Type) -> Module | undefined when
    Type :: binary() | atom(),
    Module :: module().
module_name(undefined) ->
    undefined;
module_name(A) when is_atom(A) ->
    module_name(atom_to_binary(A, utf8));
module_name(<<"survey_", Type/binary>>) ->
    Name = <<"survey_q_", Type/binary>>,
    try binary_to_existing_atom(Name, utf8) of
        Module -> loaded_module(Module)
    catch
        error:_ -> find_module(Name)
    end;
module_name(_) ->
    undefined.

loaded_module(Module) ->
    case code:ensure_loaded(Module) of
        {module, Module} -> Module;
        {error, _} -> undefined
    end.

%% The atom doesn't exist if the module has not been loaded yet.
find_module(Name) when byte_size(Name) =< 100 ->
    case re:run(Name, "^[a-z0-9_]+$", [{capture, none}]) of
        match ->
            case code:where_is_file(binary_to_list(Name) ++ ".beam") of
                non_existing -> undefined;
                _ -> loaded_module(binary_to_atom(Name, utf8))
            end;
        nomatch ->
            undefined
    end;
find_module(_Name) ->
    undefined.
