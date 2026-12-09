%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Model for survey editor condition diagnostics.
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

-module(m_survey_editor).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "frontend_developer", "model", "surveys", "forms"
    ]
}).
-moduledoc("
Inspect survey condition expressions while editing a survey. The model returns syntax and
filter diagnostics plus the variable names used by each expression. Editors can use these
names to show question references and warn about renaming or deleting referenced questions.

Expressions are parsed, never evaluated. Filters are checked for availability and argument
count without being called. The model does not save survey data or enforce validation when
a survey is saved or taken.

## Model API

| Method | Path | Payload | Result |
| --- | --- | --- | --- |
| `get` | `/validate/+id` | `{expressions: [string, ...]}` | One diagnostic result per expression, in input order. |

`+id` identifies the resource being edited. The caller must have both edit access to that
resource and permission to use `mod_admin`. The supplied expressions can come from an
unsaved editor form; the model does not read the resource's stored question blocks to
resolve references.

The request must contain an `expressions` list with at most 128 entries. Each expression
must be a binary in Erlang (a string in JSON), with a maximum size of 4096 bytes before
trimming and HTML entity decoding. An empty list is valid. Invalid payload types or any
exceeded limit reject the entire request with `badarg`; missing permissions return `eacces`.
Unsupported model paths also return `badarg`.

### Browser example

Call the model through the authenticated Cotonic bridge:

```javascript
await cotonic.ready;
const surveyId = 123;
const response = await cotonic.broker.call(
    `bridge/origin/model/survey_editor/get/validate/${surveyId}`,
    {expressions: [\"country == 'za'\", \"\"]}
);
if (response.payload.status === \"ok\") {
    const results = response.payload.result;
    // results[0].variables is [\"country\"].
    // results[1].status is \"unconditional\".
}
```

For direct Erlang calls, `m_get/3` expects
`[<<\"validate\">>, Id | Rest]` and
`#{payload := #{<<\"expressions\">> := Expressions}}`.
It returns `{ok, {Results, Rest}}` or `{error, Reason}` and applies the same ACL checks.
Ordinary template property lookup without this payload cannot submit expressions.

## Diagnostic results

Each result is a map with these fields (atoms become strings in JSON):

| Field | Meaning |
| --- | --- |
| `status` | `ok`, `unconditional`, or `error`. |
| `variables` | Sorted, unique binary variable names for a valid expression; empty for unconditional or invalid expressions. |
| `diagnostics` | A list of maps with `code` and `detail`; empty when there are no errors. |

An expression that is empty after trimming and HTML entity decoding is `unconditional`.
Other expressions must parse as a single value expression using the survey runtime grammar.
A diagnostic `code` is `syntax`, `unknown_filter`, or `filter_arguments`. Its `detail` is a
binary containing parser information or the relevant filter name, and can be empty.
A request can succeed while individual expression results have `status = error`.

Variable references distinguish property names from evaluated indexes. For example,
`profile.country` references only `profile`, whereas `answers[country]` references both
`answers` and `country`. Quoted strings and filter names are not question references.

The model does not decide whether a variable names a survey question or a value supplied
by the site. Clients must compare the returned names against the current, possibly unsaved,
question list. These results also do not validate jump destinations or detect duplicate
question names. Missing diagnostics do not guarantee that an expression will evaluate
successfully for every respondent's answers.

The survey editor caches results by expression and batches requests. Its `pending` and
`unavailable` states, and its local `too_long` diagnostic, are client-side states rather than
results returned by this model.
").
-behaviour(zotonic_model).
-export([m_get/3]).

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) ->
    {ok, {term(), list()}} | {error, term()}.
m_get([<<"validate">>, Id | Rest], #{payload := #{<<"expressions">> := Expressions}}, Context) ->
    case z_acl:rsc_editable(m_rsc:rid(Id, Context), Context)
        andalso z_acl:is_allowed(use, mod_admin, Context)
    of
        true ->
            case survey_editor_validation:validate(Expressions) of
                {ok, Results} -> {ok, {Results, Rest}};
                {error, _} = Error -> Error
            end;
        false ->
            {error, eacces}
    end;
m_get(_, _, _) ->
    {error, badarg}.
