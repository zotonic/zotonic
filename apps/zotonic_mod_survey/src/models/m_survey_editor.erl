%% @copyright 2026 Zotonic
-module(m_survey_editor).
-moduledoc("
Read-only diagnostics for the survey editor. `get /validate/+id` accepts
`{expressions: [binary()]}` and requires edit access to the survey and use of
mod_admin. Conditions are parsed, never evaluated. No survey data is changed.
Results have `status`, `variables`, and `diagnostics` (code/detail) fields.
Unknown answer names are interpreted by the client against the unsaved form.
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
