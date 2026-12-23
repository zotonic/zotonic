%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc List the languages that need input fields in the survey editor.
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

-module(filter_survey_editor_languages).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "template_filter", "surveys", "translation"]
}).
-moduledoc("
List the languages that need input fields in the survey editor.

These are the languages of the survey and the languages used in its texts. The
value has the same format as `m.translation.language_list_editable`. A survey can
have many questions, so making fields for all editable languages is slow.

The first language that is not in use is added at the end with the property
`is_template`. Its fields are rendered in an inert `<template>` element, the
browser uses them when a language is added to the survey.

```django
{% with id|survey_editor_languages as widget_languages %}
    {% include \"_admin_survey_question_q.tpl\" %}
{% endwith %}
```

Pass a question as argument to also use the languages in the texts of an unsaved
question.

See `module#mod_survey`
").

-export([
    survey_editor_languages/2,
    survey_editor_languages/3
]).

-include_lib("zotonic_core/include/zotonic.hrl").

survey_editor_languages(Id, Context) ->
    survey_editor_languages(Id, #{}, Context).

-spec survey_editor_languages(Id, Block, Context) -> Languages when
    Id :: m_rsc:resource() | undefined,
    Block :: map() | undefined,
    Context :: z:context(),
    Languages :: [ {z_language:language_code(), map()} ].
survey_editor_languages(Id, Block, Context) ->
    Texts = #{
        <<"blocks">> => m_rsc:p(Id, <<"blocks">>, Context),
        <<"block">> => Block
    },
    RscLanguages = case m_rsc:p(Id, <<"language">>, Context) of
        [_|_] = Ls -> Ls;
        _ -> [ z_context:language(Context) ]
    end,
    Used = RscLanguages ++ z_props:extract_languages(Texts),
    {InUse, NotInUse} = lists:partition(
        fun({Code, _}) -> lists:member(Code, Used) end,
        m_translation:language_list_editable(Context)),
    InUse ++ template_language(NotInUse).

template_language([ {Code, Props} | _ ]) ->
    [ {Code, Props#{ is_template => true }} ];
template_language([]) ->
    [].
