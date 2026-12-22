%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Check the matches given for a matching test question.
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

-module(filter_survey_matching_result).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "template_filter", "surveys", "boolean", "compare"]
}).
-moduledoc("
Check the given answers of a matching test question. Used for showing the results of the question.

```django
{% with result.answers|survey_matching_result:blk as r %}
    {{ r.matches }} / {{ r.total }}
{% endwith %}
```

Returns a map with the `items` in the order of the question, the number of correct `matches`, the
number of matches `needed`, the `total` number of matches, `is_answered` and `is_correct`. Each item
has a `text`, the text of the given `answer`, and `is_correct`.
").

-export([
    survey_matching_result/3
]).

-spec survey_matching_result(Answers, Block, Context) -> map() when
    Answers :: list() | map() | undefined,
    Block :: map(),
    Context :: z:context().
survey_matching_result(Answers, Block, Context) when is_map(Answers) ->
    survey_matching_result(maps:to_list(Answers), Block, Context);
survey_matching_result(Answers, Block, Context) when is_list(Answers) ->
    Given = [ {Name, answer(A)} || {Name, A} <- Answers ],
    survey_q_matching:test_result(Block, Given, Context);
survey_matching_result(undefined, Block, Context) ->
    survey_q_matching:test_result(Block, [], Context).

answer(A) when is_list(A) -> proplists:get_value(answer, A);
answer(#{ <<"answer">> := V }) -> V;
answer(_) -> undefined.
