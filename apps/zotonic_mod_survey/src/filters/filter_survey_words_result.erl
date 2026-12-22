%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Check the answer given for a short or long answer test question.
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

-module(filter_survey_words_result).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "template_filter", "surveys", "boolean", "compare"]
}).
-moduledoc("
Check the answer of a short or long answer test question. Used for showing the results of the question.

```django
{% with result.answers[blk.name].answer|survey_words_result:blk as r %}
    {{ r.points }}
{% endwith %}
```

Returns a map with the number of `matches`, the number of matches `needed`, the `total` number of
fields with words, the `points`, `is_answered` and `is_correct`.
").

-export([
    survey_words_result/3
]).

-spec survey_words_result(Answer, Block, Context) -> map() when
    Answer :: binary() | undefined,
    Block :: map(),
    Context :: z:context().
survey_words_result(Answer, Block, _Context) ->
    survey_test_words:test_result(Block, Answer).
