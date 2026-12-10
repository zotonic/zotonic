%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2026 Marc Worrell
%% @doc Validator for checking if an input value evaluates to "true"
%% @end

%% Copyright 2009-2026 Marc Worrell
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

-module(validator_base_acceptance).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "template_validator", "validate", "forms", "boolean"]
}).
-moduledoc("
Check if an input value evaluates to true.

Can be used in combination with a check box that must be checked on submit.

For example:


```django
<input type=\"checkbox\" id=\"accept\" name=\"accept\" value=\"1\" />
{% validate id=\"accept\" type={acceptance} %}
```



Arguments
---------

| Argument          | Description                                                                 | Example                                      |
| ----------------- | --------------------------------------------------------------------------- | -------------------------------------------- |
| `failure_message` | Message to be shown when the input is true. Defaults to “Must be accepted.” | `failure_message=\"Please agree to our TOS.\"` |
").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([render_validator/5, validate/5]).

render_validator(acceptance, TriggerId, _TargetId, Args, Context)  ->
	JsObject   = z_utils:js_object(z_validation:rename_args(acceptance, Args, Context)),
	Script     = [<<"z_add_validator(\"">>,TriggerId,<<"\", \"acceptance\", ">>, JsObject, <<");\n">>],
	{[], Script}.

-spec validate(term(), term(), term(), list(), z:context()) ->
    {{ok, term()}, z:context()} | {{error, term(), term()}, z:context()}.
%%          Error = invalid | novalue
validate(acceptance, Id, Value, _Args, Context) ->
    case z_utils:is_true(Value) of
        true  -> {{ok, <<"1">>}, Context};
        false -> {{error, Id, invalid}, Context}
    end.
