%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009 Marc Worrell
%% @doc Logoff the current user
%% @end

%% Copyright 2009 Marc Worrell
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

-module(action_wires_logoff).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "wire_action", "authentication", "authenticate"]
}).
-moduledoc("
This action logs off the current user and reloads the current page as the anonymous visitor.

Example:


```erlang
{% button text=\"Log off\" action={logoff} %}
```

After clicking the button the page will reload and the current user will be signed out.
Use `action={logoff p=\"/\"}` to return to another page on the same site.
External return URLs are rejected by the logoff controller.
").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([render_action/4, event/2]).

render_action(_TriggerId, _TargetId, Args, Context) ->
    %% Capture the browser URL at click time, including query and fragment.
    %% controller_logoff validates the return URL and clears authentication cookies.
    Url = z_dispatcher:url_for(logoff, Context),
    Return = case proplists:get_value(p, Args) of
        undefined -> <<"window.location.pathname + window.location.search + window.location.hash">>;
        Path -> [<<"\"">>, z_utils:js_escape(Path), <<"\"">>]
    end,
    {[<<"(function() { const url = new URL(\"">>, z_utils:js_escape(Url),
      <<"\", window.location.origin); url.searchParams.set(\"p\", ">>, Return,
      <<"); window.location = url.href; })();">>], Context}.

event(#postback{message=logoff}, Context) ->
    z_render:wire({redirect, [{dispatch, logoff}]}, Context).
