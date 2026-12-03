%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2021 Marc Worrell
%% @doc 'sanitize_html' filter, sanitize HTML.
%% @end

%% Copyright 2021 Marc Worrell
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

-module(filter_sanitize_html).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "template_filter", "html", "security"]
}).
-moduledoc("
Sanitize a HTML code. Removes elements and attributes that might be dangerous, like `<script>` elements.

This filter parses the complete HTML string and ensures that the output is safe and valid HTML.
It uses the site's HTML sanitization settings, including `site.link_noreferrer`.
External links receive `nofollow`: resource URL approvals are not available to this filter,
and `site.link_nofollow` only controls the editor default.

Do not use (without caching) on busy pages, as the sanitization process is cpu and memory intensive.
").

-export([
    sanitize_html/2
    ]).

-include_lib("zotonic_core/include/zotonic.hrl").

sanitize_html(undefined, _Context) ->
    undefined;
sanitize_html(#trans{} = Tr, Context) ->
    sanitize_html(z_trans:lookup_fallback(Tr, Context), Context);
sanitize_html(Html, Context) ->
    z_sanitize:html(z_convert:to_binary(Html), Context).
