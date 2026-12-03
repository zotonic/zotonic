%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Resource link policy shared by resource updates, sanitization and editors.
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

-module(z_link_policy).
-moduledoc("Resource link policy shared by resource updates, sanitization and editors.

`link_follow_url_list` approves exact external HTTP(S) URLs throughout a resource.
It is a normal, escaped resource property. This module normalizes both stored and
submitted lists to unescaped URLs for comparison; it never grants write access.
`site.link_nofollow` controls the editor default, not permission to approve links.
`site.link_noreferrer` controls referrer suppression. Both default to true.").

-export([normalize/1, normalize_list/1, stored_urls/1, rel_fun/2, setting/2, html_props/1]).

-spec normalize(term()) -> binary().
normalize(Url) when is_binary(Url) ->
    % Match the href sanitizer without encoding reserved query delimiters or
    % decoding percent escapes: those can identify different destinations.
    iolist_to_binary(z_html:noscript(z_string:trim(Url), false));
normalize(_) ->
    <<>>.

-spec normalize_list(term()) -> [binary()].
normalize_list(Urls) when is_binary(Urls) ->
    normalize_list(binary:split(Urls, <<"\n">>, [global]));
normalize_list(Urls) when is_list(Urls) ->
    lists:usort([U || V <- Urls, U <- [normalize(V)], is_http(U)]);
normalize_list(_) ->
    [].

%% Decode stored property escaping exactly once. Parsed hrefs and new input are
%% already unescaped: decoding them again would approve a different query string.
-spec stored_urls(term()) -> [binary()].
stored_urls(Urls) when is_list(Urls) ->
    normalize_list([z_html:unescape(U) || U <- Urls, is_binary(U)]);
stored_urls(_) ->
    [].

%% Browsers accept more than RFC URI syntax (spaces, Unicode and backslashes).
%% Classification must fail closed without rewriting the exact approval key.
is_http(Url) ->
    case z_string:to_lower(Url) of
        <<"http:", _/binary>> -> true;
        <<"https:", _/binary>> -> true;
        <<A, B, _/binary>> when (A =:= $/ orelse A =:= $\\),
                                (B =:= $/ orelse B =:= $\\) -> true;
        _ -> false
    end.

is_local(Url, Context) ->
    % Only exempt an unambiguous parsed authority belonging to this site.
    case uri_string:parse(Url) of
        #{host := Host} when Host =/= <<>> -> z_context:is_site_url(Url, Context);
        _ -> false
    end.

-spec setting(link_nofollow | link_noreferrer, z:context()) -> boolean().
setting(Key, Context) ->
    z_convert:to_bool(m_config:get_value(site, Key, true, Context)).

-spec rel_fun([binary()], z:context() | undefined) -> fun((binary()) -> [binary()]).
rel_fun(Urls, Context) ->
    Approved = maps:from_keys(normalize_list(Urls), true),
    NoReferrer = Context =:= undefined orelse setting(link_noreferrer, Context),
    fun(Href) ->
        Url = normalize(Href),
        IsLocal = Context =/= undefined andalso is_local(Url, Context),
        case is_http(Url) andalso not IsLocal of
            true ->
                [<<"nofollow">> || not maps:is_key(Url, Approved)]
                    ++ [<<"noreferrer">> || NoReferrer];
            false -> []
        end
    end.

%% Select whole top-level properties containing HTML, retaining their nested
%% siblings for an ordinary resource update. Never descend into *_unsafe data.
-spec html_props(map()) -> map().
html_props(Props) ->
    maps:filter(fun contains_html/2, Props).

contains_html(<<"body", _/binary>>, _) -> true;
contains_html(Key, Value) when is_atom(Key) -> contains_html(atom_to_binary(Key), Value);
contains_html(Key, Value) when is_binary(Key) ->
    case lists:last(binary:split(Key, <<"_">>, [global])) of
        <<"html">> -> true;
        <<"unsafe">> -> false;
        _ -> contains_html_value(Value)
    end;
contains_html(_, _) -> false.

contains_html_value(Map) when is_map(Map) -> map_size(html_props(Map)) > 0;
contains_html_value(List) when is_list(List) -> lists:any(fun contains_html_value/1, List);
contains_html_value(_) -> false.
