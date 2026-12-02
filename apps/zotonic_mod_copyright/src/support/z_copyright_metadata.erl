%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Import retained media credit, provenance and recognized license metadata.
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

-module(z_copyright_metadata).
-export([import/2]).
-include_lib("zotonic_core/include/zotonic.hrl").

%% @doc Populate empty resource properties using canonical, retained medium data.
%% Never infer a license or copyright year from a copyright notice or photo date.
-spec import(Medium, Props) -> Updated when
    Medium :: map(), Props :: map(), Updated :: map().
import(Medium, Props) ->
    Exif = case maps:get(<<"exif">>, Medium, #{}) of
        M when is_map(M) -> M;
        _ -> #{}
    end,
    Source = text(maps:get(<<"source">>, Exif, undefined)),
    SourceUrl = first_url([maps:get(<<"source_url">>, Exif, undefined), Source]),
    SourceHtml = case http_url(Source) of
        undefined -> z_html:nl2br(z_html:escape(Source));
        _ -> <<>>
    end,
    License = first_text([maps:get(K, Exif, undefined)
        || K <- [<<"license">>, <<"rights_web_statement">>, <<"usage_terms">>]]),
    Defaults = #{
        <<"rights_attribution">> => text(maps:get(<<"credit">>, Exif, undefined)),
        <<"provenance_html">> => SourceHtml,
        <<"provenance_url">> => SourceUrl,
        <<"rights">> => license(License)
    },
    maps:fold(fun(Key, Value, Acc) ->
        case not empty(Value) andalso empty(maps:get(Key, Acc, undefined)) of
            true -> Acc#{Key => Value};
            false -> Acc
        end
    end, Props, Defaults).

empty(#trans{tr = Tr}) -> lists:all(fun({_, V}) -> empty(V) end, Tr);
empty(B) when is_binary(B) -> z_string:trim(B) =:= <<>>;
empty(V) -> z_utils:is_empty(V).

text(B) when is_binary(B) ->
    case unicode:characters_to_binary(B) of
        Valid when is_binary(Valid) -> z_string:trim(z_html:strip(Valid));
        _ -> <<>>
    end;
text(_) -> <<>>.

first_text([V | Rest]) ->
    case text(V) of <<>> -> first_text(Rest); T -> T end;
first_text([]) -> <<>>.

first_url([V | Rest]) ->
    case http_url(text(V)) of undefined -> first_url(Rest); URL -> URL end;
first_url([]) -> undefined.

http_url(URL) when is_binary(URL), byte_size(URL) =< 2048 ->
    case uri_string:parse(URL) of
        #{scheme := Scheme, host := Host} = Parts
                when (Scheme =:= <<"http">> orelse Scheme =:= <<"https">>), Host =/= <<>> ->
            case maps:is_key(userinfo, Parts) of false -> URL; true -> undefined end;
        _ -> undefined
    end;
http_url(_) -> undefined.

license(<<>>) -> undefined;
license(Value) ->
    Known = m_copyright:list_other() ++ m_copyright:list_creative_commons()
        ++ m_copyright:list_rights_statements(),
    case [Name || #{<<"name">> := Name, <<"short">> := Short, <<"url">> := URL} <- Known,
            Value =:= Name orelse Value =:= Short orelse same_license_url(Value, URL)] of
        [Name | _] -> Name;
        [] -> undefined
    end.

%% HTTP/HTTPS and a trailing slash identify the same supported license. Keep
%% versions and paths exact: a CC 3.0 URL must never become the CC 4.0 code.
same_license_url(A, B) ->
    case license_url(A) of
        undefined -> false;
        Key -> Key =:= license_url(B)
    end.

license_url(URL) ->
    case http_url(URL) of
        undefined -> undefined;
        _ ->
            Parts = uri_string:parse(URL),
            case lists:any(fun(K) -> maps:is_key(K, Parts) end, [port, query, fragment]) of
                true -> undefined;
                false -> {string:lowercase(maps:get(host, Parts)),
                    string:trim(maps:get(path, Parts, <<>>), trailing, "/")}
            end
    end.
