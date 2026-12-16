%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Resource-backed panels shared by the dashboard picker and renderer.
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

-module(m_admin_dashboard_query).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model",
        "search_and_discovery", "resource", "query"
    ]
}).
-moduledoc("""
Query panels reference an existing query resource by ID. Changes to the
resource apply the next time a panel loads. The viewer must be signed in,
have permission to use `mod_admin` and be able to see the query.

| GET path | Template example | Result |
| --- | --- | --- |
| `/preview/+id/+limit` | `m.admin_dashboard_query.preview[query_id][3]` | A map with visible resource IDs in `items` and an overview `url`. |
| `/preview/+id/counter` | `m.admin_dashboard_query.preview[query_id].counter` | A map with the matching `count` and overview `url`. |

Supply an integer limit from 1 through 20. An inaccessible or unusable
query returns `{error, eacces}`. An empty result has an empty list or a zero count.

In Erlang, `find/2` returns up to 12 picker entries matching a title or ID
without running the queries. It returns an empty list in read-only sessions
or without admin access. `panels/2` resolves visible, usable `query:<id>`
keys into a map of panel definitions. Call it after checking admin access.
""").
-author("Marc Worrell <marc@worrell.nl>").
-behaviour(zotonic_model).

-include_lib("zotonic_core/include/zotonic.hrl").

-export([m_get/3, panels/2, find/2]).

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"preview">>, Id, <<"counter">> | Rest], _, Context) ->
    preview(Id, counter, Rest, Context);
m_get([<<"preview">>, Id, Limit | Rest], _, Context) when is_integer(Limit), Limit >= 1, Limit =< 20 ->
    preview(Id, Limit, Rest, Context);
m_get(_, _, _) ->
    {error, unknown_path}.

preview(Number, Limit, Rest, Context) when is_binary(Number) ->
    preview(resource_id(Number), Limit, Rest, Context);
preview(Id, Limit, Rest, Context) ->
    case m_admin:can_use_admin(Context) andalso is_integer(Id) andalso Id > 0 andalso Id < 2147483648 of
        true ->
            Args = [{<<"qquery_id">>, integer_to_binary(Id)}],
            case admin_dashboard_search:preview(Args, Limit, Context) of
                undefined -> {error, eacces};
                Result -> {ok, {Result, Rest}}
            end;
        false -> {error, eacces}
    end.

-spec panels([binary()], z:context()) -> map().
panels(Keys, Context) ->
    maps:from_list([
        {Key, panel(Id, Context)}
        || <<"query:", Number/binary>> = Key <- Keys,
           Id <- [resource_id(Number)], admin_dashboard_search:available(Id, Context)
    ]).

resource_id(Number) when byte_size(Number) =< 10 ->
    try binary_to_integer(Number) of
        Id -> case integer_to_binary(Id) of
            Number -> Id;
            _ -> undefined
        end
    catch error:badarg -> undefined
    end;
resource_id(_) -> undefined.

panel(Id, Context) ->
    Title = case z_trans:lookup_fallback(m_rsc:p(Id, title, Context), Context) of
        T when is_binary(T), T =/= <<>> -> z_html:unescape(T);
        _ -> iolist_to_binary([?__("Untitled query", Context), " (", integer_to_binary(Id), ")"])
    end,
    Key = <<"query:", (integer_to_binary(Id))/binary>>,
    (admin_dashboard_search:panel(Key, Title))#{query_id => Id}.

%% Keep the picker bounded even on sites with many queries. Exact id matches
%% precede title matches, and admin queries precede other query resources.
-spec find(binary(), z:context()) -> [map()].
find(Text, Context) ->
    case m_admin:can_use_admin(Context) andalso not z_acl:is_read_only(Context) of
        false -> [];
        true ->
            Term = z_string:trim(Text),
            Exact = resource_id(Term),
            Filter = case Term of
                <<>> -> [];
                _ -> [{filter, [pivot_title, ilike, <<"%", Term/binary, "%">>]}]
            end,
            Admin = matches([{cat, admin_content_query} | Filter], Context),
            Other = matches([{cat, query}, {cat_exclude, admin_content_query} | Filter], Context),
            Ids = [Id || Id <- lists:uniq([Exact | Admin ++ Other]), admin_dashboard_search:available(Id, Context)],
            [(panel(Id, Context))#{
                admin_query => m_rsc:is_a(Id, admin_content_query, Context),
                enabled => true, view => standard, pagelen => 5,
                inherited => #{enabled => false, view => standard, pagelen => 5}
            } || Id <- lists:sublist(Ids, 12)]
    end.

matches(Terms, Context) ->
    #search_result{result = Ids} = z_search:search(
        {query, [{is_published, all}, {sort, <<"pivot_title">>} | Terms]}, {1, 15}, Context),
    Ids.
