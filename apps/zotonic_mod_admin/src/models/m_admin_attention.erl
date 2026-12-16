%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Collect non-empty work lists for the admin dashboard.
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

-module(m_admin_attention).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model",
        "content_authoring", "logging_and_monitoring"
    ]
}).
-moduledoc("""
The Needs attention panel collects work lists for the signed-in user.
Both model paths require permission to use `mod_admin` and return
`{error, eacces}` without it.

| GET path | Result |
| --- | --- |
| `/items` | Links ordered by `sort`, each with `group`, `sort`, `title`, `count` and `url`. |
| `/groups` | Pairs of group name and links, in order of `failed`, `review`, then `schedule`. |

Empty groups, zero counts and links without a destination are omitted.

    {% for group, items in m.admin_attention.groups %}
        {% for item in items %}
            <a href="{{ item.url|escape }}">{{ item.title|escape }} ({{ item.count }})</a>
        {% endfor %}
    {% endfor %}

Modules can implement `observe_admin_dashboard_attention/3` and prepend
items to the accumulator. To link to a filtered pages overview, return

    [#{sort => 700, title => ?__("Unpublished texts", Context),
       filters => [{<<"qcat">>, <<"text">>}, {<<"qis_published">>, <<"0">>}]} | Acc]

The dashboard counts matches using the same overview query and user context.
For other destinations supply count, dispatch and args instead of filters.
The provider must check access to the destination and count only visible rows.
Set group to failed, review (default) or schedule. Items are sorted within
their group. The panel is hidden when no items remain.
""").
-author("Marc Worrell <marc@worrell.nl>").
-behaviour(zotonic_model).
-include_lib("zotonic_core/include/zotonic.hrl").
-export([m_get/3, query_term/2]).
-export_type([item/0]).

-type item() ::
    #{sort := integer(), group => failed | review | schedule, title := binary(), filters := [{binary(), binary()}]}
    | #{sort := integer(), group => failed | review | schedule, title := binary(), count := non_neg_integer(),
        dispatch := atom(), args := list()}.

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"groups">> | Rest], Msg, Context) ->
    case m_get([<<"items">>], Msg, Context) of
        {ok, {Items, []}} ->
            Groups = maps:groups_from_list(fun(#{group := Group}) -> Group end, Items),
            {ok, {[{Key, maps:get(Key, Groups)} || Key <- [failed, review, schedule],
                                                    maps:is_key(Key, Groups)], Rest}};
        Error -> Error
    end;
m_get([<<"items">> | Rest], _Msg, Context) ->
    case m_admin:can_use_admin(Context) of
        true ->
            Items = z_notifier:foldl(#admin_dashboard_attention{}, [], Context),
            Links = lists:filtermap(fun(Item) -> item_link(Item, Context) end, Items),
            {ok, {sort_links(Links), Rest}};
        false -> {error, eacces}
    end;
m_get(_, _, _) ->
    {error, unknown_path}.

sort_links(Links) ->
    lists:sort(fun(A, B) -> maps:get(sort, A) =< maps:get(sort, B) end, Links).

item_link(#{filters := Filters} = Item, Context) when is_list(Filters) ->
    Query = #{<<"query_id">> => <<"admin_overview_query">>, <<"is_published">> => <<"all">>,
              <<"qargs">> => true, <<"options">> => #{is_count_rows => true}},
    case m_search:search(<<"query">>, Query, z_context:set_q_all(Filters, Context)) of
        {ok, #search_result{result = [N]}} ->
            item_link((maps:remove(filters, Item))#{count => N, dispatch => admin_overview_rsc,
                                               args => Filters}, Context);
        _ -> false
    end;
item_link(#{sort := Sort, title := Title, count := N, dispatch := Dispatch, args := Args} = Item, Context)
        when is_integer(N), N > 0, is_atom(Dispatch), is_list(Args) ->
    case z_dispatcher:url_for(Dispatch, Args, none, Context) of
        undefined -> false;
        Url ->
            Group = case maps:get(group, Item, review) of
                failed -> failed;
                schedule -> schedule;
                _ -> review
            end,
            {true, #{group => Group, sort => Sort, title => Title, count => N, url => Url}}
    end;
item_link(_, _) ->
    false.

%% Keep publication windows disjoint. Scheduled and expired pages also match
%% the regular overview's broader is_published=false filter.
-spec query_term(term(), z:context()) -> #search_sql_term{}.
query_term(<<"drafts">>, Context) ->
    #search_sql_term{
        where = [<<"not rsc.is_published and rsc.creator_id = ">>, '$1'],
        args = [z_acl:user(Context)]
    };
query_term(<<"scheduled">>, _Context) ->
    #search_sql_term{where = [<<"rsc.is_published and rsc.publication_start > now()
        and rsc.publication_end >= rsc.publication_start">>]};
query_term(<<"expiring">>, _Context) ->
    #search_sql_term{where = [<<"rsc.is_published and rsc.publication_start <= now()
        and rsc.publication_end between now() and now() + interval '7 days'">>]};
query_term(_, _Context) ->
    #search_sql_term{where = [<<"false">>]}.
