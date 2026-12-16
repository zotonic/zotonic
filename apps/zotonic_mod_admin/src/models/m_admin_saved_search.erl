%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Personal dashboard panels backed by the pages overview.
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

-module(m_admin_saved_search).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model",
        "content_authoring", "search_and_discovery", "query"
    ]
}).
-moduledoc("""
Personal searches retain overview filters, repeated arguments and sorting.
Pagination is omitted. Hiding a panel keeps the search. Only the owner can
preview it, using the saved search ID from `panel.search_id`.

| GET path | Result |
| --- | --- |
| `/preview/+id` | A map with up to five visible resource IDs in `items` and an overview `url`. |
| `/preview/+id/+limit` | The same map with an integer limit from 1 through 20. |
| `/preview/+id/counter` | A map with the matching `count` and overview `url`. |

For example, `m.admin_saved_search.preview[panel.search_id][3]` requests
three results. Admin access is required. A missing search or one owned by
another user returns `{error, enoent}`. If a referenced query becomes
unavailable, the preview is `undefined` to prevent an unfiltered search.

In Erlang, `m_admin_saved_search:save(Title, Args, Context)` stores a personal
search and returns `ok` or an error such as `{error, duplicate}` for a reused
title. With permission to insert an `admin_content_query`, `save_query/3`
creates an unpublished reusable resource and returns `{ok, Id}` on success.
Both require a writable admin session and at least one filter.
""").
-author("Marc Worrell <marc@worrell.nl>").
-behaviour(zotonic_model).

-include_lib("zotonic_core/include/zotonic.hrl").

-export([m_get/3, panels/1, rename/3, save/3, save_query/3, delete/2, install/1]).

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"preview">>, Id, <<"counter">> | Rest], _Msg, Context) ->
    get_preview(Id, counter, Rest, Context);
m_get([<<"preview">>, Id, Limit | Rest], _Msg, Context) when is_integer(Limit), Limit >= 1, Limit =< 20 ->
    get_preview(Id, Limit, Rest, Context);
m_get([<<"preview">>, Id | Rest], _Msg, Context) ->
    get_preview(Id, 5, Rest, Context);
m_get(_, _, _) ->
    {error, unknown_path}.

get_preview(Id, Limit, Rest, Context) when is_integer(Id); is_binary(Id) ->
    case m_admin:can_use_admin(Context) of
        true ->
            case z_db:q1("select args from admin_saved_search where user_id = $1 and id::text = $2",
                    [z_acl:user(Context), z_convert:to_binary(Id)], Context) of
                undefined -> {error, enoent};
                Args -> {ok, {admin_dashboard_search:preview(Args, Limit, Context), Rest}}
            end;
        false -> {error, eacces}
    end;
get_preview(_, _, _, _) -> {error, badarg}.

-spec panels(z:context()) -> [map()].
panels(Context) ->
    case m_admin:can_use_admin(Context) of
        false -> [];
        true ->
            [
                (admin_dashboard_search:panel(<<"search:", (integer_to_binary(Id))/binary>>, Title))#{
                    search_id => Id
                }
                || {Id, Title} <- z_db:q("select id, title from admin_saved_search
                    where user_id = $1 order by id desc", [z_acl:user(Context)], Context)
            ]
    end.

%% Called in the dashboard transaction. Validate all names before changing any.
-spec rename(map(), map(), z:context()) -> ok | {error, atom()}.
rename(Panels, Form, Context) ->
    Searches = [{Id, Title, z_string:trim(maps:get(<<"title-", Key/binary>>, Form, Title))}
                || {Key, #{search_id := Id, title := Title}} <- maps:to_list(Panels)],
    Names = [Name || {_, _, Name} <- Searches],
    case m_admin:can_use_admin(Context) andalso not z_acl:is_read_only(Context)
            andalso lists:all(fun(Name) -> Name =/= <<>> andalso string:length(Name) =< 80 end, Names) of
        false -> {error, badarg};
        true ->
            case length(lists:usort(Names)) =:= length(Names) of
                false -> {error, duplicate};
                true ->
                    Changes = [{Id, Name} || {Id, Old, Name} <- Searches, Old =/= Name],
                    %% Release old names first so two searches can exchange names.
                    [set_title(Id, z_ids:id(32), Context) || {Id, _} <- Changes],
                    [set_title(Id, Name, Context) || {Id, Name} <- Changes],
                    ok
            end
    end.

set_title(Id, Title, Context) ->
    1 = z_db:q("update admin_saved_search set title = $1 where user_id = $2 and id = $3",
        [Title, z_acl:user(Context), Id], Context).

%% Only persist arguments understood by the pages overview. Never persist
%% arbitrary request parameters, pagination, or nested search options.
filter_key(Key) ->
    lists:member(Key, [
        <<"qs">>, <<"qquery_id">>, <<"qcat">>, <<"qcat_exact">>, <<"qcat_exclude">>,
        <<"qcontent_group">>, <<"qmodifier_id">>, <<"qedited_by_me">>, <<"qcreator_id">>, <<"qsort">>,
        <<"qattention">>, <<"qfailed_video">>, <<"qlanguage">>, <<"qnotlanguage">>,
        <<"qis_published">>, <<"qupcoming">>, <<"qongoing">>, <<"qfinished">>,
        <<"qhasobject">>, <<"qhasobjectpredicate">>, <<"qhassubject">>,
        <<"qhassubjectpredicate">>, <<"qis_featured">>, <<"qis_findable">>,
        <<"qis_protected">>, <<"qis_dependent">>, <<"qis_authoritative">>,
        <<"qhasmedium">>, <<"qname">>
    ]).

-spec save(Title, Args, Context) -> Result when
    Title :: binary(), Args :: list(), Context :: z:context(),
    Result :: ok | {error, atom()}.
save(Title, Args, Context) ->
    case validate(Title, Args, Context) of
        {ok, Name, Filters} ->
            case z_db:q("insert into admin_saved_search (user_id, title, args)
                    values ($1, $2, $3) on conflict (user_id, title) do nothing",
                    [z_acl:user(Context), Name, ?DB_PROPS(Filters)], Context) of
                1 -> ok;
                0 -> {error, duplicate}
            end;
        {error, _} = Error -> Error
    end.

-spec save_query(Title, Args, Context) -> Result when
    Title :: binary(), Args :: list(), Context :: z:context(),
    Result :: {ok, m_rsc:resource_id()} | {error, term()}.
save_query(Title, Args, Context) ->
    case z_acl:is_allowed(insert, admin_content_query, Context) of
        false -> {error, eacces};
        true ->
            case validate(Title, Args, Context) of
                {ok, Name, Filters} ->
                    m_rsc:insert(#{
                        <<"category_id">> => admin_content_query,
                        <<"title">> => Name,
                        <<"is_published">> => false,
                        <<"query">> => query_text(Filters, Context)
                    }, Context);
                {error, _} = Error -> Error
            end
    end.

%% Reuse qargs normalization for text, repeated categories and predicate pairs.
%% JSON preserves structured values and keeps newlines in user text literal.
query_text(Filters, Context) ->
    #{<<"q">> := Terms} = z_search_props:from_qargs(Filters),
    Defaults = case proplists:is_defined(<<"qquery_id">>, Filters) of
        true -> [];
        false ->
            All = [#{<<"term">> => <<"is_published">>, <<"value">> => <<"all">>}],
            case m_rsc:rid(admin_overview_query, Context) of
                undefined -> All;
                Id -> [#{<<"term">> => <<"query_id">>, <<"value">> => Id} | All]
            end
    end,
    z_json:encode(Defaults ++ Terms).

validate(Title, Args, Context) when is_binary(Title), is_list(Args) ->
    case m_admin:can_use_admin(Context) andalso not z_acl:is_read_only(Context) of
        false -> {error, eacces};
        true ->
            Name = z_string:trim(Title),
            Filters = [{K, V} || {K, V} <- Args, V =/= <<>>,
                not lists:member(K, [<<"qpage">>, <<"qpagelen">>, <<"qargs">>])],
            case Name =/= <<>> andalso string:length(Name) =< 80
                andalso Filters =/= []
                andalso lists:all(fun({K, V}) -> filter_key(K) andalso is_binary(V) end, Filters)
                andalso admin_dashboard_search:query_visible(Filters, Context)
            of
                false -> {error, badarg};
                true -> {ok, Name, Filters}
            end
    end;
validate(_, _, _) ->
    {error, badarg}.

-spec delete(integer(), z:context()) -> ok | {error, eacces | enoent}.
delete(Id, Context) ->
    case m_admin:can_use_admin(Context) andalso not z_acl:is_read_only(Context) of
        false -> {error, eacces};
        true ->
            case z_db:q("delete from admin_saved_search where user_id = $1 and id = $2",
                    [z_acl:user(Context), Id], Context) of
                1 -> ok;
                0 -> {error, enoent}
            end
    end.

install(Context) ->
    [] = z_db:q("create table if not exists admin_saved_search (
        id serial primary key,
        user_id int not null references rsc(id) on delete cascade,
        title varchar(80) not null,
        args bytea not null,
        unique(user_id, title)
    )", Context),
    ok.
