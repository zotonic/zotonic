%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Shared presentation, query checks and overview links for dashboard searches.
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

-module(admin_dashboard_search).
-moduledoc("""
Resource panels and personal saved searches use the same overview filters.
Validate query references when saving and again when rendering. A resource
can change category or become inaccessible after the user saves a panel.
""").
-author("Marc Worrell <marc@worrell.nl>").
-include_lib("zotonic_core/include/zotonic.hrl").

-export([panel/2, available/2, query_visible/2, preview/3]).

-spec panel(binary(), binary()) -> map().
panel(Key, Title) ->
    #{id => Key, title => Title, lazy => true, is_list => true,
      views => [compact, thumbnails, counter], template => <<"_admin_dashboard_search.tpl">>}.

%% An empty or inaccessible query must never become an unfiltered pages list.
-spec available(term(), z:context()) -> boolean().
available(Id, Context) ->
    is_integer(Id) andalso Id > 0 andalso Id < 2147483648
        andalso Id =/= m_rsc:rid(admin_overview_query, Context)
        andalso z_acl:rsc_visible(Id, Context)
        andalso m_rsc:is_a(Id, query, Context)
        andalso has_query(m_rsc:p(Id, query, Context)).

has_query(Text) when is_binary(Text) ->
    try z_search_props:from_text(z_html:unescape(Text)) of
        #{<<"q">> := [_ | _]} -> true;
        _ -> false
    catch
        error:_ -> false;
        throw:{error, _} -> false
    end;
has_query(_) -> false.

-spec query_visible(list(), z:context()) -> boolean().
query_visible(Args, Context) ->
    (not proplists:is_defined(<<"qedited_by_me">>, Args) orelse z_module_manager:active(mod_backup, Context))
    andalso (not proplists:is_defined(<<"qfailed_video">>, Args) orelse z_module_manager:active(mod_video, Context))
    andalso lists:all(fun(Id) ->
        available(m_rsc:rid(Id, Context), Context)
    end, proplists:get_all_values(<<"qquery_id">>, Args)).

-spec preview(list(), counter | pos_integer(), z:context()) -> map() | undefined.
preview(Args, Limit, Context) ->
    Base = case Limit of
        counter -> #{<<"qargs">> => true, <<"options">> => #{is_count_rows => true}};
        _ -> #{<<"qargs">> => true, <<"zsort">> => <<"-modified">>, <<"pagelen">> => Limit}
    end,
    Query = case proplists:is_defined(<<"qquery_id">>, Args) of
        true -> Base;
        false -> Base#{<<"query_id">> => <<"admin_overview_query">>, <<"is_published">> => <<"all">>}
    end,
    case query_visible(Args, Context) andalso
            m_search:search(<<"query">>, Query, z_context:set_q_all(Args, Context)) of
        {ok, #search_result{result = [N]}} when Limit =:= counter ->
            #{count => N, url => z_dispatcher:url_for(admin_overview_rsc, Args, none, Context)};
        {ok, #search_result{result = Ids}} when is_integer(Limit) ->
            %% Custom ACLs may apply additional per-resource visibility checks.
            Visible = [Id || Id <- Ids, z_acl:rsc_visible(Id, Context)],
            #{items => Visible, url => z_dispatcher:url_for(admin_overview_rsc, Args, none, Context)};
        _ -> undefined
    end.
