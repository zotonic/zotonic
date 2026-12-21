%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2012-2025 Marc Worrell
%% @doc Overview of the revisions of a resource.
%% @end

%% Copyright 2012-2025 Marc Worrell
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

-module(controller_admin_backup_revision).
-moduledoc(#{
    zotonic_keywords => ["reference", "operator", "controller", "backup_and_restore", "resource", "query"]
}).
-moduledoc("
Compare saved versions of a [resource](/id/doc_glossary#term-resource).
The URL selects the revision, comparison and saved-page view.

Handled events
--------------

* `{show_revision, Args}` updates the comparison panel without reloading the timeline.
* `{revert, Args}` restores a selected revision and, when requested, its edges
  and dependent resources.
").
-author("Marc Worrell <marc@worrell.nl>").

-export([
    service_available/1,
    is_authorized/1,
    process/4,
    event/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

service_available(Context) ->
    Context1 = z_context:set_noindex_header(Context),
    Context2 = z_context:set_nocache_headers(Context1),
    {true, Context2}.

is_authorized(Context) ->
    Id = m_rsc:rid(z_context:get_q(<<"id">>, Context), Context),
    {m_backup_revision:can_view(Id, Context), Context}.


process(_Method, _AcceptedCT, _ProvidedCT, Context) ->
    Id = m_rsc:rid(z_context:get_q(<<"id">>, Context), Context),
    Vars = [{id, Id}, {page_admin_backup, true}, {history, backup_revision_view:load(Id, Context)}],
    Html = z_template:render("admin_backup_revision.tpl", Vars, Context),
    z_context:output(Html, Context).

event(#postback{message={show_revision, Args}}, Context) ->
    Id = proplists:get_value(id, Args),
    % A late response can only update its own request's target.
    case z_context:get_q(<<"seq">>, Context) of
        Seq when is_binary(Seq), byte_size(Seq) =< 10 ->
            case re:run(Seq, <<"^[0-9]+$">>, [{capture, none}]) of
                match ->
                    History = backup_revision_view:load(Id, Context),
                    z_render:update(<<"revision-panel-", Seq/binary>>, #render{
                        template = "_admin_backup_revision_panel.tpl",
                        vars = [{id, Id}, {history, History}]
                    }, Context);
                nomatch -> Context
            end;
        _ -> Context
    end;
event(#submit{message={revert, Args}}, Context) ->
    Context1 = z_render:wire([
            {unmask, [ {body, true} ]},
            {dialog_close, []}
        ], Context),
    RscId = proplists:get_value(rsc_id, Args),
    RevId = proplists:get_value(rev_id, Args),
    case m_backup_revision:can_view(RscId, Context1) of
        true ->
            Options0 = case z_convert:to_bool(z_context:get_q(<<"incoming_edges">>, Context1)) of
                true -> [ incoming_edges ];
                false -> []
            end,
            Options1 = case z_convert:to_bool(z_context:get_q(<<"outgoing_edges">>, Context1)) of
                true -> [ outgoing_edges | Options0 ];
                false -> Options0
            end,
            Options2 = case z_convert:to_bool(z_context:get_q(<<"dependent">>, Context1)) of
                true -> [ dependent | Options1 ];
                false -> Options1
            end,
            Options3 = lists:foldl(fun(Key, Acc) ->
                case z_context:get_q(atom_to_binary(Key, utf8), Context1) of
                    undefined -> Acc;
                    Value -> [{Key, m_rsc:rid(Value, Context1)} | Acc]
                end
            end, Options2, [category_id, content_group_id]),
            do_revert(RscId, RevId, Options3, Context1);
        false ->
            z_render:growl_error(?__("You are not allowed to see the revisions", Context1), Context1)
    end.


do_revert(Id, RevId, Options, Context) ->
    case m_backup_revision:revert_resource(Id, RevId, Options, Context) of
        ok ->
            z_render:wire({redirect, [ {dispatch, admin_edit_rsc}, {id, Id} ]}, Context);
        {error, eacces} ->
            z_render:growl_error(?__("You are not allowed to recover this page.", Context), Context);
        {error, missing_reference} ->
            z_render:growl_error(?__("Select valid replacements for the missing references before restoring this page.", Context), Context);
        {error, enoent} ->
            z_render:growl_error(?__("Sorry, this backup has been deleted.", Context), Context);
        {error, _} ->
            z_render:growl_error(?__("Sorry, there was an error replacing your page.", Context), Context)
    end.
