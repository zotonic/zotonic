%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Dashboard panel discovery, layout and personal preferences.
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

-module(m_admin_dashboard).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model",
        "user_interface_and_interaction", "configuration", "authorization_and_access_control"
    ]
}).
-moduledoc("""
The admin dashboard combines module panels, saved searches and query resources
in a site, group or personal layout. All model paths require a signed-in user
with permission to use `mod_admin`.

| GET path | Result |
| --- | --- |
| `/current` | A map with the selected `scope`, available `choices`, layout `rows` and `edit_scope` for Customize. |
| `/rows` | Layout rows with either a full-width panel in `wide` or a list of panels in `columns`. |
| `/panels` | Enabled panels in display order for the selected dashboard. |
| `/catalogue` | Personal panels including those currently hidden, regardless of the selected dashboard. |
| `/editor/+scope` | Editable scopes, inheritance source and panel catalogue for the requested scope. |

Use the returned edit scope when opening Customize, for example
`m.admin_dashboard.editor[dashboard.edit_scope]` with `dashboard` set to
`m.admin_dashboard.current`. Requesting an editor for a scope the user
cannot manage returns `{error, eacces}`.

In Erlang, `save/2` updates the personal layout and `save/3` takes an explicit
scope. Pass an ordered list of panel IDs or `reset` to restore inheritance.
Writes require an editable scope and a writable session. `select_dashboard/2`
returns `ok` for a remembered choice, `temporary` for a request-only choice
or `{error, eacces}` for an unavailable dashboard.

## Contributing panels

Modules contribute maps to the `#admin_dashboard_panels{}` fold after checking
the user's permissions. Use a unique atom id (or a namespaced binary for dynamic panels) and a trusted template name.
The template can extend `admin_widget_dashboard.tpl` and use live updates.
An optional `is_default => false` makes a panel opt-in.
Set `lazy => true` to render an expensive panel once it is in view. Keep
discovery cheap and check permissions in the panel's model at render time.
The lazy template receives the same `panel` map as an inline panel.
List panels opt into the Customize controls with `is_list => true` and use
`panel.pagelen` (default 5) and `panel.hide_empty` in their template.
Use `can_hide_empty => true` for panels without a result limit.
Any panel can span the full width. Register optional `views` from compact,
thumbnails and counter, then handle `panel.view` (default standard) in the template.
The default layout stacks two columns between full-width panels.

    observe_admin_dashboard_panels(#admin_dashboard_panels{}, Acc, Context) ->
        [#{id => mysite_news, title => ?__("News", Context),
           sort => 250, template => <<"_mysite_news.tpl">>} | Acc].

## Layout and inheritance

Site configuration can specify ordered panel ids and user group overrides.
The first matching group wins. Omit the site list to use module defaults.

    {admin_dashboard_panels, [recent_work, texts, media]},
    {admin_dashboard_groups, [
        {acl_user_group_editors, [recent_work, mailinglist_recent, texts]}
    ]}

Personal choices are stored per user and profile. Unavailable ids are skipped.
Shared defaults use the scopes returned by `#acl_admin_pin_scopes{purpose = dashboard}`. The first
applicable group with saved settings wins, ordered by dashboard_priority
(lower first, default 20), then ACL order. Set applies to false for a scope
managed on behalf of others. dashboard_editable defaults to editable.

Site preferences overlay site configuration or module defaults. A configured
group list replaces the site list for that profile. Group and personal changes
are stored as differences so unmodified settings continue to inherit.
Personal searches are never included in the shared catalogue.
The query: prefix is reserved for references to existing query resources.
Only accessible references are resolved. Query panels use the same layout
preferences as module panels and never copy the resource or its results.
The editor exposes each panel's inherited visibility, position and options.
Saving a setting at its inherited value removes that override.

The `edit_scope` targets the displayed dashboard when editable, otherwise the personal dashboard.
The site and configured group layouts are available for viewing independently
of editing. A scope with dashboard_eligible set to false is excluded from
selection, editing and inheritance. Admins can view all eligible shared
dashboards returned by the ACL. Other users see groups they belong to or manage.
The tkvstore type admin_dashboard stores a scope key per user. Without a
store, or in a read-only session, a query argument selects the current view.
""").
-author("Marc Worrell <marc@worrell.nl>").
-behaviour(zotonic_model).

-include_lib("zotonic_core/include/zotonic.hrl").

-export([m_get/3, install/1, save/2, save/3, select_dashboard/2, layout/3]).
-export_type([panel/0]).

-type panel() :: #{
    id := atom() | binary(),
    views => [compact | thumbnails | counter],
    title := binary() | #trans{},
    template := binary(),
    sort => integer(),
    is_default => boolean(),
    lazy => boolean(),
    is_list => boolean(),
    can_hide_empty => boolean()
}.

-define(PERSONAL, <<"user:me">>).
-define(SITE, <<"site">>).
-define(STORE, <<"admin_dashboard">>).
-define(OPTIONS, #{pagelen => 5, hide_empty => false, full_width => false, view => <<"standard">>}).

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([Key | Rest], _Msg, Context) when Key =:= <<"current">>; Key =:= <<"rows">>; Key =:= <<"panels">> ->
    case resolve(?PERSONAL, Context) of
        {ok, Personal, Scopes} ->
            Defaults = shared_defaults(Scopes, Context),
            Choices = choices(Scopes, Defaults, Context),
            Requested = selected_key(Context),
            Selected = case [S || #{key := K} = S <- Choices, K =:= Requested] of
                [Match] -> Match;
                _ -> Personal
            end,
            Data = dashboard(Selected, Scopes, Defaults, Context),
            Scope = maps:get(key, Selected),
            EditScope = case editable(Selected) of
                true -> Scope;
                false -> ?PERSONAL
            end,
            %% Live widgets receive only their panel when they refresh.
            Panels = [P#{edit_scope => EditScope} || #{enabled := true} = P <- catalogue(Data)],
            Value = case Key of
                <<"current">> -> #{scope => Scope, edit_scope => EditScope,
                                   choices => Choices, rows => rows(Panels)};
                <<"rows">> -> rows(Panels);
                <<"panels">> -> Panels
            end,
            {ok, {Value, Rest}};
        Error -> Error
    end;
m_get([<<"editor">>, Scope | Rest], _Msg, Context) ->
    case resolve(Scope, Context) of
        {ok, Selected, Scopes} ->
            Data = dashboard(Selected, Scopes, Context),
            {Common, Groups} = lists:partition(fun(#{key := Key}) ->
                Key =:= ?PERSONAL orelse Key =:= ?SITE
            end, [S || S <- Scopes, editable(S)]),
            Editor = #{scope => Scope, title => maps:get(title, Selected),
                       shared => Scope =/= ?PERSONAL, scopes => Common ++ Groups,
                       source => maps:get(source, Data, undefined),
                       catalogue => editor_catalogue(Data)},
            {ok, {Editor, Rest}};
        Error -> Error
    end;
m_get([<<"catalogue">> | Rest], _Msg, Context) ->
    case resolve(?PERSONAL, Context) of
        {ok, Selected, Scopes} ->
            {ok, {catalogue(dashboard(Selected, Scopes, Context)), Rest}};
        Error -> Error
    end;
m_get(_, _, _) ->
    {error, unknown_path}.

%% Stack half-width panels independently until a full-width panel starts a new row.
rows([]) -> [];
rows([#{full_width := true} = Panel | Rest]) ->
    [#{wide => Panel} | rows(Rest)];
rows(Panels) ->
    {Columns, Rest} = lists:splitwith(fun(P) -> not maps:get(full_width, P) end, Panels),
    [#{columns => Columns} | rows(Rest)].

resolve(Key, Context) ->
    case m_admin:can_use_admin(Context) of
        false -> {error, eacces};
        true ->
            Personal = #{key => ?PERSONAL, editable => true, title => ?__("My dashboard", Context)},
            Shared = m_admin_pin:shared_scopes(dashboard, Context),
            Scopes = [Personal | [dashboard_scope(S, Context) || S <- Shared,
                                  maps:get(dashboard_eligible, S, true)]],
            case [S || #{key := K} = S <- Scopes, Key =:= K, editable(S)] of
                [Selected] -> {ok, Selected, Scopes};
                _ -> {error, eacces}
            end
    end.

dashboard_scope(#{key := ?SITE} = Scope, Context) ->
    Scope#{title => ?__("Site dashboard", Context)};
dashboard_scope(Scope, _Context) ->
    Scope.

editable(#{editable := Editable} = Scope) ->
    maps:get(dashboard_editable, Scope, Editable).

%% Offer only distinct shared layouts. A group without saved or configured
%% defaults would duplicate the site dashboard.
choices(Scopes, {Saved, Configured}, Context) ->
    Admin = z_acl:is_admin(Context),
    Common = [S || #{key := K} = S <- Scopes, K =:= ?PERSONAL orelse K =:= ?SITE],
    Groups = [S || #{key := K} = S <- Scopes,
        K =/= ?PERSONAL, K =/= ?SITE,
        Admin orelse editable(S) orelse maps:get(applies, S, true),
        maps:is_key(K, Saved) orelse proplists:is_defined(maps:get(owner_id, S, undefined), Configured)],
    Common ++ Groups.

selected_key(Context) ->
    case z_context:get_q(<<"dashboard">>, Context) of
        undefined ->
            z_notifier:first(#tkvstore_get{type = ?STORE, key = integer_to_binary(z_acl:user(Context))}, Context);
        Key -> Key
    end.

%% Recheck the live ACL and the existence of the dashboard at selection time.
-spec select_dashboard(binary(), z:context()) -> ok | temporary | {error, eacces}.
select_dashboard(Key, Context) ->
    case resolve(?PERSONAL, Context) of
        {ok, _, Scopes} ->
            Choices = choices(Scopes, shared_defaults(Scopes, Context), Context),
            case lists:any(fun(#{key := K}) -> K =:= Key end, Choices) of
                false -> {error, eacces};
                true -> remember(Key, Context)
            end;
        Error -> Error
    end.

remember(Key, Context) ->
    case z_acl:is_read_only(Context) of
        true -> temporary;
        false ->
            case z_notifier:first(#tkvstore_put{type = ?STORE,
                    key = integer_to_binary(z_acl:user(Context)), value = Key}, Context) of
                ok -> ok;
                undefined -> temporary
            end
    end.

shared_defaults(Scopes, Context) ->
    Keys = [K || #{key := K} <- Scopes, K =/= ?PERSONAL],
    Saved = maps:from_list(z_db:q(
        "select scope, prefs from admin_dashboard_default where scope = any($1::text[])",
        [Keys], Context)),
    {Saved, configured_groups(Context)}.

dashboard(#{key := Key} = Selected, Scopes, Context) ->
    %% The editor needs only the selected layout and its possible parents.
    Relevant = [S || #{key := K} = S <- Scopes,
        K =:= ?SITE orelse K =:= Key orelse (Key =:= ?PERSONAL andalso maps:get(applies, S, true))],
    dashboard(Selected, Scopes, shared_defaults(Relevant, Context), Context).

dashboard(#{key := Key} = Selected, Scopes, {Saved, Configured}, Context) ->
    Registered = z_notifier:foldl(#admin_dashboard_panels{}, [], Context),
    Sorted = lists:sort([
        {maps:get(sort, P, 1000), z_convert:to_binary(Id), P}
        || #{id := Id, template := T, title := _} = P <- Registered,
           (is_atom(Id) orelse is_binary(Id)), is_binary(T)
    ]),
    Panels = maps:from_list([{Id, P#{id => Id}} || {_, Id, P} <- Sorted]),
    ModuleIds = [Id || {_, Id, P} <- Sorted, maps:get(is_default, P, true)],
    SiteIds = configured(m_site:get(admin_dashboard_panels, Context), ModuleIds),
    Site = inherit({SiteIds, #{}}, maps:get(?SITE, Saved, #{})),
    Data = case Key of
        ?PERSONAL ->
            {Profile, Config} = profile(Scopes, Configured),
            {{Ids, Settings}, Source} = personal_base(Config, Site, Scopes, {Saved, Configured}, Context),
            Searches = m_admin_saved_search:panels(Context),
            All = maps:merge(Panels, maps:from_list([{I, P} || #{id := I} = P <- Searches])),
            Base = {[I || #{id := I} <- Searches] ++ Ids, Settings},
            User = z_acl:user(Context),
            Prefs = z_db:q1("select prefs from admin_dashboard where user_id = $1 and profile = $2",
                [User, Profile], Context),
            #{key => {personal, User, Profile}, panels => All, base => Base,
              prefs => personal_prefs(Prefs), source => Source};
        _ ->
            Owner = maps:get(owner_id, Selected, undefined),
            {Base, Source} = case Key of
                ?SITE -> {{SiteIds, #{}}, ?__("Site configuration and module defaults", Context)};
                _ -> group_base(Owner, Site, Configured, Context)
            end,
            #{key => {shared, Key, Owner}, panels => Panels, base => Base, source => Source,
              prefs => maps:get(Key, Saved, #{})}
    end,
    #{base := {ParentIds, _}, prefs := Local, panels := RegisteredPanels} = Data,
    Keys = ParentIds ++ maps:get(added, Local, []) ++ maps:get(hidden_queries, Local, []),
    Queries = m_admin_dashboard_query:panels(Keys, Context),
    Data#{panels => maps:merge(RegisteredPanels, Queries)}.

configured(undefined, Default) -> Default;
configured(Ids, _) -> [z_convert:to_binary(Id) || Id <- Ids].

%% Old personal rows stored all four options, including untouched defaults.
personal_prefs(undefined) -> #{};
personal_prefs(#{overrides := true} = Prefs) -> Prefs;
personal_prefs(Prefs) ->
    Settings = maps:map(fun(_, Opts) -> differences(Opts, ?OPTIONS) end, maps:get(settings, Prefs, #{})),
    Prefs#{settings => Settings}.

group_base(Owner, {Ids, Settings} = Site, Configured, Context) ->
    case proplists:get_value(Owner, Configured) of
        undefined -> {Site, ?__("Site dashboard", Context)};
        Config -> {{configured(Config, Ids), Settings}, ?__("Configured group defaults and site dashboard", Context)}
    end.

personal_base(Config, {SiteIds, Settings} = Site, Scopes, {Saved, Configured}, Context) ->
    Candidates = [{maps:get(dashboard_priority, S, 20), S}
        || #{key := K} = S <- Scopes, K =/= ?SITE,
           maps:get(applies, S, true), maps:is_key(K, Saved)],
    case lists:keysort(1, Candidates) of
        [{_, #{key := Key, title := Title} = Group} | _] ->
            %% Use the same parent as the group editor, even for multiple memberships.
            {Base, _} = group_base(maps:get(owner_id, Group, undefined), Site, Configured, Context),
            {inherit(Base, maps:get(Key, Saved)), Title};
        [] ->
            Source = case Config of
                undefined -> ?__("Site dashboard", Context);
                _ -> ?__("Configured group defaults", Context)
            end,
            {{configured(Config, SiteIds), Settings}, Source}
    end.

configured_groups(Context) ->
    case m_site:get(admin_dashboard_groups, Context) of
        Groups when is_list(Groups) ->
            [{Id, Ids} || {Group, Ids} <- Groups, Id <- [m_rsc:rid(Group, Context)], is_integer(Id)];
        _ -> []
    end.

profile(Scopes, Configured) ->
    Membership = [Id || #{owner_id := Id} = S <- Scopes, maps:get(applies, S, true)],
    case [G || {Id, _} = G <- Configured, lists:member(Id, Membership)] of
        [Match | _] -> Match;
        [] -> {0, undefined}
    end.

inherit({Defaults, Options}, Prefs) ->
    Settings = maps:merge_with(fun(_, A, B) -> maps:merge(A, B) end,
        Options, maps:get(settings, Prefs, #{})),
    {enabled(Defaults, Prefs), Settings}.

catalogue(#{panels := Panels, base := Base, prefs := Prefs}) ->
    {Ids, Settings} = inherit(Base, Prefs),
    layout_enabled(Panels, Ids, Settings).

%% Use the same validated, ACL-filtered layout for reset targets as for rendering.
%% Position is independent of visibility and the panel's presentation options.
editor_catalogue(#{panels := Panels, base := {Ids, Settings}} = Data) ->
    Parent = layout(Panels, Ids, #{settings => Settings}),
    Inherited = maps:from_list([
        {Id, (maps:with([enabled, view, pagelen, hide_empty, full_width], P))#{position => N}}
        || {N, #{id := Id} = P} <- lists:enumerate(Parent)
    ]),
    [P#{inherited => maps:get(Id, Inherited)} || #{id := Id} = P <- catalogue(Data)].

enabled(Defaults, Prefs) ->
    Enabled = lists:uniq((Defaults -- maps:get(hidden, Prefs, [])) ++ maps:get(added, Prefs, [])),
    case maps:get(order, Prefs, []) of
        [] -> Enabled;
        Order ->
            Active = maps:from_keys(Enabled, true),
            lists:uniq([Id || Id <- Order, maps:is_key(Id, Active)] ++ Enabled)
    end.

%% Only registered templates can be rendered. New defaults join the layout
%% even if the user previously customized it.
-spec layout(map(), [binary()], map()) -> [map()].
layout(Panels, Defaults, Prefs) ->
    layout_enabled(Panels, enabled(Defaults, Prefs), maps:get(settings, Prefs, #{})).

layout_enabled(Panels, Enabled, Settings) ->
    Active = maps:from_keys(Enabled, true),
    Ids = Enabled ++ lists:sort(maps:keys(maps:without(Enabled, Panels))),
    [P#{enabled => maps:is_key(Id, Active),
        full_width => maps:get(full_width, Options, false),
        view => view(P, maps:get(view, Options, <<"standard">>)),
        pagelen => maps:get(pagelen, Options, 5),
        hide_empty => maps:get(hide_empty, Options, false)}
     || Id <- Ids, {ok, P} <- [maps:find(Id, Panels)], Options <- [maps:get(Id, Settings, #{})]].

-spec save(reset | [binary()] | {[binary()], map()}, z:context()) -> ok | {error, atom()}.
save(Choice, Context) ->
    save(?PERSONAL, Choice, Context).

-spec save(binary(), reset | [binary()] | {[binary()], map()}, z:context()) -> ok | {error, atom()}.
save(Scope, Ids, Context) when is_list(Ids) ->
    save(Scope, {Ids, #{}}, Context);
save(Scope, Choice, Context) ->
    case not z_acl:is_read_only(Context) andalso resolve(Scope, Context) of
        {ok, _, Scopes} when Choice =:= reset ->
            reset(Scope, Scopes, Context);
        {ok, Selected, Scopes} ->
            {Ids, Form} = Choice,
            save_layout(lists:uniq(Ids), Form, dashboard(Selected, Scopes, Context), Context);
        _ -> {error, eacces}
    end.

save_layout(Ids, Form, #{key := Key, panels := Existing, base := {Defaults, Base}, prefs := Old}, Context) ->
    %% Revalidate new query references, including those unchecked before the first save.
    Kept = [<<"query:", N/binary>> || <<"keep-query:", N/binary>> <- maps:keys(Form)],
    New = [I || I <- Ids ++ Kept, not maps:is_key(I, Existing)],
    Panels = maps:merge(Existing, m_admin_dashboard_query:panels(New, Context)),
    case lists:all(fun(Id) -> maps:is_key(Id, Panels) end, Ids ++ Kept) of
        false -> {error, badarg};
        true ->
            Prefs = preferences(Ids, Panels, Defaults, Old),
            %% Hidden local queries stay in Customize. An explicit removal drops
            %% the reference and its settings, leaving the resource untouched.
            Local = [I || {<<"query:", _/binary>> = I, _} <- maps:to_list(Panels),
                          not lists:member(I, Defaults), not lists:member(I, Ids)],
            {Hidden, Removed} = lists:partition(fun(I) -> lists:member(I, Kept) end, Local),
            Missing = [I || I <- maps:get(hidden_queries, Old, []), not maps:is_key(I, Panels)],
            Settings = maps:fold(fun(Id, Panel, Acc) ->
                Parent = maps:merge(?OPTIONS, maps:get(Id, Base, #{})),
                Current = maps:merge(Parent, maps:get(Id, Acc, #{})),
                case differences(options(Id, Panel, Form, Current), Parent) of
                    Diff when map_size(Diff) =:= 0 -> maps:remove(Id, Acc);
                    Diff -> Acc#{Id => Diff}
                end
            end, maps:get(settings, Old, #{}), Panels),
            store(Key, Prefs#{settings => maps:without(Removed, Settings),
                hidden_queries => Hidden ++ Missing, overrides => true}, Panels, Form, Context)
    end.

differences(Opts, Parent) ->
    maps:filter(fun(K, V) -> maps:get(K, Parent, undefined) =/= V end, Opts).

%% Reset does not need to discover panels or fetch any layout overrides.
reset(?PERSONAL, Scopes, Context) ->
    User = z_acl:user(Context),
    {Profile, _} = profile(Scopes, configured_groups(Context)),
    z_db:q("delete from admin_dashboard where user_id = $1 and profile = $2", [User, Profile], Context),
    ok;
reset(Scope, _Scopes, Context) ->
    z_db:q("delete from admin_dashboard_default where scope = $1", [Scope], Context),
    ok.

%% Only accept options for registered panels. Unavailable panels keep their settings.
options(Id, Panel, Form, Old) ->
    IsList = maps:get(is_list, Panel, false),
    Size = case maps:get(<<"limit-", Id/binary>>, Form, undefined) of
        <<"3">> when IsList -> 3;
        <<"10">> when IsList -> 10;
        <<"20">> when IsList -> 20;
        undefined -> maps:get(pagelen, Old, 5);
        _ -> 5
    end,
    Hide = (IsList orelse maps:get(can_hide_empty, Panel, false))
        andalso checked(<<"empty-", Id/binary>>, Form, maps:get(hide_empty, Old, false)),
    Width = checked(<<"wide-", Id/binary>>, Form, maps:get(full_width, Old, false)),
    View = view(Panel, maps:get(<<"view-", Id/binary>>, Form, maps:get(view, Old, <<"standard">>))),
    #{pagelen => Size, hide_empty => Hide, full_width => Width, view => atom_to_binary(View)}.

checked(Key, Form, Default) ->
    case maps:find(Key, Form) of
        {ok, Value} -> Value =:= <<"1">>;
        error -> Default
    end.

%% Resolve only the modes advertised by this module, never create atoms from form values.
view(Panel, Value) ->
    case [V || V <- maps:get(views, Panel, []), atom_to_binary(V) =:= Value] of
        [V | _] -> V;
        [] -> standard
    end.

store({shared, Scope, Owner}, Prefs, _Panels, _Form, Context) ->
    1 = z_db:q("insert into admin_dashboard_default (scope, owner_id, prefs) values ($1, $2, $3)
                on conflict (scope) do update set prefs = excluded.prefs, owner_id = excluded.owner_id",
                [Scope, Owner, ?DB_PROPS(Prefs)], Context),
    ok;
store({personal, User, Profile}, Prefs, Panels, Form, Context) ->
    case z_db:transaction(fun(C) ->
        case m_admin_saved_search:rename(Panels, Form, C) of
            ok ->
                1 = z_db:q("
                    insert into admin_dashboard (user_id, profile, prefs) values ($1, $2, $3)
                    on conflict (user_id, profile) do update set prefs = excluded.prefs",
                    [User, Profile, ?DB_PROPS(Prefs)], C),
                ok;
            {error, _} = Error -> Error
        end
    end, Context) of
        ok -> ok;
        {error, _} = Error -> Error;
        {rollback, _} -> {error, badarg}
    end.

preferences(Ids, Panels, Defaults, Old) ->
    Missing = fun(Key) -> [I || I <- maps:get(Key, Old, []), not maps:is_key(I, Panels)] end,
    VisibleDefaults = [I || I <- Defaults, maps:is_key(I, Panels)],
    #{
        hidden => (VisibleDefaults -- Ids) ++ Missing(hidden),
        added => (Ids -- Defaults) ++ Missing(added),
        order => case Ids =:= ([I || I <- VisibleDefaults, lists:member(I, Ids)] ++ (Ids -- Defaults)) of
            true -> Missing(order);
            false -> Ids ++ Missing(order)
        end
    }.

install(Context) ->
    [] = z_db:q("
        create table if not exists admin_dashboard_default (
            scope text primary key,
            owner_id int references rsc(id) on update cascade on delete cascade,
            prefs bytea not null
        )", Context),
    [] = z_db:q("
        create table if not exists admin_dashboard (
            user_id int not null references rsc(id) on update cascade on delete cascade,
            profile int not null,
            prefs bytea not null,
            primary key (user_id, profile)
        )", Context),
    ok.
