%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Build one authorized revision screen. Only load the selected snapshots.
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


-module(backup_revision_view).
-export([load/2]).

-spec load(integer(), z:context()) -> map().
load(Id, Context) ->
    case m_backup_revision:can_view(Id, Context) of
        false -> #{};
        true ->
            Saved = [ (maps:from_list(R))#{key => integer_to_binary(proplists:get_value(id, R))}
                      || R <- m_backup_revision:list_revisions_assoc(Id, Context) ],
            History = timeline(m_rsc:get(Id, Context), Saved, Context),
            select(Id, History, Context)
    end.

%% mod_backup saves post-update properties. Do not compare the latest version
%% with its own backup. Keep its revision id as an alias for old bookmarks.
timeline(undefined, Saved, _) -> Saved;
timeline(Props, Saved, Context) ->
    Version = maps:get(<<"version">>, Props, undefined),
    Current = #{key => <<"latest">>, current => true, version => Version,
                created => maps:get(<<"modified">>, Props, undefined),
                user_id => maps:get(<<"modifier_id">>, Props, undefined)},
    case Saved of
        [#{version := Version, key := Key} = Rev | Rest] when is_integer(Version) ->
            case has_restore_changes(Rev, Context) of
                true -> [Current | Saved];
                false -> [Current#{alias => Key} | Rest]
            end;
        _ -> [Current | Saved]
    end.

%% Edge and medium changes need not increment the page version. Only edges
%% use the replay margin. Keep full timestamp precision for media.
has_restore_changes(#{id := Rev, created := Created}, Context) ->
    z_db:q1("
        select exists (
            select 1 from backup_edge_log e
            where (e.subject_id = r.rsc_id or e.object_id = r.rsc_id)
              and e.timestamp >= $2
        ) or exists (
            select 1 from backup_medium_log m
            where m.rsc_id = r.rsc_id
              and (m.medium_created > r.created or m.medium_deleted > r.created)
        )
        from backup_revision r where r.id = $1",
        [Rev, m_backup_revision:edge_revert_start(Created)], Context) =:= true.

select(_, [], _) -> #{};
select(Id, [First|Rest] = History, Context) ->
    Requested = z_context:get_q(<<"revision">>, Context),
    Default = case {First, Rest} of
        {#{current := true}, [Prev|_]} -> Prev;
        _ -> First
    end,
    RequestedRevision = pick(Requested, History, undefined),
    Selected = case RequestedRevision of undefined -> Default; _ -> RequestedRevision end,
    Others = lists:delete(Selected, History),
    Compare = case Others of
        [] -> undefined;
        [Other|_] -> pick(z_context:get_q(<<"compare">>, Context), Others, Other)
    end,
    Snapshot = Compare =:= undefined orelse case z_context:get_q(<<"view">>, Context) of
        <<"saved">> -> true;
        <<"changes">> -> false;
        _ -> not m_rsc:exists(Id, Context)
    end,
    {Days, _} = lists:mapfoldl(fun(R, Last) ->
        Day = z_datetime:format(maps:get(created, R), "Y-m-d", Context),
        {R#{day => Day =/= Last}, Day}
    end, undefined, History),
    Base = #{list => Days, selected => Selected, others => Others, compare => Compare,
             snapshot => Snapshot, unavailable => Requested =/= undefined
                andalso RequestedRevision =:= undefined},
    case Snapshot of
        true -> display(Id, undefined, Selected, Base, Context);
        false ->
            %% The timeline is newest first, including ties within one second.
            case lists:dropwhile(fun(R) -> R =/= Selected andalso R =/= Compare end, History) of
                [Selected|_] -> display(Id, Compare, Selected, Base, Context);
                _ -> display(Id, Selected, Compare, Base, Context)
            end
    end.

pick(undefined, _, Default) -> Default;
pick(Key, [#{key := Key} = R | _], _) -> R;
pick(Key, [#{alias := Key} = R | _], _) -> R;
pick(Key, [_|Rs], Default) -> pick(Key, Rs, Default);
pick(_, [], Default) -> Default.

display(Id, From, To, Base, Context) ->
    case {props(Id, From, Context), props(Id, To, Context)} of
        {A, B} when is_map(A), is_map(B) ->
            Base#{older => From, newer => To,
                  groups => backup_revision_diff:groups(A, B, Context),
                  edges => connections(Id, From, To, Context)};
        _ -> Base#{unavailable => true}
    end.

props(_, undefined, _) -> #{};
props(Id, #{current := true}, Context) -> m_rsc:get(Id, Context);
props(Id, #{id := Rev}, Context) ->
    case m_backup_revision:get_revision(Rev, Context) of
        {ok, #{<<"rsc_id">> := Id, <<"data">> := Props}} ->
            case m_rsc:exists(Id, Context) of
                true -> maps:filter(fun(K, _) -> z_acl:rsc_prop_visible(Id, K, Context) end, Props);
                false -> Props
            end;
        _ -> undefined
    end.

%% Connections are logged separately from page saves. Show net changes,
%% excluding inaccessible resources, rather than treating edges as properties.
connections(_, undefined, _, _) -> [];
connections(Id, From, To, Context) ->
    %% Events at the newer cutoff are replayed by both restores.
    Start = m_backup_revision:edge_revert_start(maps:get(created, From)),
    Until = case To of
        #{current := true} -> undefined;
        #{created := Created} -> m_backup_revision:edge_revert_start(Created)
    end,
    Rows = z_db:q("
        select subject_id, predicate, object_id, sum(case when is_insert then 1 else -1 end)
        from backup_edge_log
        where (subject_id = $1 or object_id = $1)
          and timestamp >= $2 and ($3::timestamptz is null or timestamp < $3)
        group by subject_id, predicate, object_id order by predicate, subject_id, object_id",
        [Id, Start, Until], Context),
    [ #{outgoing => S =:= Id, predicate => P, resource => Other, added => N > 0}
      || {S,P,O,N} <- Rows, N =/= 0,
         Other <- [case S of Id -> O; _ -> S end],
         z_acl:rsc_visible(Other, Context), z_acl:rsc_visible(P, Context) ].
