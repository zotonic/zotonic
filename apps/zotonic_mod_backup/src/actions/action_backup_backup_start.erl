%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010 Marc Worrell
%% @doc Start a manual site backup from a wired action.
%% @end

%% Copyright 2010 Marc Worrell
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

-module(action_backup_backup_start).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "wire_action", "backup_and_restore", "export"]
}).
-moduledoc("
Action which starts a manual backup.

The optional `is_full_backup` argument selects a full backup; it defaults to
`false`. A full backup includes locally stored files from the site's archive
directory in addition to the database and configuration covered by the normal
backup. When the media location accepts remote uploads
and media uploads are enabled, a full backup omits the local archive. Back up
the remote objects separately.

```django
{% button text=\"Start full backup\" action={backup_start is_full_backup} %}
```

The action requires permission to use `mod_backup`, a writable site, and manual
backups enabled in the backup configuration. It reports when another backup is
already running.
").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([
    render_action/4,
    event/2
]).

render_action(TriggerId, TargetId, Args, Context) ->
    IsFullBackup = z_convert:to_bool(proplists:get_value(is_full_backup, Args, false)),
	{PostbackMsgJS, _PickledPostback} = z_render:make_postback({backup_start, IsFullBackup}, undefined,
                                                               TriggerId, TargetId, ?MODULE, Context),
	{PostbackMsgJS, Context}.


%% @doc Start the requested backup if manual backups are enabled.
-spec event(Event, Context1) -> Context2 when
    Event :: #postback{},
    Context1 :: z:context(),
    Context2 :: z:context().
event(#postback{message={backup_start, IsFullBackup}}, Context) ->
    case not z_acl:is_read_only(Context) andalso z_acl:is_allowed(use, mod_backup, Context) of
        true ->
            case backup_config:allow_manual_backup(Context) of
                true ->
                    case mod_backup:start_backup(IsFullBackup, Context) of
                        ok ->
                	        z_render:growl(?__("Started the backup. You can keep this page open or continue working.", Context), Context);
                	    {error, in_progress} ->
                	        z_render:growl_error(?__("Could not start the backup because a backup is already in progress.", Context), Context)
                	end;
                false ->
                    z_render:growl_error(?__("Sorry, manual backups are disabled", Context), Context)
            end;
        false ->
            z_render:growl_error(?__("Only administrators can start a backup.", Context), Context)
    end.
