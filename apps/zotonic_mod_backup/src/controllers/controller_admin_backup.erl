%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2025 Marc Worrell
%% @doc Overview of all backups. Handle config change postbacks.
%% @end

%% Copyright 2010-2025 Marc Worrell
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

-module(controller_admin_backup).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "controller", "backup_and_restore", "monitor", "export",
        "import_and_migration"
    ]
}).
-moduledoc("
Open `/admin/backup` to manage backups and transfer links for `module#mod_backup`.
Generate the link with `{% url admin_backup %}`. The page requires permission to
use `mod_backup`. Transfer actions also require an administrator with write access
and manual backups enabled. Sharing requires backup downloads to be enabled.

Handled events
--------------

* `backup_share` and `backup_share_move` create single-use links for a copy or a move.
* `backup_pull` requires a matching link, a trusted source in `backup_transfer_sources`
  and the destination site name. Both servers select which Move security files to transfer.
* `{handover, Args}` completes or cancels a Move from **System → Maintenance**.
  After a lost acknowledgement, retry the same action on the destination.
* `config_backup_panel` enables or disables the backup panel.
* `config_encrypt_backups` enables or disables backup encryption.
* `config_backup_daily` enables or disables daily backups.
* `{restore, Args}` uploads and restores a resource backup.
").
-author("Marc Worrell <marc@worrell.nl>").

-export([
    service_available/1,
    is_authorized/1,
    event/2,
    restore_upload/3,
    process/4
]).

-include_lib("zotonic_core/include/zotonic.hrl").

service_available(Context) ->
    Context1 = z_context:set_noindex_header(Context),
    Context2 = z_context:set_nocache_headers(Context1),
    {true, Context2}.

is_authorized(Context) ->
    z_controller_helper:is_authorized([ {use, mod_backup} ], Context).


process(_Method, _AcceptedCT, _ProvidedCT, Context) ->
    Config = case backup_create:command_configuration() of
        {ok, Cfg} ->
            Cfg#{
                ok => true
            };
        {error, _} ->
            #{}
    end,
    Vars = [
        {is_config_locked, backup_config:is_config_locked()},
        {stores_media_remotely, backup_config:stores_media_remotely(Context)},
        {has_remote_media, backup_config:has_remote_media(Context)},
        {is_filestore_enabled, backup_config:is_filestore_enabled(Context)},
        {page_admin_backup, true},
        {transfer_sources, m_site:get(backup_transfer_sources, Context)},
        {backup_config, Config},
        {backup_in_progress, mod_backup:backup_in_progress(Context)}
    ],
	Html = z_template:render("admin_backup.tpl", Vars, Context),
	z_context:output(Html, Context).



event(#postback{message={handover, Args}}, Context) ->
    case z_acl:is_admin_editable(Context) andalso z_acl:is_allowed(use, mod_backup, Context)
         andalso backup_config:allow_manual_backup(Context) of
        true ->
            case backup_handover:decide(proplists:get_value(action, Args), Context) of
                ok -> z_render:wire({reload, []}, Context);
                _ -> z_render:growl_error(?__("Handover failed. Check both sites and retry.", Context), Context)
            end;
        false -> z_render:growl_error(?__("Access denied.", Context), Context)
    end;
event(#postback{message=backup_share}, Context) ->
    share_link(copy, Context);
event(#submit{message=backup_share}, Context) ->
    Options = case z_context:get_q(<<"read_only">>, Context) of
        <<"1">> -> [];
        _ -> [allow_writes]
    end,
    share_link(copy, Options, Context);
event(#postback{message=backup_share_move}, Context) ->
    share_link(move, Context);
event(#submit{message=backup_share_move}, Context) ->
    share_link(move, security_options(Context), Context);
event(#submit{message=backup_pull}, Context) ->
    Link = z_context:get_q(<<"transfer_link">>, Context),
    Confirm = z_context:get_q(<<"confirm_site">>, Context),
    Host = z_context:get_q(<<"source_host">>, Context),
    Mode = case z_context:get_q(<<"transfer_mode">>, Context) of
        undefined -> copy;
        <<"copy">> -> copy;
        <<"move">> -> move;
        <<"move_keep_storage">> -> move_keep_storage;
        _ -> invalid
    end,
    case backup_transfer:pull(Link, Host, Confirm, Mode, security_options(Context), Context) of
        {ok, _} ->
            Message = case Mode of
                copy -> ?__("Site copy started. Check the logs for progress. The site will restart after restore.", Context);
                _ -> ?__("Site move started. Check the logs for progress. Keep the old site paused.", Context)
            end,
            z_render:growl(Message,
                z_render:wire({reset, [{target, "backup-pull"}]}, Context));
        {error, invalid_security_files} ->
            security_error(Context);
        {error, missing_named_storage} ->
            z_render:growl_error(?__("Configure named storage locations on this site before choosing to keep them.", Context), Context);
        {error, mode_mismatch} ->
            z_render:growl_error(?__("Choose Copy for a copy link or Move for a move link.", Context), Context);
        {error, in_progress} ->
            z_render:growl_error(?__("A backup or transfer is already in progress.", Context), Context);
        {error, _} ->
            z_render:growl_error(?__("Check the transfer link, trusted source and destination site name.", Context), Context)
    end;
event(#postback{message='config_backup_panel'}, Context) ->
    set_config(admin_panel, Context);
event(#postback{message='config_encrypt_backups'}, Context) ->
    set_config_if_local(encrypt_backups, Context);
event(#postback{message='config_backup_daily'}, Context) ->
    set_config_if_local(daily_dump, Context);
event(#submit{message={restore, Args}}, Context) ->
    % Restore a revision, redirect to the edit page after the resource is restored.
    {id, Id} = proplists:lookup(id, Args),
    Upload = z_context:get_q_validated(<<"file">>, Context),
    case restore_upload(Id, Upload, Context) of
        {ok, NewId} ->
            z_render:wire([{dialog_close, []},
                           {redirect, [{dispatch, admin_edit_rsc}, {id,NewId}]}], Context);
        undefined ->
            z_render:growl_error(?__("Sorry, there is no module that can import this.", Context), Context);
        {error, badarg} ->
            z_render:growl_error(?__("Sorry, this is not a backup file or it is corrupted.", Context), Context);
        {error, Reason} ->
            Message = error_message(Reason, Context),
            z_render:growl_error(Message, Context)
    end.

%% Page backups are JSON only.
-spec restore_upload(m_rsc:resource_id(), term(), z:context()) -> {ok, integer()} | {error, term()} | undefined.
restore_upload(Id, Upload, Context) ->
    case z_acl:rsc_editable(Id, Context) of
        true -> restore_file(Id, Upload, Context);
        false -> {error, eacces}
    end.

restore_file(Id, #upload{filename=Filename} = Upload, Context) when is_binary(Filename) ->
    case z_string:to_lower(filename:extension(Filename)) of
        <<".json">> -> restore_json(Id, Upload, Context);
        _ -> {error, badarg}
    end;
restore_file(_, _, _) -> {error, badarg}.

restore_json(Id, Upload, Context) ->
    case z_upload:read_file(Upload, m_backup:resource_limit(Context)) of
        {ok, Data} ->
            try z_notifier:first(#rsc_upload{id=Id, format=json, data=Data}, Context)
            catch _:_ -> {error, badarg} end;
        {error, too_large} -> {error, sizelimit};
        _ -> {error, badarg}
    end.

error_message(duplicate_name, Context) ->
    ?__("There is already a page with this name.", Context);
error_message(eacces, Context) ->
    ?__("You don't have permission to create this page.", Context);
error_message(file_not_allowed, Context) ->
    ?__("You don't have the proper permissions to upload this type of file.", Context);
error_message(download_failed, Context) ->
    ?__("Failed to download the file.", Context);
error_message(infected, Context) ->
    ?__("This file is infected with a virus.", Context);
error_message(av_external_links, Context) ->
    ?__("This file contains links to other files or locations.", Context);
error_message(sizelimit, Context) ->
    ?__("This file is too large.", Context);
error_message(R, Context) ->
    ?LOG_WARNING(#{
        text => <<"Unknown page creation or upload error">>,
        in => zotonic_mod_backup,
        result => error,
        reason => R
    }),
    ?__("Error creating the page.", Context).


set_config_if_local(What, Context) ->
    case backup_config:is_config_locked() of
        true ->
            z_render:growl_error(?__("Sorry, a global Zotonic configuration is set and cannot be changed.", Context), Context);
        false ->
            set_config(What, Context)
    end.

set_config(What, Context) ->
    case z_acl:is_admin_editable(Context) of
        true ->
            m_config:set_value(mod_backup, What, z_context:get_q(<<"triggervalue">>, Context), Context),
            z_render:growl(?__("Changed configuration.", Context), Context);
        false ->
            z_render:growl_error(?__("Sorry, you have no permission to change the configuration.", Context), Context)
    end.

security_error(Context) ->
    z_render:growl_error(?__("Check backup_transfer_security_files in the site configuration and the selected files.", Context), Context).

security_options(Context) ->
    [K || K <- [tls, dkim, dns, extra],
          z_context:get_q(atom_to_binary(K), Context) =:= <<"1">>].

share_link(Mode, Context) -> share_link(Mode, [], Context).

share_link(Mode, Security, Context) ->
    case backup_transfer:share(Mode, Security, Context) of
        {ok, Link} ->
            z_render:dialog(?__("Transfer link", Context), "_dialog_backup_transfer.tpl",
                [{transfer_link, Link}, {is_move, Mode =:= move}, {security, Security}], Context);
        {error, invalid_security_files} ->
            security_error(Context);
        {error, _} ->
            z_render:growl_error(?__("Could not share this site. Check access, storage and running backups.", Context), Context)
    end.
