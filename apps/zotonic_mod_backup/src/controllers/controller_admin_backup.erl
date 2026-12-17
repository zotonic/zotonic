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
    zotonic_keywords => ["reference", "operator", "controller", "backup_and_restore", "monitor", "export"]
}).
-moduledoc("
Shows the admin backup screen where you can download nightly backups that were made by `module#mod_backup`.

Handled events
--------------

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
        {is_filestore_enabled, backup_config:is_filestore_enabled(Context)},
        {page_admin_backup, true},
        {backup_config, Config},
        {backup_in_progress, mod_backup:backup_in_progress(Context)}
    ],
	Html = z_template:render("admin_backup.tpl", Vars, Context),
	z_context:output(Html, Context).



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
            z_render:growl_error(Message, Context);
        _Other ->
            z_render:growl_error(?__("Sorry, there was an error replacing your page.", Context), Context)
    end.

%% Only explicit legacy filenames may reach the external-term decoder.
-spec restore_upload(m_rsc:resource_id(), term(), z:context()) -> {ok, integer()} | {error, term()} | undefined.
restore_upload(Id, Upload, Context) ->
    case z_acl:rsc_editable(Id, Context) of
        true -> restore_file(Id, Upload, Context);
        false -> {error, eacces}
    end.

restore_file(Id, #upload{filename=Filename} = Upload, Context) when is_binary(Filename) ->
    case z_string:to_lower(filename:extension(Filename)) of
        <<".json">> -> restore_upload(Id, json, Upload, Context);
        <<".bert">> -> restore_upload(Id, bert, Upload, Context);
        _ -> {error, badarg}
    end;
restore_file(_, _, _) -> {error, badarg}.

restore_upload(Id, Format, Upload, Context) ->
    case z_upload:read_import(Upload) of
        {ok, Data} ->
            try z_notifier:first(#rsc_upload{id=Id, format=Format, data=Data}, Context)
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
