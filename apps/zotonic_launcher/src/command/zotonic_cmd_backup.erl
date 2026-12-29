%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2025 Marc Worrell
%% @doc List backups, make a backup or restore a backup. The module
%% mod_backup must be enabled for the site.
%% @end

%% Copyright 2025 Marc Worrell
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

-module(zotonic_cmd_backup).
-author("Marc Worrell").

%% API
-export([info/0, run/1]).

info() ->
    "List, create, restore or transfer site backups.".

run([Site, Cmd]) when Cmd =:= "move-complete"; Cmd =:= "move-cancel"; Cmd =:= "move-recover" ->
    Action = case Cmd of
        "move-complete" -> complete;
        "move-cancel" -> cancel;
        "move-recover" ->
            io:format("Emergency release can cause duplicate mail and divergent data. Verify the other site is fenced and this database is safe. Type the site name to release this transfer hold.~n"),
            case string:trim(io:get_line("> ")) of
                Site -> recover;
                _ -> transfer_error(cancelled)
            end
    end,
    case zotonic_command:net_start() of
        ok ->
            ok = transfer_rpc(list_to_atom(Site), Action),
            io:format("~s finished. Check maintenance status on both sites.~n", [Cmd]);
        Error -> zotonic_command:format_error(Error)
    end;
run([ Site, Cmd | Options ]) when Cmd =:= "share"; Cmd =:= "pull" ->
    {Mode, Security} = transfer_options(Cmd, Options),
    case zotonic_command:net_start() of
        ok ->
            SiteName = list_to_atom(Site),
            case is_mod_backup_running(SiteName) of
                true -> transfer(Cmd, SiteName, Mode, Security);
                false -> transfer_error(module_disabled)
            end;
        Error -> zotonic_command:format_error(Error)
    end;
run([ Site, Cmd ]) when Cmd =:= "list"; Cmd =:= "start" ->
    case zotonic_command:net_start() of
        ok ->
            SiteName = list_to_atom(Site),
            case is_mod_backup_running(SiteName) of
                true when Cmd =:= "list" ->
                    case backup_list(SiteName) of
                        undefined ->
                            io:format("(No backups)");
                        Backups ->
                            io:format("Backups for ~p:~n", [ SiteName ]),
                            lists:foreach(
                                fun(B) ->
                                    io:format("~n- ~s:", [ maps:get(name, B) ]),
                                    B1 = maps:remove(name, B),
                                    zotonic_cmd_config:pretty_print_value(<<>>, B1)
                                end,
                                Backups)
                    end;
                true when Cmd =:= "start" ->
                    case backup_start(SiteName) of
                        ok ->
                            io:format("Backup started for '~p'~n", [ SiteName ]);
                        undefined ->
                            io:format("Could not start backup for '~p': no handler~n", [ SiteName ]),
                            halt();
                        {error, in_progress} ->
                            io:format("There is already a backup running for '~p'~n", [ SiteName ]),
                            halt();
                        {error, Reason} ->
                            io:format("Could not start backup for '~p': ~p~n", [ SiteName, Reason ]),
                            halt()
                    end;
                false ->
                    io:format("Backup module is not enabled for '~p'~n", [ SiteName ]),
                    halt()
            end;
        {error, _} = Error ->
            zotonic_command:format_error(Error)
    end;
run([Site, "restore", Backup]) ->
    run([Site, "restore", Backup, configured]);
run([Site, "restore", Backup, PasswordMode]) when PasswordMode =:= configured; PasswordMode =:= "--ask-password" ->
    case zotonic_command:net_start() of
        ok ->
            SiteName = list_to_atom(Site),
            case is_mod_backup_running(SiteName) of
                true ->
                    io:format("Restoring backup ~s for '~p'.~n", [ Backup, SiteName ]),
                    io:format("The site will be unavailable whilst the backup is restored.~n~n"),
                    io:format("Please type the sitename (~p) to continue, anything else to cancel.~n~n", [ SiteName ]),
                    case io:get_line("Type the sitename to continue: ") of
                        Input when is_list(Input) ->
                            case string:trim(Input) of
                                SiteNameStr when SiteNameStr =:= Site ->
                                    case restore_request_config_options() of
                                        {ok, Config} ->
                                            Options = case PasswordMode of
                                                configured -> Config;
                                                "--ask-password" ->
                                                    io:format("Original destination safety backup password: "),
                                                    case read_secret() of
                                                        <<>> -> transfer_error(cancelled);
                                                        Password -> [{recovery_password, Password} | Config]
                                                    end
                                            end,
                                            do_backup_restore(SiteName, Backup, Options);
                                        {error, _} ->
                                            io:format("Aborting restore.~n"),
                                            halt()
                                    end;
                                _ ->
                                    io:format("Aborting restore.~n"),
                                    halt()
                            end;
                        _ ->
                            io:format("Could not read input, aborting restore.~n"),
                            halt()
                    end;
                false ->
                    io:format("Backup module is not enabled for '~p'~n", [ SiteName ]),
                    halt()
            end;
        {error, _} = Error ->
            zotonic_command:format_error(Error)
    end;
run([ Site, "download" ]) ->
    case zotonic_command:net_start() of
        ok ->
            SiteName = list_to_atom(Site),
            case is_mod_backup_running(SiteName) of
                true ->
                    io:format("Downloading and restoring newest backup for '~p'.~n", [ SiteName ]),
                    io:format("The site will be unavailable whilst the backup is restored.~n~n"),
                    io:format("Please type the sitename (~p) to continue, anything else to cancel.~n~n", [ SiteName ]),
                    case io:get_line("Type the sitename to continue: ") of
                        Input when is_list(Input) ->
                            case string:trim(Input) of
                                SiteNameStr when SiteNameStr =:= Site ->
                                    do_backup_download(SiteName);
                                _ ->
                                    io:format("Aborting download and restore.~n"),
                                    halt()
                            end;
                        _ ->
                            io:format("Could not read input, aborting restore.~n"),
                            halt()
                    end;
                false ->
                    io:format("Backup module is not enabled for '~p'~n", [ SiteName ]),
                    halt()
            end;
        {error, _} = Error ->
            zotonic_command:format_error(Error)
    end;
run(_) ->
    io:format("USAGE: backup <site_name> list|start|restore|download|share|pull [backup-name-for-restore]~n"),
    io:format("       backup <site_name> restore <safety-backup-name> [--ask-password]~n"
              "       backup <site_name> share [--allow-writes | --move [security options]]~n"
              "       backup <site_name> pull [--move [--keep-storage] [security options]]~n"
              "       security options: --keep-security or [--keep-tls] [--keep-dkim] [--include-dns] [--include-security]~n"
              "       backup <site_name> move-complete|move-cancel|move-recover~n"),
    halt().


restore_request_config_options() ->
    io:format("Optionally the configuration and security files can also be restored.~n"),
    io:format("The configuration are the priv/zotonic_site.* and priv/config/* files.~n"),
    io:format("The security files are the certificates and other secrets stored in the Zotonic~n"),
    io:format("security directory for the site.~n~n"),
    io:format("Per default no configuration or security files are restored.~n~n"),
    get_config_options().

get_config_options() ->
    Prompt = "Do you want to restore the configuration files? All, Config, Security or None [a/c/s/N] ",
    case io:get_line(Prompt) of
        Input when is_list(Input) ->
            case string:trim(Input) of
                "" -> {ok, [ database, files ]};
                "N" -> {ok, [ database, files ]};
                "a" -> {ok, [ database, files, security, config ]};
                "c" -> {ok, [ database, files, config ]};
                "s" -> {ok, [ database, files, security ]};
                _ -> get_config_options()
            end;
        _ ->
            {error, eof}
    end.

%% @doc Restore a backup.
do_backup_restore(SiteName, Backup, Config) ->
    case backup_restore(SiteName, Backup, Config) of
        ok ->
            io:format("Done.~n");
        undefined ->
            io:format("Could not restore backup ~s for '~p': no handler~n", [ Backup, SiteName ]),
            halt();
        {error, recovery_password_required} ->
            io:format(standard_error, "The server recovery key is unavailable. Retry with --ask-password and the original destination backup password.~n", []),
            halt(1);
        {error, Reason} ->
            io:format("Could not restore backup ~s for '~p': ~p~n", [ Backup, SiteName, Reason ]),
            halt()
    end.

backup_restore(SiteName, Backup, Config) ->
    BackupBin = iolist_to_binary(Backup),
    zotonic_command:rpc(z, n1, [ {backup_restore, BackupBin, Config}, SiteName ]).

%% @doc Download and restore a backup.
do_backup_download(SiteName) ->
    case backup_download(SiteName) of
        ok ->
            io:format("Download and restore started, site will restart when ready.~n");
        undefined ->
            io:format("Could not download and restore newest backup for '~p': no handler~n", [ SiteName ]),
            halt();
        {error, in_progress} ->
            io:format("Download and restore are already in progress.~n"),
            halt();
        {error, no_env_backup} ->
            io:format("Error: the site MUST be set to 'backup' environment.~n"),
            halt();
        {error, Reason} ->
            io:format("Could not restore newest backup for '~p': ~p~n", [ SiteName, Reason ]),
            halt()
    end.


%% @doc Check if the site has mod_backup enabled.
is_mod_backup_running(SiteName) ->
    zotonic_command:rpc(z, is_module_enabled, [ mod_backup, SiteName ]).

%% @doc Return the list of available backups.
backup_list(SiteName) ->
    zotonic_command:rpc(z, n1, [ backup_list, SiteName ]).

%% @doc Start a new backup (if no backup is running).
backup_start(SiteName) ->
    zotonic_command:rpc(z, n1, [ backup_start, SiteName ]).

%% @doc Start a new backup (if no backup is running).
backup_download(SiteName) ->
    zotonic_command:rpc(z, n1, [ backup_download, SiteName ]).

transfer_options("share", ["--allow-writes"]) -> {copy, [allow_writes]};
transfer_options(_, []) -> {copy, []};
transfer_options(Cmd, Options) ->
    Allowed = ["--move", "--keep-security", "--keep-tls", "--keep-dkim",
               "--include-dns", "--include-security"] ++
              case Cmd of "pull" -> ["--keep-storage"]; "share" -> [] end,
    Has = fun(Flag) -> lists:member(Flag, Options) end,
    Mode = case Has("--keep-storage") of true -> move_keep_storage; false -> move end,
    case {Has("--move"), Options -- Allowed, Has("--keep-security")} of
        {true, [], false} ->
            {Mode, [K || {K, true} <- [{tls, not Has("--keep-tls")}, {dkim, not Has("--keep-dkim")},
                                      {dns, Has("--include-dns")}, {extra, Has("--include-security")}]]};
        {true, [], true} ->
            [] =:= Options -- ["--move", "--keep-storage", "--keep-security"]
                orelse transfer_error(invalid_transfer_options),
            {Mode, []};
        _ -> transfer_error(invalid_transfer_options)
    end.

transfer("share", Site, Mode, Security) ->
    case Mode of
        copy when Security =:= [allow_writes] ->
            io:format("Source writes remain enabled. Media may change during the copy.~n");
        copy ->
            io:format("The source pauses writes, tasks and outgoing mail during download.~n");
        move ->
            io:format("Move includes configuration secrets, scheduled tasks and pending mail with attachments. "
                      "Claiming this link freezes the source until handover.~n"
                      "The link authorizes export of these security groups (including private keys): ~p~n", [Security])
    end,
    {ok, Link} = transfer_rpc(Site, {share, Mode, Security}),
    io:format("Private one-use ~p link. Redeem within 10 minutes on a trusted destination.~n~s~n", [Mode, Link]);
transfer("pull", Site, Mode, Security) ->
    Link = read_link(),
    {ok, Source, Destination, Environment} = transfer_rpc(Site, {preview, Link, Mode}),
    io:format("Source: https://~s~nDestination: ~s (~p, ~p)~n"
              "Only import trusted SQL. This replaces the database (including users) and replaces changed media.~n"
              "Matching local originals and stored previews are reused. Missing or changed files download in parallel. Generated images are recreated on demand.~n"
              "The destination safety backup covers changed media only. Keep an independent full backup.~n"
              "Remote files stay in place. Destination environment and configuration files stay local.~n",
              [Source, Destination, Site, Environment]),
    case Mode of
        copy ->
            io:format("Copy keeps destination settings, active modules and tasks. Queued mail is excluded.~n"
                      "Configure access to remote files. Production copies protect shared storage.~n");
        _ ->
            io:format("Move imports settings, modules, tasks and pending mail. Existing destination mail stays queued.~n"
                      "Keep the original destination backup password separately for recovery.~n"
                      "Both sites will pause. Verify the destination before completing the move.~n"
                      "Requested security groups: ~p. TLS, DNS and extra files require matching hostnames. DKIM requires matching mail domains.~n"
                      "Keep DNS pointing to the source until handover. Use --keep-security to preserve all local keys.~n", [Security]),
            case Mode of
                move -> io:format("Using source storage settings.~n");
                move_keep_storage -> io:format("Keeping destination named storage, credentials, permissions and defaults.~n")
            end
    end,
    case io:get_line("Type the destination site name to continue: ") of
        Name when is_list(Name) ->
            string:trim(Name) =:= atom_to_list(Site) orelse transfer_error(cancelled);
        _ -> transfer_error(cancelled)
    end,
    io:format("Transferring local media and backing up the destination before restore...~n"),
    {ok, #{reused_files := RF, reused_bytes := RB,
           downloaded_files := DF, downloaded_bytes := DB, security := Installed}} = transfer_rpc(Site, {pull, Link, Mode, Security}),
    io:format("Local media: reused ~B files (~B bytes), downloaded ~B files (~B bytes).~n",
              [RF, RB, DF, DB]),
    case Mode of
        copy -> io:format("Copy complete.~n");
        _ ->
            io:format("Installed security groups: ~p. Check TLS, renewal and DKIM before completing the move.~n", [Installed]),
            io:format("Destination ready for review. Keep the source reachable. Run bin/zotonic backup ~s move-complete or move-cancel.~n", [Site])
    end.

%% Keep the capability out of argv, terminal echo and shell history.
read_link() ->
    io:format("Paste the transfer link: "),
    string:trim(read_secret()).

read_secret() ->
    case erlang:function_exported(io, get_password, 0) andalso shell:start_interactive({noshell, raw}) of
        ok ->
            try
                secret_binary(io:get_password())
            after
                shell:start_interactive({noshell, cooked})
            end;
        _ ->
            %% OTP 27 and terminals without raw shell support.
            case os:cmd("stty -echo </dev/tty && echo ok") of
                "ok\n" ->
                    try secret_binary(io:get_line(""))
                    after os:cmd("stty echo </dev/tty"), io:nl() end;
                _ -> transfer_error(no_terminal)
            end
    end.

secret_binary(Input) when is_list(Input); is_binary(Input) ->
    unicode:characters_to_binary(string:trim(Input, trailing, "\r\n"));
secret_binary(_) ->
    transfer_error(cancelled).

transfer_rpc(Site, Request) ->
    case zotonic_command:rpc(backup_transfer, cli, [Site, Request]) of
        {error, Reason} -> transfer_error(Reason);
        Result -> Result
    end.

transfer_error(invalid_security_files) ->
    io:format(standard_error, "Security file validation failed. Check certificate coverage, key pairs and the security file lists. Check move status before retrying.~n", []),
    halt(1);
transfer_error(mode_mismatch) ->
    io:format(standard_error, "Use pull for a copy link or pull --move for a move link.~n", []),
    halt(1);
transfer_error(missing_named_storage) ->
    io:format(standard_error, "Configure named storage locations on the destination before using --keep-storage.~n", []),
    halt(1);
transfer_error({destination_filestore_required, Host}) ->
    io:format(standard_error, "Configure read access to all remote originals and previews on ~p before retrying.~n", [Host]),
    halt(1);
transfer_error(media_changed) ->
    io:format(standard_error, "A local file changed during transfer. Check the destination media and maintenance status before retrying.~n", []),
    halt(1);
transfer_error(email_id_conflict) ->
    io:format(standard_error, "Mail queue ID conflict. Check both sites before retrying. No conflicting message was overwritten.~n", []),
    halt(1);
transfer_error(Reason) ->
    io:format(standard_error, "Site transfer failed: ~p~n", [Reason]),
    halt(1).
