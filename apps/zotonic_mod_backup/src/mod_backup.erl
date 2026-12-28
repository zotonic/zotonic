%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2026 Marc Worrell
%% @doc Backup module. Creates backup of the database and files.  Allows downloading of the backup.
%% Support creation of periodic backups.
%% @end

%% Copyright 2010-2026 Marc Worrell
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

-module(mod_backup).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "module", "backup_and_restore", "schedule", "import_and_migration",
        "file_storage", "email_delivery", "tls_and_certificates"
    ]
}).
-moduledoc("
Enable `mod_backup` to back up a site, restore individual pages or transfer a site
between servers. Open **Admin → Backup** to configure nightly backups or create
a transfer link. Use **Copy** to refresh a separate installation and **Move** to
hand over the running site, including its pending mail.


Page backups
------------

Editors can download a JSON file with the saved properties and category of the page.
Restoring a complete backup removes editable custom properties added since the backup.
Permission-filtered backups and older JSON files update only the properties they contain.
Local resource references keep their IDs.
Connections, media files and unsaved changes are excluded. The download and
restore limit for JSON backups is 16 MiB or less if restricted by upload settings.

Daily backup of database and files
----------------------------------

Losing data is bad for business. This applies to your customers as well if you are building sites for them. It is
critical to keep backups of any Zotonic sites you develop.

After enabling mod_backup, it checks hourly for a backup of the site’s data and configuration
between 03:00 (inclusive) and 06:00 (exclusive) in the site’s default timezone.
Failed backups are retried only within this window. Queued automatic backups also check the window before starting; running
backups may finish after the window closes. Manual backups can start at any time.

Database dumps have a two-hour timeout. Set `mod_backup.database_backup_timeout` to a
positive number of seconds to override it. This setting also supports the
`zotonic_mod_backup` application configuration and its configuration lock.

It keeps
the last 7 daily copies of the data and a weekly backup for the last 4 weeks, so you have always a backup to roll back to.

The backups are stored under `backup` in the files directory of your site. Check in the admin under System > Status to
see where the site files directory is located.

The site’s media files are stored as a `<site-name>-N.tar.gz` file. The configuration is named
`config-<site-name>-N.tar.gz`, while the database is stored compressed in a `<site-name>-N.sql.gz` file. N is the
day number. Sunday (day 1) is stored as the weekly backup, which rotates over w1..w4.

It is possible to encrypt the backups by enabeling the Encrypt Backups option on the configuration page of the backup
service. When you enable this for the first time, a password will be generated automatically. This password should be
stored in a safe location to be able to decrypt the backups. When encryption is enabled, the files have the `.enc` extension.

The zotonic shell command `decrypt` can be used to decrypt encrypted zotonic backup files.

In **System → Cloud File Store**, choose separate defaults for media and backups.
With writable remote media storage, regular backups omit the media archive.
Keep an independent backup of remote objects, including files in previous locations.
With local or read-only media storage, full backups include the local media files.

A writable backup location receives the database, configuration, any local media
archive and the backup index. If backups stay local, arrange an off-server copy.



Per-resource revision log
-------------------------

If a resource is updated or deleted then a copy of the resource data is saved to a revision log.

Use `m.search[{query edited_by_me pagelen=5}]` to list pages edited by the
current admin user, including those subsequently edited by others. The filter uses retained
page revisions, excludes deletion records, and sorts by the user's latest edit by default.

Using the revision log a resource can be rolled back to an older revision or, when deleted, recovered.

Edges are added to the revision log, and are replayed in reverse chronological order to recover the connections of a resource.

If a connection is re-instantiated and it is referring to a *dependent* resource that is now deleted, then that
*dependent* resource will also be recovered.

Medium files are kept for 4 weeks before they are deleted. That means that up to four weeks a medium file can be
recovered, and after that it will be lost. Unless the file is still available on the filestore (which has its own
deletion interval).

Revisions are pruned daily and deleted if:

1. older than 18 months; This can be changed by setting the configuration `mod_backup.revision_retention_months` to
another number of months.
2. of user resources and older than 90 days; This can be changed by setting the configuration
`mod_backup.user_revision_retention_days` to another number of days.
3. of users resources and the users was deleted for at least 30 days; This can be changed by setting the configuration
`mod_backup.user_deletion_retention_days` to another number of days (maximum 30).



Replication and failover
------------------------

It is possible to replicate data from one server to another server. The receiving server must have the site running with
its environment set to `backup`.

If a site’s environment is set to `backup` then the site will start in a special mode. In backup mode only essential
modules, `mod_filestore` and `mod_backup` are started.

If there is a working filestore configuration then the backup module will start polling for new backups uploaded to the
filestore. Any newly found backups are downloaded to the local file system. After all backup files are downloaded, then
for the newest backup:

*   the database backup will be imported; and
*   the configuration files in the `priv/` and `priv/config.d/` overwritten with the config files from the backup; and
*   certificates and secrets are written to the site’s security directory; and
*   any files backup tar will be unpacked in the local files directory; and finally
*   a file `priv/BACKUP` will be written.

After this the site will restart.

Because the file `priv/BACKUP` is present the environment of the site will be forced to `backup` and the site will start
checking again for a new backup.

If a failover is needed, then:

 1. change the DNS to point to the new server; and
 2. remove the `priv/BACKUP` file; and
 3. restart the site to start the site normally.


Command-line backups
--------------------

Run these commands from the Zotonic installation directory. The `backup` commands connect to a running
Zotonic node and require `mod_backup` to be enabled for the named site. Replace `mysite` with the site name.

| Command | Description |
| --- | --- |
| `bin/zotonic backup mysite list` | List available backups and their names and file metadata. |
| `bin/zotonic backup mysite start` | Start a backup in the background using the site's backup configuration. Reports an error if a backup is already running. |
| `bin/zotonic backup mysite restore BACKUP_NAME` | Restore the backup identified by a name from `list`. |
| `bin/zotonic backup mysite restore recent` | Restore the most recent available backup. |
| `bin/zotonic backup mysite download` | Download and restore the newest backup from the configured filestore. Requires the site's environment to be `backup`. |

Both `restore` and `download` ask you to type the site name to confirm. The site is unavailable during
restoration and restarts afterwards. The `download` command starts the download and restoration in the
background; its return does not mean that restoration has finished.

The `restore` command also asks which configuration and security files to restore. Database and media
files are always selected. Press Enter or type `N` to keep the current configuration and security files,
`c` to restore configuration, `s` to restore certificates and other security files, or `a` to restore both.
The `download` command follows the replication and failover workflow described above.

Copy or move a site with a transfer link
----------------------------------------

Use a single-use link between trusted servers with compatible code, matching PostgreSQL
schema names and mod_backup running on both sites. Standby sites are excluded.
Pause writes on both sites and isolate mail, scheduled jobs
and integrations before copying production data to acceptance. Copies include users,
identities and personal data. They are not anonymized.

Choose **Copy** (the default) to refresh a separate installation. Choose **Move**
to continue running the same site on a new server. Both keep the destination
environment and configuration files on disk. Copy always keeps local security files.
The operation is explicit even when the two environments are identical.

### Copy a site

1. On the source run `bin/zotonic backup garden share` or choose **Create copy link**
   in Admin → Backup. Treat the link like a password. It can be claimed once within ten minutes.
2. On the destination run `bin/zotonic backup garden pull`. Paste the link at the hidden
   prompt, check both hostnames and type the destination site name. Only accept a link
   from a trusted source. Importing a database executes SQL with the site's privileges.
3. Check the restarted site, login, media and integrations before resuming traffic.

### Move a site

1. Use versions supporting queue migration on both servers. Keep both
   sites reachable during the transfer. Install the source modules on the destination.
2. On the source choose **Create move link** in Admin → Backup or run
   `bin/zotonic backup garden share --move`. Protect the link. It gives access
   to the source database configuration, including secrets.
3. On the destination choose **Move — use source settings and storage** or run
   `bin/zotonic backup garden pull --move`. To keep previously configured named
   storage instead, choose **Move — keep destination named storage locations**
   or run `bin/zotonic backup garden pull --move --keep-storage`.
4. Paste the move link, check the destination and type its site name. Copy links
   cannot authorize moves. Wait for the restart, verify login and media access,
   and inspect the active modules, tasks and mail queue.
5. In **System → Maintenance** on the destination choose **Complete move** or
   run `bin/zotonic backup garden move-complete`. The source stays read-only.
   To resume the source instead, choose **Cancel move** or run
   `bin/zotonic backup garden move-cancel`. The destination stays offline.

Both sites pause automatically. The source finishes active deliveries and retains
pending messages until handover. The destination stages the pending queue privately,
including retry times, message IDs and attachments. Existing destination messages
remain queued. Check routing for both sets before completion. Conflicting IDs block
the move. Cancellation discards staged mail and leaves the source queue intact.
A copy never transfers the delivery queue.

A move imports the source `config` table, module activation, scheduled tasks and
queued email. If site names differ, the destination site application replaces the
source site application. The copy-only `backup_post_restore` safeguards do not run.
With `--keep-storage`, only the named location definitions, their credentials and
permissions and the two defaults come from the destination. Other settings,
including legacy storage and site-wide read-only mode, come from the source.
The destination must already have named locations. The option leaves the media
registry unchanged. Configure access to the original URLs before the move.

### Move certificates and signing keys

The **Create move link** form and `share --move` authorize the holder to
download TLS and DKIM private keys. Only give the link to a trusted operator.
The destination independently selects what to install. Use compatible versions
on both servers and check the installed groups in Admin → Backup or the CLI.

* TLS certificates, chains and keys from the CA and Let’s Encrypt providers
  require the same primary hostname and aliases. The destination checks dates,
  the supplied chain, hostname coverage and the private key before restoring.
  Verify public trust and renewal separately. A destination certificate managed
  by site code in `priv/security` must be deployed separately.
* DKIM keys require matching email domains. Verify the selector and DNS before
  enabling mail. This check is independent of the web hostname.
* Use `--keep-security` to exclude all security files, or `--keep-tls` and
  `--keep-dkim` individually. These options work on either side. In Admin
  clear the corresponding checkboxes. The destination safety backup includes
  its original site security directory.
* DNS credentials require `--include-dns` on both sides. Additional files require
  `--include-security` on both sides and the same explicit site configuration
  list, e.g. `{backup_transfer_security_files, [<<\"custom/identity.dat\">>]}`.
  Both options require matching web hostnames. Do not list configuration files
  or server-wide keys. The ACME account key is never transferred.

For identical hostnames keep DNS pointing to the old server through completion
or cancellation. The destination must resolve the link to the source even
while you test the new server from your workstation. Complete the move before
switching traffic. Cancellation leaves the source files intact and keeps the
restored destination offline. Restore its original security files from the
safety backup as part of recovery.

### Requirements and recovery

For the Admin form, set the destination site's top-level `backup_transfer_sources`
to a list of trusted binary hostnames, for example
`{backup_transfer_sources, [<<\"acceptance.example.com\">>]}` in Erlang site configuration.
Reload the configuration and paste the link in Admin → Backup. CLI pulls use operator
confirmation instead. The source must have a public HTTPS hostname on port 443.
Both methods require manual backups and sharing requires backup downloads.

With external storage the link copies database references and local media. Remote
objects stay in place. For a copy or a move keeping destination storage,
configure read access for the referenced objects first. Zotonic checks the service,
URL and configured read permission of each remote-only original and stored preview
against the destination, independently of the default for new uploads. This check
does not contact the provider. Test a remote download after the restart.
Both servers must support the same media index version.
When using **Copy** from production to another environment, `mod_filestore` blocks uploads
and deletions on shared named locations. Legacy or uncertain configurations
trigger site-wide read-only mode. Check **Cloud File Store** after the copy. Review pending uploads and deletions before enabling writes.

Copy and Move reuse local originals and stored medium previews when the destination
path, size and SHA-256 checksum match. The destination downloads missing or changed
files individually, up to six at a time. The file list and database dump use the
same PostgreSQL snapshot. Zotonic counts each shared CAFS object once. It skips
unrelated files and generated images, which the destination recreates on demand.
The CLI reports file and byte totals for reused and downloaded local media.
Admin shows the last successful transfer on this node until the node restarts.
A missing required source file, a failed download check or a change to a reused
file detected during maintenance stops the transfer before restore. Use compatible versions
of Zotonic on both servers. Manual backups still use a media archive.

The transfer uses private temporary directories
with unencrypted staging files and verifies sizes and SHA-256 checksums over HTTPS.
Allow space for the downloads and a local safety backup. Before applying Copy or Move,
Zotonic creates `garden-before-transfer` on the destination. It keeps the database,
configuration and security files, plus a record of media paths that may change.
It does not create a full media tar. Files being replaced are hard-linked into a
private directory under `backup/`. Across filesystems Zotonic copies those files
instead. With backup encryption enabled it stores encrypted copies. Reused files
and unrelated media stay in place. The next transfer replaces this recovery set.

To undo a transfer on the same destination, keep it offline and restore
`bin/zotonic backup garden restore garden-before-transfer`. Select security or
configuration files if needed. Recovery restores replaced media and removes new
files only if they still match the transfer. Resolve later edits before retrying.
A hard link shares storage with the original. Keep independent backups of the
local archive and remote objects for disk loss.
A copy excludes source settings in the config table, queued email and scheduled
tasks. It keeps the destination's settings, active modules, scheduled tasks, configuration
files, environment, certificates and secrets on disk. Module schema versions follow the
imported tables. Check that local tasks still refer to the intended resources.

Destination modules can handle `backup_post_restore` to sanitize imported data or reject
the copy. Observers run in the database transaction after local settings, modules and
tasks are restored, before installing local media and restarting the site. Return `ok` or `undefined`
to continue. An error or exception rolls back the database copy.


The destination database including user accounts is otherwise replaced. Matching local
media are overwritten and unrelated files are kept. Database import is transactional,
but media writes are separate. On failure check the logs and restore the safety backup
if necessary. Claiming a link alone does not freeze the source. The first status
request starts the snapshot after the destination has saved its session. The source
download session expires after four hours or when downloading finishes.

If a Move stops, run `bin/zotonic maintenance garden status` on both servers.
Wait while the transfer worker is active. If the destination reports
`interrupted` or `restore_failed`, cancel the move. If it reports `completing`
or `cancelling`, retry that same decision, even after a restart. Keep DNS
pointing to the source until completion succeeds. To cancel on the destination,
choose **Cancel move** in **System → Maintenance**
or run `bin/zotonic backup garden move-cancel`. This also works after a crash during
download or restore. Once completion starts, finish it with `move-complete` even
if the source already shows `retired`.

Cancellation resumes the source and quarantines the destination. Check the
database, media and security directory against the safety backup before releasing
the destination. Only use `bin/zotonic backup garden move-recover` for emergency
local recovery after verifying which server owns writes and queued mail. It does
not restore data or contact the other server. A separate manual hold stays in place.

Encrypted backup files can be decrypted separately:

```sh
bin/zotonic decrypt PASSWORD BACKUP_FILE.enc
bin/zotonic decrypt PASSWORD BACKUP_FILE.enc OUTPUT_FILE
```

The password is the backup encryption password (`mod_backup.backup_encrypt_password`). If no output
filename is given, the command removes the `.enc` suffix to determine the output filename. Decryption
operates on local files and does not require a running site. It decrypts the file; it does not restore
the database or unpack the archive.


Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_admin_menu`: Add backup and restore entries to the admin menu.
- `observe_backup_download`: Validate and stream a requested backup archive from the backup directory.
- `observe_backup_list`: List available backup archives from the configured backup directory.
- `observe_backup_restore`: Restore a selected backup archive after path and permission validation.
- `observe_backup_start`: Start creation of a new backup archive in the backup directory.
- `observe_edge_delete`: Record edge removals as backup revisions for changed resources.
- `observe_edge_insert`: Record edge insertions as backup revisions for changed resources.
- `observe_m_config_update`: Toggle revision backup behavior immediately when backup config flags change.
- `observe_media_update_done`: Store a backup revision when media metadata or file references are updated.
- `observe_rsc_delete`: Preserve media and complete resource revisions, including URI aliases and deleted-page metadata, before resource deletion.
- `observe_rsc_update_done`: Save a resource revision snapshot after successful updates.
- `observe_rsc_upload`: Include uploaded files in backup revision tracking and metadata.
- `observe_search_query`: Provide module-specific search query handlers with ACL-aware filtering.
- `observe_search_query_term`: Filter resources by the current user's retained revisions.
- `observe_tick_24h`: Run daily backup retention and cleanup tasks according to site environment settings.

").
-author("Marc Worrell <marc@worrell.nl>").
-behaviour(gen_server).

-mod_title("Backup").
-mod_description("Make a backup of the database and files.").
-mod_prio(600).
-mod_provides([backup]).
-mod_depends([]).
-mod_schema(7).
-mod_config([
        #{
            key => daily_dump,
            type => integer,
            default => "0",
            description => "How to perform a daily backup. 0 = no backup, 1 = database and file, 2 = only database."
        },
        #{
            key => database_backup_timeout,
            type => integer,
            default => 7200,
            description => "Database dump timeout in seconds. Must be positive; defaults to two hours."
        },
        #{
            key => admin_panel,
            type => boolean,
            default => false,
            description => "Show the revisions admin panel on the resource edit pages in the admin."
        },
        #{
            key => allow_backup_download,
            type => boolean,
            default => true,
            description => "Allow downloading of the backup files from the admin backups page."
        },
        #{
            key => allow_manual_backup,
            type => boolean,
            default => true,
            description => "Allow manual backups to be started from the admin backups page."
        },
        #{
            key => revision_retention_months,
            type => integer,
            default => 18,
            description => "How many months to keep revisions of resources. At least 1 month."
        },
        #{
            key => user_revision_retention_days,
            type => integer,
            default => 90,
            description => "How many days to keep revisions of resources with personal information. At least 1 day."
        },
        #{
            key => user_deletion_retention_days,
            type => integer,
            default => 30,
            description => "How many days to keep revisions of resources with personal information of deleted users. Maximum is 30 days."
        },
        #{
            key => encrypt_backups,
            type => boolean,
            default => false,
            description => "Encrypt backups with a password. If enabled, a password is generated if not set in the config."
        },
        #{
            key => backup_encrypt_password,
            type => string,
            default => "",
            description => "The password to encrypt the backups with. This must be kept secret and copied to offline, secure storage. "
                           "If not set, a random password is generated."
        }
    ]).

%% gen_server exports
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).
-export([start_link/1]).

%% interface functions
-export([
    observe_admin_menu/3,

    observe_rsc_delete/2,
    observe_rsc_update_done/2,
    observe_rsc_upload/2,

    observe_search_query/2,
    observe_search_query_term/2,
    observe_tick_24h/2,
    observe_m_config_update/2,

    observe_edge_insert/2,
    observe_edge_delete/2,
    observe_media_update_done/2,

    observe_backup_list/2,
    observe_backup_start/2,
    observe_backup_restore/2,
    observe_backup_download/2,

    start_backup/1,
    start_backup/2,
    list_backups/1,

    download_backup/1,
    restore_backup/1,
    restore_backup/3,

    file_exists/2,
    file_forbidden/2,

    backup_in_progress/1,
    is_uploading/1,

    manage_schema/2,
    manage_data/2
]).


-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").

-include("backup.hrl").

-record(state, {
    is_env_backup = false :: boolean(),
    context :: z:context(),
    backup_start :: undefined | calendar:datetime(),
    backup_pid :: undefined | pid(),
    upload_start :: undefined | calendar:datetime(),
    upload_pid :: undefined | pid(),
    upload_name :: undefined | binary(),
    download_start :: undefined | calendar:datetime(),
    download_pid :: undefined | pid(),
    timer_ref :: timer:tref()
}).

% Interval for checking for new and/or changed files.
-define(BCK_POLL_INTERVAL, 3600 * 1000).

% Number of weekly backups to keep
-define(WEEKLY_BACKUPS, 5).


observe_rsc_upload(#rsc_upload{} = Upload, Context) ->
    backup_rsc_upload:rsc_upload(Upload, Context).

observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
        % Menu to access all backups and settings
        #menu_item{
            id = admin_backup,
            parent = admin_modules,
            label = ?__("Backup", Context),
            url = {admin_backup},
            visiblecheck = {acl, use, mod_backup}
        },

        % Menu to view and recover deleted pages
        #menu_separator{
            parent = admin_content,
            visiblecheck = {acl, use, mod_admin},
            sort=2000000
        },
        #menu_item{id=admin_backup_deleted,
            parent = admin_content,
            label = ?__("Deleted pages", Context),
            url = {admin_backup_deleted},
            visiblecheck = {acl, use, mod_admin},
            sort=2000000
        }
        | Acc
    ].

observe_rsc_delete(#rsc_delete{ id = Id }, Context) ->
    m_backup_revision:medium_delete_check(Id, Context),
    % Deletion is already authorized and holds the resource lock. Preserve all
    % properties before deletion cascades to the URI aliases, regardless of view ACLs.
    {ok, Props} = m_rsc:get_raw(Id, Context),
    m_backup_revision:save_deleted(Id, Props, Context).

observe_rsc_update_done(#rsc_update_done{ action = insert, id = Id, post_props = Props }, Context) ->
    m_backup_revision:save_revision(Id, Props, Context);
observe_rsc_update_done(#rsc_update_done{ action = update, id = Id, post_props = Props }, Context) ->
    m_backup_revision:save_revision(Id, Props, Context);
observe_rsc_update_done(#rsc_update_done{}, _Context) ->
    ok.

observe_edge_delete(#edge_delete{ subject_id = Id, predicate = Predicate, object_id = ObjId }, Context) ->
    m_backup_revision:edge_delete(Id, Predicate, ObjId, Context).

observe_edge_insert(#edge_insert{ subject_id = Id, predicate = Predicate, object_id = ObjId }, Context) ->
    m_backup_revision:edge_insert(Id, Predicate, ObjId, Context).

observe_media_update_done(#media_update_done{ id = Id, action = insert, post_props = Props }, Context) ->
    m_backup_revision:medium_insert(Id, Props, Context);
observe_media_update_done(#media_update_done{ id = Id, action = update, post_props = Props }, Context) ->
    m_backup_revision:medium_update(Id, Props, Context);
observe_media_update_done(#media_update_done{ id = Id, action = delete, pre_props = Props }, Context) ->
    m_backup_revision:medium_delete(Id, Props, Context).


observe_search_query_term(#search_query_term{term = <<"edited_by_me">>, arg = Enabled}, Context) ->
    case z_convert:to_bool(Enabled) of
        true -> m_backup_revision:edited_by_me(Context);
        false -> []
    end;
observe_search_query_term(#search_query_term{}, _Context) ->
    undefined.

observe_search_query(#search_query{ name = <<"backup_deleted">>, offsetlimit = OffsetLimit }, Context) ->
    m_backup_revision:list_deleted(OffsetLimit, Context);
observe_search_query(#search_query{}, _Context) ->
    undefined.

observe_tick_24h(tick_24h, Context) ->
    case m_site:environment(Context) of
        backup -> ok;
        _Env -> m_backup_revision:periodic_cleanup(Context)
    end.

observe_m_config_update(#m_config_update{module = ?MODULE, key = encrypt_backups}, Context) ->
    % When the backup encryption is enabled, make sure there is an encryption password
    % in the config. When there is no password, generate a new one.
    case m_config:get_boolean(?MODULE, encrypt_backups, Context) of
        true ->
            case m_config:get_value(?MODULE, backup_encrypt_password, Context) of
                Password when is_binary(Password) andalso size(Password) > 0 ->
                    ok;
                _ ->
                    m_config:set_value(?MODULE, backup_encrypt_password, z_ids:password(), Context)
            end;
        false ->
            ok
    end;
observe_m_config_update(#m_config_update{}, _Context) ->
    ok.


observe_backup_list(backup_list, Context) ->
    list_backups(Context).

observe_backup_start(backup_start, Context) ->
    start_backup(Context).

observe_backup_restore({backup_restore, Backup, Options}, Context) ->
    restore_backup(Backup, Options, Context).

observe_backup_download(backup_download, Context) ->
    download_backup(Context).


%% @doc Callback for controller_file. Check if the backup file exists and return
%% the path to the file on disk.
-spec file_exists(File, Context) -> {true, FilePath} | false when
    File :: file:filename_all(),
    Context :: z:context(),
    FilePath :: file:filename_all().
file_exists(File, Context) ->
    Root = without_extension(File),
    Admin = backup_create:read_admin_file(Context),
    case maps:get(Root, Admin, undefined) of
        undefined ->
            ?LOG_WARNING(#{
                text => <<"Download of backup file failed because backup does not exist">>,
                in => zotonic_mod_backup,
                result => error,
                reason => nobackup,
                backup => Root,
                file => File
            }),
            false;
        #{<<"media_rollback">> := #{<<"directory">> := Dir}, <<"database">> := Db} ->
            % Expose only the SQL dump via the usual download name.
            case Root =:= safety_backup_name(Context) andalso
                 re:run(Dir, <<"^rollback-[a-z]{24}\\z">>, [{capture, none}]) =:= match andalso
                 (File =:= <<Root/binary, ".sql.gz">> orelse File =:= <<Root/binary, ".sql.gz.enc">>) andalso
                 Db =:= filename:join(Dir, File) of
                true -> {true, filename:join(backup_create:dir(Context), Db)};
                false -> false
            end;
        #{
            <<"database">> := DatabaseDump,
            <<"files">> := FilesTar
        } ->
            if
                File =:= DatabaseDump ->
                    ?LOG_INFO(#{
                        text => <<"Download of database backup requested">>,
                        in => zotonic_mod_backup,
                        result => ok,
                        backup => Root,
                        file => File
                    }),
                    {true, filename:join([backup_create:dir(Context), DatabaseDump])};
                File =:= FilesTar ->
                    ?LOG_INFO(#{
                        text => <<"Download of files backup requested">>,
                        in => zotonic_mod_backup,
                        result => ok,
                        backup => Root,
                        file => File
                    }),
                    {true, filename:join([backup_create:dir(Context), FilesTar])};
                true ->
                    false
            end
    end.

%% @doc Callback for controller_file. Check if access to the backup file is allowed.
-spec file_forbidden(File, Context) -> IsForbidden when
    File :: file:filename_all(),
    Context :: z:context(),
    IsForbidden :: boolean().
file_forbidden(File, Context) ->
    case (z_acl:is_admin(Context) orelse z_acl:is_allowed(use, mod_backup, Context))
        andalso backup_config:allow_backup_download(Context)
    of
        true ->
            false;
        false ->
            ?LOG_WARNING(#{
                text => <<"Download of backup file failed because access is forbidden">>,
                in => zotonic_mod_backup,
                result => error,
                reason => eacces,
                file => File
            }),
            true
    end.

%% @doc Start download backup files if the environment is 'backup'.
-spec download_backup(Context) -> ok | {error, Reason} when
    Context :: z:context(),
    Reason :: not_env_backup | uploading.
download_backup(Context) ->
    case m_site:environment(Context) of
        backup ->
            gen_server:call(z_utils:name_for_site(?MODULE, Context), download_backup);
        _ ->
            {error, not_env_backup}
    end.

%% @doc Restore the most recent backup
-spec restore_backup(Context) -> ok | {error, Reason} when
    Context :: z:context(),
    Reason :: atom().
restore_backup(Context) ->
    Options = backup_restore:default_options(),
    restore_backup(recent, Options, Context).

%% @doc Restore a specific backup. Pass the name of the backup.
%% The name is like "sitename-N" where N is 1..6 or w1..w4.
-spec restore_backup(Name, Options, Context) -> ok | {error, Reason} when
    Name :: binary() | recent,
    Options :: backup_restore:restore_options(),
    Context :: z:context(),
    Reason :: atom().
restore_backup(<<"recent">>, Options, Context) ->
    restore_backup(recent, Options, Context);
restore_backup(Name, Options, Context) ->
    case backup_in_progress(Context) of
        true ->
            {error, in_progress};
        false ->
            case is_uploading(Context) of
                true ->
                    {error, uploading};
                false ->
                    restore_backup_1(Name, Options, Context)
            end
    end.

restore_backup_1(recent, Options, Context) ->
    backup_restore:restore_newest_backup(Options, Context);
restore_backup_1(Name, Options, Context) ->
    backup_restore:restore_backup(Name, Options, Context).


%% @doc Start a full backup
start_backup(Context) ->
    start_backup(true, Context).

%% @doc Start a backup, either a full backup (including archived files) or a database only backup.
start_backup(IsFullBackup, Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, Context), {start_backup, IsFullBackup}).

%% @doc List all backups present.  Newest first.
-spec list_backups( z:context() ) -> list( map() ).
list_backups(Context) ->
    Files = list_backup_files(Context),
    case gen_server:call(z_utils:name_for_site(?MODULE, Context), in_progress_start) of
        undefined ->
            Files;
        InProgress ->
            [
                #{
                    timestamp => InProgress,
                    is_running => true,
                    name => iolist_to_binary([ $(, name(Context), $) ])
                }
                | Files
            ]
    end.

%% @doc Check if there is a backup in progress.
-spec backup_in_progress(z:context()) -> boolean().
backup_in_progress(Context) ->
    case gen_server:call(z_utils:name_for_site(?MODULE, Context), in_progress_start) of
        undefined -> false;
        _ -> true
    end.

-spec is_uploading( z:context() ) -> boolean().
is_uploading(Context) ->
    gen_server:call(z_utils:name_for_site(?MODULE, Context), is_uploading).

manage_schema(install, Context) ->
    ok = m_backup_revision:install(Context),
    % Datamodel reinstalls also use 'install'. Only initialize migration before
    % the module manager has recorded the first installed schema version.
    case z_db:q1("select schema_version from module where name = $1", [?MODULE], Context) =:= undefined
        andalso z_db:q1("select exists(select 1 from rsc_gone)", Context)
    of
        true -> backup_gone_migration:start(Context);
        false -> ok
    end;
manage_schema({upgrade, 6}, Context) ->
    ok = m_backup_revision:install(Context),
    backup_gone_migration:start(Context);
manage_schema(_Version, Context) ->
    m_backup_revision:install(Context).

%% Schema changes are committed before the module manager calls manage_data/2.
manage_data(_Version, Context) ->
    backup_gone_migration:resume(Context).


%%====================================================================
%% API
%%====================================================================

%% @doc Starts the server
start_link(Args) when is_list(Args) ->
    Context = proplists:get_value(context, Args),
    Name = z_utils:name_for_site(?MODULE, z_context:site(Context)),
    gen_server:start_link({local, Name}, ?MODULE, Args, []).



%%====================================================================
%% gen_server callbacks
%%====================================================================

%% @doc Initiates the server.
init(Args) ->
    process_flag(trap_exit, true),
    {context, Context} = proplists:lookup(context, Args),
    z_context:logger_md(Context),
    IsEnvBackup = (m_site:environment(Context) =:= backup),
    ok = backup_gone_migration:resume(Context),
    % A jobs queue to ensure that we only run a single Database dump at a time.
    ensure_job_queue(?MODULE, [ {regulators, [{counter, [{limit, 1} ]} ]} ]),
    ensure_job_queue(?CONFIG_UPDATE_JOB, [ {regulators, [{counter, [{limit, 1} ]} ]} ]),
    BackupTimerMessage = case IsEnvBackup of
        true -> periodic_download;
        false -> periodic_backup
    end,
    {ok, TimerRef} = timer:send_interval(?BCK_POLL_INTERVAL, BackupTimerMessage),
    {ok, #state{
        context = z_acl:sudo(z_context:new(Context)),
        is_env_backup = IsEnvBackup,
        timer_ref = TimerRef
    }}.

%% Transfers share the backup slot with manual and periodic jobs.
handle_call({transfer, Cmd}, _, #state{backup_pid = undefined, upload_pid = undefined,
        is_env_backup = false, context = Context} = State) ->
    SafetyName = safety_backup_name(Context),
    Result0 = case z_maintenance:hold(transfer, Context) of
        undefined -> backup_transfer:start(Cmd, SafetyName, Context);
        _ -> {error, in_progress}
    end,
    case Result0 of
        {ok, Pid, Result} ->
            {reply, {ok, Result}, State#state{backup_pid = Pid, backup_start = calendar:universal_time()}};
        {error, _} = Error ->
            {reply, Error, State}
    end;
handle_call({transfer, _}, _, State) ->
    {reply, {error, in_progress}, State};

%% @doc Start a backup
handle_call({start_backup, IsFullBackup}, _From, #state{ backup_pid = undefined, is_env_backup = false } = State) ->
    Now = calendar:universal_time(),
    Context = State#state.context,
    Pid = do_backup(Now, name(Context), IsFullBackup, Context),
    {reply, ok, State#state{backup_pid=Pid, backup_start=Now}};
handle_call({start_backup, _IsFullBackup}, _From, #state{ backup_pid = _Pid, is_env_backup = false } = State) ->
    {reply, {error, in_progress}, State};
handle_call({start_backup, _IsFullBackup}, _From, #state{ is_env_backup = true } = State) ->
    {reply, {error, env_backup}, State};

%% @doc Return the start datetime of the current running backup, if any.
handle_call(in_progress_start, _From, #state{ backup_start = BackupStart } = State) ->
    {reply, BackupStart, State};

%% @doc Check if there is an upload process running.
handle_call(is_uploading, _From, #state{ upload_pid = Pid } = State) ->
    {reply, is_pid(Pid), State};

%% @doc Check if there is a download process running.
handle_call(is_downloading, _From, #state{ download_pid = Pid } = State) ->
    {reply, is_pid(Pid), State};

handle_call(download_backup, _From, #state{ backup_pid = Pid } = State) when is_pid(Pid) ->
    {reply, {error, uploading}, State};
handle_call(download_backup, _From, #state{ upload_pid = Pid } = State) when is_pid(Pid) ->
    {reply, {error, uploading}, State};
handle_call(download_backup, _From, #state{ download_pid = Pid } = State) when is_pid(Pid) ->
    {reply, {error, in_progress}, State};
handle_call(download_backup, _From, #state{ is_env_backup = true } = State) ->
    State1 = maybe_filestore_download(State),
    case is_pid(State1#state.download_pid) of
        true ->  {reply, ok, State1};
        false -> {reply, {error, not_started}, State1}
    end;
handle_call(download_backup, _From, #state{} = State) ->
    {noreply, {error, not_env_backup}, State};

%% @doc Trap unknown calls
handle_call(Message, _From, #state{} = State) ->
    {stop, {unknown_call, Message}, State}.

handle_cast(Message, #state{} = State) ->
    {stop, {unknown_cast, Message}, State}.


handle_info(periodic_backup, #state{ backup_pid = Pid } = State) when is_pid(Pid) ->
    {noreply, State};
handle_info(periodic_backup, #state{ upload_pid = Pid } = State) when is_pid(Pid) ->
    {noreply, State};
handle_info(periodic_backup, #state{ is_env_backup = false } = State) ->
    case z_maintenance:is_read_only(State#state.context) of
        true -> {noreply, State};
        false -> periodic_backup(State)
    end;
handle_info(periodic_download, #state{ backup_pid = Pid } = State) when is_pid(Pid) ->
    {noreply, State};
handle_info(periodic_download, #state{ download_pid = Pid } = State) when is_pid(Pid) ->
    {noreply, State};
handle_info(periodic_download, #state{ upload_pid = Pid } = State) when is_pid(Pid) ->
    {noreply, State};
handle_info(periodic_download, #state{ is_env_backup = true } = State) ->
    State1 = maybe_filestore_download(State),
    {noreply, State1};

handle_info({'EXIT', Pid, normal}, #state{ backup_pid = Pid } = State) ->
    z_mqtt:publish(
        <<"model/backup/event/backup">>,
        #{ status => <<"completed">> },
        State#state.context),
    State1 = State#state{
        backup_pid = undefined,
        backup_start = undefined
    },
    State2 = case z_maintenance:is_read_only(State#state.context) of
        true -> State1;
        false -> maybe_filestore_upload(State1)
    end,
    {noreply, State2};

handle_info({'EXIT', Pid, Reason}, #state{ backup_pid = Pid } = State) ->
    ?LOG_ERROR(#{
        text => <<"Backup process crashed">>,
        in => zotonic_mod_backup,
        result => error,
        reason => Reason,
        pid => Pid
    }),
    z_mqtt:publish(
        <<"model/backup/event/backup">>,
        #{ status => <<"error">>},
        State#state.context),
    State1 = State#state{
        backup_pid = undefined,
        backup_start = undefined
    },
    {noreply, State1};

handle_info({'EXIT', Pid, normal}, #state{ upload_pid = Pid } = State) ->
    z_mqtt:publish(
        <<"model/backup/event/backup">>,
        #{ status => <<"uploaded">> },
        State#state.context),
    State1 = State#state{
        upload_pid = undefined,
        upload_start = undefined,
        upload_name = undefined
    },
    {noreply, State1};

handle_info({'EXIT', Pid, Reason}, #state{ upload_pid = Pid } = State) ->
    z_mqtt:publish(
        <<"model/backup/event/backup">>,
        #{ status => <<"upload_error">> },
        State#state.context),
    ?LOG_ERROR(#{
        text => <<"Backup uploader crashed">>,
        in => zotonic_mod_backup,
        result => error,
        reason => Reason,
        pid => Pid
    }),
    State1 = State#state{
        upload_pid = undefined,
        upload_start = undefined,
        upload_name = undefined
    },
    {noreply, State1};

handle_info({'EXIT', Pid, normal}, #state{ download_pid = Pid } = State) ->
    %% TODO: check if new database dump has been downloaded, if so, then
    %% import this as in our schema.
    State1 = State#state{
        download_pid = undefined,
        download_start = undefined
    },
    {noreply, State1};

handle_info({'EXIT', Pid, Reason}, #state{ download_pid = Pid } = State) ->
    ?LOG_ERROR(#{
        text => <<"Backup downloader crashed">>,
        in => zotonic_mod_backup,
        result => error,
        reason => Reason,
        pid => Pid
    }),
    State1 = State#state{
        download_pid = undefined,
        download_start = undefined
    },
    {noreply, State1};

handle_info(Info, #state{} = State) ->
    ?DEBUG(Info),
    {noreply, State}.

terminate(_Reason, State) ->
    timer:cancel(State#state.timer_ref),
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.


%%====================================================================
%% support functions
%%====================================================================

ensure_job_queue(Name, Options) ->
    jobs:run(zotonic_singular_job, fun() ->
        case jobs:queue_info(Name) of
            undefined -> jobs:add_queue(Name, Options);
            {queue, _Props} -> ok
        end
    end).

maybe_daily_dump(IsFullBackup, State) ->
    Context = State#state.context,
    Now = calendar:universal_time(),
    Timezone = z_context:tz_config(Context),
    {Date, _} = z_datetime:to_local(Now, Timezone),
    case is_backup_time(Now, Timezone) of
        true ->
            Ts = lists:map(
                fun(#{ timestamp := T }) -> z_datetime:to_local(T, Timezone) end,
                list_backup_files(Context)),
            DoStart = case Ts of
                [] -> true;
                _ -> lists:max(Ts) < {Date, {0,0,0}}
            end,
            case DoStart of
                true ->
                    Pid = do_backup(Now, name(Context), IsFullBackup, true, Context),
                    State#state{
                        backup_pid = Pid,
                        backup_start = Now
                    };
                false ->
                    State
            end;
        false ->
            State
    end.

safety_backup_name(Context) ->
    <<(atom_to_binary(z_context:site(Context)))/binary, "-before-transfer">>.

maybe_filestore_upload(#state{ context = Context, upload_pid = undefined } = State) ->
    case backup_config:filestore_mode(Context) of
        writable ->
            %% The safety copy belongs only to this destination, never to a standby.
            Data = maps:remove(safety_backup_name(Context), backup_create:read_admin_file(Context)),
            ToUpload = maps:fold(
                fun(Nm, Bck, Acc) ->
                    case maps:get(<<"is_filestore_uploaded">>, Bck, false) of
                        true ->
                            Acc;
                        false ->
                            Tm = maps:get(<<"timestamp">>, Bck),
                            [ {Tm, Nm, Bck} | Acc ]
                    end
                end,
                [],
                Data),
            case lists:sort(ToUpload) of
                [] ->
                    State;
                Sorted ->
                    % Start uploader for newest backup
                    {_, Name, Backup} = lists:last(Sorted),
                    Pid = do_upload(Name, Backup, Context),
                    State#state{
                        upload_start = calendar:universal_time(),
                        upload_pid = Pid,
                        upload_name = Name
                    }
            end;
        _ ->
            State
    end;
maybe_filestore_upload(State) ->
    ?LOG_INFO(#{
        in => zotonic_mod_backup,
        text => <<"Backup delaying upload of database and config file to filestore because another upload is busy.">>,
        reason => busy,
        upload_pid => State#state.upload_pid
    }),
    State.

do_upload(Name, Backup, Context) ->
    z_proc:spawn_link_md(
        fun() ->
            Location = backup_location(Context),
            case upload_database(Backup, Context) of
                ok ->
                    case upload_config(Backup, Context) of
                        ok ->
                            F = fun(Data) ->
                                Bck = maps:get(Name, Data),
                                Data#{
                                    Name => Bck#{
                                        <<"filestore_location">> => Location,
                                        <<"is_filestore_uploaded">> => true
                                    }
                                }
                            end,
                            Data = F(backup_create:read_admin_file(Context)),
                            RemoteAdminFile = <<"backup/backup.json">>,
                            case upload_index(RemoteAdminFile, Data, Location, Context) of
                                ok ->
                                    {ok, _} = backup_create:update_admin_file(F, Context),
                                    ?LOG_INFO(#{
                                        text => <<"Backup uploaded database and config file to filestore">>,
                                        in => zotonic_mod_backup,
                                        result => ok,
                                        name => Name
                                    }),
                                    ok;
                                {error, Reason} = Error ->
                                    ?LOG_ERROR(#{
                                        text => <<"Backup error uploading backup.json to filestore">>,
                                        in => zotonic_mod_backup,
                                        result => error,
                                        reason => Reason,
                                        remote => RemoteAdminFile
                                    }),
                                    Error
                            end;
                        {error, Reason} = Error ->
                            ?LOG_ERROR(#{
                                text => <<"Backup error uploading config file to filestore">>,
                                in => zotonic_mod_backup,
                                result => error,
                                reason => Reason,
                                local => maps:get(<<"config_files">>, Backup)
                            }),
                            Error
                    end;
                {error, Reason} = Error ->
                    ?LOG_ERROR(#{
                        text => <<"Backup error uploading database file to filestore">>,
                        in => zotonic_mod_backup,
                        result => error,
                        reason => Reason,
                        local => maps:get(<<"database">>, Backup)
                    }),
                    Error;
                undefined ->
                    ?LOG_INFO(#{
                        text => <<"Backup not uploading database file to filestore">>,
                        in => zotonic_mod_backup,
                        result => error,
                        reason => no_filestore
                    })
            end
        end).

%% Keep the local safety copy out of the index used by standby sites.
%% Older indexes have no location tag and belong to the legacy store.
backup_location(Context) ->
    case z_notifier:first(#filestore_credentials_lookup{path = <<"backup/backup.json">>}, Context) of
        {ok, #filestore_credentials{credentials = #{backup_location := Id}}} -> Id;
        _ -> <<"legacy">>
    end.

upload_index(Remote, Data, Location, Context) ->
    Safety = safety_backup_name(Context),
    Index = maps:filter(fun(Name, Entry) ->
        Name =/= Safety andalso maps:get(<<"is_filestore_uploaded">>, Entry, false)
            andalso maps:get(<<"filestore_location">>, Entry, <<"legacy">>) =:= Location
    end, Data),
    Local = z_tempfile:new(".json"),
    try
        ok = file:write_file(Local, z_json:encode(Index)),
        z_notifier:first(#filestore_request{action = upload, remote = Remote, local = Local}, Context)
    after
        file:delete(Local)
    end.

upload_database(#{ <<"database">> := Db }, Context) when is_binary(Db), Db =/= <<>> ->
    RemoteDbFile = <<"backup/", Db/binary>>,
    LocalDbFile = filename:join(backup_create:dir(Context), Db),
    z_notifier:first(
        #filestore_request{
            action = upload,
            remote = RemoteDbFile,
            local = LocalDbFile
        }, Context);
upload_database(#{}, _Context) ->
    ok.

%% A dedicated backup location can also hold archives of locally stored media.
upload_config(Backup, Context) ->
    case upload_part(maps:get(<<"config_files">>, Backup, undefined), Context) of
        ok -> upload_part(maps:get(<<"files">>, Backup, undefined), Context);
        Error -> Error
    end.

upload_part(File, Context) when is_binary(File), File =/= <<>> ->
    z_notifier:first(#filestore_request{
        action = upload,
        remote = <<"backup/", File/binary>>,
        local = filename:join(backup_create:dir(Context), File)
    }, Context);
upload_part(_, _) ->
    ok.

maybe_filestore_download(#state{ context = Context } = State) ->
    case backup_config:is_filestore_enabled(Context) of
        true ->
            % Download the new backup.json and new files from the filestore
            Pid = do_download(Context),
            State#state{
                download_start = calendar:universal_time(),
                download_pid = Pid
            };
        false ->
            State
    end.


do_download(Context) ->
    z_proc:spawn_link_md(
        fun() ->
            RemoteAdminFile = <<"backup/backup.json">>,
            LocalAdminFile = filename:join(backup_create:dir(Context), "backup.json"),
            LocalAdminFileTmp = filename:join(backup_create:dir(Context), "backup.json.tmp"),
            case z_notifier:first(
                #filestore_request{
                    action = download,
                    remote = RemoteAdminFile,
                    local = LocalAdminFileTmp
                }, Context)
            of
                ok ->
                    case backup_create:read_json_file(LocalAdminFileTmp) of
                        {ok, NewData} ->
                            CurrentData = backup_create:read_admin_file(Context),
                            maps:foreach(
                                fun(Name, NewStatus) ->
                                    IsChanged = case maps:get(Name, CurrentData, undefined) of
                                        undefined ->
                                            true;
                                        CurrentStatus when NewStatus =:= CurrentStatus ->
                                            % Not changed - try re-downloading missing files
                                            backup_restore:is_file_missing(maps:get(<<"database">>, NewStatus, undefined), Context)
                                            orelse backup_restore:is_file_missing(maps:get(<<"config_files">>, NewStatus, undefined), Context)
                                            orelse backup_restore:is_file_missing(maps:get(<<"files">>, NewStatus, undefined), Context);
                                        _ ->
                                            % New - download all files
                                            true
                                    end,
                                    if
                                        IsChanged ->
                                            try_download_file(
                                                maps:get(<<"database">>, NewStatus, undefined),
                                                maps:get(<<"database_hash">>, NewStatus, undefined),
                                                Context),
                                            try_download_file(
                                                maps:get(<<"config_files">>, NewStatus, undefined),
                                                maps:get(<<"config_files_hash">>, NewStatus, undefined),
                                                Context),
                                            try_download_file(
                                                maps:get(<<"files">>, NewStatus, undefined),
                                                maps:get(<<"files_hash">>, NewStatus, undefined),
                                                Context);
                                        true ->
                                            ok
                                    end
                                end,
                                NewData),
                            jobs:run(?CONFIG_UPDATE_JOB,
                                fun() ->
                                    _ = file:delete(LocalAdminFile),
                                    ok = file:rename(LocalAdminFileTmp, LocalAdminFile)
                                end),
                            z_proc:spawn_md(
                                fun() ->
                                    z_sites_config:maybe_set_backup_env(Context),
                                    Options = [ database, files, security, config ],
                                    backup_restore:restore_newest_backup(Options, Context)
                                end),
                            ok;
                        {error, Reason} = Error ->
                            ?LOG_ERROR(#{
                                text => <<"Backup error reading downloaded backup.json temp file">>,
                                in => zotonic_mod_backup,
                                result => error,
                                reason => Reason,
                                remote => RemoteAdminFile,
                                local => LocalAdminFileTmp
                            }),
                            Error
                    end;
                {error, Reason} = Error ->
                    ?LOG_ERROR(#{
                        text => <<"Backup error downloading backup.json file from filestore">>,
                        in => zotonic_mod_backup,
                        result => error,
                        reason => Reason,
                        remote => RemoteAdminFile,
                        local => LocalAdminFileTmp
                    }),
                    file:delete(LocalAdminFileTmp),
                    Error;
                undefined ->
                    ok
            end
        end).

%% @doc If a filename is given, then download that file from the filestore.
try_download_file(undefined, _Hash, _Context) ->
    ok;
try_download_file(<<>>, _Hash, _Context) ->
    ok;
try_download_file(Filename, Hash, Context) ->
    RemoteFile = <<"backup/", Filename/binary>>,
    LocalFileTmp = filename:join(backup_create:dir(Context), <<Filename/binary, ".tmp">>),
    LocalFile = filename:join(backup_create:dir(Context), Filename),
    case z_notifier:first(
        #filestore_request{
            action = download,
            remote = RemoteFile,
            local = LocalFileTmp
        }, Context)
    of
        ok ->
            case z_crypto:hex_sha2_file(LocalFileTmp) of
                {ok, TmpHash} when Hash =:= TmpHash; Hash =:= undefined ->
                    ok = file:rename(LocalFileTmp, LocalFile),
                    ?LOG_INFO(#{
                        text => <<"Backup downloaded file from filestore">>,
                        in => zotonic_mod_backup,
                        result => ok,
                        remote => RemoteFile,
                        local => LocalFile
                    }),
                    ok;
                {ok, TmpHash} ->
                    ?LOG_ERROR(#{
                        text => <<"Backup error, hash mismatch for downloaded file">>,
                        in => zotonic_mod_backup,
                        result => error,
                        reason => hash,
                        remote => RemoteFile,
                        local => LocalFileTmp,
                        remote_hash => Hash,
                        local_hash => TmpHash
                    }),
                    file:delete(LocalFileTmp),
                    {error, hash};
                {error, Reason} = Error ->
                    ?LOG_ERROR(#{
                        text => <<"Backup error calculating hash for downloaed file">>,
                        in => zotonic_mod_backup,
                        result => error,
                        reason => Reason,
                        remote => RemoteFile,
                        local => LocalFileTmp
                    }),
                    file:delete(LocalFileTmp),
                    Error
            end;
        {error, Reason} = Error ->
            ?LOG_ERROR(#{
                text => <<"Backup error downloading file from filestore">>,
                in => zotonic_mod_backup,
                result => error,
                reason => Reason,
                remote => RemoteFile,
                local => LocalFileTmp
            }),
            file:delete(LocalFileTmp),
            Error
    end.


%% @doc Start a backup and return the pid of the backup process, whilst linking to the process.
do_backup(DT, Name, IsFullBackup, Context) ->
    do_backup(DT, Name, IsFullBackup, false, Context).

do_backup(DT, Name, IsFullBackup, IsAutomatic, Context) ->
    z_mqtt:publish(<<"model/backup/event/backup">>, #{ status => <<"started">> }, Context),
    z_proc:spawn_link_md(
        fun() ->
            jobs:run(
                ?MODULE,
                fun() ->
                    % A shared queue can postpone execution beyond the nightly window.
                    Now = calendar:universal_time(),
                    case not IsAutomatic orelse is_backup_time(Now, z_context:tz_config(Context)) of
                        true -> z_maintenance:run(backup, fun() ->
                            backup_create:make_backup(DT, Name, IsFullBackup, Context)
                        end, Context);
                        false -> ok
                    end
                end)
        end).


%% @doc List all backups in the backup directory.
list_backup_files(Context) ->
    Data = backup_create:read_admin_file(Context),
    List = maps:fold(
        fun(Name, Dump, Acc) ->
            Timestamp = maps:get(<<"timestamp">>, Dump),
            IsEncrypted = (maps:get(<<"is_encrypted">>, Dump, false) =:= true),
            IsDatabase = (maps:get(<<"database">>, Dump, undefined) =/= undefined),
            IsFiles = (maps:get(<<"files">>, Dump, undefined) =/= undefined),
            IsConfigFiles = (maps:get(<<"config_files">>, Dump, undefined) =/= undefined),
            [
                {Timestamp, #{
                    name => Name,
                    timestamp => z_datetime:timestamp_to_datetime(Timestamp),
                    is_encrypted => IsEncrypted,
                    is_database_present => IsDatabase,
                    is_files_present => IsFiles,
                    is_transfer_rollback => maps:is_key(<<"media_rollback">>, Dump),
                    is_config_files_present => IsConfigFiles,
                    is_filestore_uploaded => maps:get(<<"is_filestore_uploaded">>, Dump, false)
                }}
                | Acc
            ]
        end,
        [],
        Data),
    List1 = lists:reverse(lists:sort(List)),
    [ V || {_, V} <- List1 ].

%%
%% Helpers
%%

%% Strip all extensions from a filename.
without_extension(Filename) ->
    case filename:rootname(Filename) of
        Filename -> Filename;
        Root -> without_extension(Root)
    end.

%% @doc Return the base name of the backup files. We have 6 daily backups and 4
%% weekly backups. The daily backups have the daynumber in them, the weekly backups
%% use a week number (modulo 4) and are made on Sundays.
name(Context) ->
    {Date, _} = calendar:universal_time(),
    case calendar:day_of_the_week(Date) of
        7 ->
            GregorianDays = calendar:date_to_gregorian_days(Date),
            WeekNr = (GregorianDays div 7) rem ?WEEKLY_BACKUPS,
            iolist_to_binary([
                atom_to_list(z_context:site(Context)),
                "-w",
                integer_to_binary(WeekNr)
            ]);
        Day ->
            iolist_to_binary([
                atom_to_list(z_context:site(Context)),
                "-",
                integer_to_binary(Day)
            ])
    end.

%% @doc Automatic starts and retries use the nighttime window in the site’s default timezone.
-spec is_backup_time(Now, Timezone) -> boolean() when
    Now :: calendar:datetime(),
    Timezone :: binary().
is_backup_time(Now, Timezone) ->
    {_, Time} = z_datetime:to_local(Now, Timezone),
    Time >= {3, 0, 0} andalso Time < {6, 0, 0}.

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

is_backup_time_test() ->
    Date = {2026, 11, 26},
    ?assertNot(is_backup_time({Date, {2, 59, 59}}, <<"UTC">>)),
    ?assert(is_backup_time({Date, {3, 0, 0}}, <<"UTC">>)),
    ?assert(is_backup_time({Date, {5, 59, 59}}, <<"UTC">>)),
    ?assertNot(is_backup_time({Date, {6, 0, 0}}, <<"UTC">>)),
    ?assertNot(is_backup_time({Date, {12, 0, 0}}, <<"UTC">>)),
    ?assertNot(is_backup_time({Date, {23, 59, 59}}, <<"UTC">>)).

is_backup_time_timezone_test() ->
    {ok, _} = application:ensure_all_started(qdate),
    Winter = {2026, 11, 26},
    Summer = {2026, 7, 26},
    Timezone = <<"Europe/Amsterdam">>,
    ?assertNot(is_backup_time({Winter, {1, 59, 59}}, Timezone)),
    ?assert(is_backup_time({Winter, {2, 0, 0}}, Timezone)),
    ?assertNot(is_backup_time({Winter, {5, 0, 0}}, Timezone)),
    ?assertNot(is_backup_time({Summer, {0, 59, 59}}, Timezone)),
    ?assert(is_backup_time({Summer, {1, 0, 0}}, Timezone)),
    ?assertNot(is_backup_time({Summer, {4, 0, 0}}, Timezone)),
    % The local backup window can fall on the previous UTC date.
    ?assert(is_backup_time({Winter, {18, 0, 0}}, <<"Asia/Tokyo">>)),
    ?assertNot(is_backup_time({Winter, {21, 0, 0}}, <<"Asia/Tokyo">>)).
-endif.

periodic_backup(State) ->
    State1 = case backup_config:daily_dump(State#state.context) of
        ?BACKUP_NONE -> State;
        ?BACKUP_ALL -> maybe_daily_dump(true, State);
        ?BACKUP_DB -> maybe_daily_dump(false, State)
    end,
    State2 = case State1#state.backup_pid of
        undefined ->
            % Only upload backup files if there are no backups running.
            maybe_filestore_upload(State1);
        _Pid ->
            State1
    end,
    {noreply, State2}.
