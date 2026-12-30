%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2014-2026 Marc Worrell
%% @doc Module managing the storage of files on remote servers.
%% @end

%% Copyright 2014-2026 Marc Worrell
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

-module(mod_filestore).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "module", "file_storage", "file_store", "file_uploads", "reliability",
        "backup_and_restore", "import_and_migration"
    ]
}).
-moduledoc("
Store uploaded media and generated previews on S3-compatible storage, FTP/FTPS,
or WebDAV. Zotonic keeps a database registry of remote files and serves them
through a shared local cache when they are no longer on the site's disk.

## Set up remote storage

1. Enable `mod_filestore` for the site.
2. Open **System → Cloud File Store** in the admin. Changing settings and starting
   bulk moves require the `use mod_admin_config` permission.
3. Choose **Add storage location**. Enter a unique lowercase name, base URL,
   credentials and optional S3 region. Use separate buckets or non-overlapping
   directories. Each location has its own **Read**, **Upload** and **Delete**
   permissions. Grant only the operations the site needs.
4. In the dialog, choose **Test connection** to try the entered URL, region
   and credentials before saving. Confirm to upload, verify and delete a
   temporary file regardless of the selected permissions. The dialog stays
   open. Choose **Save location** to store the settings or **Cancel** to discard
   them. For a saved location, **Test location** uses its saved settings.
   If the location restricts any of these operations, **Test anyway** overrides
   its permissions for this test only. Provider restrictions and site-wide
   read-only mode still apply. Saving a named location alone does not run the
   test. Both credentials are required when editing. To change the name or URL,
   add another location.
5. Under **Storage defaults**, choose **New media** and **Backups** separately.
   Select **Local disk only** for either role to stop sending new files there
   to remote storage. Backups use the `backup/` directory under the selected root.
6. A remote **New media** destination enables automatic uploads when it has
   read and upload permission. Choose whether to keep a local copy and set
   the deletion delay. Save the defaults.
7. Upload a test image and check both the original and a resized preview.
   Create a backup and verify that the files appear at the backup location.

Sites without saved defaults use **Legacy storage location**. If an older site
disabled uploads with the site setting `is_upload_enabled=false`, **New media**
shows **Local disk only**, even if a remote location was previously selected.
The backup destination and access to existing remote files are preserved.
Saving **Storage defaults** makes the selected destination authoritative.
The old database or site-file flag is then ignored.
The legacy form retains its write, read and delete test unless the site is
read-only. Locked sites continue to use system configuration exclusively.
Site-wide read-only mode overrides upload and delete permissions everywhere.

For example, acceptance can read production media through a read-only location
and upload its own media to a separate writable location. Configure both roots
and choose the acceptance location for new media. The remote deletion delay
applies only where deletion is allowed.

### Supported services and URLs

| Service | Base URL example | Credentials | `service` value |
| --- | --- | --- | --- |
| S3-compatible | `https://mybucket.s3.amazonaws.com/mysite` | Access key and secret key | `s3` |
| FTP over TLS | `ftps://files.example.com/mysite` | Username and password | `ftp` |
| WebDAV over HTTPS | `webdavs://files.example.com/remote.php/dav/files/alice/mysite` | Username and password | `webdav` |

The admin derives the service from the URL scheme. `http:` and `https:` select
S3, not WebDAV. For WebDAV use `webdav:` or `webdavs:`; `dav:` and `davs:` are
aliases. Use `webdavs:` or `davs:` to protect the WebDAV credentials with HTTPS.

Both `ftp:` and `ftps:` select the FTP backend. The server must support TLS:
the client uses passive FTP with explicit TLS by default, or implicit TLS when
port 990 is specified, for example `ftps://files.example.com:990/mysite`.
Allow the server's passive data connections through the firewall. SFTP (SSH file
transfer) is not supported by this backend.

FTP and WebDAV create missing directories during upload. Their accounts need
permission to create directories and write, read, and delete files in the chosen
location. For S3, the admin can try to create a private bucket if it is missing;
this requires permission to create a bucket. The checkbox is a setup action, not
a saved configuration option.

### S3 signature version and region

The **S3 region** field (`s3region`) selects the signature version automatically:

| Effective region | Signature version |
| --- | --- |
| Empty, including whitespace-only values | Signature V2 (legacy) |
| Nonempty, for example `eu-west-1` | Signature V4, signed for that region |

Leading and trailing whitespace is removed. Use the region supplied by your
storage provider; Zotonic does not infer it from the endpoint URL. There is no
separate signature-version setting and no automatic fallback to V2 if a V4
request fails. Providers requiring V4 need a nonempty, correct region.

This selection applies to settings tests and all S3 file operations, including
uploads, downloads, streaming, deletion, and bucket-creation requests. FTP and
WebDAV ignore the region.

An unset site region inherits the system-wide `s3region` default. An explicitly
empty site region overrides that default and selects V2. When configuration is
locked, the system-wide region determines the signature version. Existing
installations without a region continue to use V2.

### S3 permissions

Use a bucket or prefix dedicated to the site. Grant bucket listing where required
by the provider and grant the following object permissions beneath the base URL:

| Path | Permissions |
| --- | --- |
| `-zotonic-filestore-test-file-*` (named locations) or `-zotonic-filestore-test-file-` (legacy) | `s3:GetObject`, `s3:PutObject`, `s3:DeleteObject` |
| `archive/*` | `s3:GetObject`, `s3:PutObject`; `s3:DeleteObject` when remote deletion is enabled |
| `moved/*` | `s3:GetObject` and `s3:PutObject` for storage moves, plus `s3:DeleteObject` for cleanup |
| `preview/*` | `s3:GetObject`, `s3:PutObject`; `s3:DeleteObject` when remote deletion is enabled |

Other applications using the filestore may write additional paths. Give those
paths the corresponding permissions. Files do not need public-read access:
Zotonic retrieves them using the configured credentials.

## Configuration reference

For an unlocked site, Zotonic looks up each setting under `mod_filestore`
in the database (`m_config`), then in `zotonic_site.config` if the database
key is absent. Missing or empty values fall back to the corresponding
`zotonic_mod_filestore` application setting in `zotonic.config`. The exceptions
for converted legacy connections, signing regions, uploads and read-only mode are described below. The historical
`s3` prefixes also apply to FTP and WebDAV, except `s3region`, which only applies to S3.
An explicitly empty site region selects V2 instead of inheriting a global region.
An unset site region inherits the global setting until conversion. Locked configuration always uses the global setting.

| Key | Meaning |
| --- | --- |
| `service` | Backend identifier: `s3`, `ftp`, or `webdav`. Set it explicitly outside the admin; an empty value falls back to `s3`. TLS variants are URL schemes, not backend identifiers. |
| `s3url` | Base URL, including the bucket or directory and optional site prefix. |
| `s3region` | S3 signing region, for example `eu-west-1`. A nonempty region enables Signature V4; empty uses legacy Signature V2. |
| `s3key` | S3 access key, or FTP/WebDAV username. |
| `s3secret` | S3 secret key, or FTP/WebDAV password. |
| `is_read_only` | Download-only mode. Blocks uploads, remote deletion and write-based credential tests for every backend. Default `false`. A global or site-file `true` cannot be overridden by other settings. |
| `is_upload_enabled` | Global media upload switch, enabled by default. Set to `false` in `zotonic.config` to pause media uploads on every site. Site-level values are used only for compatibility with older defaults. |
| `is_local_keep` | Keep local files after successful upload. When false (the default), uploaded files move into the evictable cache. |
| `delete_interval` | Extra delay before deleting files marked for remote deletion: `0` (the default, no extra delay), `false` (never), seconds, or a value such as `1 week`, `2 days`, or `3 months`. |
| `tls_options` | Erlang list of TLS options passed to the selected storage client. Not an admin form field; an empty list uses the client's defaults. |

### System-wide defaults and locked settings

Set the keys above in the `zotonic_mod_filestore` entry in `zotonic.config`.
Use an Erlang list for `tls_options` in this file. The connection keys
(`service`, `s3url`, `s3region`, `s3key`, `s3secret`) describe one legacy
connection. Named locations have their own connection settings and share
the site's TLS and storage policies.

The global-only option `is_config_locked` defaults to `false`. Leave it off
to supply defaults that sites can override. Set it to `true` to disable
editing and conversion in Cloud File Store and use the global connection
for both media and backups. Zotonic ignores saved named locations and
defaults while locked. Unlocking makes them available again. Before locking,
check that the global connection can read existing registered URLs.
Locking alone allows writes.

Set `{is_upload_enabled, false}` in the global `zotonic_mod_filestore` entry to
pause media uploads even on unlocked sites. Admin shows a warning under
**Storage defaults**. Unlocked sites can still save a media destination. Setting the
global option to `true` or removing it resumes pending uploads to the current
destination, subject to permissions and read-only mode. The pause does not
affect backups, downloads, remote deletion or moves between remote locations.

Setting `is_read_only` to `true` in the
**global `zotonic_mod_filestore` configuration makes storage read-only for every
site**, including sites with their own endpoints or credentials. A site cannot
turn it off with `false`. This restriction works independently of
`is_config_locked`; locking configuration is not required to enforce read-only
storage. A site can also enable read-only mode when the global value is false.

For example, merge this application entry into the system's Erlang configuration
list, using your own endpoint and credentials:

```erlang
{zotonic_mod_filestore, [
    {service, <<\"webdav\">>},
    {s3url, <<\"webdavs://files.example.com/zotonic/{{site}}\">>},
    {s3key, <<\"storage-user\">>},
    {s3secret, <<\"replace-with-password\">>},
    {is_read_only, false},
    {is_upload_enabled, true},
    {is_local_keep, true},
    {delete_interval, <<\"false\">>},
    {is_config_locked, true}
]}
```

The example permits uploads. Set `{is_read_only, true}` in the same application
entry to make all sites download-only. It takes precedence over
`{is_upload_enabled, true}` and any `delete_interval`: uploads and remote deletes
are blocked without changing those saved settings. This is useful when a staging
or recovery installation needs to read existing storage without modifying it.

In a **system-configured** base URL, `{{site}}` is replaced with the site name.
If the placeholder is absent, Zotonic appends the site name as a directory.
A base URL saved in the site's admin is used as entered, without this expansion.
Configure `service` alongside the URL: URL-based service detection happens when
saving the admin form, not when reading application configuration.

### Site-managed settings

Use **Storage locations** and **Storage defaults** to manage these values.

| Site key | Purpose |
| --- | --- |
| `mod_filestore.locations_secret` | Private JSON containing named connections, per-location read, upload and delete permissions, the media and backup defaults, and, after conversion, the original legacy backup identifier and `legacy_fallback: false`. Each default can select `legacy`, `local` or a named location independently. Keep this value confidential. |
| `mod_filestore.read_only_after_restore` | Internal flag for the Admin notice after a production copy falls back to site-wide protection. The restriction itself is `is_read_only`. |

### Read-only storage

To allow downloads while preventing remote writes for **all sites**, merge this
entry into the Zotonic global Erlang configuration list (or add the key to its
existing `zotonic_mod_filestore` entry):

```erlang
{zotonic_mod_filestore, [
    {is_read_only, true}
]}
```

For one site, add this to its site configuration:

```erlang
{mod_filestore, [
    {is_read_only, true}
]}
```

These examples show the entry to merge into the existing configuration list.
The setting can also be stored as `mod_filestore.is_read_only` in `m_config`.
Restrictions are additive: a global or site-file `true` remains effective even
if another source says `false`, or the service configuration is locked. The
default is `false`. To restore writes, remove or disable every active read-only
restriction; changing only a site setting cannot lift a global restriction.

Read-only mode blocks background uploads, remote deletion, direct filestore
upload/delete requests and the admin's write-based credential test. Direct writes
return `{error, read_only}`. Existing upload and deletion queues are retained and
can resume when read-only mode is disabled. Local registry deletion marks can still
be recorded. Already dispatched remote operations cannot be revoked by changing
configuration; enable read-only mode before starting the site when that matters.

When you use **Copy** from production to another environment, the destination's
`observe_backup_post_restore` callback disables uploads and deletion for shared
named locations. Enable `mod_filestore` on the destination before copying.
Zotonic compares the service and normalized base URL independently of the name.
Destination-only locations retain their permissions. Legacy defaults, missing
metadata or ambiguous roots trigger site-wide read-only mode. An existing site-wide
restriction is never cleared. Check **Cloud File Store** for the affected locations.
A site **Move** skips this callback and imports the source settings. Use
`--keep-storage` to retain the destination's named locations and defaults.
Legacy settings and the site-wide restriction still come from the source.
Remote objects stay in place. For a manual restore,
set read-only mode in the destination configuration before starting the site.
Check the storage location and pending uploads and deletions before enabling writes.

Normal downloads, cached reads and copying remote files to local disk remain
available. The admin shows the effective mode and disables upload/test buttons.
Settings can be saved without a write test; verify credentials by downloading an
existing file. Read-only accounts need only the provider's read permissions for
those objects. No test object or bucket is created in this mode.

## Uploads, local copies, and the cache

New media files and previews are queued for asynchronous upload. Queue entries
become eligible after one minute. Processing runs on a minute tick, with bounded
batches, database-load checks, and backoff, so completion can take longer.

With `is_local_keep` enabled, remote storage holds an additional copy of local
media. Otherwise, successfully uploaded files move from the site's files directory
into `filezcache`, where they can be evicted. When a remote-only file is requested,
Zotonic downloads it into the cache and can serve it while the download proceeds.

The `filezcache` application is shared by all sites. Its `max_bytes` application
setting controls cache capacity (default 10 GiB). Cache files are disposable;
retain the remote files and database registry. Keeping remote media copies does
not replace a backup of the site's database, configuration, and application code.

## Read failures and retries

A failed remote cache read remains in the file registry and is retried when the
file is requested again. This includes `forbidden` and `enoent`: a permission or
account problem can be temporary, and S3 can return `forbidden` for missing files.

Each file has its own exponential retry delay: nominally 5, 10, 20, 40 seconds,
and so on, capped at ten minutes. Jitter varies each delay between 80% and 100%
of that value. During the cooldown, requests do not start another remote read;
an existing local or cached copy remains usable. A successful remote read clears
the error and resets the delay. There is no automatic permanent cutoff, and files
that are not requested generate no read retries.

Retry eligibility is not a scheduled download time. Zotonic's file-serving
negative cache can add up to 60 seconds before another lookup occurs. Retry state
survives restarts. An expiring database claim limits concurrent attempts across
nodes; abandoned claims expire after ten minutes.

This policy applies to remote reads into `filezcache`. Background queue processing
has separate batch-size backoff. Direct `#filestore_request{}` calls do not use
this persistent read-retry policy.

## Deletion and moving existing files

Zotonic normally retains deleted media for five weeks to allow recovery. The
filestore's `delete_interval` adds a delay after a file is marked for remote
deletion. `0` means no **extra** delay, not deletion at the instant a page is
removed. `false` keeps remote files indefinitely; it does not make the remote
service itself immutable.

In **System → Cloud File Store → Move existing files**, choose **To remote**
to queue local media and previews for upload to the current media default.
Choose **To local** to download files from all registered remote locations.
Enable **Keep local files after upload** to keep both copies in either direction.
Otherwise uploads move local files into the cache and downloads mark remote
files for deletion under the configured policy.

Follow the upload and download queues in **Cloud File Store Statistics**.
Each download request walks a fixed range of registry
IDs once, including entries previously recorded as local so missing local files
can be recovered. Keeping the remote copy does not cause completed entries to be
queued again. Files registered after the walk starts require a new request.
Moving files to disk requires enough disk space and
working credentials for their existing locations. Disable uploads when bringing
files back for a storage migration.

Changing a default affects pending and future uploads. It does not move existing
media or copy old backups. Zotonic resolves each registered file by its original
service and URL. Keep the corresponding credentials available. A named location
cannot be removed while it is a default or has registered media. Removing its
settings leaves remote files intact.

### Convert legacy storage to a named location

In **Legacy storage location**, open **Convert legacy storage to a named location**,
enter an unused name and click **Convert legacy storage**. On the command line:

```bash
bin/zotonic filestore mysite convert-legacy production
```

This converts a database-managed connection in one transaction. It transfers
the URL, service, credentials and signing region, then removes the old connection
settings. Files and queues stay in place. Only defaults set to `legacy` change.
Existing backups keep their index association. Site-wide policies remain in
effect. A read-only store becomes a read-only location, and disabled deletion
stays disabled on the location.

An unlocked server can supply defaults. Conversion is available when the site
database overrides the connection settings. If the site still inherits a URL,
key, secret, signing region or non-default service, save the site's own settings
first. An explicitly empty region selects S3 V2. The built-in service default
`s3` is allowed. Locked connections and site-file settings cannot be converted.

Conversion disables automatic fallback to the server's legacy connection for
this site. The legacy fields stay empty even if the server defaults change.
You can still save a new legacy connection explicitly. Other sites, TLS options
and server-wide policies are unaffected. A server lock still forces the global
connection while locked. Unlocking restores the site's saved settings.

### Move media between locations

1. Configure both locations and grant read access to both and upload access to
   the destination. Site-wide read-only mode must be off. The site environment
   does not select a source or destination.
2. If new uploads should go to the destination, change the media default first.
3. In **Move existing files → Between locations**, select the source
   and destination. Keep the originals when another site uses the source.
4. Click **Start move**. Refresh progress to see successes and failures.
   Check the site log for failed registry IDs. Repeat the move to retry files
   still registered at the source, including after a site restart.

The same operation is available from the command line. Use `legacy` for the
original configured storage location.

```bash
bin/zotonic filestore mysite move legacy newstore
bin/zotonic filestore mysite status
```

To remove the originals, select the deletion checkbox or add `--delete-source`
**when starting the move**. This requires source delete permission and a remote
deletion interval other than **Never**. The interval starts when each verified
copy replaces the original. Check the deletion queue before removing credentials.
A later move skips files already switched and cannot delete retained originals.

Zotonic processes registered media and previews one at a time. It needs temporary
disk space for the largest file. It writes a new object under `moved/`, downloads
it again and verifies the size and SHA-256 digest before updating the registry.
The media path and local copy stay unchanged. A failure before switching leaves
the original registered and may leave an unused destination object. This operation
does not scan buckets, migrate backups or change either default.

## Statistics and troubleshooting

The admin shows registered media, estimated local file counts and sizes, remote
file counts and sizes, and upload, download, and delete queue counts. These figures
come from the site's database; they are not a scan or integrity check of remote
storage. Local totals are estimates, not a scan of the files directory.

If uploads do not progress, check that uploads are enabled, the module is active,
and the URL and credentials pass the settings test. Inspect logs for connection,
permission, TLS, or storage errors. For FTP, check passive data connections; for
WebDAV, check the full collection path and the `webdavs:` scheme. Allow for the
queue delay and backoff before assuming a newly queued file is stuck.

### Health warnings and error details

The admin dashboard and filestore configuration page warn administrators when:

- At least five remote cache reads failed and failures account for at least 20%
  of completed reads in the current and preceding fourteen minute buckets.
- At least one active, unresolved read error is older than 24 hours.

The read-error rate is shared across nodes. It counts completed remote attempts,
not cache hits or requests suppressed by the cooldown. The 24-hour age runs from
the first failure in the current unresolved sequence; repeated failures do not
restart that clock.

Follow **View errors** to the filestore page for details. The list shows **50 files
per page**, oldest first, with Previous/Next navigation. Each row shows the relative
file path, storage service, latest recorded error, consecutive failure count,
failing-since time, and retry eligibility. Only errors older than 24 hours are
listed, including entries explicitly marked unrecoverable. Remote URLs and
credentials are not included in the list.

### Marking a file unrecoverable

Only the administrator account, **user 1**, sees the **Mark unrecoverable** action.
After confirmation, the server rechecks both the user ID and that the entry still
has an unresolved error older than 24 hours. Other administrators cannot perform
this action, and a recovered or recently failed entry is not eligible.

Marking an entry unrecoverable stops automatic remote cache-read retries and
removes it from active unresolved-error counts. Its row remains in the error list
with an **Unrecoverable** label. The file registry record and error details are
retained; no local or remote files are deleted. Historical read-rate statistics
are unchanged, so a high-error-rate warning can remain until those attempts leave
the reporting window. Late callbacks from an attempt already in flight cannot
clear the unrecoverable state. A new successful upload of the path resets it.

## Integration points

`mod_filestore` handles these notifications:

- `#media_update_done{}` queues inserted or updated media files.
- `#filestore{}` handles file lookup, upload, and deletion through the file registry and cache.
- `#filestore{action=cafs_adopt}` registers a known-checksum remote original under
  its canonical CAFS path without downloading. `cafs_retire` retires a redundant
  legacy path once the canonical remote copy is healthy. Adoption retargets the
  registry entry while keeping its URL. Both use the caller's transaction.
- `#filestore{action=purge_previews}` removes old generated-preview queue entries and
  schedules deletion of remote `preview/` files. Archive preview originals are kept.
- `#filestore{action=delete_status}` requests deletion and returns `absent`, `pending`,
  or an error. Exact paths and prefixes include queued uploads and remote entries;
  repeated requests preserve the deletion retention deadline.
- `#filestore{action=cancel_delete}` cancels an undispatched deletion in the caller’s
  transaction. It returns `true` when safe to reuse the path, and `false` once
  deletion has been dispatched. No handler means cancellation is unconfirmed.
- `#filestore_request{}` handles direct storage upload, download, and deletion requests.
- `#filestore_credentials_lookup{}` maps a local path and optional resource ID to remote credentials and location.
- `#filestore_credentials_revlookup{}` resolves credentials for an existing remote service and location.
- `#admin_menu{}` adds the admin menu entry.

Applications can provide credential lookup observers to route files to different
services. See `zotonic_file.hrl` for the notification records and `model#filestore`
for the configuration and statistics model. Storage requests use `s3filez`,
`ftpfilez`, or `webdavfilez`; `filezcache` manages the shared download cache.
").

-author("Marc Worrell <marc@worrell.nl>").
-mod_title("File Storage").
-mod_description("Store files on cloud storage services using FTP, S3 and WebDAV").
-mod_prio(500).
-mod_schema(17).
-mod_provides([filestore]).
-mod_depends([cron]).
-mod_config([
        #{
            key => service,
            type => string,
            default => "",
            description => "The service to use for storing files. One of: s3, ftp, webdav. TLS is selected by the URL scheme"
        },
        #{
            key => s3url,
            type => string,
            default => "",
            description => "The base URL of the S3, FTP/FTPS, or WebDAV service, including its bucket or directory"
        },
        #{
            key => s3region,
            type => string,
            default => "",
            description => "S3 signing region. A nonempty region enables Signature V4; empty uses Signature V2"
        },
        #{
            key => s3key,
            type => string,
            default => "",
            description => "The S3 access key or FTP/WebDAV username, used for authentication."
        },
        #{
            key => s3secret,
            type => string,
            default => "",
            description => "The S3 secret key or FTP/WebDAV password, used for authentication"
        },
        #{
            key => is_local_keep,
            type => boolean,
            default => false,
            description => "Keep a local copy of the files that are uploaded to the remote server. "
                           "If set, the storage server is used as a backup for the locally uploaded files."
        },
        #{
            key => is_read_only,
            type => boolean,
            default => false,
            description => "Allow downloads only. Block uploads, remote deletion and write-based credential tests."
        },
        #{
            key => delete_interval,
            type => string,
            default => <<"0">>,
            description => "The interval at which to delete files marked as deleted. "
                           "Set to 'false' to disable deletion of remote files. Use seconds, 'false', or "
                           "'N days/weeks/months' to specify the interval. "
                           "The default is '0', which means no extra delay after a file is marked for remote deletion."
        }
    ]).

-behaviour(gen_server).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_core/include/zotonic_file.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").

-define(BATCH_SIZE, 500).  %% Max batch size for filestore batch operations (queue_all and upload/download/delete processing)
-define(MAX_FILENAME_LENGTH, 64).

-export([
    observe_filestore/2,
    observe_filestore_request/2,
    observe_backup_post_restore/2,
    observe_backup_filestore_locations/2,
    observe_media_update_done/2,
    observe_filestore_credentials_lookup/2,
    observe_filestore_credentials_revlookup/2,
    observe_admin_menu/3,

    pid_observe_tick_1m/3,

    testcred/1,

    queue_all/1,
    queue_all_stop/1,

    task_queue_all/3,

    lookup/2,
    lookup/3,

    update_backoff/2,
    batch_size/1,
    next_batch/2,

    delete_ready/5,
    download_stream/5,
    manage_schema/2
    ]).

-export([
    start_link/1,
    init/1,
    handle_call/3,
    handle_cast/2
    ]).

-export([
    shorten_filename/1
    ]).

-record(state, {
        backoff :: backoff:backoff(),
        context :: z:context(),
        in_flight = 0 :: non_neg_integer()
    }).

%% @doc Only export validated public roots, never the credential maps.
-spec observe_backup_filestore_locations(backup_filestore_locations, z:context()) -> [map()] | undefined.
observe_backup_filestore_locations(backup_filestore_locations, Context) ->
    filestore_locations:manifest(Context).

%% @doc A production copy may still reference production objects. Never
%% relax an existing restriction when copying in any other direction.
-spec observe_backup_post_restore(Event, Context) -> ok | {error, term()} when
    Event :: #backup_post_restore{},
    Context :: z:context().
observe_backup_post_restore(#backup_post_restore{
        source_environment = production,
        destination_environment = Destination
    }, Context) when Destination =/= production ->
    Locations = z_context:get(backup_source_filestore_locations, Context),
    filestore_locations:protect(Locations, Context);
observe_backup_post_restore(#backup_post_restore{}, _Context) ->
    ok.

observe_media_update_done(#media_update_done{action=insert, post_props=Props}, Context) ->
    queue_medium(Props, Context);
observe_media_update_done(#media_update_done{action=update, post_props=Props}, Context) ->
    queue_medium(Props, Context);
observe_media_update_done(#media_update_done{}, _Context) ->
    ok.

observe_filestore(#filestore{action=exists, path=Path}, Context) ->
    case m_filestore:lookup(Path, Context) of
        {ok, #{error := undefined, delete_started := false}} -> true;
        {ok, _} -> {error, unavailable};
        {error, enoent} -> false;
        {error, _} = Error -> Error
    end;
observe_filestore(#filestore{action=cafs_invalidate, path=Path}, Context) ->
    case m_filestore:lookup(Path, Context) of
        {ok, #{location := Location}} ->
            lists:foreach(fun(Pid) ->
                try z_file_entry:stop(Pid)
                catch exit:_ -> ok end
            end, m_cafs:readers(Path, Context)),
            filezcache:delete(Location);
        Error -> Error
    end;
observe_filestore(#filestore{action=lookup, path=Path, local_path=OptLocalPath}, Context) ->
    lookup(Path, OptLocalPath, Context);
observe_filestore(#filestore{action=upload, path=Path, mime=undefined} = Upload, Context) ->
    Mime = z_media_identify:guess_mime(Path),
    observe_filestore(Upload#filestore{mime=Mime}, Context);
observe_filestore(#filestore{action=upload} = Request, Context) ->
    case filestore_config:is_upload_enabled(Context) of
        true -> queue_filestore_upload(Request, Context);
        false -> {error, read_only}
    end;
observe_filestore(#filestore{action=Action, path=Path, target_path=Target}, Context)
    when Action =:= cafs_adopt; Action =:= cafs_retire ->
    m_filestore:cafs_migrate(Action, Path, Target, Context);
observe_filestore(#filestore{action=purge_previews,
        path={prefix, <<"preview/">>}, older_than=Before}, Context) ->
    m_filestore:purge_previews(Before, Context);
observe_filestore(#filestore{action=delete_status, path=Path}, Context) ->
    m_filestore:delete_status(Path, Context);
observe_filestore(#filestore{action=cancel_delete, path=Path}, Context) ->
    m_filestore:cancel_pending_delete(Path, Context);
observe_filestore(#filestore{action=delete, path=PathOrPrefix}, Context) ->
    mark_filestore_deleted(PathOrPrefix, Context).

queue_filestore_upload(#filestore{path=Path, mime=Mime}, Context) ->
    MediaProps = #{
        <<"mime">> => Mime
    },
    maybe_queue_file(<<>>, Path, true, MediaProps, Context),
    ok.

mark_filestore_deleted(PathOrPrefix, Context) ->
    case m_filestore:mark_deleted(PathOrPrefix, Context) of
        {ok, Count} ->
            ?LOG_INFO(#{
                text => <<"Filestore marked entries as deleted.">>,
                in => zotonic_mod_filestore,
                result => ok,
                path => PathOrPrefix,
                count => Count
            }),
            ok;
        {error, enoent} ->
            ?LOG_INFO(#{
                text => <<"Filestore no entries to delete.">>,
                in => zotonic_mod_filestore,
                result => ok,
                path => PathOrPrefix,
                count => 0
            }),
            ok
    end.

observe_filestore_request(#filestore_request{
            action = upload,
            remote = RemoteFile,
            local = LocalFile,
            mime = Mime
    }, Context) ->
    filestore_request:upload(LocalFile, RemoteFile, Mime, Context);
observe_filestore_request(#filestore_request{
            action = download,
            remote = RemoteFile,
            local = LocalFile
    }, Context) ->
    filestore_request:download(LocalFile, RemoteFile, Context);
observe_filestore_request(#filestore_request{
            action = delete,
            remote = RemoteFile
    }, Context) ->
    filestore_request:delete(RemoteFile, Context).


%% @doc New objects use the default for their role. Existing objects keep
%% their registered location, even when either default changes.
observe_filestore_credentials_lookup(#filestore_credentials_lookup{path = Path}, Context) ->
    case filestore_locations:for_path(Path, Context) of
        #filestore_credentials{service_url = Root} = Cred ->
            Url = make_url(Root, Path),
            case filestore_locations:matches(Root, Url) of
                true -> {ok, Cred#filestore_credentials{location = Url}};
                false -> undefined
            end;
        undefined -> undefined
    end.

observe_filestore_credentials_revlookup(
        #filestore_credentials_revlookup{service = Service, location = Url}, Context) ->
    case filestore_locations:for_url(Service, Url, Context) of
        #filestore_credentials{} = Cred -> {ok, Cred#filestore_credentials{location = Url}};
        undefined -> undefined
    end.

observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
     #menu_item{id=admin_filestore,
                sort = 50,
                parent=admin_config_group,
                label=?__("Cloud File Store", Context),
                url={admin_filestore},
                visiblecheck={acl, use, mod_admin_config}}

     |Acc].


make_url(S3Url, Path) ->
    make_url_1(S3Url, z_url:url_path_encode(shorten_filename(Path))).

make_url_1(S3Url, <<$/, _/binary>> = Path) ->
    <<S3Url/binary, Path/binary>>;
make_url_1(S3Url, Path) ->
    <<S3Url/binary, $/, Path/binary>>.


%% @doc Not all remote services allow the long filenames generated by
%% filters and user generated filenames. Shorten those path by truncating
%% the path's basename and adding a hash of the rootname. Also replace all
%% non "simple" ascii characters with a "-", this because some S3 compatible
%% services have a problem with characters like () and *.
-spec shorten_filename(Path) -> ShortPath when
    Path :: binary(),
    ShortPath :: binary().
shorten_filename(Path) ->
    Basename = filename:basename(Path),
    CleanedBasename = replace_special_chars(Basename, <<>>),
    Basename1 = shorten(CleanedBasename, Basename),
    case filename:dirname(Path) of
        <<".">> -> Basename1;
        Dir -> z_convert:to_binary(filename:join(Dir, Basename1))
    end.

shorten(Name, OrgName) when size(Name) > ?MAX_FILENAME_LENGTH; OrgName =/= Name ->
    Root = filename:rootname(Name),
    Ext = filename:extension(Name),
    case size(Ext) < 10 of
        true ->
            Short = shorten_1(Root, OrgName),
            <<Short/binary, Ext/binary>>;
        false ->
            shorten_1(Name, OrgName)
    end;
shorten(_Name, OrgName) ->
    OrgName.

shorten_1(Root, OrgName) ->
    Truncated = z_string:truncatechars(Root, 32),
    Hash = z_crypto:hex_sha(OrgName),
    <<Truncated/binary, $-, Hash/binary>>.

replace_special_chars(<<>>, Acc) ->
    Acc;
replace_special_chars(<<C/utf8, Rest/binary>>, Acc) when C >= $a, C =< $z ->
    replace_special_chars(Rest, <<Acc/binary, C/utf8>>);
replace_special_chars(<<C/utf8, Rest/binary>>, Acc) when C >= $A, C =< $Z ->
    replace_special_chars(Rest, <<Acc/binary, C/utf8>>);
replace_special_chars(<<C/utf8, Rest/binary>>, Acc) when C >= $0, C =< $9 ->
    replace_special_chars(Rest, <<Acc/binary, C/utf8>>);
replace_special_chars(<<C/utf8, Rest/binary>>, Acc) when
    C =:= $_; C =:= $-; C =:= $.  ->
    replace_special_chars(Rest, <<Acc/binary, C/utf8>>);
replace_special_chars(<<_/utf8, Rest/binary>>, Acc) ->
    replace_special_chars(Rest, <<Acc/binary, $->>).


pid_observe_tick_1m(Pid, tick_1m, _Context) ->
    gen_server:cast(Pid, next_batch).

%% @doc Update the filestore backoff with a success or failure signal.
%% On failure, the batch size is lowered, on success it is increased.
-spec update_backoff(What, Context) -> ok when
    What :: success | fail,
    Context :: z:context().
update_backoff(What, Context) when What =:= success; What =:= fail ->
    Name = name(Context),
    gen_server:cast(Name, What).

%% @doc Return the current batch size, used for batch processing of
%% uploads, downloads and deletions. Between 0 and ?BATCH_SIZE.
-spec batch_size(Context) -> non_neg_integer() when
    Context :: z:context().
batch_size(Context) ->
    Name = name(Context),
    {ok, BatchSize} = gen_server:call(Name, batch_size),
    BatchSize.

manage_schema(What, Context) ->
    m_filestore:install(What, Context).

%% @doc Find a file in the filestore, if not found then return 'undefined'.
%% If the file is found and it is in the caching system then return a
%% reference to the cached file. If it is not cached then start a download
%% and return a reference to the download stream.
-spec lookup(Path, Context) -> Found | undefined when
    Path :: binary(),
    Context :: z:context(),
    Found :: {ok, {filename, Filename, StoreEntry}}
           | {ok, {filezcache, Pid, StoreEntry}},
    Filename :: binary(),
    Pid :: pid(),
    StoreEntry :: map().
lookup(Path, Context) ->
    lookup(Path, undefined, Context).

%% @doc If there is a local file and the 'is_local_keep' config is set then
%% return 'undefined' to let the lookup process use the local file.
%% If there is no local file then check the filestore, if not found then return 'undefined'.
%% If the file is found and it is in the caching system then return a
%% reference to the cached file. If it is not cached then start a download
%% and return a reference to the download stream.
-spec lookup(Path, LocalPath, Context) -> Found | undefined when
    Path :: binary(),
    LocalPath :: file:filename_all() | undefined,
    Context :: z:context(),
    Found :: {ok, {filename, Filename, StoreEntry}}
           | {ok, {filezcache, Pid, StoreEntry}},
    Filename :: binary(),
    Pid :: pid(),
    StoreEntry :: map().
lookup(Path, undefined, Context) ->
    lookup_1(Path, Context);
lookup(Path, LocalPath, Context) ->
    case filestore_config:is_local_keep(Context) of
        true ->
            case filelib:is_regular(LocalPath) of
                true ->
                    % There is a local file, let z_file_locate use that.
                    undefined;
                false ->
                    % No local file, let the filestore lookup proceed.
                    % TODO: on success we might want to download the remote
                    % file to the local file system.
                    lookup_1(Path, Context)
            end;
        false ->
            lookup_1(Path, Context)
    end.

lookup_1(Path, Context) ->
    case m_filestore:lookup(Path, Context) of
        {ok, #{location := Location, service := Service} = Entry} ->
            case z_notifier:first(#filestore_credentials_revlookup{
                    service = Service, location = Location}, Context) of
                {ok, #filestore_credentials{credentials = #{allow_read := false}}} -> undefined;
                {ok, #filestore_credentials{} = Cred} -> lookup_cache(Entry, Cred, Context);
                undefined -> undefined
            end;
        {error, _} -> undefined
    end.

lookup_cache(#{location := Location} = Entry, Cred, Context) ->
    case filezcache:locate_monitor(Location) of
        {ok, {file, _Size, Filename}} -> {ok, {filename, Filename, Entry}};
        {ok, {pid, Pid}} -> {ok, {filezcache, Pid, Entry}};
        {error, enoent} -> load_cache_if_due(Entry, Cred, Context)
    end.

%% Cached copies remain usable during a remote outage. Only a cache miss needs
%% the cooldown check; the atomic claim below arbitrates concurrent retries.
load_cache_if_due(#{is_unrecoverable := true}, _Cred, _Context) ->
    undefined;
load_cache_if_due(#{retry_after := RetryAfter} = Entry, Cred, Context) ->
    case RetryAfter =:= undefined orelse RetryAfter =< calendar:universal_time() of
        true -> load_cache(Entry, Cred, Context);
        false -> undefined
    end.

load_cache(#{location := Location, size := Size, id := Id} = StoreEntry,
           #filestore_credentials{service = CredService, location = Location1, credentials = Cred},
           Context) when CredService =:= <<"s3">>; CredService =:= <<"webdav">>; CredService =:= <<"ftp">> ->
    ?LOG_DEBUG(#{
        text => <<"File store cache load">>,
        in => zotonic_mod_filestore,
        location => Location
    }),
    Ctx = z_context:prune_for_async(Context),
    StreamFun = fun(CachePid) ->
        z_context:logger_md(Ctx),
        Claim = case m_filestore:claim_download(Id, Ctx) of
            {ok, C} -> C;
            {error, _} -> exit(normal)
        end,
        Mod = filestore_request:filezmod(CredService),
        try Mod:stream(
            Cred,
            Location1,
            fun StreamCallback({error, FinalError}) when FinalError =:= enoent; FinalError =:= forbidden ->
                    ?LOG_ERROR(#{
                        text => <<"File store remote file has problems.">>,
                        in => zotonic_mod_filestore,
                        result => error,
                        reason => FinalError,
                        service => CredService,
                        remote => Location,
                        id => Id
                    }),
                    % Do not signal a backoff, as s3 has the strange behaviour
                    % of returning 'forbidden' on missing entries...
                    ok = m_filestore:complete_download(Id, Claim, {error, FinalError}, Ctx),
                    exit(normal);
                StreamCallback({error, Reason} = Error) ->
                    % Abnormal exit when receiving an error.
                    % This takes down the cache entry.
                    ?LOG_ERROR(#{
                        text => <<"File store error on cache load.">>,
                        in => zotonic_mod_filestore,
                        result => error,
                        reason => Reason,
                        service => CredService,
                        remote => Location,
                        id => Id
                    }),
                    ok = m_filestore:complete_download(Id, Claim, Error, Ctx),
                    update_backoff(fail, Ctx),
                    exit(Error);
                StreamCallback(stream_start) ->
                    nop;
                StreamCallback(T) when is_tuple(T) ->
                    nop;
                StreamCallback(B) when is_binary(B) ->
                    filezcache:append_stream(CachePid, B);
                StreamCallback(eof) ->
                    ok = m_filestore:complete_download(Id, Claim, ok, Ctx),
                    update_backoff(success, Ctx),
                    filezcache:finish_stream(CachePid);
                StreamCallback(Reason) when is_atom(Reason); is_integer(Reason) ->
                    % WebDAV delivers bare reasons/status codes; FTP and
                    % S3 deliver {error, Reason}. Use the same retry path.
                    StreamCallback({error, Reason})
            end)
        of
            {error, _} = StreamError ->
                ok = m_filestore:complete_download(Id, Claim, StreamError, Ctx),
                exit(StreamError);
            ok -> ok
        catch
            Class:Reason:Stack ->
                % Also cover transport exceptions and failures before the
                % first callback. A completed token makes this idempotent.
                _ = m_filestore:complete_download(Id, Claim, {error, Reason}, Ctx),
                erlang:raise(Class, Reason, Stack)
        end
    end,
    case filezcache:insert_stream(Location, Size, StreamFun, [monitor]) of
        {ok, Pid} ->
            {ok, {filezcache, Pid, StoreEntry}};
        {error, {already_started, Pid}} ->
            {ok, {filezcache, Pid, StoreEntry}}
    end;
load_cache(_, _, _) ->
    undefined.

%% @doc Try to put a file onto the remote server, testing the credentials.
-spec testcred(Context) -> ok | {error, Reason} when
    Context :: z:context(),
    Reason :: term().
testcred(Context) ->
    filestore_admin:testcred(Context).

queue_all(Context) ->
    ok = m_cafs:queue_all(Context),
    Max = z_db:q1("select count(*) from medium", Context),
    z_pivot_rsc:insert_task(?MODULE, task_queue_all, filestore_queue_all, [0, Max], Context).

queue_all_stop(Context) ->
    z_pivot_rsc:delete_task(?MODULE, task_queue_all, filestore_queue_all, Context).

task_queue_all(Offset, Max, Context) when Offset =< Max ->
    case z_db:qmap_props("
        select *
        from medium
        order by id asc
        limit $1
        offset $2",
        [ ?BATCH_SIZE, Offset ],
        [ {keys, binary} ],
        Context)
    of
        {ok, Media} ->
            ?LOG_INFO(#{
                text => <<"Ensuring files are queued for remote upload.">>,
                in => zotonic_mod_filestore,
                count => length(Media)
            }),
            lists:foreach(fun(M) ->
                            queue_medium(M, Context)
                          end,
                          Media),
            {delay, 0, [Offset+?BATCH_SIZE, Max]};
        {error, Reason} ->
            ?LOG_ERROR(#{
                text => <<"Error queueing files for remote upload.">>,
                in => zotonic_mod_filestore,
                result => error,
                reason => Reason
            }),
            {delay, 60, [Offset, Max]}
    end;
task_queue_all(_Offset, _Max, _Context) ->
    ok.


%% @doc Queue the medium entry and its preview for upload.
-spec queue_medium( z_media_identify:media_info(), z:context() ) -> ok | nop.
queue_medium(Medium, Context) ->
    Filename = maps:get(<<"filename">>, Medium, undefined),
    IsDeletable = maps:get(<<"is_deletable_file">>, Medium, undefined),
    Preview = maps:get(<<"preview_filename">>, Medium, undefined),
    PreviewDeletable = maps:get(<<"is_deletable_preview">>, Medium, undefined),
    Medium1 = maps:remove(<<"exif">>, Medium),
    % Queue the main medium record for upload.
    maybe_queue_file(<<"archive/">>, Filename, IsDeletable, Medium1, Context),
    % Queue the (optional) preview file.
    MediumPreview = #{
        <<"id">> => maps:get(<<"id">>, Medium, undefined)
    },
    maybe_queue_file(<<"archive/">>, Preview, PreviewDeletable, MediumPreview, Context).


maybe_queue_file(_Prefix, undefined, _IsStaticFile, _MediaInfo, _Context) ->
    nop;
maybe_queue_file(_Prefix, <<>>, _IsStaticFile, _MediaInfo, _Context) ->
    nop;
maybe_queue_file(_Prefix, _Path, false, _MediaInfo, _Context) ->
    nop;
maybe_queue_file(Prefix, Filename, true, MediaInfo, Context) ->
    FilenameBin = z_convert:to_binary(Filename),
    Path = case Prefix of
        <<"archive/">> ->
            case m_cafs:lookup(FilenameBin, Context) of
                {ok, Hash} -> m_cafs:path(Hash);
                {error, enoent} -> <<Prefix/binary, FilenameBin/binary>>
            end;
        _ -> <<Prefix/binary, FilenameBin/binary>>
    end,
    case m_filestore:queue(Path, MediaInfo, Context) of
        ok -> ok;
        {error, duplicate} -> ok
    end.


name(Context) ->
    z_utils:name_for_site(?MODULE, Context).

%%% ------------------------------------------------------------------------------------
%%% Supervisor callbacks
%%% ------------------------------------------------------------------------------------

start_link(Args) ->
    {context, Context} = proplists:lookup(context, Args),
    Name = name(Context),
    gen_server:start_link({local, Name}, ?MODULE, Args, []).

init(Args) ->
    {context, Context} = proplists:lookup(context, Args),
    z_context:ensure_logger_md(Context),
    {ok, #state{
        backoff = backoff:init(1, ?BATCH_SIZE - 1),
        context = Context,
        in_flight = 0
    }}.

handle_call(batch_size, _From, #state{ backoff = Backoff } = State) ->
    BatchSize = current_batch_size(Backoff),
    {reply, {ok, BatchSize}, State}.

handle_cast(next_batch, #state{ backoff = Backoff, context = Context } = State) ->
    BatchSize = current_batch_size(Backoff),
    % Isolate database/queue failures from the module process. A slow batch
    % must not overlap with the next tick for this site.
    case z_sidejob:start_site_unique(mod_filestore_next_batch,
        ?MODULE, next_batch, [BatchSize], Context)
    of
        {ok, _Pid} -> ok;
        {error, already_running} -> ok;
        {error, overload} -> ok
    end,
    {noreply, State};
handle_cast(success, #state{ backoff = Backoff } = State) ->
    {_, Backoff1} = backoff:succeed(Backoff),
    {noreply, State#state{ backoff = Backoff1 }};
handle_cast(fail, #state{ backoff = Backoff } = State) ->
    {_, Backoff1} = backoff:fail(Backoff),
    {noreply, State#state{ backoff = Backoff1 }}.


%%% ------------------------------------------------------------------------------------
%%% Support routines
%%% ------------------------------------------------------------------------------------

%% @doc Site-unique sidejob entry point. Leave queued work for the next tick
%% when foreground requests are using the database connections.
-spec next_batch(BatchSize, Context) -> ok | {error, busy} when
    BatchSize :: non_neg_integer(),
    Context :: z:context().
next_batch(BatchSize, Context) ->
    z_maintenance:run(filestore, fun() ->
        z_db:run_if_low_load(fun() -> next_batch_1(BatchSize, Context) end, Context)
    end, Context).

next_batch_1(BatchSize, Context) ->
    case filestore_config:is_upload_enabled(Context) of
        true ->
            ok = m_cafs:queue_uploads(Context),
            start_uploaders(m_filestore:fetch_queue(BatchSize, Context), Context);
        false ->
            ok
    end,
    start_downloaders(m_filestore:fetch_move_to_local(BatchSize, Context), Context),
    case filestore_config:delete_interval(Context) of
        <<"false">> ->
            ok;
        Interval ->
            start_deleters(m_filestore:fetch_deleted(Interval, BatchSize, Context), Context)
    end.

current_batch_size(Backoff) ->
    case z_sidejob:space() of
        N when N > 50 ->
            erlang:max(erlang:min(?BATCH_SIZE - backoff:get(Backoff), N - 50), 0);
        _ ->
            0
    end.

-spec start_uploaders({ok, [ m_filestore:queue_entry() ]} | {error, term()}, z:context()) -> ok.
start_uploaders({ok, Rs}, Context) ->
    lists:foreach(
        fun(QueueEntry) ->
            start_uploader(QueueEntry, Context)
        end,
        Rs);
start_uploaders({error, _}, _Context) ->
    % Ignore error, will be retried later
    ok.

start_uploader(#{ id := Id, path := Path, props := MediumInfo }, Context) ->
    Path1 = z_convert:to_binary(Path),
    PathLookup = m_filestore:lookup(Path1, Context),
    filestore_uploader:upload(Id, Path1, PathLookup, MediumInfo, Context).

-spec start_deleters( {ok, [ m_filestore:filestore_entry() ]} | {error, term()}, z:context() ) -> ok.
start_deleters({ok, Rs}, Context) ->
    lists:foreach(
        fun(FilestoreEntry) ->
            start_deleter(FilestoreEntry, Context)
        end,
        Rs);
start_deleters({error, _}, _Context) ->
    % Ignore errors, will be fixed on a later retry
    ok.

start_deleter(Entry, Context) ->
    case filestore_config:is_read_only(Context) of
        true -> ok;
        false -> start_deleter_writable(Entry, Context)
    end.

start_deleter_writable(#{
            id := Id,
            path := Path,
            service := Service,
            location := Location
        }, Context) ->
    case z_notifier:first(#filestore_credentials_revlookup{
            service = Service,
            location = Location
        }, Context)
    of
        {ok, #filestore_credentials{credentials = #{is_read_only := true}}} ->
            m_filestore:defer_delete(Id, read_only, Context);
        {ok, #filestore_credentials{credentials = #{allow_delete := false}}} ->
            m_filestore:defer_delete(Id, read_only, Context);
        {ok, #filestore_credentials{
                service = CredService,
                service_url = CredServiceUrl,
                location = Location1,
                credentials = Cred
        }} when CredService =:= <<"s3">>;
                CredService =:= <<"webdav">>;
                CredService =:= <<"ftp">> ->
            case filestore_request:is_matching_url(CredServiceUrl, Location1) of
                true ->
                    ?LOG_DEBUG(#{
                        text => <<"Queue delete">>,
                        in => zotonic_mod_filestore,
                        path => Path,
                        service => CredService,
                        location => Location1,
                        id => Id
                    }),
                    ContextAsync = z_context:prune_for_async(Context),
                    Mod = filestore_request:filezmod(CredService),
                    case m_filestore:claim_delete(Id, Context) of
                        true ->
                            Submit = fun(Job, Async) ->
                                Mod:queue_delete_id(Job, Cred, Location1,
                                    {?MODULE, delete_ready, [Id, Path, Async]})
                            end,
                            case filestore_request:queue(filestore_delete, Id, Submit, ContextAsync) of
                                {error, _} = Error -> delete_ready_1(Id, Path, ContextAsync, undefined, Error);
                                ok -> ok
                            end;
                        false -> ok % Cancelled before dispatch (e.g. identical CAFS reupload).
                    end;
                false ->
                    ?LOG_WARNING(#{
                        in => zotonic_mod_filestore,
                        text => <<"Not deleting remote file as it is not matching with service url - retaining for retry">>,
                        result => error,
                        reason => service_url_mismatch,
                        service => CredService,
                        service_url => CredServiceUrl,
                        location => Location1,
                        id => Id,
                        path => Path,
                        action => delete
                    }),
                    m_filestore:defer_delete(Id, service_url_mismatch, Context),
                    update_backoff(fail, Context)
            end;
        {ok, #filestore_credentials{ service = CredService }} ->
            ?LOG_DEBUG(#{
                text => <<"No credentials for queue delete -- service mismatch">>,
                in => zotonic_mod_filestore,
                service => Service,
                service_cred => CredService,
                location => Location,
                path => Path,
                id => Id
            }),
            m_filestore:defer_delete(Id, service_mismatch, Context);
        undefined ->
            ?LOG_DEBUG(#{
                text => <<"No credentials for queue delete.">>,
                in => zotonic_mod_filestore,
                service => Service,
                location => Location,
                path => Path,
                id => Id
            }),
            m_filestore:defer_delete(Id, no_credentials, Context)
    end.

%% Filez callbacks run in library workers, without the caller's logger metadata.
delete_ready(Id, Path, Context, Ref, Result) ->
    z_context:logger_md(Context),
    z_maintenance:callback(z_context:get(maintenance_ticket, Context), true,
        fun() -> delete_ready_1(Id, Path, Context, Ref, Result) end, Context).

delete_ready_1(Id, Path, Context, _Ref, ok) ->
    ?LOG_INFO(#{
        text => <<"Delete remote file done">>,
        in => zotonic_mod_filestore,
        result => ok,
        path => Path,
        action => delete
    }),
    update_backoff(success, Context),
    m_filestore:purge_deleted(Id, Context);
delete_ready_1(Id, Path, Context, _Ref, {error, Reason})
    when Reason =:= enoent; Reason =:= epath ->
    ?LOG_INFO(#{
        text => <<"Delete remote file was not found">>,
        in => zotonic_mod_filestore,
        result => error,
        reason => Reason,
        path => Path,
        action => delete
    }),
    m_filestore:purge_deleted(Id, Context);
delete_ready_1(Id, Path, Context, _Ref, {error, forbidden}) ->
    ?LOG_WARNING(#{
        text => <<"Delete remote file was forbidden - retaining for retry">>,
        in => zotonic_mod_filestore,
        path => Path,
        result => error,
        reason => forbidden,
        id => Id,
        action => delete
    }),
    m_filestore:defer_delete(Id, forbidden, Context),
    update_backoff(fail, Context);
delete_ready_1(Id, Path, Context, _Ref, {error, Reason}) ->
    ?LOG_ERROR(#{
        text => <<"Delete remote file failed, will retry">>,
        in => zotonic_mod_filestore,
        path => Path,
        result => error,
        reason => Reason,
        id => Id,
        action => delete
    }),
    m_filestore:defer_delete(Id, delete_failed, Context),
    update_backoff(fail, Context).


-spec start_downloaders( {ok, [ m_filestore:filestore_entry() ]} | {error, term()}, z:context() ) -> ok.
start_downloaders({ok, Rs}, Context) ->
    lists:foreach(
        fun(FilestoreEntry) ->
            start_downloader(FilestoreEntry, Context)
        end,
        Rs);
start_downloaders({error, _}, _Context) ->
    ok.

start_downloader(#{id := Id} = Entry, Context) ->
    case m_filestore:claim_download(Id, Context) of
        {ok, Claim} ->
            Ctx = z_context:set(filestore_download_claim, Claim, Context),
            start_downloader_claimed(Entry, Ctx);
        {error, _} -> ok
    end.

start_downloader_claimed(#{
            id := Id,
            path := Path,
            service := Service,
            location := Location
        }, Context) ->
    case z_notifier:first(#filestore_credentials_revlookup{service=Service, location=Location}, Context) of
        {ok, #filestore_credentials{credentials = #{allow_read := false}}} ->
            m_filestore:complete_download(Id, z_context:get(filestore_download_claim, Context),
                                          {error, forbidden}, Context);
        {ok, #filestore_credentials{service=CredService, location=Location1, credentials=Cred}}
            when CredService =:= <<"s3">>;
                 CredService =:= <<"webdav">>;
                 CredService =:= <<"ftp">> ->
            LocalPath = z_path:files_subdir(Path, Context),
            ok = z_filelib:ensure_dir(LocalPath),
            ?LOG_DEBUG(#{
                text => <<"Queue moved to local.">>,
                in => zotonic_mod_filestore,
                service => CredService,
                location => Location1,
                path => Path,
                local_path => LocalPath,
                id => Id
            }),
            case validate_download(Id, Path, LocalPath, Context) of
                ok ->
                    % File is present - no download needed;
                    ?LOG_DEBUG(#{
                        text => <<"Download remote file skipped, file already downloaded">>,
                        result => ok,
                        in => zotonic_mod_filestore,
                        local => LocalPath
                    }),
                    download_publish(Id, Path, LocalPath, LocalPath, Context);
                {error, _} ->
                    ContextAsync = z_context:prune_for_async(Context),
                    Mod = filestore_request:filezmod(CredService),
                    Submit = fun(Job, Async) ->
                        Mod:queue_stream_id(Job, Cred, Location1,
                            {?MODULE, download_stream, [Id, Path, LocalPath, Async]})
                    end,
                    case filestore_request:queue(filestore_download, Id, Submit, ContextAsync) of
                        {error, Reason} -> download_stream_1(Id, Path, LocalPath, ContextAsync, {error, Reason});
                        ok -> ok
                    end
            end;
        undefined ->
            ?LOG_DEBUG(#{
                text => <<"No credentials for downloader.">>,
                in => zotonic_mod_filestore,
                service => Service,
                location => Location,
                path => Path,
                id => Id
            })
    end.

%% Establish metadata even if the first callback is an error before stream_start.
download_stream(Id, Path, LocalPath, Context, Data) ->
    z_context:ensure_logger_md(Context),
    Final = case Data of eof -> true; {error, _} -> true; _ -> false end,
    z_maintenance:callback(z_context:get(maintenance_ticket, Context), Final,
        fun() -> download_stream_1(Id, Path, LocalPath, Context, Data) end, Context).


%% Each claim owns its temporary file. A stale callback must never publish over
%% a newer attempt, and a write failure aborts the backend's stream callback.
download_stream_1(Id, Path, LocalPath, Context, stream_start) ->
    case file:write_file(download_temp(LocalPath, Context), <<>>, [raw, binary]) of
        ok -> ok;
        {error, Reason} -> download_write_error(Id, Path, LocalPath, Reason, Context)
    end;
download_stream_1(Id, Path, LocalPath, Context, {content_type, _}) ->
    %% HTTP backends can start with a content-type callback instead of stream_start.
    download_stream_1(Id, Path, LocalPath, Context, <<>>);
download_stream_1(Id, Path, LocalPath, Context, Data) when is_binary(Data) ->
    case file:write_file(download_temp(LocalPath, Context), Data, [append, raw, binary]) of
        ok -> ok;
        {error, Reason} -> download_write_error(Id, Path, LocalPath, Reason, Context)
    end;
download_stream_1(Id, Path, LocalPath, Context, eof) ->
    Temp = download_temp(LocalPath, Context),
    case validate_download(Id, Path, Temp, Context) of
        ok -> download_publish(Id, Path, Temp, LocalPath, Context);
        {error, Reason} -> download_stream_1(Id, Path, LocalPath, Context, {error, Reason})
    end;
download_stream_1(Id, Path, LocalPath, Context, {error, Reason}) ->
    ?LOG_WARNING(#{
        text => <<"Download error on file stream; retained for retry">>,
        in => zotonic_mod_filestore, result => error, reason => Reason,
        local => LocalPath, id => Id, path => Path
    }),
    update_backoff(fail, Context),
    file:delete(download_temp(LocalPath, Context)),
    Claim = z_context:get(filestore_download_claim, Context),
    m_filestore:complete_download(Id, Claim, {error, Reason}, Context);
download_stream_1(_Id, _Path, _LocalPath, _Context, _Other) ->
    ok.

download_write_error(Id, Path, LocalPath, Reason, Context) ->
    download_stream_1(Id, Path, LocalPath, Context, {error, Reason}),
    error({download_write, Reason}).

%% Check legacy sizes too. CAFS additionally verifies its immutable content key.
validate_download(Id, Path, File, Context) ->
    Size = z_db:q1("select size from filestore where id=$1", [Id], Context),
    case file:read_file_info(File) of
        {ok, #file_info{type=regular, size=Size}} when is_integer(Size) ->
            case m_cafs:path_hash(Path) of
                undefined -> ok;
                Hash ->
                    case z_crypto:hex_sha2_file(File) of
                        {ok, Hash} -> ok;
                        {ok, _} -> {error, checksum_mismatch};
                        Error -> Error
                    end
            end;
        {ok, _} -> {error, size_mismatch};
        {error, _} = Error -> Error
    end.

download_publish(Id, Path, Temp, LocalPath, Context) ->
    #{download_token := Token} = Claim = z_context:get(filestore_download_claim, Context),
    Result = z_db:transaction(fun(Ctx) ->
        case z_db:q1("select download_token from filestore where id=$1
                and not is_deleted and not is_unrecoverable for update", [Id], Ctx) of
            Token ->
                case Temp =:= LocalPath orelse file:rename(Temp, LocalPath) of
                    true -> download_published(Id, Path, Claim, Ctx);
                    ok -> download_published(Id, Path, Claim, Ctx);
                    Error -> Error
                end;
            _ -> {error, stale_download}
        end
    end, Context),
    case Result of
        ok ->
            update_backoff(success, Context),
            filezcache:delete({z_context:site(Context), Path}),
            filestore_uploader:stale_file_entry(Path, Context);
        {error, Reason} -> download_stream_1(Id, Path, LocalPath, Context, {error, Reason});
        {rollback, Reason} -> download_stream_1(Id, Path, LocalPath, Context, {error, Reason})
    end.

download_published(Id, _Path, Claim, Context) ->
    ok = m_filestore:complete_download(Id, Claim, ok, Context),
    m_filestore:purge_move_to_local(Id, filestore_config:is_local_keep(Context), Context),
    ok.

download_temp(LocalPath, Context) ->
    #{download_token := Token} = z_context:get(filestore_download_claim, Context),
    <<(z_convert:to_binary(LocalPath))/binary, ".downloading-", Token/binary>>.
