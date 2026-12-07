---
keywords:
  - how_to_guide
  - backend_developer
  - media_management
  - pivot_index
module: mod_media_text
---

# Index text from uploaded documents, text and JSON files

Enable **Document text** (`mod_media_text`) on the content site. Its application
is `zotonic_mod_media_text`, in `apps/zotonic_mod_media_text`. For PDF and Office
extraction, install the **Xberg CLI**
on the machine executing media jobs: either the Zotonic host or every eligible
[media runner](mediarunner.md). No Xberg HTTP server is needed.

The module supports PDF, DOC/DOCX, XLS/XLSX, PPT/PPTX and OpenDocument
ODT/ODS/ODP MIME types, plus `text/*`, `application/json`, `application/*+json`
and `application/x-ndjson`. Text and JSON are handled directly in Erlang and do
not require Xberg or a media runner. OCR is disabled: image-only scanned pages do not become
searchable. Password-protected and malformed documents can fail extraction.

## Behavior and limits

After a media insert or file replacement, extraction runs in the persistent task
queue. Uploads do not wait for Xberg. The job retrieves files through Zotonic's
storage abstraction, including remote filestore, and checks the medium's filename,
digest, creation time and MIME before saving. Replaced/deleted files cannot receive
an earlier job's result. Transient failures are retried twice, after five and ten
minutes; final failures are logged and leave the upload usable.

`medium.media_text` holds plain, untrusted UTF-8 text: at most **30 KiB (30,720
bytes)**, ending on a complete Unicode character. Runs of ASCII or Unicode whitespace
are collapsed to a single space before this stored-text limit is applied. Upload-supplied values of this
property are discarded. `pivot/_block_text.tpl` escapes and includes it in weighted
block C, after page-block content. Successful extraction schedules repivoting.
The existing pivoter additionally limits each weighted block to 30,000 characters,
so page blocks retain priority and only the remaining space is used for document
text. Not every stored character necessarily reaches the index.

For PDF and Office files, the `xberg` sandbox profile retains only the first 128 KiB of stdout, discards later
stdout, and waits for successful exit. This bounds retained text, **not the number
of pages parsed**. Xberg may still read the entire document. Errors after the text
limit are not treated as success. The profile defaults to 60 seconds wall time,
60 seconds CPU time, 2 GiB address space on Linux and 1 MiB per output file.
The retained stdout is normalized and then limited to 30 KiB for storage.
Stderr is separately limited to 128 KiB. No OCR, layout models, configuration
discovery, image extraction or persistent extraction cache are enabled.

Existing uploads are not automatically backfilled. To process them, open
**System → Maintenance → Media → Document text** and click **Extract document text**.
This requires configuration-maintenance permission and a writable admin session.
The persistent task scans existing supported document, text and JSON media in batches of 100 and queues
the usual extraction jobs. It also refreshes previously extracted text. New
uploads continue through the normal upload hook. Follow queued work on the
**Status** page. Clicking again starts a new pass over the existing media.

To queue a single resource from an authorized site shell:

```erlang
m_media_text:reindex(ResourceId, Context).
```

This checks edit permission. Queue selected existing resources in bounded batches;
there is no need to re-upload their files. Reindex after upgrading Xberg if desired.

## Text and JSON without Xberg

The native reader reads at most **128 KiB** from the local file, converts the
prefix and stores at most **30 KiB** of UTF-8 text. Remote filestore retrieval
can still materialize the complete file before this bounded read. No executable
is started, and the same task retries, stale-file checks and pivot priority apply.

UTF-8 is the default. UTF-8, UTF-16LE/BE and UTF-32LE/BE byte-order marks are
recognized and removed. Invalid code units become spaces;
an incomplete final unit is discarded. Other legacy encodings are not detected.
MIME charset parameters and HTML/XML declarations do not override this policy.

For `text/html` and `text/xml`, Zotonic's parser removes markup, comments, scripts
and styles, retaining text and decoding character references. It does not fetch
external entities or resources. Parsing is limited to the input prefix, so a
large comment or markup section can leave little or no indexable text.

Other `text/*` files are retained as source text, including Markdown, CSV and RTF.
There is no native RTF conversion. JSON and NDJSON likewise retain source keys,
values, punctuation and escapes: the reader does not parse, validate, pretty-print
or unescape JSON. A truncated or malformed JSON document can still contribute
searchable source text. Medium MIME values are expected to be canonical lowercase
types without parameters, as for the existing document allow-list.

## Choose and verify a release

Xberg is the renamed continuation of Kreuzberg. This integration was exercised
with **Xberg 1.5.4**, including its CLI flags, on macOS ARM64. Pin a release and
verify the archive's SHA-256 against its asset digest on the
[official releases page](https://github.com/xberg-io/xberg/releases).
Do not substitute an old `kreuzberg` executable: its CLI and runtime dependencies
can differ. The current source is MIT-licensed; preserve the archive's license
and third-party notices when distributing it.

Use the official [installation guide](https://docs.xberg.io/getting-started/installation/)
and [platform matrix](https://docs.xberg.io/concepts/platform-support/) to select
an archive for the host OS and architecture. Not every release necessarily ships
every asset. The 1.5.4 macOS archive includes shared libraries alongside `xberg`:
keep them together. Later releases may have different dependencies.

## macOS

With Homebrew:

```sh
brew install xberg-io/tap/xberg
xberg --version
```

For a pinned release, download `xberg-cli-aarch64-apple-darwin.tar.gz` on Apple
Silicon, or `xberg-cli-x86_64-apple-darwin.tar.gz` on Intel, from that release's
assets. Verify with `shasum -a 256 ARCHIVE`, extract the complete archive to a
versioned, administrator-owned directory, and place a symlink to its `xberg`
executable in `/usr/local/bin` (or add that directory to Zotonic's service PATH).
Do not copy only the executable and leave the adjacent libraries behind.

For example, after extracting the ARM64 archive into the current directory:

```sh
sudo mkdir -p /usr/local/lib/xberg
sudo cp -R xberg-cli-aarch64-apple-darwin /usr/local/lib/xberg/1.5.4
sudo ln -sfn /usr/local/lib/xberg/1.5.4/xberg /usr/local/bin/xberg
/usr/local/bin/xberg --version
```

The sandbox resolves executable symlinks and grants read access to adjacent
`*.dylib`/`*.so*` files. The tested macOS build requires `libheif.1.dylib`,
`libde265.0.dylib` and `libaom.3.dylib` even for PDF/Office extraction. Standard
macOS framework grants already exist. Seatbelt requires the Zotonic process to
be allowed to initialize a sandbox; an already sandboxed launcher can prevent
this. macOS does not enforce the profile's address-space limit.

## Linux: Ubuntu and Debian

The development Docker image, media runner image and cloud-init provisioning
install Xberg automatically using `docker/install-xberg.sh`. CI uses the same
installer and enables the PDF/Office sandbox tests. It pins version 1.5.4 and
verifies architecture-specific SHA-256 checksums for amd64 and arm64. To install
that same release manually from a Zotonic checkout:

```sh
sudo sh docker/install-xberg.sh
```

The optional first argument selects a different installation prefix; its `bin`
directory must be on the service PATH. Release upgrades must update both pinned
checksums in the installer. Media runner builds require a Zotonic revision that
includes this script and the Xberg profile.

Prefer an official standalone CLI archive; Java, LibreOffice and a Python
virtual environment are not required for this integration. On Debian/Ubuntu:

```sh
sudo apt-get update
sudo apt-get install ca-certificates curl tar build-essential libseccomp-dev linux-libc-dev
uname -m
```

Choose `x86_64-unknown-linux-musl` for amd64 or
`aarch64-unknown-linux-musl` for arm64. The official `xberg-cli-binstall-<target>`
assets are intended for a self-contained executable; other release archives can
contain additional runtime libraries which must stay beside the executable.
For glibc archives, check the release's minimum libc version before deployment.

An example download for amd64, pinned to the tested CLI version:

```sh
curl -fLO https://github.com/xberg-io/xberg/releases/download/v1.5.4/xberg-cli-binstall-x86_64-unknown-linux-musl.tar.gz
sha256sum xberg-cli-binstall-x86_64-unknown-linux-musl.tar.gz
# Compare with the official release asset digest before extracting/installing.
tar -xzf xberg-cli-binstall-x86_64-unknown-linux-musl.tar.gz
sudo mkdir -p /usr/local/lib/xberg
sudo cp -R xberg-cli-binstall-x86_64-unknown-linux-musl /usr/local/lib/xberg/1.5.4
sudo ln -sfn /usr/local/lib/xberg/1.5.4/xberg /usr/local/bin/xberg
/usr/local/bin/xberg --version
```

For arm64, substitute `aarch64` for `x86_64` throughout. Check the actual archive
directory name with `tar -tzf` if a release changes its packaging. Build Zotonic
with `make` so its native sandbox helper is compiled against libseccomp.

The media sandbox requires **Landlock ABI 3+** (normally Linux 6.2+) and
libseccomp 2.5+. Ubuntu 24.04's standard kernel is suitable; on Ubuntu 22.04 use
a suitable HWE kernel. Debian 12's standard 6.1 kernel is too old for this
requirement: use a suitable backports kernel or Debian 13. Kernel security
configuration and outer container policies can still disable Landlock. Check
actual enforcement, not just the distribution version.

The Xberg profile permits private Unix socket pairs needed by its signal handler;
network and host Unix-socket connections remain blocked. Deploy the updated native
helper together with the Erlang profile (`make` rebuilds it).

## BSD

Upstream's published binary matrix does not list a native BSD CLI build, and
Zotonic currently has **no BSD media-sandbox backend**. Do not install a Linux
archive as if it were a native BSD executable or assume `exec_sandbox=required`
provides isolation there: unsupported systems log a notice and execute without
OS sandboxing.

The recommended installation for a BSD-hosted Zotonic site is a **Linux media
runner**, on a separate host or Linux VM. Install Xberg and the sandbox dependencies
on that runner using the Linux instructions above, deploy the updated runner/core,
and configure the BSD site's media runner connection. Keep
`media_runner_local_fallback` false. The BSD site does not need Xberg installed.

For an experimental native FreeBSD source build, install a current Rust toolchain,
C/C++ build tools and pkg-config, then build only the non-ML CLI features. For
example, after `pkg install rust pkgconf cmake gmake` and verifying that Rust meets
the pinned release's minimum supported version:

```sh
cargo install xberg-cli --version 1.5.4 --locked --no-default-features \
  --features formats-no-heic,analysis,core-cli,ocr-surface
```

This is an **unverified source-build route**, not a supported BSD deployment
recipe; transitive dependencies can require porting. It avoids optional ONNX,
Tesseract and HEIC engines. Verify that every integration flag is available with
`xberg extract --help`. Install the result from Cargo's bin directory into an
administrator-owned directory on the service PATH. Other BSDs need their own
build validation. If using a native build, provide separate OS isolation such as
an appropriately restricted FreeBSD jail; Zotonic does not create that jail.

## Service environment and media runners

Ensure `xberg` is on the **service process's PATH**, not just the administrator's
interactive PATH. Restart Zotonic/the runner after changing service environment
or replacing executables. On systemd use a service override with an explicit
PATH including `/usr/local/bin`; on launchd configure the service environment.
Keep binaries, shared libraries and their directories non-writable by uploaders.

Both ends must use the updated Zotonic core. Runners advertise
`xberg.available` and `xberg.text_version = 1`; older or missing-capability runners
are excluded from Xberg jobs. Xberg jobs use the runner's general worker pool.
The media-text module is enabled on the content site, not required on the runner.

Additional administrator-controlled paths can be configured when packaging puts
libraries outside standard locations:

```erlang
{exec_sandbox_profiles, #{
    xberg => #{read => ["/opt/xberg/lib"], execute => ["/opt/xberg/bin/xberg"]}
}}.
```

The executable must still be found on PATH. Do not grant the media archive,
home directories or broad writable trees. Native-library read grants do not
implicitly grant execution of other tools.

## Admin availability checks

The admin Status page lists Xberg availability and versions for the local host
and each media runner. With `mod_media_text` enabled, the dashboard loads an
asynchronous warning if local Xberg cannot start, no reachable configured runner
advertises compatible Xberg support, or the runner configuration is invalid.
The warning also reports available local fallback when enabled. Text and JSON
extraction do not need Xberg. These checks probe executable versions and runner
capabilities; they do not establish that sandboxed extraction succeeds.

## Verify and troubleshoot

First run the CLI as the service user:

```sh
xberg extract --no-config-discovery --ocr false --no-cache true \
  --extract-images false --quality false --max-threads 2 \
  --content-format plain --format text /absolute/path/document.pdf
```

Then use Zotonic's shell to verify enforcement and a real sandbox invocation:

```erlang
z_exec:sandbox_status().
z_exec:run_local(xberg,
    "xberg extract --no-config-discovery --ocr false --no-cache true --extract-images false --quality false --max-threads 2 --content-format plain --format text /absolute/path/document.pdf",
    #{read => ["/absolute/path/document.pdf"]}).
```

Use `z_filelib:os_filename/1` when constructing commands with filenames containing
spaces or shell metacharacters. Layout detection is off by default, and
`--no-config-discovery` keeps project/user configuration from enabling it. Do not
add `--layout false`: lean Linux and BSD builds omit the layout CLI option.
A successful `--version` alone does not establish
sandbox compatibility. Test PDF, DOCX, XLSX and PPTX fixtures on each deployment.
Missing library permissions fail startup; missing input permissions fail reads.
`{error, timeout}` and `{error, output_limit}` indicate time or stderr limits.
Do not use Xberg's `--output`: it rejects the sandbox's pre-created files; the
integration reads stdout directly.

See [media sandboxing](../technotes/media-sandboxing.md) for platform limitations
and aggregate resource controls. The 30 KiB text limit is not a memory quota for
the parser, and per-process CPU/memory limits do not bound a whole worker pool.
