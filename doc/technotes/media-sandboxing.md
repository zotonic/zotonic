# Sandboxing media processes

Media commands use `z_exec:run(Profile, Command, Options)`. Existing `run/1,2`
callers keep their existing behavior; backups and other server commands are not
assigned a media policy. Profiles are `file`, `imagemagick`, `imagemagick_pdf`,
`ffmpeg`, `ffmpeg_preview`, `ffprobe`, `exiftool`, `exiftool_strip`, and `xberg`.

`ffmpeg_preview` marks lightweight video thumbnails and audio artwork extraction
for the media runner's general worker pool. Full `ffmpeg` conversions use its
separate render pool. Both names use the same `ffmpeg` sandbox limits and
`exec_sandbox_profiles` grants; this distinction changes scheduling only.

MIME sniffing with `file --mime-type` runs locally without sandboxing or remote
routing, with a 10-second timeout and a 64 KiB output bound. Image inspection and
conversion still use sandboxed profiles. The generic `file` profile remains
sandboxed because its command string can contain arbitrary shell commands.

The profile-aware API runs a standalone native launcher before executing the
command. Configured command strings retain shell syntax, but the shell and all
its delegates run inside the sandbox. Profile permissions are explicit; neither
the command's working directory nor the input/output parent directories are
implicitly accessible. Use absolute paths for inputs, outputs and `cd`.

```erlang
z_exec:run(imagemagick, Command, #{
    read => [InputFile],
    write => [OutputFile],
    timeout => 120000
}).
```

`read` contains input files and any required assets. `write` contains regular
output files, never directories. Missing output files are exclusively created
before launch; existing symlinks and non-regular files are refused. This permits
writing the specified output without granting write access to neighboring files.
Tools must overwrite the output itself, rather than unlinking it or replacing it
by renaming another file. Existing outputs are not rolled back on failure; newly
created outputs are removed on failure. As with the existing media pipeline,
callers own validation and publication of successful output.

Each invocation gets a private scratch directory and a cleared environment, with
`PATH`, a fixed locale, and scratch-backed `HOME`, `TMPDIR`,
`MAGICK_TEMPORARY_PATH`, and `XDG_CACHE_HOME`. Additional inherited descriptors
are closed. Runtime libraries and application-specific configuration, font and
resource paths are readable. Executable permissions cover the shell, dynamic
loader and selected tools. The PDF profile adds Ghostscript. Paths are resolved
by the native launcher; missing explicit paths fail setup.

On Debian 12/13 and Ubuntu 24.04, allowing `/etc/fonts` alone is insufficient: its `conf.d`
entries link to rules in `/usr/share/fontconfig/conf.avail`. Both locations are
readable by the ImageMagick profiles, alongside `/usr/share/fonts`,
`/usr/local/share/fonts` and `/var/cache/fontconfig`. The PDF profile also allows
Ghostscript's `/var/lib/ghostscript/fonts` and `/usr/share/cups/fonts`, plus
`/var/lib/ghostscript/CMap` and `/usr/share/poppler/cMap`: the packaged
`Resource/CMap` directory and its entries use symlinks to these locations.
Directory read grants do not grant access to symlink targets outside that tree.
Verified with the native sandbox in Debian 12 (Ghostscript 10.00.0), Debian 13
(Ghostscript 10.05.1), and Ubuntu 24.04 (Ghostscript 10.02.1): without these
additional grants, font-rule and CMap reads fail and Helvetica matches DejaVu
Sans; with them, both reads succeed and Helvetica matches Nimbus Sans, as it
does outside the sandbox on the tested Debian installations.
User-installed fonts under the service account's home are not inherited; install
them system-wide or grant their directory explicitly with `exec_sandbox_profiles`.

On macOS, `/System/Library` already covers system fonts and downloaded Apple
font assets. The ImageMagick profiles also allow `/Library/Fonts` for fonts
installed for all users, plus Homebrew font configuration, shared font resources,
and read-only font caches under `/opt/homebrew` and `/usr/local`. Fontconfig can
write new caches in the job's private `XDG_CACHE_HOME`. The Apple Silicon runtime
already allows `/opt/homebrew/Cellar`, including Ghostscript's bundled fonts.
Fonts in `~/Library/Fonts` still require an explicit administrator read grant.

On Linux the helper reads each executable's ELF `PT_INTERP` entry and grants
execution to that exact loader. Library directories remain read-only, without
recursive execute grants. Custom scripts need an explicit execute grant for
their interpreter. These restrictions do not prevent an already compromised
process from running code within its permitted filesystem and network access.

Image previews are generated in a private directory alongside the destination
and atomically renamed into place after successful conversion. Concurrent
requests coordinate by destination path; partial outputs are never published.

## Linux

Build dependencies: a C compiler. On Linux, building the sandbox helper
additionally requires Linux headers with Landlock support and libseccomp 2.5+
development files (`libseccomp-dev` on Debian/Ubuntu).

The rebar compile hook attempts to build
`apps/zotonic_core/priv/bin/zotonic-sandbox`.

The development Docker image includes the Linux dependencies. Release builds
that include the helper must also include the resulting `priv` directory and
the runtime libseccomp library. The helper is **not setuid**.

Hex packages exclude the compiled helper and include its C source and Makefile,
allowing dependency compilation to build it for the consumer's OS and
architecture when supported.

The sandbox requires enabled Landlock ABI 3 or newer (upstream Linux 6.2+),
detected by syscall at execution time. ABI 1/2 are rejected because they cannot
restrict truncation. The launcher handles all filesystem rights through ABI 3,
plus device ioctl rights when ABI 5 is available. Unspecified rights in newer
ABIs are not claimed as protections. Seccomp independently blocks sockets,
networking through io_uring, process inspection/signalling APIs and
process-group/session changes. It is a denylist, not a general syscall allowlist
or a VM boundary. Resource-limit operations through `prlimit64` are permitted
only with PID zero (the calling process); explicit PID targets are denied,
including other processes owned by the Zotonic user.

Seccomp also denies `clone()` with `CLONE_NEWUSER`, preventing creation of a
user namespace with new capabilities while preserving ordinary fork/thread
creation. `clone3()` returns `ENOSYS` so libc can fall back to `clone()`.
The new mount APIs (`fsopen`, `fsconfig`, `fsmount`, `move_mount`, `open_tree`,
`mount_setattr`, and `fspick`) are denied because Landlock does not mediate
filesystem topology changes.

A supervisor keeps the decoder and delegates in a job process group. On normal
completion, failure, or cancellation, it kills that group with SIGKILL. The
Linux filter prevents delegates from moving into another group. If the Erlang
caller dies, a monitor asks the supervisor to cancel the job.

Wall-clock time, CPU time, address space, file size, open descriptors, stdout and
stderr are bounded. CPU/address-space/file-size limits apply per process/file;
they are not aggregate job limits. Use deployment-level cgroup memory/PID/CPU
limits and disk quotas for protection against aggregate resource exhaustion.
Inputs and outputs should be on a filesystem supported by Landlock. Validate
actual deployment mounts, especially host-shared filesystems in virtualized
container environments; never work around a denial by automatically rerunning
without the sandbox.

## macOS

The same helper uses Seatbelt's deprecated `sandbox_init` API with a generated
OS sandbox profile. This is unrelated to ImageMagick's `policy.xml`. File content
access and network access are restricted; file metadata and the root directory
are readable for dyld startup. System frameworks, the dyld cache and Homebrew
runtime resources are readable.

CPU, file-size, descriptor and output limits apply. There is no address-space
limit on macOS: `RLIMIT_AS` is not usable for this implementation. Seatbelt does
not prevent `setsid`/`setpgid`, so cleanup of descendants that deliberately detach
is **best effort**. This backend does not offer Linux's process-group guarantee.
Apple's API is deprecated; test each supported OS version. Already-sandboxed
parents may reject Seatbelt initialization; that error is propagated.

Windows and BSD backends are not implemented. Unsupported platforms log a NOTICE
and continue without OS isolation, retaining timeouts, bounded output and process-group
cleanup. Linux kernels without Landlock ABI 3 have the same fallback. The media runner
admin dashboard explicitly displays this state.
Cancellation sends SIGTERM, escalates to SIGKILL after one second, and bounds the
wait for exit notification. This also applies when no native sandbox supervisor
is available and the command ignores SIGTERM.

## Configuration and failures

The Zotonic application setting `exec_sandbox` defaults to `required`. The helper's
`--check` probe distinguishes unsupported OS/kernel support (exit 78) from installation
or policy errors. Missing helpers and other setup failures stop processing. Media-command
exit codes are never used to trigger an unrestricted retry.
`exec_sandbox = disabled` is an explicit administrator opt-out for the media
call sites. `z_exec:sandbox_status/0` probes actual policy enforcement, including
seccomp on Linux; it does not prove every installed tool's resource paths fit.

Additional trusted assets or custom executables can be supplied per profile:

```erlang
{exec_sandbox_profiles, #{
    imagemagick => #{read => ["/srv/media-assets/fonts"]},
    imagemagick_pdf => #{read => ["/srv/media-assets/fonts"]},
    ffmpeg => #{execute => ["/opt/media/bin/ffmpeg"]}
}}.
```

These grants are additive, and the profiles are independent. A custom binary's
libraries/configuration may need additional read grants. Avoid granting an entire
site directory, `/etc`, `/tmp`, or the media archive. `read`, `write`, `cd` and
resource limits are server-side API options, not user-supplied request options.

**The root-maintained ImageMagick policy is never changed.** If it disables PDF
or a delegate, the operation still fails. Administrators retain control over
accepted formats and ImageMagick resource limits. Sandbox permissions do not
override that policy. Error tuples preserve bounded stdout and stderr separately.

## Verification

On Linux, test the launcher's seccomp rules independently of outer container
filters and kernel capability checks (requires libseccomp development headers):

```sh
cc -std=c11 -Wall -Wextra -Werror -o /tmp/zotonic-sandbox-seccomp-test \
    apps/zotonic_core/test/sandbox_seccomp_test.c -lseccomp
/tmp/zotonic-sandbox-seccomp-test
```

This test includes the actual launcher policy and first installs a baseline
filter returning `EUCLEAN` for the tested calls. After verifying that baseline,
it installs the production filter and requires `EPERM` for user namespace and
mount calls, `ENOSYS` for `clone3`, and unchanged `EUCLEAN` for ordinary `clone`.
The newest matching `ERRNO` action supplies the error, so outer denials cannot
hide a missing production rule. No namespaces or mounts are created. CI runs
this test as an unprivileged user under its normal container policy.

Build with `./rebar3 compile`. For integration tests, install ImageMagick,
Ghostscript, FFmpeg and `file`, then run from the repository root as a non-root
user on a host that permits sandbox initialization:

```sh
cc -Wall -Wextra -Werror -pthread -o /tmp/zotonic-sandbox-probe \
    apps/zotonic_core/test/sandbox_probe.c
# Linux only: install a deliberately ungranted executable in a readable tree.
if [ "$(uname -s)" = Linux ]; then
    sudo install -m 755 /tmp/zotonic-sandbox-probe /usr/lib/zotonic-sandbox-denied-probe
fi
erlc -o /tmp apps/zotonic_core/test/z_exec_tests.erl
ZOTONIC_SANDBOX_TESTS=1 ZOTONIC_SANDBOX_PROBE=/tmp/zotonic-sandbox-probe \
    ZOTONIC_SANDBOX_DENIED_EXEC=/usr/lib/zotonic-sandbox-denied-probe \
    erl -noshell -pa _build/default/lib/*/ebin /tmp \
    -eval 'case eunit:test(z_exec_tests, [verbose]) of ok -> halt(0); _ -> halt(1) end.'
# After testing on Linux:
if [ "$(uname -s)" = Linux ]; then
    sudo rm /usr/lib/zotonic-sandbox-denied-probe
fi
```

Opting in makes unavailable enforcement a test failure, not a skip. Tests cover
file/network denials, executable restrictions, environment clearing, quoted
filenames, output limits, cancellation, output cleanup, symlink rejection,
image conversion, FFmpeg conversion/probing and Ghostscript rendering. The PDF
delegate is tested directly so that tests need not modify or bypass the
administrator's ImageMagick policy. Linux additionally tests descendant
process-group escape denial, user namespace and mount API denials, and ordinary
fork/thread creation, including in descendants.

## Metadata privacy

`exiftool` reads PDF metadata with probe limits and a 1 MiB output limit.
`exiftool_strip` writes a new JPEG, PNG or GIF using a 60-second default timeout,
image resource limits and a 1 GiB file ceiling. The client verifies compressed
image data and rendering information before archiving the result. PDF stripping
is not supported. An enabled stripping policy rejects supported-image uploads if
no capable processor is available or verification fails.

Both profiles grant Perl libraries and only specific executables. Homebrew's
ExifTool wrapper, libexec script and declared interpreter are supported without
making the Cellar executable recursively. Custom installations may need explicit
read/execute grants for both profiles. ExifTool config loading is disabled.

Run the opt-in native tests with `ZOTONIC_EXIFTOOL_TESTS=1` and ExifTool installed:
`z_media_exiftool_tests` and `z_media_strip_check_tests`. The latter also exercises
runner upload/output transport with all three image formats. These tests require
a host that permits Zotonic's native sandbox to initialize.

## Document text extraction

The `xberg` profile runs the optional Xberg CLI for `mod_media_text`. It grants
execution to Xberg and reads to adjacent native libraries, retains the first
128 KiB of stdout (normalized and limited to 30 KiB before storage), and waits for command completion. Stderr overflow and nonzero
exits remain errors. On Linux, only this profile permits anonymous `AF_UNIX`
socket pairs for the CLI runtime's signal handler. Creating network sockets,
connecting to host Unix sockets and passing descriptors remain denied.
See [installation and behavior](../guides/media-text.md)
for macOS, Linux, BSD, service PATH and media-runner instructions.
