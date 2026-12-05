#!/bin/sh
# Install the tested, self-contained Linux CLI. Keep this release and its
# checksums together; never substitute an unchecked latest-release download.
set -eu

version=1.5.4
prefix=${1:-/usr/local}
test "$(uname -s)" = Linux || { echo 'Xberg installer requires Linux.' >&2; exit 1; }
case "$(uname -m)" in
    x86_64|amd64)
        target=x86_64-unknown-linux-musl
        checksum=335debcd01336e38ed1ec2ca7b79d8b2e409924431d4374b4f8b4c33b9d511c7
        ;;
    aarch64|arm64)
        target=aarch64-unknown-linux-musl
        checksum=1d23780fc29210d7c9dba32b8a281add52b3e8e5e741d2e5854baf54a95a750f
        ;;
    *) echo 'Xberg installer supports Linux amd64 and arm64 only.' >&2; exit 1 ;;
esac

work_dir=$(mktemp -d)
trap 'rm -rf "$work_dir"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
archive=xberg-cli-binstall-$target
curl --fail --location --retry 3 \
    "https://github.com/xberg-io/xberg/releases/download/v$version/$archive.tar.gz" \
    --output "$work_dir/archive.tar.gz"
printf '%s  %s\n' "$checksum" "$work_dir/archive.tar.gz" | sha256sum --check --status
tar -xzf "$work_dir/archive.tar.gz" -C "$work_dir"
test -x "$work_dir/$archive/xberg"
mkdir -p "$prefix/bin" "$prefix/lib/xberg/$version"
prefix=$(cd "$prefix" && pwd)
# Preserve the bundled license/third-party notices alongside the executable.
cp -R "$work_dir/$archive/." "$prefix/lib/xberg/$version/"
ln -sfn "$prefix/lib/xberg/$version/xberg" "$prefix/bin/xberg"
"$prefix/bin/xberg" --version
