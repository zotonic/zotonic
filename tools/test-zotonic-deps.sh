#!/bin/sh
# Offline integration tests. Run from the checkout with tools/test-zotonic-deps.sh.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
rebar=${REBAR:-"$root/rebar3"}
tmp=$(mktemp -d "${TMPDIR:-/tmp}/zotonic-deps.XXXXXXXX")
trap 'rm -rf "$tmp"' EXIT
cd "$tmp"
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 GIT_ALLOW_PROTOCOL=file
unset ZOTONIC_APPS ZOTONIC_SKIP_GIT_DEPS

app() {
    mkdir -p "$1/src"
    echo "{application,$2,[{description,\"fixture\"},{vsn,\"1\"},{modules,[]},
        {applications,[kernel,stdlib${3-}]}]}." > "$1/src/$2.app.src"
}

repo() {
    git -C "$1" init -q -b main
    git -C "$1" add .
    git -C "$1" -c user.name=test -c user.email=test@example.org commit -qm initial
}

expect_failure() {
    message=$1
    shift
    if "$@" > output 2>&1 || ! grep -Fq "$message" output; then
        cat output
        echo "Expected failure containing $message" >&2
        exit 1
    fi
    test -z "$(find apps_user -name '.zotonic-deps-*' -print)"
}

mkdir tools
cp "$root/tools/zotonic-deps.escript" tools/
cp "$root/rebar.config" "$root/rebar.config.script" .
deps=./tools/zotonic-deps.escript
app apps/zotonic_core zotonic_core
mkdir apps/zotonic_core/include
echo '-define(VALUE, ok).' > apps/zotonic_core/include/zotonic.hrl
app apps_user/sites/apps/site site ,zotonic_core
site=apps_user/sites/apps/site/rebar.config
app repos/addon addon ,zotonic_core
app repos/shared shared ,zotonic_core
cat > repos/shared/src/shared.erl <<'ERL'
-module(shared).
-include_lib("zotonic_core/include/zotonic.hrl").
-export([run/0]).
run() -> ?VALUE.
ERL
repo repos/shared
git -C repos/shared tag v1
git -C repos/shared -c user.name=test -c user.email=test@example.org commit -qm later --allow-empty
shared="{shared,{git,\"file://$tmp/repos/shared\",{tag,\"v1\"}}}"
addon="{addon,{git,\"file://$tmp/repos/addon\",{branch,\"main\"}}}"
echo "{deps,[$shared]}." > repos/addon/rebar.config
repo repos/addon
echo "{deps,[$addon]}." > "$site"

# Prove discovery happens before dependency compilation, even on a clean build.
ZOTONIC_APPS=none "$rebar" as test compile
test ! -e apps_user/addon
# Reproduce the original failure separately and exercise migration from _build.
mkdir migration
cp -R apps apps_user tools rebar.config rebar.config.script migration/
(
    cd migration
    export ZOTONIC_SKIP_GIT_DEPS=1
    expect_failure 'zotonic.hrl' "$rebar" compile
    test ! -e apps_user/addon
    grep -q shared rebar.lock
    unset ZOTONIC_SKIP_GIT_DEPS
    "$rebar" compile
    test -d apps_user/shared/.git
    if grep -q shared rebar.lock; then exit 1; fi
)
"$rebar" compile
test -f _build/default/lib/shared/ebin/shared.beam
test -d apps_user/addon/.git
test -d apps_user/shared/.git
test "$(git -C apps_user/shared rev-parse HEAD)" = "$(git -C repos/shared rev-parse v1)"
if grep -q shared rebar.lock; then exit 1; fi
mv repos offline
echo dirty > apps_user/addon/local
"$rebar" clean
"$rebar" compile
test "$(cat apps_user/addon/local)" = dirty
mv offline repos

# Overrides may be symlinks or have a different directory name.
mv apps_user/shared local
ln -s ../local apps_user/renamed
echo "{deps,[$shared,{zotonic_core,{git,\"missing\"}},{hex_dep,\"1.0.0\"}]}." > "$site"
"$deps"
test ! -e apps_user/shared

# A cyclic graph with a shared dependency, a pinned commit and an umbrella.
app repos/bundle/apps/left left
app repos/bundle/apps/right right
app repos/leaf leaf
left="{left,{git,\"file://$tmp/repos/bundle\"}}"
echo "{deps,[$left]}." > repos/leaf/rebar.config
repo repos/leaf
sha=$(git -C repos/leaf rev-parse HEAD)
git -C repos/leaf -c user.name=test -c user.email=test@example.org commit -qm later --allow-empty
leaf="{leaf,{git,\"file://$tmp/repos/leaf\",{ref,\"$sha\"}}}"
echo "{deps,[$leaf]}." > repos/bundle/apps/left/rebar.config
echo "{deps,[$leaf]}." > repos/bundle/apps/right/rebar.config
repo repos/bundle
echo "{deps,[$left]}." > "$site"
"$deps"
test -f apps_user/left/apps/right/src/right.app.src
test "$(git -C apps_user/leaf rev-parse HEAD)" = "$sha"

# Fail before publishing anything, including a parent of a conflicting dep.
app repos/parent parent
app repos/child child
repo repos/child
echo "{deps,[{child,{git,\"file://$tmp/repos/child\",{branch,\"main\"}}}]}." > repos/parent/rebar.config
repo repos/parent
echo "{deps,[{child,{git,\"file://$tmp/repos/child\",{tag,\"v2\"}}},
    {parent,{git,\"file://$tmp/repos/parent\"}}]}." > "$site"
expect_failure 'Conflicting Git dependencies for child' "$deps"
grep -q 'parent/rebar.config' output
grep -q "$site" output
test ! -e apps_user/parent
test ! -e apps_user/child
echo '{deps,[{bad,{git,"one"}},{bad,{git,"two"}}]}.' > "$site"
expect_failure 'Conflicting Git dependencies for bad' "$deps"
echo "{deps,[{bad,{git,\"file://$tmp/repos/child\"}}]}." > "$site"
expect_failure 'does not provide bad' "$deps"
echo '{deps,[{bad,{git,"missing"}}]}.' > "$site"
expect_failure 'git exited' "$deps"
test ! -e apps_user/bad
ln -s missing apps_user/bad
expect_failure 'Refusing to overwrite' "$rebar" compile
test -L apps_user/bad
# Extra application roots participate, while clones always go to apps_user.
echo '{deps,[]}.' > "$site"
app extra/example example
git -C repos/child branch feature
echo "{deps,[{child,{git,\"file://$tmp/repos/child\",{ref,\"feature\"}}}]}." > extra/example/rebar.config
ZOTONIC_APPS=extra "$rebar" compile
test -f _build/default/lib/child/ebin/child.app
echo 'zotonic-deps tests passed'
