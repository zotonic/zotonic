# Releasing Zotonic

A release is prepared and committed **before** its Git tag is created. Hex
packages must be published from a clean checkout of that exact tag.

Run the commands below from the repository root. Replace the example version
`1.2.3` with the release version; prereleases such as `1.2.3-rc.1` are supported.
The tag must match `VERSION` exactly, without an extra `v` prefix.

## 1. Choose where to publish

For local publishing, follow all the steps below, including the local Hex setup.
For GitHub Actions, use the alternative in step 6.

**Choose one publisher for each release.** Publishing a GitHub release
automatically triggers the [Publish workflow](../.github/workflows/publish.yml).
If publishing from your computer, disable that workflow in GitHub Actions before
publishing the GitHub release, and keep it disabled until the release is published.
Otherwise GitHub will try to publish the same packages again. Pushing a tag alone
does not trigger this workflow.

## 2. Set up local Hex publishing once

Use a Hex account that owns, or is authorized to publish, the Zotonic packages.
Install the project's build prerequisites, including Erlang/OTP, GNU Make,
PostgreSQL and the external tools required by the tests. See the
[project README](../README.md) and the
[test workflow](../.github/workflows/test.yml) for the CI environment.

Add the Hex plugin to `~/.config/rebar3/rebar.config`:

```erlang
{plugins, [rebar3_hex]}.
```

Create the directory and file if needed. If a `plugins` entry already exists,
add `rebar3_hex` to its list instead of overwriting your configuration. Then run:

```sh
./rebar3 plugins upgrade rebar3_hex
./rebar3 plugins list
```

Create a dedicated publishing key on the
[Hex keys dashboard](https://hex.pm/dashboard/keys). Give it `api:read` and
`publish` permissions, or use individual `publish:PACKAGE` permissions for each
package in this release. The account must have publishing rights for every
package; the key cannot grant additional rights. The broader `api:write`
permission suggested by the script's missing-key message is not necessary.

Key creation requires two-factor authentication. Publishing with the generated
key through `HEX_API_KEY` does not require a one-time code for each upload.
See [Hex key permissions](https://hex.pm/docs/keys).

### Store the key in macOS Keychain

In **Keychain Access**, add a password item to the **login** keychain:

- **Keychain Item Name:** `zotonic-hex-release`
- **Account Name:** your macOS username, as printed by `whoami`
- **Password:** the generated Hex API key

Enter the key in Keychain Access rather than a shell command, so it does not
enter shell history. Step 6 retrieves it when needed. Keychain may ask you to
authorize access.

On other systems, retrieve the key from your password manager into
`HEX_API_KEY` for the publishing process. Do not commit the key or put it in a
shell startup file.

## 3. Prepare the release commit

Start on the branch that will contain the release, with the intended changes
reviewed and committed. Check for local changes:

```sh
git status --short
```

Write or update the release notes in `doc/release-notes/`, following the existing
format. Include changes, compatibility requirements and any upgrade steps.

Set the release version:

```sh
release/prepare-release.sh 1.2.3
git diff --cached
```

The preparation script updates and stages `VERSION` and
`apps/zotonic_core/include/zotonic_release.hrl`. It does not create a commit,
tag, GitHub release, or Hex release. Stage the release notes explicitly, review
all staged changes, and commit them:

```sh
git add doc/release-notes/1.2.3.md
git diff --cached
git commit -m "Prepare release 1.2.3"
```

## 4. Validate the release commit

With PostgreSQL configured for your local test environment, run:

```sh
make
bin/zotonic connectdb
bin/zotonic runtests
make xref
```

Run tests as a regular user, not root. The local publish script compiles packages
but does **not** run the test suite or XRef for you.

Push the release commit to its branch and wait for the applicable GitHub checks
to pass. The test workflow runs on pushes to `master` and pull requests targeting
`master`; a tag push alone does not run that workflow. If validation requires
fixes, commit and validate those fixes before tagging.

Check `git status --short` again. Resolve any changes before proceeding, including
any `rebar.lock` changes caused by build tools. Review them instead of committing
or discarding them blindly. The publishing script rejects tracked changes and
untracked files.

## 5. Tag the validated commit

Ensure `HEAD` is the release commit, then create and push its tag:

```sh
git tag -a 1.2.3 -m "Zotonic 1.2.3"
git push origin 1.2.3
```

If publishing from a different checkout, check out the tag there first:

```sh
git fetch origin --tags
git switch --detach 1.2.3
```

Do not run `prepare-release.sh` after tagging. That would change the tagged
checkout, and the published source would no longer match the release commit.

## 6. Publish the Hex packages

### From your computer (macOS)

From the clean, tagged checkout, run this in Bash or Zsh:

```sh
(
    HEX_API_KEY="$(security find-generic-password \
        -s zotonic-hex-release -a "$(whoami)" -w)" || exit 1
    [ -n "$HEX_API_KEY" ] || exit 1
    export HEX_API_KEY

    release/hex-publish.sh
)
```

The assignment and `export` are separate so a failed Keychain lookup stops the
command. The subshell keeps the retrieved key out of the parent shell. Do not run
this with shell tracing (`set -x`), which would print the key.

The script checks the API key, version files, exact tag and clean checkout. It
then temporarily pins internal dependencies to the release version, compiles and
publishes packages in dependency order, waits for Hex to index dependencies, and
publishes the aggregate `zotonic_apps` package last. It restores application
configuration and lock files on exit.

Wait for `Published all Zotonic 1.2.3 packages successfully.` and check that
`git status --short` is still clean.

### Alternative: GitHub Actions

Store the publishing key as the repository or organization Actions secret
`HEX_API_KEY`, with access granted to this repository. Enable the **Publish**
workflow. Create and publish a GitHub release using the existing release tag and
the release notes; mark prereleases accordingly.

Publishing the GitHub release triggers the workflow, which checks that `VERSION`
matches the tag, builds, runs tests and XRef, and calls `release/hex-publish.sh`.
It can also be started manually using **Run workflow**, selecting the release
tag rather than a branch. Do not run it if you already published locally.

The workflow deliberately does not prepare the release: preparation belongs in
the reviewed commit before tagging. Its job is to validate and publish that
tagged source.

### Staged releases and interrupted publishing

Hex can require approval for releases published with an API key. If staged
publishing applies, approve the staged releases on Hex with two-factor
authentication before they can appear in the registry. An API key does not
bypass this approval policy. See
[Hex publishing documentation](https://rebar3-hex.hexdocs.pm/rebar3_hex_publish.html#staged-publishing).

The script currently retries indexing 12 times with 10-second pauses. It does
not wait indefinitely for approval, so staged releases can cause an index timeout.
Check the package's staging settings before starting an unattended release.

Publishing multiple packages is not atomic. If the script fails, some packages
may already be published. Inspect the error and the versions on Hex before
retrying; the script does not skip existing versions or automatically replace
them. Do not move the release tag to work around a partial publication. If the
script reports that restoration failed, it prints the backup directory to use
for recovering the original application configuration and lock files.

## 7. Finish and verify

Verify that the expected version of `zotonic_apps` and the constituent packages
is available on [Hex](https://hex.pm/packages/zotonic_apps), and that a consumer
can resolve the release's dependencies.

For a local publication, now create and publish the GitHub release from the same
tag, using the release notes and the appropriate prerelease setting. Keep the
**Publish** workflow disabled during this step to avoid a duplicate publication.
It may be re-enabled afterwards for future releases.

Check that the GitHub release, Git tag, `VERSION`, and Hex package versions all
identify the same release. The current Docker workflow builds and tests images;
it does not publish a release image to a registry.
