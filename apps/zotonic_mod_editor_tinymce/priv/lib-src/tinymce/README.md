# Maintaining Zotonic's TinyMCE builds

Keep the public editor versions at 4.9.3 and 5.10.2. The runtime files under
`priv/lib/js` include local security fixes dated 15 December 2026.
See the [TinyMCE license](../../../LICENSE-TINYMCE).

## Rebuild

Run from the Zotonic root with Python 3.9+, Git and esbuild 0.28.1 on PATH.
Fetch the original npm distributions once and keep the archives for offline checks.

```sh
archives=$(mktemp -d)
for version in 4.9.3 4.9.11 5.10.2; do
    curl -fsSL "https://registry.npmjs.org/tinymce/-/tinymce-$version.tgz" -o "$archives/tinymce-$version.tgz"
done
module=apps/zotonic_mod_editor_tinymce
python3 "$module/priv/lib-src/tinymce/build.py" "$archives" --check
```

Omit `--check` to replace the eight generated files. The script checks
archive SHA-256 values, extracts individual unminified files, applies
the versioned diffs in a temporary directory and minifies for ES5.
Edit the source diffs and rebuild when making changes.

* 4.9.3 uses selected 4.9.11 parser changes, 5.x URL and schema checks,
  a matching stock link check and Modern notification encoding. The stock
  paste, visualchars and media plugins come from 4.9.11 in full.
* 5.10.2 uses text encoding for Silver alerts, confirms and notifications.
  Plugins should pass plain text for messages on both branches.
* Both cores clean temporary markup on a copy when needed for history and
  raw export, following the 5.10.8 and 5.10.9 changes. Both serialize current
  URL and style attributes independently of private editor mirrors.

Preserve zlink, zmedia, 5.x zanchor, 4.x compat3x, adapters, language
packs, initialization files and Zotonic wrappers when refreshing assets.
Review site-specific plugins that rely on HTML messages or private attributes.

## Test

Install the Tiptap test dependencies from its lock file and run the bundled tests.

```sh
(cd apps/zotonic_mod_editor_tiptap/priv/lib-src/tiptap && npm ci && npm test)
node --test apps/zotonic_mod_editor_tinymce/test/*.test.cjs
```

Before deployment, test both editors in admin and frontend pages with real
clipboard input, saved drafts, translated dialogs and Zotonic media and
link pickers. Refresh caches and check the served files against the build.
