"""Reproduce the two patched TinyMCE distributions from pinned npm archives."""

import argparse
import hashlib
from pathlib import Path
import subprocess
import tarfile
import tempfile

HERE = Path(__file__).resolve().parent
LIB = HERE.parents[1] / 'lib' / 'js'
ARCHIVES = {
    '4.9.3': '71f4babc3520dc04db255d0a7346ecf60bcc8d73a3ced56b9ce929f84f62126b',
    '4.9.11': 'f62d98aaf11f18cfcc34416887ce469309134dc6884175eaab58ec8d82318b0a',
    '5.10.2': 'dbdd3478521810dee910fef9357e7ebeee31233b0d2b0651efc253529cdb92f8',
}
# The three upstream 4.x plugin fixes are self-contained. Keep Zotonic plugins intact.
SOURCES = {
    '4.9.3': {
        '4.9.3': ['tinymce.js', 'themes/modern/theme.js', 'plugins/link/plugin.js'],
        '4.9.11': ['plugins/paste/plugin.js', 'plugins/visualchars/plugin.js', 'plugins/media/plugin.js'],
    },
    '5.10.2': {'5.10.2': ['tinymce.js', 'themes/silver/theme.js']},
}


def build(archives, version, root):
    files = {}
    for release, paths in SOURCES[version].items():
        archive = archives / f'tinymce-{release}.tgz'
        if hashlib.sha256(archive.read_bytes()).hexdigest() != ARCHIVES[release]:
            raise ValueError(f'Unexpected SHA-256 for {archive}')
        with tarfile.open(archive) as package:
            for path in paths:
                source = root / path
                source.parent.mkdir(parents=True, exist_ok=True)
                source.write_bytes(package.extractfile('package/' + path).read())
                files[source] = release
    subprocess.run(['git', 'apply', '--no-index', str(HERE / f'{version}.patch')],
                   cwd=root, check=True)
    for source, release in files.items():
        dest = LIB / f'tinymce-{version}' / 'tinymce' / source.relative_to(root).with_suffix('.min.js')
        banner = (f'/*! TinyMCE {release} | Copyright Tiny Technologies, Inc. | LGPL-2.1 | '
                  'Zotonic security build 2026-12-15 | see priv/lib-src/tinymce */')
        data = subprocess.check_output(['esbuild', '--minify', '--target=es5',
                                        '--banner:js=' + banner, str(source)])
        yield dest, data


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('archives', type=Path)
    parser.add_argument('--check', action='store_true')
    args = parser.parse_args()
    if subprocess.check_output(['esbuild', '--version'], text=True).strip() != '0.28.1':
        parser.error('Use esbuild 0.28.1')
    with tempfile.TemporaryDirectory() as tmp:
        outputs = [item for v in SOURCES for item in build(args.archives, v, Path(tmp) / v)]
    for dest, data in outputs:
        if args.check:
            if dest.read_bytes() != data:
                raise SystemExit(f'Out of date: {dest}')
        else:
            dest.write_bytes(data)


if __name__ == '__main__':
    main()
