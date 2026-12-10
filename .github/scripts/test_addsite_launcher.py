#!/usr/bin/env python3
"""Check both launcher scripts and the real addsite parser without creating sites."""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[2]
LAUNCHERS = ("bin/zotonic", "apps/zotonic_launcher/bin/zotonic")
PROBE = """#!/usr/bin/env escript
main(["addsite" | Args]) ->
    Source = os:getenv("TEST_ADDSITE_SOURCE"),
    %% Export the private parser only in this isolated test VM.
    {ok, Mod, Bin} = compile:file(Source, [binary, export_all]),
    {module, Mod} = code:load_binary(Mod, Source, Bin),
    {ok, {Options, ["test_site"]}} = Mod:parse(Args),
    {ok, Cwd} = file:get_cwd(),
    Cwd = os:getenv("TEST_EXPECTED_CWD"),
    case lists:member("-L", Args) of
        true ->
            Expected = os:getenv("TEST_EXPECTED_SITE_DIR"),
            Expected = maps:get(site_dir, Options);
        false ->
            false = maps:is_key(site_dir, Options)
    end,
    io:format("ok~n").
"""


class AddsiteLauncherTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="zotonic-addsite-launcher-")
        self.addCleanup(self.temp.cleanup)
        base = Path(self.temp.name).resolve()
        self.checkout = base / "checkout"
        self.caller = base / "empty caller directory"
        self.caller.mkdir()
        for launcher in LAUNCHERS:
            target = self.checkout / launcher
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(ROOT / launcher, target)
        self.probe = self.checkout / "apps/zotonic_launcher/bin/zotonic.escript"
        self.probe.write_text(PROBE)
        self.probe.chmod(0o755)
        self.env = os.environ.copy()
        # Do not let the developer's launcher configuration affect the fixture.
        for key in list(self.env):
            if key == "ZOTONIC" or key.startswith("ZOTONIC_"):
                del self.env[key]
        self.env.update(
            TEST_ADDSITE_SOURCE=str(ROOT / "apps/zotonic_launcher/src/command/zotonic_cmd_addsite.erl"),
            TEST_EXPECTED_CWD=str(self.checkout),
            TEST_EXPECTED_SITE_DIR=str(self.caller),
        )

    def run_launcher(self, launcher, local=True):
        args = [str(launcher), "addsite"]
        if local:
            args.append("-L")
        result = subprocess.run(
            args + ["test_site"], cwd=self.caller, env=self.env,
            capture_output=True, text=True, timeout=30,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stdout.strip(), "ok")
        self.assertEqual(list(self.caller.iterdir()), [])

    def test_local_directory_through_both_launchers(self):
        for launcher in LAUNCHERS:
            with self.subTest(launcher=launcher):
                self.run_launcher(self.checkout / launcher)

    def test_default_directory_through_both_launchers(self):
        for launcher in LAUNCHERS:
            with self.subTest(launcher=launcher):
                self.run_launcher(self.checkout / launcher, local=False)

    def test_outer_launcher_replaces_stale_directory(self):
        self.env["ZOTONIC_CALLER_DIR"] = "/stale/directory"
        self.run_launcher(self.checkout / LAUNCHERS[0])

    def test_direct_escript_falls_back_to_cwd(self):
        self.env["TEST_EXPECTED_CWD"] = str(self.caller)
        self.run_launcher(self.probe)
        self.env["ZOTONIC_CALLER_DIR"] = ""
        self.run_launcher(self.probe)


if __name__ == "__main__":
    unittest.main()
