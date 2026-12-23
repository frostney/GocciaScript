#!/usr/bin/env python3
"""Exercise disable-spotlight.sh with stand-ins for uname, sudo and mdutil.

The script must never fail the job, and must say so with a warning whenever
indexing is not off on every volume afterwards: mdutil failing, sudo refusing,
a volume still enabled, a state mdutil cannot report, or a status query that
fails or prints a message in place of a state (#3200)."""

import os
from pathlib import Path
import stat
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).with_name("disable-spotlight.sh")

# mdutil -a -s output as macOS prints it, a trailing space after "Indexing enabled." included
OFF = "/:\n\tIndexing disabled.\n/System/Volumes/Data:\n\tIndexing disabled.\n"
ON = "/:\n\tIndexing disabled.\n/System/Volumes/Data:\n\tIndexing enabled. \n"
UNKNOWN = "/:\n\tIndexing disabled.\n/System/Volumes/Data:\n\tError: unknown indexing state.\n"
NOT_INDEXED = OFF + "/Volumes/Other:\n\tIndexing and searching disabled.\n"
NEW_STATE = OFF + "/Volumes/Other:\n\tIndexing paused.\n"
# an error on a line of its own, without a tab: mdutil prints one for a path it cannot use and still exits 0
MESSAGE = OFF + "Error: invalid path `/Volumes/Gone'.\n"

STUBS = {
    "uname": 'echo "$STUB_OS"\n',
    # sudo -n <command...>: runs the command, or refuses as sudo does without a password;
    # a call without -n fails, so a test notices a script that could wait for a password
    "sudo": 'if [ "$1" != -n ]; then echo "stub sudo: called without -n" >&2; exit 1; fi\n'
            'shift\n'
            'if [ -n "${STUB_SUDO_REFUSES:-}" ]; then echo "sudo: a password is required" >&2; exit 1; fi\n'
            'exec "$@"\n',
    # mdutil -a -i off records the call and exits STUB_MDUTIL_RC; mdutil -a -s prints STUB_STATE
    # and exits STUB_QUERY_RC
    "mdutil": 'if [ "$2" = -i ]; then echo "$*" >> "$STUB_LOG"; exit "${STUB_MDUTIL_RC:-0}"; fi\n'
              'printf "%s" "$STUB_STATE"\n'
              'exit "${STUB_QUERY_RC:-0}"\n',
}


class DisableSpotlightTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        bin_dir = Path(self.dir.name, "bin")
        bin_dir.mkdir()
        for name, body in STUBS.items():
            path = bin_dir / name
            path.write_text("#!/bin/bash\n" + body)
            path.chmod(path.stat().st_mode | stat.S_IXUSR)
        self.log = Path(self.dir.name, "mdutil.log")
        self.env = {"PATH": f"{bin_dir}:/usr/bin:/bin", "STUB_OS": "Darwin", "STUB_STATE": OFF,
                    "STUB_LOG": str(self.log)}

    def run_script(self, **env):
        result = subprocess.run(["bash", str(SCRIPT)], capture_output=True, text=True,
                                env={**self.env, **env})
        self.assertEqual(result.returncode, 0, result.stderr)
        return result.stdout

    def test_switches_off_every_volume_without_a_warning(self):
        out = self.run_script()
        self.assertEqual(self.log.read_text(), "-a -i off\n")
        self.assertIn("Indexing disabled.", out)
        self.assertNotIn("::warning", out)

    def test_warns_with_the_exit_status_when_mdutil_fails(self):
        # every volume reads as off, so only the exit status can raise the warning
        out = self.run_script(STUB_MDUTIL_RC="3")
        self.assertIn("::warning title=Spotlight indexing not switched off::sudo -n mdutil -a -i off exited 3; "
                      "volumes now: /: Indexing disabled. /System/Volumes/Data: Indexing disabled. The job goes on; "
                      "any volume not shown as disabled may still be indexed", out)
        # nothing is put back, so the warning must not say the image's indexing is what the job runs with
        self.assertNotIn("as the runner image had it", out)

    def test_warns_when_the_state_query_fails(self):
        # every volume it listed reads as off, so only the query's own exit status can raise the warning
        out = self.run_script(STUB_QUERY_RC="2")
        self.assertIn("sudo -n mdutil -a -i off exited 0; volumes now: /: Indexing disabled. "
                      "/System/Volumes/Data: Indexing disabled. mdutil -a -s exited 2. The job", out)

    def test_warns_on_a_message_that_is_not_a_state(self):
        out = self.run_script(STUB_STATE=MESSAGE)
        self.assertIn("Error: invalid path `/Volumes/Gone'.", out.split("::warning", 1)[1])

    def test_a_volume_it_does_not_index_counts_as_off(self):
        out = self.run_script(STUB_STATE=NOT_INDEXED)
        self.assertIn("Indexing and searching disabled.", out)
        self.assertNotIn("::warning", out)

    def test_warns_on_a_state_it_does_not_know(self):
        out = self.run_script(STUB_STATE=NEW_STATE)
        self.assertIn("/Volumes/Other: Indexing paused.", out.split("::warning", 1)[1])

    def test_warns_when_sudo_refuses(self):
        out = self.run_script(STUB_SUDO_REFUSES="1", STUB_STATE=ON)
        self.assertFalse(self.log.exists())
        self.assertIn("sudo -n mdutil -a -i off exited 1", out)

    def test_warns_when_a_volume_is_still_enabled(self):
        out = self.run_script(STUB_STATE=ON)
        self.assertIn("sudo -n mdutil -a -i off exited 0; volumes now: /: Indexing disabled. "
                      "/System/Volumes/Data: Indexing enabled.", out)

    def test_warns_when_a_volume_reports_no_state(self):
        out = self.run_script(STUB_STATE=UNKNOWN)
        self.assertIn("Error: unknown indexing state.", out.split("::warning", 1)[1])

    def test_warns_when_mdutil_lists_no_volume(self):
        out = self.run_script(STUB_STATE="")
        self.assertIn("::warning title=Spotlight indexing not switched off::sudo -n mdutil -a -i off exited 0; "
                      "volumes now: none listed. The job", out)

    def test_does_nothing_off_macos(self):
        out = self.run_script(STUB_OS="Linux")
        self.assertFalse(self.log.exists())
        self.assertIn("not macOS", out)


if __name__ == "__main__":
    unittest.main()
