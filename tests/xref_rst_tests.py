# SPDX-License-Identifier: GPL-2.0-or-later

import os
import subprocess
import sys


THIS_DIR = os.path.normpath(os.path.abspath(os.path.dirname(__file__)))

EMACS_BIN = os.environ.get("EMACS_BIN") or "emacs"


def run_xref_rst_tests() -> int:
    cmd = [
        EMACS_BIN,
        "-batch",
        # Ensure site-wide start-up files don't change the results.
        "-Q",
        # Ensure a stale `*.elc` is never used.
        "--eval", "(setq load-prefer-newer t)",
        "-l", os.path.join(THIS_DIR, "xref_rst_tests.el"),
        "-f", "ert-run-tests-batch-and-exit",
    ]
    return subprocess.call(cmd)


def main() -> int:
    return run_xref_rst_tests()


if __name__ == "__main__":
    sys.exit(main())
