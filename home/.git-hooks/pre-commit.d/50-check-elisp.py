#
# Author: James Cherti
# URL: https://github.com/jamescherti/jc-dev
#
# Distributed under terms of the MIT license.
#
# Copyright (C) 2004-2026 James Cherti
#
# Permission is hereby granted, free of charge, to any person obtaining a copy
# of this software and associated documentation files (the "Software"), to deal
# in the Software without restriction, including without limitation the rights
# to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
# copies of the Software, and to permit persons to whom the Software is
# furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included in all
# copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
# AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
# OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
# SOFTWARE.
#

# The pre-commit.d plugins are loaded by run_plugins() through importlib
# and are not a Python package.
# ruff: noqa: INP001

"""Elisp pre-commit plugin: check every staged .el file with the Elisp check scripts."""

import os
import subprocess
import sys
from pathlib import Path
from shutil import which

from pre_commit_hook import PreCommitHook

# Scripts run, in order, on every staged .el file.
ELISP_CHECK_SCRIPTS = ("elisp-check-parens", "elisp-check-byte-compile")


def check(hook: PreCommitHook) -> None:
    """Run the Elisp syntax checks on every staged .el file.

    For each staged file whose name ends with .el, runs the scripts
    listed in ELISP_CHECK_SCRIPTS, in that order, with the file as
    argument. The scripts are expected to be in PATH.

    Args:
        hook: The PreCommitHook instance, providing modified_files and
            logging.

    Raises:
        SystemExit: If a check script is missing from PATH or if a
            check exits non-zero.
    """
    elisp_files = [file for file in hook.modified_files if Path(file).suffix == ".el"]

    if not elisp_files:
        return

    check_bins: dict[str, str] = {}
    for script_name in ELISP_CHECK_SCRIPTS:
        check_bin = which(script_name)
        if check_bin is None:
            hook.log(
                f"[ERROR] {script_name} not found in {os.environ.get('PATH', '')}."
            )
            sys.exit(1)

        check_bins[script_name] = check_bin

    for file in elisp_files:
        for script_name in ELISP_CHECK_SCRIPTS:
            if (
                subprocess.run(
                    [check_bins[script_name], file],
                    check=False,
                ).returncode
                != 0
            ):
                hook.log(f"[ERROR] {script_name} failed on: {file}")
                sys.exit(1)

        hook.log(f"[ELISP CHECKS PASSED] {file}")
