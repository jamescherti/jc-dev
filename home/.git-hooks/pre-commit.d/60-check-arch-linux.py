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

"""Arch Linux pre-commit plugin: update .SRCINFO when a PKGBUILD is staged."""

import subprocess
import sys
from pathlib import Path

from pre_commit_hook import PreCommitHook


def check(hook: PreCommitHook) -> None:
    """Update and verify .SRCINFO when a PKGBUILD is present.

    Args:
        hook: The PreCommitHook instance, providing run_git() and logging.

    Raises:
        SystemExit: If .SRCINFO was updated and needs to be re-committed.
    """
    pkgbuild = Path("PKGBUILD")
    if not pkgbuild.is_file():
        return

    srcinfo = Path(".SRCINFO")
    srcinfo_stale = (
        not srcinfo.is_file()
        or pkgbuild.stat().st_mtime_ns > srcinfo.stat().st_mtime_ns
    )

    if srcinfo_stale:
        hook.log("[INFO] Update .SRCINFO")

        with srcinfo.open("wb") as srcinfo_file:
            subprocess.run(
                ["makepkg", "--printsrcinfo"],
                stdout=srcinfo_file,
                check=True,
            )

        srcinfo_status = hook.run_git(
            "status",
            "--porcelain",
            ".SRCINFO",
            optional_locks=False,
        )

        status = srcinfo_status.stdout
        if any(char != " " for char in status[:2]):
            subprocess.run(
                ["makepkg", "--verifysource", "-f"],
                check=True,
            )
            hook.log(
                "[FAILED] The .SRCINFO file has been updated successfully. "
                "Please commit again."
            )
            sys.exit(1)

    subprocess.run(
        ["makepkg", "--verifysource", "-f"],
        check=True,
    )
