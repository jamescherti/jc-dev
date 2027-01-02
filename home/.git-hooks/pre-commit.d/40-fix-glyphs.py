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

"""Glyph pre-commit plugin: fix glyphs in staged text files using trimw and glyphfix."""

import os
import sys
from pathlib import Path
from shutil import which

from pre_commit_hook import PreCommitHook


def check(hook: PreCommitHook) -> None:
    """Normalize glyphs in every staged text file using glyphfix.

    Runs trimw and glyphfix on each modified file that is a regular file
    inside the source tree, then re-stages the result. Binary files,
    symlinks, README files, and files outside the source tree are left
    untouched.

    Args:
        hook: The PreCommitHook instance, providing modified_files,
            is_binary(), run_formatter(), run_git(), and logging.

    Raises:
        SystemExit: If glyphfix is missing from PATH or any step fails.
    """
    # Ignore forks.
    src_dir = (Path.home() / "src").resolve()
    forks_dir = (src_dir / "forks").resolve()

    # Ensure that all glyphs are fixed in every text file that is committed
    # by running it through glyphfix, which is expected to be in PATH. It
    # normalizes AI-generated text (curly quotes, em dashes, ...) to ASCII.
    # Binary files are left untouched.
    glyphfix_bin = which("glyphfix")
    if glyphfix_bin is None:
        hook.log(f"[ERROR] glyphfix not found in {os.environ.get('PATH', '')}.")
        sys.exit(1)

    trimw_bin = which("trimw")
    if trimw_bin is None:
        hook.log(f"[ERROR] trimw not found in {os.environ.get('PATH', '')}.")
        sys.exit(1)

    for file in hook.modified_files:
        file_path = Path(file)

        if file_path.is_symlink():
            hook.log(f"[SKIP] glyphfix: Not a regular file: {file}")
            continue

        file_resolved = file_path.resolve()

        if not file_resolved.is_relative_to(src_dir):
            hook.log(
                f"[SKIP] glyphfix: Skipped because it is not "
                f"inside {src_dir}: {file_resolved}"
            )
            return

        if file_resolved.is_relative_to(forks_dir):
            hook.log(f"[SKIP] glyphfix: Skipped because it is a fork: {file}")
            return

        base_name = file_path.name
        if base_name.lower().endswith(".md") or base_name in (
            "glyphfix",
            "outline-indent.el",
        ):
            hook.log(f"[SKIP] glyphfix: README file: {file}")
            continue

        # Skip deleted files, symlinks, and non-regular files.
        if not file_path.is_file():
            hook.log(f"[SKIP] glyphfix: Not a regular file: {file}")
            continue

        if hook.is_binary(file):
            hook.log(f"[SKIP] glyphfix: Binary file: {file}")
            continue

        # Avoid accidentally staging previously unstaged changes.
        if (
            hook.run_git(
                "diff",
                "--quiet",
                "--",
                f":(literal){file}",
                check=False,
                optional_locks=False,
            ).returncode
            != 0
        ):
            hook.log(f"[ERROR] glyphfix: Unstaged changes detected: {file}")
            sys.exit(1)

        # if (
        #     subprocess.run(
        #         ["trimw", file, "-o", file],
        #         check=False,
        #     ).returncode
        #     != 0
        # ):
        #     log(f"[ERROR] trimw failed on: {file}")
        #     sys.exit(1)

        # log(f"[SUCCESS] trimw: {file}")

        # trimw
        please_stage = False
        please_stage |= hook.run_formatter("trimw", file_path)
        please_stage |= hook.run_formatter("glyphfix", file_path)

        if please_stage:
            hook.log(f"[ERROR] File modified: {file}")
            hook.log("Please stage the updated file and run the commit again.")
            sys.exit(1)

        # TODO: remove
        # run_git(
        #     "add",
        #     "--",
        #     f":(literal){file}",
        #     check=True,
        # )

        hook.log(f"[GLYPHS FIXED] {file}")
