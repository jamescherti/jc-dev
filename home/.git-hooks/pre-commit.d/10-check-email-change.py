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

"""Email change pre-commit plugin: abort when git-setup reports a change."""

import os
import subprocess
import sys
from shutil import which

from pre_commit_hook import PreCommitHook


def check(hook: PreCommitHook) -> None:
    """Cancel the commit if git-setup reports a name or email change.

    Args:
        hook: The PreCommitHook instance, used for logging.

    Raises:
        SystemExit: If git-setup is missing or exits non-zero.
    """
    git_setup = which("git-setup")
    if not git_setup:
        hook.log(f"[ERROR] git-setup not found in {os.environ.get('PATH', '')}.")
        sys.exit(1)

    if subprocess.run([git_setup], check=False).returncode != 0:
        hook.log("")
        hook.log(
            "WARNING: The commit has been canceled because the name / email "
            "has been changed. Please commit again."
        )
        sys.exit(1)
