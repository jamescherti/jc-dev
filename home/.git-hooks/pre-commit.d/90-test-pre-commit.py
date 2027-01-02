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

"""Test pre-commit plugin: display every file included in the commit."""

from pre_commit_hook import PreCommitHook


def check(hook: PreCommitHook) -> None:
    """Display every file included in the commit.

    Args:
        hook: The PreCommitHook instance, carrying the cached staged state:
            git_config, against, install_hooks_gitroot, modified_files, and
            deleted_files.
    """
    for file in hook.modified_files:
        hook.log(f"[PLUGIN test-pre-commit] modified: {file}")

    for file in hook.deleted_files:
        hook.log(f"[PLUGIN test-pre-commit] deleted: {file}")
