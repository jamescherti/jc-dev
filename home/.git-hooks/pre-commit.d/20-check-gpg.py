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

"""GPG pre-commit plugin: verify that commit signing is configured."""

import sys

from pre_commit_hook import PreCommitHook


def check(hook: PreCommitHook) -> None:
    """Verify that GPG signing is configured.

    Args:
        hook: The PreCommitHook instance, providing git_config and
            logging.

    Raises:
        SystemExit: If commit.gpgsign is not true or user.signingkey is
            unset.
    """
    gpg_error = False

    gpgsign = hook.git_config.get("commit.gpgsign", "")
    if gpgsign.lower() != "true":
        hook.log(
            "ERROR: you need to activate GPG signature with: "
            "git config commit.gpgsign true"
        )
        gpg_error = True

    gpgkey = hook.git_config.get("user.signingkey", "")
    if not gpgkey:
        hook.log(
            "ERROR: you need to specify your GPG key with: "
            "git config user.signingkey <GPG-KEY-ID>"
        )
        gpg_error = True

    if gpg_error:
        hook.log("[WARNING] You need to configure your GIT with GPG.")
        sys.exit(1)
