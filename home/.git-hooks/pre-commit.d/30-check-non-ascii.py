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

"""Non-ASCII pre-commit plugin: reject staged file names with non-ASCII characters."""

import subprocess
import sys

from pre_commit_hook import FULL_LINE, PreCommitHook


def check(hook: PreCommitHook) -> None:
    """Reject staged file names that contain non-ASCII characters.

    Cross-platform projects tend to avoid non-ASCII filenames; prevent
    them from being added to the repository. The printable ASCII range
    starts at the space character and ends with tilde.

    Args:
        hook: The PreCommitHook instance, providing against and logging.

    Raises:
        SystemExit: If any added file name contains non-ASCII bytes.
    """
    # If you want to allow non-ASCII filenames set this variable to True.
    # allownonascii = git config --bool hooks.allownonascii
    allownonascii = False

    if not allownonascii:
        result = subprocess.run(
            [
                "git",
                "diff",
                "--cached",
                "--name-only",
                "--diff-filter=A",
                "-z",
                hook.against,
            ],
            stdout=subprocess.PIPE,
            check=True,
        )

        # Remove printable ASCII (0x20-0x7E) and NUL, like
        # tr -d '[ -~]\0'. Any remaining bytes are non-ASCII.
        printable = set(range(0x20, 0x7F)) | {0x00}
        remaining = bytes(byte for byte in result.stdout if byte not in printable)

        if remaining:
            hook.log(FULL_LINE)
            hook.log("[ERROR] Attempt to add a non-ASCII file name:")
            sys.stdout.buffer.write(result.stdout)
            sys.stdout.buffer.flush()
            hook.log()
            hook.log()
            hook.log("[ERROR] non-ASCII file names can cause problems because we work ")
            hook.log("        with people who use different operating systems. To be ")
            hook.log(
                "        portable, would you please rename the non-ASCII file name "
            )
            hook.log("        to an valid ASCII name with:")
            hook.log("        git mv nonasciifile validfilename")
            hook.log()
            hook.log(FULL_LINE)
            sys.exit(1)
