#!/usr/bin/env python3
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
"""Git pre-commit hook.

Validates the author identity, GPG configuration, and staged file names,
normalizes glyphs in text files, and delegates to the pre-commit framework
when a .pre-commit-config.yaml is present.
"""

import os
import subprocess
import sys
from dataclasses import dataclass, field
from pathlib import Path
from shutil import which

# The empty tree object, used as the diff base for the initial commit.
EMPTY_TREE = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"

# Python interpreter used to invoke the pre-commit framework.
INSTALL_PYTHON = "/usr/bin/python3"

# Separator lines used in error messages.
RULE_68 = "-" * 68
RULE_66 = "-" * 66


def error(*messages: str) -> None:
    """Print one or more messages to standard error."""
    print(*messages, file=sys.stderr)


def run_git(*args: str, check: bool = False) -> subprocess.CompletedProcess:
    """Run a git command and return the completed process.

    Args:
        *args: Arguments passed to git.
        check: Raise CalledProcessError on a non-zero exit status.

    Returns:
        The completed process.
    """
    # TODO Your Git helpers still use capture_output=True. This captures stderr without
    # displaying it. Your exception handler also does not print the captured stderr,
    # making Git failures harder to troubleshoot. I recommend inheriting stderr by
    # default and using check=True for commands that must succeed. Explicitly use
    # check=False for commands where nonzero exit statuses are expected.
    return subprocess.run(["git", *args], capture_output=True, check=check)


# TODO remove run_git_bytes and use run_git instead
def run_git_bytes(*args: str) -> subprocess.CompletedProcess:
    """Run a git command and return the completed process with raw bytes.

    Args:
        *args: Arguments passed to git.

    Returns:
        The completed process with binary stdout.
    """
    return subprocess.run(["git", *args], check=False, capture_output=True)


@dataclass(slots=True)
class PreCommitHook:
    """State and operations for the pre-commit hook."""

    git_config: dict[str, str] = field(default_factory=dict)
    modified_files: list[str] = field(default_factory=list)
    deleted_files: list[str] = field(default_factory=list)
    against: str = ""
    install_hooks_gitroot: Path | None = None
    init_success: bool = False

    def load_git_config(self) -> None:
        """Populate git_config from git config --list.

        Keys are lowercased; values are stored verbatim.
        """
        result = run_git("config", "--list")
        for line in result.stdout.decode().splitlines():
            if "=" not in line:
                continue
            key, value = line.split("=", 1)
            self.git_config[key.lower()] = value

    def init(self) -> None:
        """Validate the author name and determine the diff base and root.

        Raises:
            SystemExit: If the author name is missing a space or the hook is
                not inside a git directory.
        """
        self.load_git_config()

        git_username = self.git_config.get("user.name", "")
        if " " not in git_username:
            error(
                f"[ERROR] Your GIT username '{git_username}' is incomplete. "
                "It needs to contain 'firstname lastname' (separated by a space)."
            )
            print()
            error("Please put your firstname and lastname with this command:")
            error(RULE_68)
            error("    git config --global user.name 'Firstname Lastname'")
            error(RULE_68)
            print()
            sys.exit(1)

        if run_git("rev-parse", "--verify", "HEAD").returncode == 0:
            self.against = "HEAD"
        else:
            # Initial commit: diff against an empty tree object.
            self.against = EMPTY_TREE

        # Use INSTALL_HOOKS_GITROOT to update the symbolic links
        # (from absolute to relative: it is better for people who move
        #  their directory locally).
        if Path(".git").is_dir():
            self.install_hooks_gitroot = Path.cwd()
        else:
            toplevel = run_git("rev-parse", "--show-toplevel", check=True)
            self.install_hooks_gitroot = Path(toplevel.stdout.decode().strip())
            if not (self.install_hooks_gitroot / ".git").is_dir():
                print(
                    f"Error: the script {sys.argv[0]} is not in a GIT "
                    f"directory: {Path.cwd()}"
                )
                sys.exit(1)
            os.chdir(self.install_hooks_gitroot)

        self.init_success = True

    def check_email_change(self) -> None:
        """Cancel the commit if git-setup reports a name or email change.

        Raises:
            SystemExit: If git-setup is present and exits non-zero.
        """
        git_setup = which("git-setup")
        if git_setup is None:
            return
        if subprocess.run([git_setup], check=False).returncode != 0:
            print()
            error(
                "WARNING: The commit has been canceled because the name / email "
                "has been changed. Please commit again."
            )
            sys.exit(1)

    def check_gpg(self) -> None:
        """Verify that GPG signing is configured.

        Raises:
            SystemExit: If commit.gpgsign is not true or user.signingkey is
                unset.
        """
        gpg_error = False

        gpgsign = self.git_config.get("commit.gpgsign", "")
        if gpgsign.lower() != "true":
            error(
                "ERROR: you need to activate GPG signature with: "
                "git config commit.gpgsign true"
            )
            gpg_error = True

        gpgkey = self.git_config.get("user.signingkey", "")
        if not gpgkey:
            error(
                "ERROR: you need to specify your GPG key with: "
                "git config user.signingkey <GPG-KEY-ID>"
            )
            gpg_error = True

        if gpg_error:
            print("[WARNING] You need to configure your GIT with GPG.")
            sys.exit(0)

    def update_list_files(self) -> None:
        """Populate modified_files and deleted_files from the staged diff.

        Added, copied, modified, and renamed files are tracked in
        modified_files (skipped if they no longer exist on disk). Deleted
        files are tracked in deleted_files.
        """
        # TODO This does not safely handle filenames containing newlines or tabs. It also
        # mishandles renamed and copied files because Git reports both the original and
        # destination filenames. Use --name-status -z and parse the NUL-delimited
        # records.
        result = run_git("diff-index", "--cached", "--name-status", self.against)
        for line in result.stdout.decode().splitlines():
            if "\t" not in line:
                continue
            status, file = line.split("\t", 1)
            if status.startswith("D"):
                self.deleted_files.append(file)
            elif status[0] in ("A", "C", "M", "R"):
                if not Path(file).exists():
                    print(f"[IGNORED] {file}")
                    continue
                self.modified_files.append(file)

    def check_non_ascii(self) -> None:
        """Reject staged file names that contain non-ASCII characters.

        Cross-platform projects tend to avoid non-ASCII filenames; prevent
        them from being added to the repository. The printable ASCII range
        starts at the space character and ends with tilde.

        Raises:
            SystemExit: If any added file name contains non-ASCII bytes.
        """
        # If you want to allow non-ASCII filenames set this variable to True.
        # allownonascii = git config --bool hooks.allownonascii
        allownonascii = False

        if not allownonascii:
            result = run_git_bytes(
                "diff",
                "--cached",
                "--name-only",
                "--diff-filter=A",
                "-z",
                self.against,
            )
            # Remove printable ASCII (0x20-0x7E) and NUL, like
            # tr -d '[ -~]\0'. Any remaining bytes are non-ASCII.
            printable = set(range(0x20, 0x7F)) | {0x00}
            remaining = bytes(b for b in result.stdout if b not in printable)
            if remaining:
                error(RULE_66)
                print("[ERROR] Attempt to add a non-ASCII file name:")
                sys.stdout.buffer.write(result.stdout)
                sys.stdout.buffer.flush()
                print()
                print()
                print(
                    "[ERROR] non-ASCII file names can cause problems because we work "
                )
                print("        with people who use different operating systems. To be ")
                print(
                    "        portable, would you please rename the non-ASCII file name "
                )
                print("        to an valid ASCII name with:")
                print("        git mv nonasciifile validfilename")
                print()
                error(RULE_66)
                sys.exit(1)

    def fix_glyphs(self) -> None:
        """Normalize glyphs in every staged text file using glyphfix.

        Runs trimw and glyphfix on each modified file that is a regular file
        inside the source tree, then re-stages the result. Binary files,
        symlinks, README files, and files outside the source tree are left
        untouched.

        Raises:
            SystemExit: If glyphfix is missing from PATH or any step fails.
        """
        # Ignore forks.
        src_dir = Path.home() / "src"
        src_dir = src_dir.resolve()

        forks_dir = Path.home() / "src" / "forks"
        forks_dir = forks_dir.resolve()

        # Ensure that all glyphs are fixed in every text file that is committed
        # by running it through glyphfix, which is expected to be in PATH. It
        # normalizes AI-generated text (curly quotes, em dashes, ...) to ASCII.
        # Binary files are left untouched.
        glyphfix_bin = which("glyphfix")
        if glyphfix_bin is None:
            error(f"[ERROR] glyphfix not found in {os.environ.get('PATH', '')}.")
            sys.exit(1)

        for file in self.modified_files:
            file_resolved = Path(file).resolve()
            # NOTE: this matches the bash condition
            #   [[ "${file_resolved#"$src_dir"/}" != "$file_resolved" ]]
            # which is true when the file IS inside src_dir, so the hook
            # returns (skips) for files inside src_dir. The message text
            # ("not inside") contradicts the condition in the original bash;
            # the behavior is preserved here as-is.
            if not file_resolved.is_relative_to(src_dir):
                print(
                    f"[SKIP] glyphfix: Skipped because it is not "
                    f"inside {src_dir}: {file_resolved}"
                )
                return

            if file_resolved.is_relative_to(forks_dir):
                print(f"[SKIP] glyphfix: Skipped because it is a fork: {file}")
                return

            base_name = Path(file).name
            if base_name in ("glyphfix", "README.md"):
                print(f"[SKIP] glyphfix: README file: {file}")
                continue

            # Skip deleted files, symlinks, and non-regular files.
            if not Path(file).is_file() or Path(file).is_symlink():
                print(f"[SKIP] glyphfix: Not a regular file: {file}")
                continue

            # Binary files show '-' in the numstat output.
            # TODO: Binary-file detection is still missing
            # But you never inspect numstat_result.stdout. As a result, binary files are
            # Bstill passed to trimw and glyphfix. Check whether the first two numstat
            # Bfields are - and skip the file when they are.
            numstat_result = run_git(
                "diff",
                "--cached",
                "--numstat",
                self.against,
                "--",
                file,
            )
            if numstat_result.returncode != 0:
                error(f"[ERROR] glyphfix: Could not inspect staged file: {file}")
                sys.exit(1)

            # Avoid accidentally staging previously unstaged changes.
            if run_git("diff", "--quiet", "--", file).returncode != 0:
                error(f"[ERROR] glyphfix: Unstaged changes detected: {file}")
                sys.exit(1)

            if subprocess.run(["trimw", file, "-o", file], check=False).returncode != 0:
                error(f"[ERROR] trimw failed on: {file}")
                sys.exit(1)
            else:
                print(f"[SUCCESS] trimw: {file}")

            if (
                subprocess.run([glyphfix_bin, file, "-o", file], check=False).returncode
                != 0
            ):
                error(f"[ERROR] glyphfix failed on: {file}")
                sys.exit(1)

            if subprocess.run(["git", "add", "--", file], check=False).returncode != 0:
                error(f"[ERROR] Could not stage glyph-fixed file: {file}")
                sys.exit(1)

            print(f"[GLYPHS FIXED] {file}")

    def check_arch_linux(self) -> None:
        """Update and verify .SRCINFO when a PKGBUILD is present.

        Raises:
            SystemExit: If .SRCINFO was updated and needs to be re-committed.
        """
        if not Path("PKGBUILD").is_file():
            return

        srcinfo = Path(".SRCINFO")
        srcinfo_stale = (
            not srcinfo.is_file()
            # TODO Use st_mtime_ns instead of st_mtime when comparing PKGBUILD and
            # .SRCINFO.
            or Path("PKGBUILD").stat().st_mtime > srcinfo.stat().st_mtime
        )
        if srcinfo_stale:
            print("[INFO] Update .SRCINFO")
            with srcinfo.open("wb") as srcinfo_file:
                subprocess.run(
                    ["makepkg", "--printsrcinfo"],
                    stdout=srcinfo_file,
                    check=True,
                )
            srcinfo_status = run_git("status", "--porcelain", ".SRCINFO")
            status = srcinfo_status.stdout.decode().strip()
            if status and status[0] in (" ", "M"):
                subprocess.run(["makepkg", "--verifysource", "-f"], check=True)
                print(
                    "[FAILED] The .SRCINFO file has been updated successfully. "
                    "Please commit again."
                )
                sys.exit(1)

        subprocess.run(["makepkg", "--verifysource", "-f"], check=True)

    def check_pre_commit(self, *args: str) -> None:
        """Delegate to the pre-commit framework when configured.

        Only runs when .pre-commit-config.yaml exists, the repository is
        inside the source tree, and it is not inside an excluded directory.
        Replaces the current process with the pre-commit hook implementation.

        Args:
            *args: Arguments forwarded to the pre-commit hook.
        """
        # Short-circuit: only run if the config file exists.
        if self.install_hooks_gitroot is None:
            return
        if not (self.install_hooks_gitroot / ".pre-commit-config.yaml").is_file():
            print("[IGNORE] pre-commit (Missing: .pre-commit-config.yaml)")
            return

        repo_path = self.install_hooks_gitroot.resolve()
        src_dir = (Path.home() / "src").resolve()

        # 1. Require the repository to be inside ~/src.
        if not repo_path.is_relative_to(src_dir):
            print(f"[IGNORE] pre-commit (Path '{repo_path}' is outside '{src_dir}')")
            return

        # 2. Block the repository if it is inside ~/src/forks.
        if repo_path.is_relative_to(src_dir / "forks"):
            print("[IGNORE] pre-commit (Excluded directory: forks)")
            return

        # 3. Block the repository if it is inside ~/src/local.
        if repo_path.is_relative_to(src_dir / "local"):
            print("[IGNORE] pre-commit (Excluded directory: local)")
            return

        # Skip if git-crypt is handling the filter.
        gitattributes = Path(".gitattributes")
        if gitattributes.is_file() and "filter=git-crypt" in gitattributes.read_text():
            print("[IGNORE] pre-commit (git-crypt)")
            return

        # File generated by pre-commit: https://pre-commit.com
        pre_commit_bin = which("pre-commit")
        if pre_commit_bin is None:
            return

        here = Path(sys.argv[0]).parent.resolve()

        hook_args = [
            "hook-impl",
            "--config=.pre-commit-config.yaml",
            "--hook-type=pre-commit",
            "--hook-dir",
            str(here),
            "--",
            *args,
        ]

        if os.access(INSTALL_PYTHON, os.X_OK):
            # Both paths are absolute (INSTALL_PYTHON is a constant,
            # pre_commit_bin comes from shutil.which), so S606 is a false
            # positive.
            os.execv(INSTALL_PYTHON, [INSTALL_PYTHON, "-mpre_commit", *hook_args])  # noqa: S606
        else:
            os.execv(pre_commit_bin, [pre_commit_bin, *hook_args])  # noqa: S606


def main(hook_args: list[str]) -> None:
    """Run the pre-commit hook checks.

    Args:
        hook_args: Arguments passed to the hook by git.
    """
    print("[HOOK] pre-commit")
    authorinfo = run_git("var", "GIT_AUTHOR_IDENT").stdout.decode().strip()
    print(f"[INFO] Author: {authorinfo}")

    hook = PreCommitHook()
    print("[INFO] client side pre-commit hook started")
    hook.init()
    if not hook.init_success:
        error("You need to run init() before main()")
        sys.exit(1)

    # Get the current branch name.
    current_branch = run_git("branch", "--show-current")
    current_branch = current_branch.stdout.decode().strip()

    default_branch = ""
    git_default_branch = which("git-default-branch")
    if git_default_branch is not None:
        result = subprocess.run([git_default_branch], check=False, capture_output=True)
        default_branch = result.stdout.decode().strip()

    allow_direct_commits = os.environ.get("ALLOW_DIRECT_COMMITS", "0")
    try:
        allow_direct_commits_value = int(allow_direct_commits)
    except ValueError:
        allow_direct_commits_value = 0

    # Check if the current branch is main or master.
    if (
        allow_direct_commits_value == 0
        and default_branch != "develop"
        and current_branch == default_branch
    ):
        print(
            f"Error: Direct commits to the '{current_branch}' branch are "
            "forbidden. Please use another branch.",
            file=sys.stderr,
        )
        sys.exit(1)

    # Update the list of files.
    hook.update_list_files()

    # Checks.
    hook.check_email_change()
    hook.check_gpg()
    hook.check_non_ascii()

    # Fix the glyphs of every text file that is about to be committed,
    # so that check_forbidden_characters runs on the fixed content.
    hook.fix_glyphs()

    # check_arch_linux
    hook.check_arch_linux()
    hook.check_pre_commit(*hook_args)


if __name__ == "__main__":
    try:
        main(sys.argv[1:])
    except subprocess.CalledProcessError as exc:
        error(f"Error: command failed with status {exc.returncode}: {exc.cmd}")
        sys.exit(exc.returncode)
    except OSError as exc:
        error(f"Error: {exc}")
        sys.exit(1)
