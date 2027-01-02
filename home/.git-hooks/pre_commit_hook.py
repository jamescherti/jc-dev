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

"""Git pre-commit hook framework.

Provides the PreCommitHook class shared by the pre-commit script and
the pre-commit.d plugins: Git helpers, staged file bookkeeping, author
name and default branch checks, and the run_plugins() loader that
calls the check(hook) entry point of every plugin.
"""

import importlib.util
import os
import subprocess
import sys
import tempfile
from dataclasses import dataclass, field
from pathlib import Path
from shutil import copyfile, which
from typing import TYPE_CHECKING, Literal, overload

if TYPE_CHECKING:
    from collections.abc import Callable

# The empty tree object, used as the diff base for the initial commit.
EMPTY_TREE = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"

# Separator lines used in error messages.
FULL_LINE = "-" * 68


@dataclass(slots=True)
class PreCommitHook:
    """State and operations for the pre-commit hook."""

    git_config: dict[str, str] = field(default_factory=dict)
    modified_files: list[str] = field(default_factory=list)
    deleted_files: list[str] = field(default_factory=list)
    against: str = ""
    install_hooks_gitroot: Path | None = None
    init_success: bool = False
    binary_cache: dict[str, bool] = field(default_factory=dict)

    @staticmethod
    def log(*args: object) -> None:
        """Print one or more messages to standard error."""
        print(*args, file=sys.stderr)

    @overload
    def run_git(
        self,
        *args: str,
        check: bool = True,
        optional_locks: bool = True,
        text: Literal[True] = True,
    ) -> subprocess.CompletedProcess[str]: ...

    @overload
    def run_git(
        self,
        *args: str,
        check: bool = True,
        optional_locks: bool = True,
        text: Literal[False],
    ) -> subprocess.CompletedProcess[bytes]: ...

    def run_git(
        self,
        *args: str,
        check: bool = True,
        optional_locks: bool = True,
        text: bool = True,
    ) -> subprocess.CompletedProcess[str] | subprocess.CompletedProcess[bytes]:
        """Run Git with settings suitable for scripted execution.

        Args:
            *args: Arguments passed to Git.
            check: Raise CalledProcessError on failure.
            optional_locks: Allow optional Git operations requiring locks.
            text: Return stdout as text instead of bytes.
        """
        environment = None
        if not optional_locks:
            environment = os.environ.copy()
            environment["GIT_OPTIONAL_LOCKS"] = "0"

        return subprocess.run(
            ["git", *args],
            stdout=subprocess.PIPE,
            check=check,
            env=environment,
            text=text,
        )

    def get_default_git_branch(self) -> str:
        """Return the default Git branch."""
        git_default_branch = which("git-default-branch")

        if git_default_branch is None:
            self.log(
                f"[ERROR] git-default-branch not found in {os.environ.get('PATH', '')}."
            )
            sys.exit(1)

        result = subprocess.run(
            [git_default_branch],
            check=True,
            stdout=subprocess.PIPE,
            text=True,
        )

        default_branch = result.stdout.strip()
        if not default_branch:
            self.log("[ERROR] git-default-branch returned an empty branch name.")
            sys.exit(1)

        return default_branch

    def prevent_commit_main_branch(self) -> None:
        """Prevent commits directly to the default branch."""
        current_branch = self.run_git(
            "branch",
            "--show-current",
        ).stdout.strip()

        default_branch = self.get_default_git_branch()

        try:
            allow_direct_commits = int(os.environ.get("ALLOW_DIRECT_COMMITS", "0"))
        except ValueError:
            allow_direct_commits = 0

        if (
            allow_direct_commits == 0
            and default_branch != "develop"
            and current_branch == default_branch
        ):
            self.log(
                f"Error: Direct commits to the '{current_branch}' branch "
                "are forbidden. Please use another branch."
            )
            sys.exit(1)

    def load_git_config(self) -> None:
        """Populate git_config from git config --list.

        Keys are lowercased; values are stored verbatim.
        """
        result = self.run_git("config", "--list", check=False)
        for line in result.stdout.splitlines():
            if "=" not in line:
                continue

            key, value = line.split("=", 1)
            self.git_config[key.lower()] = value

    def init(self) -> None:
        """Validate the author name and determine the diff base and root.

        Raises:
            SystemExit: If the author name is missing a space or the hook is
                not inside a Git repository.
        """
        self.load_git_config()

        git_username = self.git_config.get("user.name", "").strip()
        if " " not in git_username:
            self.log(
                f"[ERROR] Your GIT username '{git_username}' is incomplete. "
                "It needs to contain 'firstname lastname' (separated by a space)."
            )
            self.log("")
            self.log("Please put your firstname and lastname with this command:")
            self.log(FULL_LINE)
            self.log("    git config --global user.name 'Firstname Lastname'")
            self.log(FULL_LINE)
            self.log("")
            sys.exit(1)

        if self.run_git("rev-parse", "--verify", "HEAD", check=False).returncode == 0:
            self.against = "HEAD"
        else:
            # Initial commit: diff against an empty tree object.
            self.against = EMPTY_TREE

        # Use INSTALL_HOOKS_GITROOT to update the symbolic links (from absolute to
        # relative: it is better for people who move their directory locally).
        if Path(".git").exists():
            self.install_hooks_gitroot = Path.cwd()
        else:
            toplevel = self.run_git("rev-parse", "--show-toplevel", check=True)
            self.install_hooks_gitroot = Path(toplevel.stdout.rstrip("\n"))
            if not (self.install_hooks_gitroot / ".git").exists():
                self.log(
                    f"Error: the script {__file__} is not in a GIT "
                    f"directory: {Path.cwd()}"
                )
                sys.exit(1)
            os.chdir(self.install_hooks_gitroot)

        self.init_success = True

    def update_list_files(self) -> None:
        """Populate modified_files and deleted_files from the staged diff.

        Added, copied, modified, and renamed files are tracked in
        modified_files (skipped if they no longer exist on disk). Deleted
        files are tracked in deleted_files.

        The diff is parsed as NUL-delimited records (--name-status -z) so that
        file names containing newlines or tabs are handled safely, and renamed
        or copied files contribute only their destination name.
        """
        result = self.run_git(
            "diff-index",
            "--cached",
            "--name-status",
            "-z",
            self.against,
            check=True,
            text=False,
        )
        records = result.stdout.split(b"\0")
        index = 0
        while index < len(records):
            status_bytes = records[index]
            index += 1

            if not status_bytes:
                continue

            status = status_bytes.decode("ascii")

            if status[0] in ("R", "C"):
                # Rename or copy: the original name is followed by the
                # destination name; only the destination is tracked.
                if index + 1 >= len(records):
                    break

                index += 1  # skip the original name
                file = os.fsdecode(records[index])
                index += 1
            else:
                if index >= len(records):
                    break

                file = os.fsdecode(records[index])
                index += 1

            if status.startswith("D"):
                self.deleted_files.append(file)
            elif status[0] in ("A", "C", "M", "R"):
                if not Path(file).exists():
                    self.log(f"[IGNORED] {file}")
                    continue

                self.modified_files.append(file)

        self.binary_cache.clear()

    def is_binary(self, file: str) -> bool:
        """Report whether the staged version of a file is binary.

        Binary files show '-' instead of line counts in the git diff
        numstat output. Results are cached per file name.

        Args:
            file: Path relative to the Git root.

        Returns:
            True when Git reports the staged diff as binary.
        """
        cached = self.binary_cache.get(file)
        if cached is not None:
            return cached

        numstat_result = self.run_git(
            "diff",
            "--cached",
            "--numstat",
            self.against,
            "--",
            f":(literal){file}",
        )
        numstat_line = numstat_result.stdout.strip()

        if not numstat_line:
            self.binary_cache[file] = False
            return False

        numstat_fields = numstat_line.split("\t")
        binary = (
            len(numstat_fields) >= 2
            and numstat_fields[0] == "-"
            and numstat_fields[1] == "-"
        )
        self.binary_cache[file] = binary
        return binary

    @staticmethod
    def run_formatter(
        formatter_bin: str,
        file_path: Path,
    ) -> bool:
        """Run a formatter and report whether it modified the file.

        Args:
            formatter_bin: Path to the formatter executable.
            file_path: File to process.

        Returns:
            True if the file was modified, otherwise False.
        """
        with tempfile.NamedTemporaryFile() as tmp_file:
            result = subprocess.run(
                [formatter_bin, str(file_path), "-o", tmp_file.name],
                check=False,
            )

            if result.returncode != 0:
                PreCommitHook.log(f"[ERROR] {formatter_bin} failed on: {file_path}")
                sys.exit(1)

            cmp_result = subprocess.run(
                ["cmp", "-s", str(file_path), tmp_file.name],
                check=False,
            )

            if cmp_result.returncode == 1:
                copyfile(tmp_file.name, file_path)
                PreCommitHook.log(f"[INFO] {formatter_bin} modified: {file_path}")
                return True

            if cmp_result.returncode != 0:
                PreCommitHook.log(f"[ERROR] cmp failed while checking: {file_path}")
                sys.exit(1)

        return False

    def check_pre_commit(self, *args: str) -> None:
        """Delegate to the pre-commit framework when configured.

        Only runs when .pre-commit-config.yaml exists, the repository is
        inside the source tree, and it is not inside an excluded directory.
        Replaces the current process with the pre-commit hook implementation.

        Args:
            *args: Arguments forwarded to the pre-commit hook.
        """
        if self.install_hooks_gitroot is None:
            return

        if not (self.install_hooks_gitroot / ".pre-commit-config.yaml").is_file():
            self.log("[IGNORE] pre-commit (Missing: .pre-commit-config.yaml)")
            return

        repo_path = self.install_hooks_gitroot.resolve()
        src_dir = (Path.home() / "src").resolve()

        # 1. Require the repository to be inside ~/src.
        if not repo_path.is_relative_to(src_dir):
            self.log(f"[IGNORE] pre-commit (Path '{repo_path}' is outside '{src_dir}')")
            return

        # 2. Block the repository if it is inside ~/src/forks.
        if repo_path.is_relative_to(src_dir / "forks"):
            self.log("[IGNORE] pre-commit (Excluded directory: forks)")
            return

        # 3. Block the repository if it is inside ~/src/local.
        if repo_path.is_relative_to(src_dir / "local"):
            self.log("[IGNORE] pre-commit (Excluded directory: local)")
            return

        # Skip if git-crypt is handling the filter.
        gitattributes = Path(".gitattributes")
        if gitattributes.is_file() and "filter=git-crypt" in gitattributes.read_text():
            self.log("[IGNORE] pre-commit (git-crypt)")
            return

        # File generated by pre-commit: https://pre-commit.com
        pre_commit_bin = which("pre-commit")
        if pre_commit_bin is None:
            return

        here = Path(__file__).resolve().parent

        pre_commit_hook_args = [
            "hook-impl",
            "--config=.pre-commit-config.yaml",
            "--hook-type=pre-commit",
            "--hook-dir",
            str(here),
            "--",
            *args,
        ]

        os.execv(pre_commit_bin, [pre_commit_bin, *pre_commit_hook_args])  # noqa: S606

    def run_plugins(self) -> None:
        """Load and run the plugin scripts from the pre-commit.d directory.

        Plugins are Python files named NNN-name.py located in the
        pre-commit.d directory next to this module, and they run in
        filename order. Each plugin must define a callable check(hook)
        that receives this instance with its cached state. Every plugin
        is loaded and validated before any plugin runs.

        Raises:
            RuntimeError: If a plugin cannot be imported.
            TypeError: If a plugin does not define a callable check().
        """
        plugins_dir = Path(__file__).resolve().parent / "pre-commit.d"

        if not plugins_dir.is_dir():
            return

        plugin_paths = sorted(
            path
            for path in plugins_dir.iterdir()
            if path.is_file() and path.suffix == ".py"
        )

        plugins: list[tuple[Path, Callable[[PreCommitHook], None]]] = []

        for plugin_path in plugin_paths:
            module_name = f"pre_commit_plugin_{plugin_path.stem}"
            spec = importlib.util.spec_from_file_location(
                module_name,
                plugin_path,
            )
            if spec is None or spec.loader is None:
                raise RuntimeError(f"Failed to import plugin: {plugin_path}")

            module = importlib.util.module_from_spec(spec)
            sys.modules[module_name] = module
            spec.loader.exec_module(module)

            check = getattr(module, "check", None)
            if not callable(check):
                raise TypeError(f"Plugin without a callable check(hook): {plugin_path}")

            plugins.append((plugin_path, check))

        for plugin_path, check in plugins:
            self.log(f"[PLUGIN] {plugin_path.name}")
            check(self)
