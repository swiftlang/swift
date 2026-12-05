import subprocess
import tempfile
from typing import List
import unittest
from pathlib import Path

from .scheme_mock import UPDATE_CHECKOUT_PATH


class TestStatusCommand(unittest.TestCase):
    def call(self, args: List[str], cwd: Path):
        subprocess.check_call(
            args, cwd=cwd, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL
        )

    def init_repo(self, path: Path, with_changes: bool):
        self.call(args=["git", "init"], cwd=path)

        (path / "file.txt").write_text("initial\n")
        self.call(args=["git", "add", "file.txt"], cwd=path)
        self.call(args=["git", "commit", "-m", "initial commit"], cwd=path)

        if with_changes:
            (path / "file.txt").write_text("modified\n")

    def test_repositories_with_active_changes(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            root = Path(tmpdir)

            repo_1 = root / "repo_1"
            repo_2 = root / "repo_2"
            repo_1.mkdir()
            repo_2.mkdir()

            self.init_repo(repo_1, True)
            self.init_repo(repo_2, True)

            output = subprocess.run(
                [UPDATE_CHECKOUT_PATH, "--source-root", str(root), "status"],
                capture_output=True,
                text=True,
            ).stdout

            self.assertIn("The following repositories have active changes:", output)
            self.assertIn("  - [repo_1] 1 active change", output)
            self.assertIn("  - [repo_2] 1 active change", output)

    def init_linked_worktree(self, root: Path) -> Path:
        repo = root / "main"
        worktree = root / "linked"
        repo.mkdir()
        self.init_repo(repo, False)
        self.call(
            ["git", "worktree", "add", "-b", "linked", str(worktree)], cwd=repo
        )
        return worktree

    def test_linked_worktree_with_active_changes(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            root = Path(tmpdir)
            worktree = self.init_linked_worktree(root)
            (worktree / "file.txt").write_text("modified\n")

            result = subprocess.run(
                [UPDATE_CHECKOUT_PATH, "--source-root", str(root), "status"],
                capture_output=True,
                text=True,
                check=True,
            )

            self.assertIn("  - [linked] 1 active change", result.stdout)
            self.assertNotIn("  - [main]", result.stdout)

    def test_status_ignores_invalid_git_file(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            root = Path(tmpdir)
            clean_repo = root / "clean"
            clean_repo.mkdir()
            self.init_repo(clean_repo, False)
            not_a_repo = root / "not-a-repo"
            not_a_repo.mkdir()
            (not_a_repo / ".git").write_text("gitdir: missing\n")

            result = subprocess.run(
                [UPDATE_CHECKOUT_PATH, "--source-root", str(root), "status"],
                capture_output=True,
                text=True,
                check=True,
            )

            self.assertIn("No repositories have active changes.", result.stdout)

    def test_repositories_without_active_changes(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            root = Path(tmpdir)

            repo_1 = root / "repo_1"
            repo_2 = root / "repo_2"
            repo_1.mkdir()
            repo_2.mkdir()

            self.init_repo(repo_1, False)
            self.init_repo(repo_2, False)

            output = subprocess.run(
                [UPDATE_CHECKOUT_PATH, "--source-root", str(root), "status"],
                capture_output=True,
                text=True,
            ).stdout

            self.assertIn("No repositories have active changes.", output)


if __name__ == "__main__":
    unittest.main()
