# ===--- test_clone.py ----------------------------------------------------===#
#
# This source file is part of the Swift.org open source project
#
# Copyright (c) 2014 - 2020 Apple Inc. and the Swift project authors
# Licensed under Apache License v2.0 with Runtime Library Exception
#
# See https:#swift.org/LICENSE.txt for license information
# See https:#swift.org/CONTRIBUTORS.txt for the list of Swift project authors
#
# ===----------------------------------------------------------------------===#

import os

from . import scheme_mock
from .scheme_mock import call_quietly


WORKTREE_NAME = "feature"


def path_for_worktree(workspace_path, worktree_name):
    return os.path.join(workspace_path, worktree_name)


def setup_worktree(workspace_path, local_path, worktree_name):
    worktree_path = path_for_worktree(workspace_path, worktree_name)
    os.makedirs(worktree_path)
    for project in os.listdir(local_path):
        local_project_path = os.path.join(local_path, project)
        worktree_project_path = os.path.join(worktree_path, project)
        call_quietly(
            ["git", "-C", local_project_path, "worktree", "add", worktree_project_path]
        )


def teardown_worktree(workspace_path, local_path, worktree_name):
    worktree_path = path_for_worktree(workspace_path, worktree_name)
    for project in os.listdir(local_path):
        local_project_path = os.path.join(local_path, project)
        worktree_project_path = os.path.join(worktree_path, project)
        call_quietly(
            [
                "git",
                "-C",
                local_project_path,
                "worktree",
                "remove",
                worktree_project_path,
            ]
        )


class WorktreeTestCase(scheme_mock.SchemeMockTestCase):

    def __init__(self, *args, **kwargs):
        super(WorktreeTestCase, self).__init__(*args, **kwargs)

    def test_worktree(self):
        self.call(
            [
                self.update_checkout_path,
                "--config",
                self.config_path,
                "--source-root",
                self.worktree_path,
                "--scheme",
                "main",
            ]
        )

    def test_clone_skips_worktree_repositories(self):
        self.call(
            [
                self.update_checkout_path,
                "--config",
                self.config_path,
                "--source-root",
                self.worktree_path,
                "--scheme",
                "main",
                "--clone",
            ]
        )

    def test_worktree_updates_to_remote_tracking_tip(self):
        repo_path = os.path.join(self.local_path, "repo1")
        call_quietly(
            ["git", "commit", "--allow-empty", "-m", "remote advance 1"],
            cwd=repo_path,
        )
        call_quietly(
            ["git", "commit", "--allow-empty", "-m", "remote advance 2"],
            cwd=repo_path,
        )
        remote_tip = call_quietly(["git", "rev-parse", "HEAD"], cwd=repo_path).strip()
        call_quietly(["git", "push", "origin", "main"], cwd=repo_path)
        call_quietly(["git", "reset", "--hard", "HEAD~2"], cwd=repo_path)

        output = self.call(
            [
                self.update_checkout_path,
                "--config",
                self.config_path,
                "--source-root",
                self.worktree_path,
                "--scheme",
                "main",
            ]
        )

        worktree_repo_path = os.path.join(self.worktree_path, "repo1")
        worktree_head = call_quietly(
            ["git", "rev-parse", "HEAD"], cwd=worktree_repo_path
        ).strip()
        self.assertEqual(worktree_head, remote_tip)
        self.assertIn(
            "Warning: could not check out 'main' as a branch; "
            "using a detached HEAD.",
            output,
        )

    def setUp(self):
        super(WorktreeTestCase, self).setUp()
        self.worktree_path = os.path.join(self.workspace, WORKTREE_NAME)
        setup_worktree(self.workspace, self.local_path, WORKTREE_NAME)

    def tearDown(self):
        teardown_worktree(self.workspace, self.local_path, WORKTREE_NAME)
        super(WorktreeTestCase, self).tearDown()
