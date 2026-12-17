# utils/update_checkout.py - Utility to update local checkouts --*- python -*-
#
# This source file is part of the Swift.org open source project
#
# Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
# Licensed under Apache License v2.0 with Runtime Library Exception
#
# See https://swift.org/LICENSE.txt for license information
# See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors

import difflib
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import subprocess
import sys
import traceback
from typing import Any, Dict, Hashable, Optional, List, Tuple, Union

from .cli_arguments import CliArguments
from .git_command import Git, GitException, is_any_repository_locked, is_commit_hash
from .retry import NonRetryableError, exponential_retry
from .runner_arguments import AdditionalSwiftSourcesArguments, UpdateArguments
from .parallel_runner import ParallelRunner
from .commands import status


SCRIPT_FILE = Path(__file__).absolute()
SCRIPT_DIR = SCRIPT_FILE.parent


class SkippedReason:
    def __init__(self, repo_name: str, reason: str):
        self.repo_name = repo_name
        self.reason = reason

    @staticmethod
    def print_skipped_repositories(skipped_reasons: List["SkippedReason"], step: str):
        if not skipped_reasons:
            return
        print(f"Skipped {step}:")
        for reason in skipped_reasons:
            print(f"  '{reason.repo_name}' - {reason.reason}")


def confirm_tag_in_repo(repo_path: Path, tag: str, repo_name: str) -> Optional[str]:
    """Confirm that a given tag exists in a git repository. This function
    assumes that the repository is already a current working directory before
    it's called.

    Args:
        repo_path (Path): path to the repository
        tag (str): tag to look up in the repository
        repo_name (str): name the repository for the look up, used for logging

    Returns:
        str | None: returns `tag` argument value or `None` if the tag doesn't
        exist.
    """

    tag_exists, _, _ = Git.run(
        repo_path, ["ls-remote", "--tags", "origin", tag], fatal=True
    )
    if not tag_exists:
        print(
            "Tag '"
            + tag
            + "' does not exist for '"
            + repo_name
            + "', just updating regularly"
        )
        return None
    return tag


def find_rev_by_timestamp(
    repo_path: Path, timestamp: str, repo_name: str, refspec: str
) -> str:
    refspec_exists = True
    try:
        Git.run(repo_path, ["rev-parse", "--verify", refspec])
    except Exception:
        refspec_exists = False
    args = ["log", "-1", "--format=%H", "--first-parent", "--before=" + timestamp]
    if refspec_exists:
        args.append(refspec)
    rev, _, _ = Git.run(repo_path, args, fatal=True)
    if rev:
        return rev
    else:
        raise RuntimeError("No rev in %s before timestamp %s" % (repo_name, timestamp))


def output_prefix(repo_name: str):
    return f"[{repo_name}] ".ljust(40)


def get_pr_branch(
    *,
    repo_path: Path,
    repo_name: str,
    pr_id: str,
    base_branch: str,
):
    prefix = output_prefix(repo_name)
    is_shallow_repository = Git.is_shallow(repo_path=repo_path)
    pr_merge_ref_name = f"pull/{pr_id}/merge"
    local_pr_merge_ref = f"refs/remotes/origin/{pr_merge_ref_name}"

    # 1. Fetch the PR merge ref.
    Git.run(
        repo_path,
        [
            "fetch",
            "origin",
            # Overwrite the ref if it already exists.
            "--force",
            # If we omitted the depth and the local repository was shallow, this
            # command would effectively (and wastefully) unshallow it, so do
            # not fetch more than necessary.
            #
            # If it happens that we need to update the PR merge ref, its parent
            # commits are enough history to find a merge base between it and the
            # PR base branch.
            "--depth=2",
            f"refs/{pr_merge_ref_name}:{local_pr_merge_ref}",
        ],
        echo=True,
        prefix=prefix,
    )

    # 2. Check out a dedicated branch at the PR merge ref, hard-resetting the
    #    branch if it's already checked out or exists.
    pr_branch = "ci_pr_{0}".format(pr_id)
    Git.run(
        repo_path,
        ["checkout", "--force", "-B", pr_branch, local_pr_merge_ref],
        echo=True,
        prefix=prefix,
    )

    # A PR merge ref is up to date if its first parent matches the remote tip
    # of the PR base branch.
    def is_pr_merge_ref_up_to_date():
        # The PR merge ref's first parent is the base branch tip at the time
        # GitHub last computed the ref. If that still matches the current remote
        # base branch tip, the merge ref is up to date and we can skip the
        # re-merge.
        base_parent_object_id, _, _ = Git.run(
            repo_path,
            ["rev-parse", f"{local_pr_merge_ref}^1"],
            echo=True,
            prefix=prefix,
        )
        remote_base_branch_object_id_and_ref, _, _ = Git.run(
            repo_path,
            [
                "ls-remote",
                # This command should fail if no matching refs are found.
                "--exit-code",
                "--heads",
                "origin",
                # Important for disambiguation. Just 'base_branch' matches
                # both 'base_branch' and '*/base_branch'.
                f"refs/heads/{base_branch}",
            ],
            echo=True,
            prefix=prefix,
        )

        remote_base_branch_object_id, _ = remote_base_branch_object_id_and_ref.split()

        return base_parent_object_id == remote_base_branch_object_id

    # 3. Check whether the merge ref is stale. If up to date, that's it.
    if is_pr_merge_ref_up_to_date():
        return pr_branch

    # The PR merge ref is out of date. This path exists because GitHub is not
    # consistent in keeping PR merge refs up to date.
    #
    # 4. If the local repository is non-shallow, fetch the base branch.
    #    Otherwise, fetch and deepen the base branch incrementally until we
    #    find a merge base and until a certain limit.
    deepen_increment = 100
    max_iterations = 10
    for _ in range(max_iterations):
        Git.run(
            repo_path,
            [
                "fetch",
                "origin",
                # This matters only when the local repository is shallow, and
                # has no effect otherwise.
                f"--deepen={deepen_increment}",
                base_branch,
            ],
            echo=True,
            prefix=prefix,
        )

        # If the local repository is non-shallow, we should never be missing a
        # merge base after the above fetch.
        if not is_shallow_repository:
            break

        def merge_base_exists():
            # Exit code 0 means true, 1 means false. Errors are signaled
            # by other exit codes.
            try:
                Git.run(
                    repo_path,
                    ["merge-base", local_pr_merge_ref, f"origin/{base_branch}"],
                    echo=True,
                    prefix=prefix,
                )
                return True
            except GitException as e:
                if e.returncode == 1:
                    return False
                else:
                    raise  # Pass the error up the chain.

        # Do we have a merge base between .
        if merge_base_exists():
            break
    else:
        # This is probably a shallow repository, and the PR merge ref is
        # WAY behind. Give up and ask them to rebase. This seems better than
        # to waste traffic on unshallowing a potentially huge repository
        # like llvm-project on a machine where the checkout is regularly
        # wiped clean.
        raise RuntimeError(
            f"Could not find a merge-base between {local_pr_merge_ref} "
            f"and origin/{base_branch} after deepening by "
            f"{max_iterations * deepen_increment} commits. The PR may be "
            f"too far behind the base branch; please rebase."
        )

    # 5. Merge in the freshly fetched base branch.
    try:
        Git.run(
            repo_path,
            ["merge", f"origin/{base_branch}", "--no-edit"],
            echo=True,
            prefix=prefix,
        )
    except Exception:
        # If the merge fails, odds are there's a conflict. Either way
        # we do not want to proceed. Abort the merge (ignoring errors) to leave
        # a clean working directory behind, and fail with the merge error.
        try:
            Git.run(repo_path, ["merge", "--abort"], echo=True, prefix=prefix)
        except Exception:
            pass
        raise

    return pr_branch


def get_branch_for_repo(
    repo_path: Path,
    config: Dict[str, Any],
    repo_name: str,
    scheme_name: str,
    scheme_map: Optional[Dict[str, str]],
    cross_repos_pr: Dict[str, str],
):
    """Infer, fetch, and return a branch corresponding to a given PR, otherwise
    return a branch found in the config for this repository name.

    Args:
        repo_path (Path): path to the repository
        config (Dict[str, Any]): deserialized `update-checkout-config.json`
        repo_name (str): name of the repository for checking out the branch
        scheme_name (str): name of the scheme to look up in the config
        scheme_map (Dict[str, str] | None): map of repo names to branches to check out
        cross_repos_pr (Dict[str, str]): map of repo ids to PRs to check out

    Returns:
        Tuple[str, bool]: a pair of a checked out branch and a boolean
        indicating whether this repo matched any `cross_repos_pr`.
    """

    cross_repo = False
    repo_branch = scheme_name
    if scheme_map:
        scheme_branch = scheme_map[repo_name]
        remote_repo_id = config["repos"][repo_name]["remote"]["id"]
        if remote_repo_id in cross_repos_pr:
            cross_repo = True
            pr_id = cross_repos_pr[remote_repo_id]
            repo_branch = get_pr_branch(
                repo_path=repo_path,
                repo_name=repo_name,
                pr_id=pr_id,
                base_branch=scheme_branch,
            )
        else:
            repo_branch = scheme_branch

    return repo_branch, cross_repo


def fetch_tag_args(pool_args: UpdateArguments, need_tags: bool = True) -> List[str]:
    """Return the tag options for a 'git fetch' in update_single_repository.

    With '--skip-tags', this is '--no-tags' rather than nothing, because git
    otherwise still fetches tags that point into the fetched history.
    Otherwise it is '--tags' when the fetch needs tags, and nothing when it
    doesn't.
    """
    if pool_args.skip_tags:
        return ["--no-tags"]
    return ["--tags"] if need_tags else []


def update_single_repository(pool_args: UpdateArguments):
    verbose = pool_args.verbose
    repo_name = pool_args.repo_name

    repo_path = pool_args.source_root.joinpath(repo_name)
    if not repo_path.is_dir() or repo_path.is_symlink():
        return

    try:
        prefix = output_prefix(repo_name)
        if verbose:
            print(f"{prefix}Updating '{repo_path}'")

        # Options for every 'git fetch' below that limit how much history
        # and how many blobs are downloaded.
        fetch_history_args = []
        if pool_args.skip_history:
            fetch_history_args.extend(["--depth", "1"])
        if pool_args.partial_clone:
            fetch_history_args.extend(["--filter", "blob:none"])

        cross_repo = False
        checkout_target = None
        if pool_args.tag:
            checkout_target = confirm_tag_in_repo(repo_path, pool_args.tag, repo_name)
        elif pool_args.scheme_name:
            checkout_target, cross_repo = get_branch_for_repo(
                repo_path,
                pool_args.config,
                repo_name,
                pool_args.scheme_name,
                pool_args.scheme_map,
                pool_args.cross_repos_pr,
            )
            if pool_args.timestamp:
                checkout_target = find_rev_by_timestamp(
                    repo_path, pool_args.timestamp, repo_name, checkout_target
                )

        # The '--clean' and '--stash' options
        # 1. clear the index and working tree ('--stash' stashes those
        #   changes rather than discarding them)
        # 2. delete ignored files
        # 3. abort an ongoing rebase
        if pool_args.clean or pool_args.stash:

            def run_for_repo_and_each_submodule_rec(args: List[str]):
                Git.run(repo_path, args, echo=verbose, prefix=prefix)
                Git.run(
                    repo_path,
                    ["submodule", "foreach", "--recursive", "git"] + args,
                    echo=verbose,
                    prefix=prefix,
                )

            if pool_args.stash:
                # Stash tracked and untracked changes.
                run_for_repo_and_each_submodule_rec(["stash", "-u"])
            elif pool_args.clean:
                # Delete tracked changes.
                run_for_repo_and_each_submodule_rec(["reset", "--hard", "HEAD"])

            # Delete untracked changes and ignored files.
            run_for_repo_and_each_submodule_rec(["clean", "-fdx"])
            del run_for_repo_and_each_submodule_rec

            # It is possible to reset --hard and still be mid-rebase.
            try:
                Git.run(repo_path, ["rebase", "--abort"], echo=verbose, prefix=prefix)
            except Exception:
                pass

        if checkout_target:
            Git.run(repo_path, ["status", "--porcelain", "-uno"])

            # Some of the projects switch branches/tags when they
            # are updated. Local checkout might not have that tag/branch
            # fetched yet, so let's attempt to fetch before attempting
            # checkout.
            try:
                Git.run(
                    repo_path, ["rev-parse", "--verify", checkout_target], echo=verbose
                )
            except Exception:
                # The target isn't known locally. This can happen when the
                # repo was cloned with --single-branch (e.g. via
                # --skip-history) and we now need a different branch or tag.
                # Fetch the ref explicitly.
                is_tag, _, _ = Git.run(
                    repo_path,
                    ["ls-remote", "--tags", "origin", checkout_target],
                )
                if is_tag:
                    Git.run(
                        repo_path,
                        [
                            "fetch",
                            "--recurse-submodules=yes",
                            "origin",
                            f"+refs/tags/{checkout_target}"
                            f":refs/tags/{checkout_target}",
                        ]
                        + fetch_history_args,
                        echo=verbose,
                        prefix=prefix,
                    )
                elif not is_commit_hash(checkout_target):
                    Git.run(
                        repo_path,
                        [
                            "fetch",
                            "--recurse-submodules=yes",
                        ]
                        + fetch_tag_args(pool_args)
                        + [
                            "origin",
                            f"+refs/heads/{checkout_target}"
                            f":refs/remotes/origin/{checkout_target}",
                        ]
                        + fetch_history_args,
                        echo=verbose,
                        prefix=prefix,
                    )
                    # Shallow clones do not auto-create a local tracking branch
                    # on checkout. Check if it exists if not set up tracking.
                    # --list output is empty string if the branch doesn't exist,
                    # non-empty if it does.
                    existing_branch, _, _ = Git.run(
                        repo_path,
                        ["branch", "--list", checkout_target],
                    )
                    if not existing_branch:
                        Git.run(
                            repo_path,
                            [
                                "branch",
                                checkout_target,
                                f"refs/remotes/origin/{checkout_target}",
                            ],
                            echo=verbose,
                            prefix=prefix,
                        )
                else:
                    Git.run(
                        repo_path,
                        ["fetch", "--recurse-submodules=yes"]
                        + fetch_tag_args(pool_args)
                        + fetch_history_args,
                        echo=verbose,
                        prefix=prefix,
                    )

            try:
                Git.run(
                    repo_path,
                    ["checkout", checkout_target],
                    echo=verbose,
                    prefix=prefix,
                )
            except Exception:
                try:
                    revision, _, _ = Git.run(repo_path, ["rev-parse", checkout_target])
                    Git.run(
                        repo_path, ["checkout", revision], echo=verbose, prefix=prefix
                    )
                except Exception:
                    raise

        # It's important that we checkout, fetch, and rebase, in order.
        # .git/FETCH_HEAD updates the not-for-merge attributes based on
        # which branch was checked out during the fetch. Without history, the
        # tags are not needed, and fetching each of them at depth 1 takes
        # minutes in the larger repositories.
        Git.run(
            repo_path,
            ["fetch", "--recurse-submodules=yes"]
            + fetch_tag_args(pool_args, need_tags=not pool_args.skip_history)
            + fetch_history_args,
            echo=verbose,
            prefix=prefix,
        )

        # If we were asked to reset to the specified branch, do the hard
        # reset and return.
        if checkout_target and pool_args.reset_to_remote and not cross_repo:
            full_target = full_target_name(repo_path, "origin", checkout_target)
            Git.run(
                repo_path, ["reset", "--hard", full_target], echo=verbose, prefix=prefix
            )
            return

        # Query whether we have a "detached HEAD", which will mean that
        # we previously checked out a tag rather than a branch.
        detached_head = False
        try:
            # This git command returns error code 1 if HEAD is detached.
            # Otherwise there was some other error, and we need to handle
            # it like other command errors.
            Git.run(repo_path, ["symbolic-ref", "-q", "HEAD"])
        except GitException as e:
            if e.returncode == 1:
                detached_head = True
            else:
                raise  # Pass this error up the chain.

        # If we have a detached HEAD in this repository, we don't want
        # to rebase. With a detached HEAD, the fetch will have marked
        # all the branches in FETCH_HEAD as not-for-merge, and the
        # "git rebase FETCH_HEAD" will try to rebase the tree from the
        # default branch's current head, making a mess.

        # Prior to Git 2.6, this is the way to do a "git pull
        # --rebase" that respects rebase.autostash.  See
        # http://stackoverflow.com/a/30209750/125349
        if not cross_repo and not detached_head:
            dirty, _, _ = Git.run(
                repo_path, ["status", "--porcelain", "--untracked-files=no"]
            )
            if dirty.strip():
                raise NonRetryableError(
                    f"[{repo_name}] Cannot rebase '{repo_name}': working directory "
                    "has uncommitted changes. Commit or stash them, or rerun with "
                    "--stash or --clean."
                )
            Git.run(repo_path, ["rebase", "FETCH_HEAD"], echo=verbose, prefix=prefix)
        elif detached_head and verbose:
            print(
                prefix + "Detached HEAD; probably checked out a tag. No need "
                "to rebase."
            )

        Git.run(
            repo_path,
            ["submodule", "update", "--recursive"],
            echo=verbose,
            prefix=prefix,
        )
    except NonRetryableError:
        raise
    except Exception:
        if verbose:
            print('Error on repo "%s": %s' % (repo_path, traceback.format_exc()))
        raise


def get_timestamp_to_match(match_timestamp: bool, source_root: Path):
    """Computes a timestamp of the last commit on the current branch in
    the `swift` repository.

    Args:
        match_timestamp (bool): value of `--match-timestamp` to check.
        source_root (Path): directory that contains sources of the Swift project.

    Returns:
        str | None: a timestamp of the last commit of `swift` repository if
        `match_timestamp` argument has a value, `None` if `match_timestamp` is
        falsy.
    """
    if not match_timestamp:
        return None
    swift_repo_path = source_root.joinpath("swift")
    output, _, _ = Git.run(swift_repo_path, ["log", "-1", "--format=%cI"], fatal=True)
    return output


def get_scheme_map(
    config: Dict[str, Any], scheme_name: str
) -> Optional[Dict[str, str]]:
    """Find a mapping from repository IDs to branches in the config.

    Args:
        config (Dict[str, Any]): deserialized `update-checkout-config.json`
        scheme_name (str): name of the scheme to look up in `config`

    Returns:
        Dict[str, str]: a mapping from repos to branches for the given scheme.
    """

    if scheme_name:
        # This loop is only correct, since we know that each alias set has
        # unique contents. This is checked by validate_config. Thus the first
        # branch scheme data that has scheme_name as one of its aliases is
        # the only possible correct answer.
        for v in config["branch-schemes"].values():
            if scheme_name in v["aliases"]:
                return v["repos"]

    return None


def get_scheme_map_or_exit(
    config: Dict[str, Any], scheme_name: str
) -> Dict[str, str]:
    """Like `get_scheme_map`, but exits with an error if the scheme is unknown.

    Args:
        config (Dict[str, Any]): deserialized `update-checkout-config.json`
        scheme_name (str): name of the scheme to look up in `config`

    Returns:
        Dict[str, str]: a mapping from repos to branches for the given scheme.
    """

    scheme_map = get_scheme_map(config, scheme_name)
    if scheme_map is not None:
        return scheme_map

    print(
        f"update-checkout error: unknown branch scheme '{scheme_name}'. "
        "Add it to 'branch-schemes' in update-checkout-config.json, or pass "
        "an existing scheme with --scheme."
    )
    aliases = [
        alias for v in config["branch-schemes"].values() for alias in v["aliases"]
    ]
    close_matches = difflib.get_close_matches(scheme_name, aliases, n=5)
    if close_matches:
        print("Did you mean one of: " + ", ".join(close_matches) + "?")
    sys.exit(1)


def check_missing_clones(
    args: CliArguments, config: Dict[str, Any], scheme_map: Dict[str, Any]
) -> List[str]:
    """
    Verify that all repositories defined in the scheme map are present in the
    source root directory.

    This function respects explicitly skipped repositories and platform
    restrictions: if the repo is skipped or the current platform is not listed
    for a repo, that repo is ignored.

    Args:
        args (CliArguments): Parsed CLI arguments.
        config (Dict[str, Any]): deserialized `update-checkout-config.json`.
        scheme_map (Dict[str, str] | None): map of repo names to branches.

    Returns:
        List[str]: the names of the scheme's repositories that are not present
            in the source root.
    """

    missing = []
    for repo in scheme_map:
        if should_skip_repo(args, config, repo):
            continue
        if not args.source_root.joinpath(repo).exists():
            missing.append(repo)
    return missing


def _check_git_config(
    args: CliArguments, config: Dict[str, Any], scheme_map: Dict[str, Any]
):
    """
    Verify git configuration for all cloned repositories.
    Warns if core.symlinks or core.autocrlf are not set correctly.

    Args:
        args (CliArguments): Parsed CLI arguments.
        config (Dict[str, Any]): deserialized `update-checkout-config.json`.
        scheme_map (Dict[str, str] | None): map of repo names to branches to check out.
    """

    git_configs = {
        "core.symlinks": "true",
        "core.autocrlf": "false",
    }

    for repo in scheme_map:
        if should_skip_repo(args, config, repo):
            continue

        repo_path = args.source_root.joinpath(repo)
        if not repo_path.exists():
            continue

        for config_key, expected_value in git_configs.items():
            try:
                output = subprocess.check_output(
                    ["git", "-C", str(repo_path), "config", "--get", config_key],
                    text=True,
                    stderr=subprocess.DEVNULL,
                )
                if expected_value not in output:
                    print(
                        f"[WARNING] '{repo}' was not cloned with "
                        f"'{config_key}={expected_value}'. "
                        "This can cause build/tests failures."
                    )
            except subprocess.CalledProcessError:
                pass


def should_skip_repo(args: CliArguments, config: Dict[str, Any], repo: str) -> bool:
    """Check if a repository should be skipped based on platform or skip list."""
    if repo in args.skip_repository_list:
        return True

    repo_config = config["repos"].get(repo, {})
    if "platforms" in repo_config:
        current_platform = platform.system()
        if current_platform not in repo_config["platforms"]:
            return True

    return False


def _move_llvm_project_to_first_index(
    pool_args: Union[List[UpdateArguments], List[AdditionalSwiftSourcesArguments]],
):
    llvm_project_idx = None
    for i in range(len(pool_args)):
        if pool_args[i].repo_name == "llvm-project":
            llvm_project_idx = i
            break
    if llvm_project_idx is not None:
        pool_args.insert(0, pool_args.pop(llvm_project_idx))


def update_all_repositories(
    args: CliArguments,
    config: Dict[str, Any],
    scheme_name: str,
    scheme_map: Optional[Dict[str, Any]],
    cross_repos_pr: Dict[str, str],
) -> Tuple[List[SkippedReason], List[Union[Exception, None]]]:
    skipped_repositories = []
    pool_args: List[UpdateArguments] = []
    timestamp = get_timestamp_to_match(args.match_timestamp, args.source_root)
    for repo_name in config["repos"].keys():
        if repo_name in args.skip_repository_list:
            skipped_repositories.append(
                SkippedReason(
                    repo_name,
                    "requested by user",
                )
            )
            continue

        # If the repository is not listed in the branch-scheme, skip it.
        if scheme_map and repo_name not in scheme_map:
            # If the repository exists locally, notify we are skipping it.
            if args.source_root.joinpath(repo_name).is_dir():
                skipped_repositories.append(
                    SkippedReason(
                        repo_name,
                        f"repository not listed in the {scheme_name} branch-scheme",
                    )
                )
            continue

        my_args = UpdateArguments(
            source_root=args.source_root,
            config=config,
            repo_name=repo_name,
            scheme_name=scheme_name,
            scheme_map=scheme_map,
            tag=args.tag,
            timestamp=timestamp,
            reset_to_remote=args.reset_to_remote,
            clean=args.clean,
            stash=args.stash,
            cross_repos_pr=cross_repos_pr,
            skip_history=args.skip_history,
            skip_tags=args.skip_tags,
            partial_clone=args.partial_clone,
            output_prefix="Updating",
            verbose=args.verbose,
        )
        pool_args.append(my_args)

    locked_repositories = is_any_repository_locked(pool_args)
    if len(locked_repositories) > 0:
        return skipped_repositories, [
            Exception(f"'{repo_name}' is locked by git. Cannot update it.")
            for repo_name in locked_repositories
        ]
    _move_llvm_project_to_first_index(pool_args)
    retried_update = exponential_retry(max_retries=args.max_retries, base_delay=args.retry_base_delay)(
        update_single_repository
    )
    return (
        skipped_repositories,
        ParallelRunner(retried_update, pool_args, args.n_processes).run(),
    )


def obtain_additional_swift_sources(pool_args: AdditionalSwiftSourcesArguments):
    args = pool_args.args
    repo_name = pool_args.repo_name
    repo_branch = pool_args.repo_branch
    verbose = pool_args.verbose
    skip_tags = args.skip_tags
    remote = pool_args.remote

    env = dict(os.environ)
    env.update({"GIT_TERMINAL_PROMPT": "0"})

    if verbose:
        print("Cloning '" + pool_args.repo_name + "'")

    if args.skip_history:
        filter_args = ["--filter", "blob:none"] if args.partial_clone else []
        if is_commit_hash(repo_branch):
            Git.run(
                args.source_root,
                [
                    "clone",
                    "--config",
                    "core.symlinks=true",
                    "--config",
                    "core.autocrlf=false",
                    "--depth",
                    "1",
                    remote,
                    repo_name,
                ]
                + filter_args
                + (["--no-tags"] if skip_tags else []),
                env=env,
                echo=verbose,
            )
            repo_path = args.source_root.joinpath(repo_name)
            Git.run(
                repo_path,
                ["fetch", "--depth", "1", "origin", repo_branch] + filter_args,
                env=env,
                echo=verbose,
            )
            Git.run(repo_path, ["checkout", repo_branch], env=env, echo=verbose)
        else:
            Git.run(
                args.source_root,
                [
                    "clone",
                    "--config",
                    "core.symlinks=true",
                    "--config",
                    "core.autocrlf=false",
                    "--recursive",
                    "--depth",
                    "1",
                    "--single-branch",
                    "--branch",
                    repo_branch,
                    remote,
                    repo_name,
                ]
                + filter_args
                + (["--no-tags"] if skip_tags else []),
                env=env,
                echo=verbose,
            )
    elif args.use_submodules:
        Git.run(
            args.source_root,
            ["submodule", "add", remote, repo_name]
            + (["--no-tags"] if skip_tags else []),
            env=env,
            echo=verbose,
        )
    else:
        filter_args = ["--filter", "blob:none"] if args.partial_clone else []
        Git.run(
            args.source_root,
            [
                "clone",
                "--config",
                "core.symlinks=true",
                "--config",
                "core.autocrlf=false",
                "--recursive",
                remote,
                repo_name,
            ]
            + filter_args
            + (["--no-tags"] if skip_tags else []),
            env=env,
            echo=verbose,
        )

    repo_path = args.source_root.joinpath(repo_name)
    if pool_args.scheme_name:
        src_path = repo_path.joinpath(".git")
        Git.run(
            args.source_root,
            [
                "--git-dir",
                str(src_path),
                "--work-tree",
                str(repo_path),
                "checkout",
                repo_branch,
            ],
            env=env,
        )
    Git.run(repo_path, ["submodule", "update", "--recursive"], env=env)


def remote_url_for_repo(
    repo_name: str,
    remote_repo_info: Dict[str, Any],
    config: Dict[str, Any],
    clone_with_ssh: bool,
) -> str:
    """Computes the URL to clone the given repository from.

    By default, the URL is interpolated from the top-level clone pattern that
    matches the requested protocol and the repository's remote "id". A
    repository can override that URL entirely, either per-protocol
    ("ssh-url", "https-url") or for both protocols at once ("url"). When both
    kinds of override are present, the one matching the requested protocol
    wins; when only the override for the other protocol is present, it is used
    as a last resort, since an override is always more specific than the
    interpolated URL.
    """

    # A configuration that does not provide an https clone pattern only
    # supports ssh, so pick the ssh overrides in that case as well.
    use_ssh = clone_with_ssh or "https-clone-pattern" not in config

    if use_ssh:
        url_keys = ["ssh-url", "url", "https-url"]
    else:
        url_keys = ["https-url", "url", "ssh-url"]

    for url_key in url_keys:
        if url_key in remote_repo_info:
            return remote_repo_info[url_key]

    if "id" not in remote_repo_info:
        raise RuntimeError(
            "'remote' for '{0}' must have an 'id', 'url', 'ssh-url' or "
            "'https-url' item".format(repo_name)
        )

    clone_pattern_key = "ssh-clone-pattern" if use_ssh else "https-clone-pattern"
    return config[clone_pattern_key] % remote_repo_info["id"]


def obtain_all_additional_swift_sources(
    args: CliArguments,
    config: Dict[str, Any],
    scheme_name: str,
    skip_repository_list: List[str],
):
    skipped_repositories = []
    pool_args = []
    retried_obtain = exponential_retry(max_retries=args.max_retries, base_delay=args.retry_base_delay)(
        obtain_additional_swift_sources
    )
    for repo_name, repo_info in config["repos"].items():
        repo_path = args.source_root.joinpath(repo_name)
        if repo_name in skip_repository_list:
            skipped_repositories.append(SkippedReason(repo_name, "requested by user"))
            continue

        if args.use_submodules:
            repo_exists = False
            submodules_status, _, _ = Git.run(
                repo_path, ["submodule", "status"], fatal=True
            )
            if submodules_status:
                for line in submodules_status.splitlines():
                    if line[0].endswith(repo_name):
                        repo_exists = True
                        break

        else:
            repo_exists = repo_path.joinpath(".git").exists()

        if repo_exists:
            skipped_repositories.append(
                SkippedReason(repo_name, "directory already exists")
            )
            continue

        remote = remote_url_for_repo(
            repo_name, repo_info["remote"], config, args.clone_with_ssh
        )

        repo_branch: Optional[str] = None
        repo_not_in_scheme = False
        if scheme_name:
            for v in config["branch-schemes"].values():
                if scheme_name not in v["aliases"]:
                    continue
                # If repo is not specified in the scheme, skip cloning it.
                if repo_name not in v["repos"]:
                    repo_not_in_scheme = True
                    continue
                repo_branch = v["repos"][repo_name]
                break
            else:
                repo_branch = scheme_name
        if repo_not_in_scheme:
            continue

        if repo_branch is None:
            raise RuntimeError("repo_branch is None")

        new_args = AdditionalSwiftSourcesArguments(
            args=args,
            source_root=args.source_root,
            repo_name=repo_name,
            repo_info=repo_info,
            repo_branch=repo_branch,
            remote=remote,
            scheme_name=scheme_name,
            skip_repository_list=skip_repository_list,
            output_prefix="Cloning",
            verbose=args.verbose,
        )

        if args.use_submodules:
            retried_obtain(new_args)
        else:
            pool_args.append(new_args)

    # Only use `ParallelRunner` when submodules are not used, since `.git` dir
    # can't be accessed concurrently.
    if args.use_submodules:
        return [], None
    if not pool_args:
        print("Not cloning any repositories.")
        return [], None

    _move_llvm_project_to_first_index(pool_args)
    return (
        skipped_repositories,
        ParallelRunner(retried_obtain, pool_args, args.n_processes).run(),
    )


def dump_repo_hashes(
    args: CliArguments, config: Dict[str, Any], branch_scheme_name: str = "repro"
):
    """
    Dumps the current state of the repo into a new config file that contains a
    main branch scheme with the relevant branches set to the appropriate
    hashes.
    """
    new_config = {}
    config_copy_keys = ["ssh-clone-pattern", "https-clone-pattern", "repos"]
    for config_copy_key in config_copy_keys:
        new_config[config_copy_key] = config[config_copy_key]
    repos = {}
    repos = repo_hashes(args, config)
    branch_scheme = {"aliases": [branch_scheme_name], "repos": repos}
    new_config["branch-schemes"] = {branch_scheme_name: branch_scheme}
    json.dump(new_config, sys.stdout, indent=4)


def repo_hashes(args: CliArguments, config: Dict[str, Any]) -> Dict[str, str]:
    repos = {}
    for repo_name, _ in sorted(config["repos"].items(), key=lambda x: x[0]):
        repo_path = args.source_root.joinpath(repo_name)
        if repo_path.exists():
            h, _, _ = Git.run(repo_path, ["rev-parse", "HEAD"], fatal=True)
        else:
            h = "skip"
        repos[repo_name] = str(h)
    return repos


def describe_local_merge_commit(repo_path: Path, commit: str) -> Optional[str]:
    """If `commit` is a merge commit that is not reachable from any remote
    branch, describe its parents.

    CI checks out pull requests as temporary merge commits of the PR into its
    base branch (e.g. GitHub's `pull/<id>/merge` refs). Those commits do not
    exist upstream, so printing only their hash makes it hard to tell which
    base branch commit a build was based on.

    Returns:
        str | None: a description of the merge commit's base and PR head, or
        `None` if `commit` is not such a merge commit.
    """

    def is_on_upstream_branch(rev: str) -> bool:
        # PR refs (e.g. 'origin/pull/<id>/merge' fetched by `get_pr_branch`,
        # or 'origin/pr/<id>' fetched by CI) are remote-tracking branches too,
        # but they do not count as upstream history.
        output, _, _ = Git.run(
            repo_path,
            ["branch", "--remotes", "--format=%(refname:short)", "--contains", rev],
        )
        return any(
            not re.match(r"^[^/]+/(pull|pr)/", branch)
            for branch in output.splitlines()
        )

    try:
        parents, _, _ = Git.run(repo_path, ["log", "-1", "--format=%P", commit])
        parents = parents.split()
        if len(parents) < 2 or is_on_upstream_branch(commit):
            return None
        base = next((p for p in parents if is_on_upstream_branch(p)), parents[0])
    except Exception:
        return None
    others = ", ".join(p for p in parents if p != base)
    return f"(local merge of {others} into base {base})"


def print_repo_hashes(args: CliArguments, config: Dict[str, Any]):
    repos = repo_hashes(args, config)
    max_length = max(len(name) for name in repos.keys())
    for repo_name, repo_hash in sorted(repos.items(), key=lambda x: x[0]):
        line = f"{repo_name:<{max_length + 1}}: {repo_hash}"
        if repo_hash != "skip":
            merge_description = describe_local_merge_commit(
                args.source_root.joinpath(repo_name), repo_hash
            )
            if merge_description:
                line += f" {merge_description}"
        print(line)


def merge_no_duplicates(
    a: Dict[Hashable, Any], b: Dict[Hashable, Any]
) -> Dict[Hashable, Any]:
    result = {**a}
    for key, value in b.items():
        if key in a:
            raise ValueError(f"Duplicate scheme {key}")

        result[key] = value
    return result


def merge_config(config: Dict[str, Any], new_config: Dict[str, Any]) -> Dict[str, Any]:
    """
    Merge two configs, with a 'last-wins' strategy.

    The branch-schemes are rejected if they define duplicate schemes.
    """

    result = {**config}
    for key, value in new_config.items():
        if key == "branch-schemes":
            # We reject duplicates here since this is the most conservative
            # behavior, so it can be relaxed in the future.
            # TODO: Another semantics might be nicer, define that as it is needed.
            result[key] = merge_no_duplicates(config.get(key, {}), value)
        elif key == "repos":
            # The "repos" object is last-wins on a key-by-key basis
            result[key] = {**config.get(key, {}), **value}
        else:
            # Anything else is just last-wins
            result[key] = value

    return result


def validate_config(config: Dict[str, Any]):
    # Make sure that our branch-names are unique.
    scheme_names = config["branch-schemes"].keys()
    if len(scheme_names) != len(set(scheme_names)):
        raise RuntimeError("Configuration file has duplicate schemes?!")

    # Ensure the branch-scheme name is also an alias
    # This guarantees sensible behavior of update_repository_to_scheme when
    # the branch-scheme is passed as the scheme name
    for scheme_name in config["branch-schemes"].keys():
        if scheme_name not in config["branch-schemes"][scheme_name]["aliases"]:
            raise RuntimeError(
                'branch-scheme name: "{0}" must be an alias ' "too.".format(scheme_name)
            )

    # Then make sure the alias names used by our branches are unique.
    seen: Dict[str, Any] = dict()
    for scheme_name, scheme in config["branch-schemes"].items():
        aliases = scheme["aliases"]
        for alias in aliases:
            if alias in seen:
                raise RuntimeError(
                    "Configuration file defines the alias {0} "
                    "in both the {1} scheme and the {2} scheme?!".format(
                        alias, seen[alias], scheme_name
                    )
                )
            else:
                seen[alias] = scheme_name


def load_config(configs: List[str]) -> Dict[str, Any]:
    """Loads and merges update-checkout configuration files.

    Args:
        configs (List[str]): configuration file paths. When empty, the
            update-checkout-config.json shipped alongside update-checkout is
            used.

    Returns:
        Dict[str, Any]: the merged, validated configuration.
    """

    if not configs:
        configs = [str(SCRIPT_DIR.parent.joinpath("update-checkout-config.json"))]
    config: Dict[str, Any] = {}
    for config_path in configs:
        with open(config_path) as f:
            config = merge_config(config, json.load(f))
    validate_config(config)
    return config


def hash_files(paths: List[Path]) -> Dict[Path, Optional[str]]:
    """Map each path to a digest of its contents (None if unreadable)."""
    result: Dict[Path, Optional[str]] = {}
    for path in paths:
        try:
            result[path] = hashlib.sha256(path.read_bytes()).hexdigest()
        except OSError:
            result[path] = None
    return result


def hash_config(config: Dict[str, Any]) -> str:
    """A digest of the contents of a loaded configuration."""
    return hashlib.sha256(
        json.dumps(config, sort_keys=True).encode("utf-8")
    ).hexdigest()


def script_file_paths() -> List[Path]:
    """The files that make up update-checkout itself."""
    paths = sorted(SCRIPT_DIR.rglob("*.py"))
    paths.append(SCRIPT_DIR.parent.parent.joinpath("update-checkout"))
    return paths


def restart_script():
    """Re-exec update-checkout so that it picks up its updated sources."""
    print("update-checkout has been updated; restarting.", flush=True)
    sys.stdout.flush()
    sys.stderr.flush()
    argv = [sys.executable] + sys.argv
    if sys.platform == "win32":
        # os.execv doesn't behave like a real exec on Windows.
        sys.exit(subprocess.call(argv))
    os.execv(sys.executable, argv)


def full_target_name(repo_path: Path, remote: str, target: str) -> str:
    branch, _, _ = Git.run(repo_path, ["branch", "--list", target], fatal=True)
    branch = branch.replace("* ", "")
    if branch == target:
        name = "%s/%s" % (remote, target)
        return name

    # This is either a tag or commit hash -- we can use it as is
    return target


def skip_list_for_platform(config: Dict[str, Any], all_repos: bool) -> List[str]:
    """Computes a list of repositories to skip when updating or cloning, if not
    overridden by `--all-repositories` CLI argument.

    Args:
        config (Dict[str, Any]): deserialized `update-checkout-config.json`
        all_repos (bool): include all repositories.

    Returns:
        List[str]: a resulting list of repositories to skip or empty list if
        `all_repos` is not empty.
    """

    if all_repos:
        return []  # Do not skip any platform-specific repositories

    # If there is a platforms key only include the repo if the
    # platform is in the list
    skip_list = []
    platform_name = platform.system()

    for repo_name, repo_info in config["repos"].items():
        if "platforms" in repo_info:
            if platform_name not in repo_info["platforms"]:
                print("Skipping", repo_name, "on", platform_name)
                skip_list.append(repo_name)
            else:
                print("Including", repo_name, "on", platform_name)

    return skip_list


def main() -> int:
    args = CliArguments.parse_args()

    if args.command == "status":
        return status.StatusCommand(args).run()

    if not args.scheme:
        if args.reset_to_remote:
            print(
                "update-checkout usage error: --reset-to-remote must "
                "specify --scheme=foo"
            )
            sys.exit(1)
        if args.match_timestamp:
            # without a scheme, we won't be able match timestamps forward in
            # time, which is an annoying footgun for bisection etc.
            print(
                "update-checkout usage error: --match-timestamp must "
                "specify --scheme=foo"
            )
            sys.exit(1)

    config = load_config(args.configs)

    cross_repos_pr: Dict[str, str] = {}
    if args.github_comment:
        regex_pr = (
            r"(apple/[-a-zA-Z0-9_]+/pull/\d+"
            r"|apple/[-a-zA-Z0-9_]+#\d+"
            r"|swiftlang/[-a-zA-Z0-9_]+/pull/\d+"
            r"|swiftlang/[-a-zA-Z0-9_]+#\d+)"
        )
        repos_with_pr = re.findall(regex_pr, args.github_comment)
        print("Found related pull requests:", str(repos_with_pr))
        repos_with_pr = [pr.replace("/pull/", "#") for pr in repos_with_pr]
        cross_repos_pr = dict(pr.split("#") for pr in repos_with_pr)

    # If branch is None, default to using the default branch alias
    # specified by our configuration file.
    scheme_name = args.scheme
    if scheme_name is None:
        scheme_name = config["default-branch-scheme"]

    scheme_map = get_scheme_map_or_exit(config, scheme_name)

    # Updating the swift repository can change update-checkout itself or its
    # configuration, so remember what they looked like when we started.
    script_hashes = hash_files(script_file_paths())

    fail_count = 0

    @exponential_retry(max_retries=args.max_retries, base_delay=args.retry_base_delay)
    def do_checkout() -> int:
        nonlocal config, scheme_map, script_hashes, fail_count
        clone_results = None
        skip_repo_list = []
        if args.clone or args.clone_with_ssh:
            skip_repo_list = skip_list_for_platform(config, args.all_repositories)
            skip_repo_list.extend(args.skip_repository_list)
            skipped_repositories, clone_results = obtain_all_additional_swift_sources(
                args, config, scheme_name, skip_repo_list
            )
            _check_git_config(args, config, scheme_map)

            SkippedReason.print_skipped_repositories(skipped_repositories, "clone")

        swift_repo_path = args.source_root.joinpath("swift")
        if "swift" not in skip_repo_list and swift_repo_path.exists():
            # Check if `swift` repo itself needs to switch to a cross-repo branch.
            branch_name, cross_repo = get_branch_for_repo(
                swift_repo_path,
                config,
                "swift",
                scheme_name,
                scheme_map,
                cross_repos_pr,
            )

            if cross_repo:
                Git.run(
                    swift_repo_path,
                    ["checkout", branch_name],
                    echo=True,
                    prefix=output_prefix("swift"),
                )

                # Re-read the config after checkout.
                config = load_config(args.configs)
                scheme_map = get_scheme_map_or_exit(config, scheme_name)

        if args.dump_hashes:
            dump_repo_hashes(args, config)
            return 0

        if args.dump_hashes_config:
            dump_repo_hashes(args, config, args.dump_hashes_config)
            return 0

        if check_missing_clones(args=args, config=config, scheme_map=scheme_map):
            print(
                "You don't have all swift sources. "
                "Call this script with --clone to get them."
            )

        # If updating changes the configuration, the set of repositories and
        # the branches/tags we want may be different, so start the update again
        # with the new configuration.  A change to update-checkout itself means
        # we need to restart the whole script to pick up the new code.
        max_config_restarts = 3
        restarts = 0
        config_hash = hash_config(config)
        while True:
            skipped_repositories, update_results = update_all_repositories(
                args, config, scheme_name, scheme_map, cross_repos_pr
            )

            if hash_files(script_file_paths()) != script_hashes:
                if args.restart == "all":
                    restart_script()
                print(
                    "update-checkout has been updated; re-run it to use the"
                    " new version.",
                    flush=True,
                )
                # Don't repeat the message on later passes.
                script_hashes = hash_files(script_file_paths())

            new_config = load_config(args.configs)
            new_config_hash = hash_config(new_config)
            if new_config_hash == config_hash:
                break

            if args.restart == "never":
                print(
                    "Configuration changed; re-run update-checkout to apply"
                    " the changes.",
                    flush=True,
                )
                break

            if restarts >= max_config_restarts:
                print(
                    "update-checkout: configuration keeps changing; "
                    "giving up on restarting the update."
                )
                break
            restarts += 1
            print("Configuration changed; restarting update.", flush=True)
            config = new_config
            config_hash = new_config_hash
            scheme_map = get_scheme_map_or_exit(config, scheme_name)
        SkippedReason.print_skipped_repositories(skipped_repositories, "update")

        fail_count = 0
        fail_count += ParallelRunner.check_results(clone_results, "CLONE")
        fail_count += ParallelRunner.check_results(update_results, "UPDATE")
        if any(
            isinstance(r, NonRetryableError)
            for results in (clone_results, update_results)
            if results is not None
            for r in results
        ):
            raise NonRetryableError()
        return fail_count

    try:
        fail_count = do_checkout()
    except NonRetryableError:
        pass
    if fail_count > 0:
        print("update-checkout failed, fix errors and try again")
    elif not args.dump_hashes and not args.dump_hashes_config:
        print("update-checkout succeeded")
        print_repo_hashes(args, config)
    sys.exit(fail_count)
