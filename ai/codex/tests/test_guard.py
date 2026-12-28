import contextlib
import importlib.machinery
import importlib.util
import io
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch


GUARD = Path(__file__).resolve().parents[1] / "hooks/pr-workflow-guard"
loader = importlib.machinery.SourceFileLoader("codex_guard", str(GUARD))
spec = importlib.util.spec_from_loader(loader.name, loader)
guard = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = guard
loader.exec_module(guard)


class GuardTests(unittest.TestCase):
    def setUp(self):
        guard.judge_against_record.cache_clear()

    def test_draft_and_unrelated_commands_pass(self):
        for command in ['gh pr create --draft --title "test"', "gh pr view 1", "git status", "gh pr ready 1 --undo"]:
            with self.subTest(command=command):
                self.assertIsNone(guard.judge_command(command, Path.cwd()))

    def test_non_draft_and_early_reviewers_are_denied(self):
        for command in ["gh pr create", "gh pr create -d -r reviewer", "gh pr create --draft --reviewer=reviewer", "git status && gh pr create"]:
            with self.subTest(command=command):
                verdict = guard.judge_command(command, Path.cwd())
                self.assertEqual("deny", verdict.decision)

    def test_unverifiable_routes_are_denied(self):
        for command in ["gh pr ready 1 -R org/repo", "gh api graphql -f query='mutation { requestReviews }'", "gh api repos/org/repo/pulls/1/requested_reviewers -X POST"]:
            with self.subTest(command=command):
                self.assertEqual("deny", guard.judge_command(command, Path.cwd()).decision)

    def test_lookup_failure_is_denied(self):
        with patch.object(guard, "resolve_pr_branches", side_effect=LookupError("offline")):
            self.assertEqual("deny", guard.judge_command("gh pr ready 1", Path.cwd()).decision)

    def test_hook_protocol(self):
        payload = {"tool_name": "Bash", "tool_input": {"command": "gh pr create"}, "cwd": str(Path.cwd())}
        result = subprocess.run([sys.executable, str(GUARD), "hook"], input=json.dumps(payload), capture_output=True, text=True)
        self.assertEqual(0, result.returncode)
        output = json.loads(result.stdout)["hookSpecificOutput"]
        self.assertEqual("PreToolUse", output["hookEventName"])
        self.assertEqual("deny", output["permissionDecision"])

    def test_malformed_hook_input_blocks(self):
        for payload in ["not json", "[]", '{"tool_name":"Bash"}']:
            with self.subTest(payload=payload):
                result = subprocess.run([sys.executable, str(GUARD), "hook"], input=payload, capture_output=True, text=True)
                self.assertEqual(2, result.returncode)

    def test_real_git_record_and_changed_content(self):
        with tempfile.TemporaryDirectory() as folder:
            cwd = Path(folder)

            def git(*args):
                return subprocess.run(["git", *args], cwd=cwd, check=True, capture_output=True, text=True)

            git("init", "-b", "main")
            git("config", "user.name", "Test")
            git("config", "user.email", "test@example.invalid")
            git("config", "commit.gpgsign", "false")
            git("config", "core.hooksPath", str(cwd / "no-hooks"))
            (cwd / "file.txt").write_text("base\n")
            git("add", "file.txt")
            git("commit", "-m", "base")
            git("checkout", "-b", "feature")
            (cwd / "file.txt").write_text("feature\n")
            git("commit", "-am", "feature")
            with patch.object(guard, "resolve_pr_branches", return_value=("feature", "main")):
                self.assertEqual("deny", guard.judge_against_record("1", cwd).decision)
                with patch.object(guard.Path, "cwd", return_value=cwd), contextlib.redirect_stdout(io.StringIO()):
                    guard.run_record("feature", "main")
                guard.judge_against_record.cache_clear()
                self.assertIsNone(guard.judge_against_record("1", cwd))
                self.assertTrue((cwd / ".git/codex/self-review.json").exists())
                self.assertFalse((cwd / ".git/claude").exists())
                (cwd / "file.txt").write_text("changed again\n")
                git("commit", "-am", "later")
                guard.judge_against_record.cache_clear()
                self.assertEqual("deny", guard.judge_against_record("1", cwd).decision)


if __name__ == "__main__":
    unittest.main()
