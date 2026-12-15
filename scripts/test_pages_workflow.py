"""Offline checks of the Pages deployment freshness guard."""
import os
from pathlib import Path
import shutil
import subprocess
import textwrap
import unittest

import advanced_curation as ac


WORKFLOW = Path(__file__).resolve().parents[1] / ".github" / "workflows" / "pages.yml"


class PagesWorkflowTest(unittest.TestCase):
    def test_concurrency_keeps_pending_main_runs(self):
        workflow = WORKFLOW.read_text(encoding="utf-8")
        concurrency = workflow.split("\nconcurrency:\n", 1)[1].split("\njobs:\n", 1)[0]
        self.assertIn("queue: max", concurrency)
        self.assertIn("cancel-in-progress: false", concurrency)
        self.assertIn("github.event.pull_request.number", concurrency)
        self.assertIn("github.ref", concurrency)

    def test_refresh_budget_matches_workflow_and_is_captured_before_checkout(self):
        refresh = WORKFLOW.read_text(encoding="utf-8").split("  refresh:\n", 1)[1].split("  deploy:\n", 1)[0]
        timeout_lines = [line.strip() for line in refresh.splitlines()
                         if line.strip().startswith("timeout-minutes:")]
        self.assertEqual(timeout_lines, [f"timeout-minutes: {ac.REFRESH_JOB_SECONDS // 60}"])
        self.assertLess(refresh.index("Record refresh budget start"), refresh.index("uses: actions/checkout"))
        self.assertIn("REFRESH_JOB_STARTED: ${{ steps.budget.outputs.started }}", refresh)
        self.assertIn('--job-started "$REFRESH_JOB_STARTED"', refresh)
        self.assertIn("path: ${{ steps.refresh.outputs.public_path }}", refresh)

    @unittest.skipUnless(shutil.which("sh"), "POSIX shell required for runner guard")
    def test_production_guards_require_exact_main_ref(self):
        workflow = WORKFLOW.read_text(encoding="utf-8")
        for name in ("Verify current main", "Reject stale refresh and superseded main revision",
                     "Check publication gate"):
            step = workflow.split("      - name: " + name + "\n", 1)[1]
            script = textwrap.dedent(step.split("        run: |\n", 1)[1].split("      - name:", 1)[0])
            for ref in ("refs/heads/main", "refs/heads/Main", "refs/tags/main", ""):
                env = dict(os.environ, GITHUB_REF=ref, GITHUB_SHA="a" * 40,
                           GITHUB_REPOSITORY="example/repo", REFRESH_ATTEMPT="2", GITHUB_RUN_ATTEMPT="2",
                           REFRESH_RESULT="success", DEPLOY_RESULT="success", DEPLOY_REQUIRED="true")
                with self.subTest(step=name, ref=ref):
                    result = subprocess.run(["sh", "-e", "-c",
                        'gh() { printf "%s\\n" "$GITHUB_SHA"; }\n' + script],
                        env=env, capture_output=True, timeout=5, check=False)
                    self.assertEqual(result.returncode == 0, ref == "refs/heads/main", result.stderr)

    def test_rerun_attempt_gates_are_unconditional_and_fail_closed(self):
        workflow = WORKFLOW.read_text(encoding="utf-8")
        deploy, verify = workflow.split("\n  deploy:\n", 1)[1].split("\n  verify:\n", 1)
        for job, guard, condition in (
                (deploy, "Reject stale refresh and superseded main revision",
                 "github.event_name != 'pull_request' && github.ref == 'refs/heads/main' && needs.refresh.outputs.deploy == 'true'"),
                (verify, "Check publication gate",
                 "always() && github.event_name != 'pull_request' && github.ref == 'refs/heads/main'")):
            header = job.split("    steps:\n", 1)[0]
            self.assertEqual([line.strip() for line in header.splitlines() if line.startswith("    if:")],
                             ["if: " + condition])
            self.assertNotIn("continue-on-error:", header)
            steps = job.split("    steps:\n", 1)[1]
            self.assertTrue(steps.startswith("      - name: " + guard + "\n"))
            step = steps.split("      - name: ", 2)[1]
            self.assertFalse(any(line.startswith(("        if:", "        continue-on-error:"))
                                 for line in step.splitlines()))

    def test_refresh_attempt_is_captured_and_wired_to_deploy(self):
        workflow = WORKFLOW.read_text(encoding="utf-8")
        refresh, deploy = workflow.split("  deploy:\n", 1)
        self.assertIn("attempt: ${{ steps.attempt.outputs.value }}", refresh)
        self.assertIn("id: attempt\n", refresh)
        self.assertIn("printf 'value=%s\\n' \"$GITHUB_RUN_ATTEMPT\" >> \"$GITHUB_OUTPUT\"", refresh)
        self.assertIn("REFRESH_ATTEMPT: ${{ needs.refresh.outputs.attempt }}", deploy)
        self.assertLess(deploy.index("Reject stale refresh"), deploy.index("uses: actions/deploy-pages"))
        self.assertIn("name: github-pages-${{ github.run_attempt }}", refresh)
        self.assertIn("artifact_name: github-pages-${{ github.run_attempt }}", deploy)

    @unittest.skipUnless(shutil.which("sh"), "POSIX shell required for runner guard")
    def test_deploy_guard_fails_closed_for_old_or_missing_attempt_and_moved_main(self):
        workflow = WORKFLOW.read_text(encoding="utf-8")
        step = workflow.split("      - name: Reject stale refresh and superseded main revision\n", 1)[1]
        script = textwrap.dedent(step.split("        run: |\n", 1)[1].split("      - name:", 1)[0])
        sha = "a" * 40
        for attempt, current_main, expected in (
                ("1", sha, False), ("", sha, False),
                ("2", "b" * 40, False), ("2", "", False), ("2", sha, True)):
            with self.subTest(attempt=attempt, current_main=current_main):
                env = dict(os.environ, REFRESH_ATTEMPT=attempt, GITHUB_RUN_ATTEMPT="2",
                           GITHUB_SHA=sha, GITHUB_REPOSITORY="example/repo", GITHUB_REF="refs/heads/main",
                           TEST_MAIN_SHA=current_main)
                # Stub the only external command, without network or credentials.
                result = subprocess.run(["sh", "-e", "-c",
                                         'gh() { printf "%s\\n" "$TEST_MAIN_SHA"; }\n' + script],
                                        env=env, capture_output=True, timeout=5, check=False)
                self.assertEqual(result.returncode == 0, expected, result.stderr)

    @unittest.skipUnless(shutil.which("sh"), "POSIX shell required for runner guard")
    def test_verify_rejects_stale_refresh_even_if_deploy_skipped(self):
        workflow = WORKFLOW.read_text(encoding="utf-8")
        verify = workflow.split("  verify:\n", 1)[1]
        self.assertIn("REFRESH_ATTEMPT: ${{ needs.refresh.outputs.attempt }}", verify)
        step = verify.split("      - name: Check publication gate\n", 1)[1]
        script = textwrap.dedent(step.split("        run: |\n", 1)[1].split("      - name:", 1)[0])
        for attempt, required, result, expected in (
                ("1", "false", "skipped", False), ("", "false", "skipped", False),
                ("2", "false", "skipped", True), ("1", "true", "success", False),
                ("2", "true", "success", True)):
            with self.subTest(attempt=attempt, required=required):
                env = dict(os.environ, REFRESH_ATTEMPT=attempt, GITHUB_RUN_ATTEMPT="2",
                           REFRESH_RESULT="success", DEPLOY_RESULT=result, DEPLOY_REQUIRED=required,
                           GITHUB_REF="refs/heads/main")
                run = subprocess.run(["sh", "-e", "-c", script], env=env,
                                     capture_output=True, timeout=5, check=False)
                self.assertEqual(run.returncode == 0, expected, run.stderr)
