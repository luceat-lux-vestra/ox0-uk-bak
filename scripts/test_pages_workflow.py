"""Offline checks of the Pages deployment freshness guard."""
import os
from pathlib import Path
import shutil
import subprocess
import textwrap
import unittest


WORKFLOW = Path(__file__).resolve().parents[1] / ".github" / "workflows" / "pages.yml"


class PagesWorkflowTest(unittest.TestCase):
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
                           GITHUB_SHA=sha, GITHUB_REPOSITORY="example/repo",
                           TEST_MAIN_SHA=current_main)
                # Stub the only external command, without network or credentials.
                result = subprocess.run(["sh", "-c",
                                         'gh() { printf "%s\\n" "$TEST_MAIN_SHA"; }\n' + script],
                                        env=env, capture_output=True, timeout=5, check=False)
                self.assertEqual(result.returncode == 0, expected, result.stderr)
