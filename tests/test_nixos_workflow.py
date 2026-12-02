from pathlib import Path
import re
import unittest


ROOT = Path(__file__).parents[1]
WORKFLOW = ROOT / ".github/workflows/nixos-build.yml"
CI_NIX = ROOT / "ci.nix"
FLAKE_NIX = ROOT / "flake.nix"


class NixOSWorkflowTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.workflow = WORKFLOW.read_text()

    def test_triggers_on_master_and_workflow_dispatch(self):
        self.assertIn("pull_request:", self.workflow)
        self.assertIn("push:", self.workflow)
        self.assertIn("branches: [master]", self.workflow)
        self.assertIn("workflow_dispatch:", self.workflow)
        self.assertIn("concurrency:", self.workflow)

    def test_fast_check_job_runs_before_host_builds(self):
        self.assertIn("python3 tests/test_nixos_workflow.py", self.workflow)
        self.assertIn(
            "nix flake check --no-build --no-update-lock-file --log-lines 500",
            self.workflow,
        )
        self.assertRegex(self.workflow, r"needs:\s*check")

    def test_matrix_builds_both_hosts_via_ci_jobs(self):
        self.assertTrue(CI_NIX.is_file(), "ci.nix must exist")
        self.assertIn("ciJobs = import ./ci.nix", FLAKE_NIX.read_text())
        self.assertIn("fail-fast: false", self.workflow)
        self.assertRegex(self.workflow, r"-\s+aevora\b")
        self.assertRegex(self.workflow, r"-\s+zephyrus\b")
        self.assertIn('.#ciJobs.${{ matrix.host }}', self.workflow)
        self.assertIn("--no-update-lock-file", self.workflow)
        self.assertIn(
            "kernel.apparmor_restrict_unprivileged_userns=0",
            self.workflow,
        )
        self.assertIn("sandbox = true", self.workflow)
        self.assertIn("sandbox-fallback = false", self.workflow)

    def test_permissions_and_actions_are_pinned(self):
        self.assertRegex(self.workflow, r"permissions:\s*\n\s+contents:\s*read")
        for pinned in (
            "actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1",
            "cachix/install-nix-action@3dc140bfc76c49fbd4dd958429132e3746bcb086",
            "cachix/cachix-action@38b082610b782e7e93e209c35fd730d399dee866",
            "DeterminateSystems/flake-checker-action@786422608c7bded2bbc9741ad9f91356842bf520",
            "actions/upload-artifact@cf430e030ddbb5b0abf93d22962f4752f3646cd9",
        ):
            self.assertIn(pinned, self.workflow)
        # Ensure no unpinned third-party action references exist
        for match in re.finditer(r"uses:\s+([^\s#]+)", self.workflow):
            ref = match.group(1)
            self.assertRegex(
                ref,
                r"@([0-9a-f]{40})$",
                f"GitHub Action must be pinned to a 40-char commit SHA: {ref}",
            )

    def test_cachix_is_optional_and_read_only_for_pull_requests(self):
        self.assertRegex(
            self.workflow,
            r"if:\s*\$\{\{\s*vars\.CACHIX_CACHE_NAME\s*!=\s*''\s*\}\}",
        )
        self.assertIn("secrets.CACHIX_AUTH_TOKEN", self.workflow)
        self.assertRegex(
            self.workflow,
            r"authToken:.*github\.event_name == 'push'.*CACHIX_AUTH_TOKEN",
        )
        self.assertRegex(
            self.workflow,
            r"skipPush:.*github\.event_name != 'push'.*CACHIX_AUTH_TOKEN",
        )

    def test_workflow_never_activates_or_deploys(self):
        for forbidden in (
            "nixos-rebuild switch",
            "home-manager switch",
            "ssh ",
            "deploy",
        ):
            self.assertNotIn(forbidden, self.workflow.lower())


if __name__ == "__main__":
    unittest.main()
