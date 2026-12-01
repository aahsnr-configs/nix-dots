from pathlib import Path
import unittest


WORKFLOW = Path(__file__).parents[1] / ".github/workflows/nixos-build.yml"


class NixOSWorkflowTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.workflow = WORKFLOW.read_text()

    def test_builds_both_hosts_for_pr_and_main_push(self):
        self.assertIn("pull_request:", self.workflow)
        self.assertIn("push:", self.workflow)
        self.assertIn("branches: [main]", self.workflow)
        self.assertIn(
            ".#nixosConfigurations.aevora.config.system.build.toplevel",
            self.workflow,
        )
        self.assertIn(
            ".#nixosConfigurations.zephyrus.config.system.build.toplevel",
            self.workflow,
        )

    def test_permissions_and_actions_are_pinned(self):
        self.assertRegex(self.workflow, r"permissions:\s*\n\s+contents:\s*read")
        self.assertIn(
            "actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1",
            self.workflow,
        )
        self.assertIn(
            "cachix/install-nix-action@3dc140bfc76c49fbd4dd958429132e3746bcb086",
            self.workflow,
        )
        self.assertIn(
            "cachix/cachix-action@38b082610b782e7e93e209c35fd730d399dee866",
            self.workflow,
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
