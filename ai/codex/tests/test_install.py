import contextlib
import importlib.util
import io
from pathlib import Path
import tempfile
import tomllib
import unittest


SOURCE = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("codex_install", SOURCE / "install.py")
installer = importlib.util.module_from_spec(spec)
spec.loader.exec_module(installer)


class InstallTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.home = Path(self.temp.name)
        self.codex = self.home / ".codex"
        self.codex.mkdir()
        self.config = self.codex / "config.toml"

    def install(self):
        with contextlib.redirect_stdout(io.StringIO()):
            installer.install(SOURCE, self.home)

    def test_fresh_install_and_repeat(self):
        self.install()
        first = self.config.read_bytes()
        self.install()
        self.assertEqual(first, self.config.read_bytes())
        self.assertEqual([], list(self.codex.glob("*.backup-*")))
        self.assertTrue(self.config.is_symlink())
        self.assertEqual(SOURCE / "config.toml", self.config.resolve())
        self.assertEqual((SOURCE / "AGENTS.md").resolve(), (self.codex / "AGENTS.md").resolve())
        skills = self.home / ".agents/skills"
        self.assertEqual(5, len(list(skills.iterdir())))
        self.assertTrue((skills / "self-review-pr/references/pr-review-steps.md").is_file())

    def test_keep_existing_values_and_auth(self):
        original = '[projects."/some/path"]\ntrust_level = "trusted"\n[tui]\nscreen_reader_detection_done = true\n'
        self.config.write_text(original)
        auth = self.codex / "auth.json"
        auth.write_text("test-only-auth")
        self.install()
        local = self.codex / "local.config.toml"
        settings = tomllib.loads(local.read_text())
        self.assertEqual("trusted", settings["projects"]["/some/path"]["trust_level"])
        self.assertTrue(settings["tui"]["screen_reader_detection_done"])
        self.assertEqual("test-only-auth", auth.read_text())
        self.assertEqual(original, local.read_text())
        self.assertTrue(self.config.is_symlink())

    def test_local_profile_is_preserved_on_every_run(self):
        local = self.codex / "local.config.toml"
        original = 'model_reasoning_effort = "high"\n[tui]\nalternate_screen = "never"\n'
        local.write_text(original)
        self.install()
        self.install()
        self.assertEqual(original, local.read_text())
        self.assertEqual("xhigh", tomllib.loads(self.config.read_text())["model_reasoning_effort"])

    def test_conflict_stops_before_writing(self):
        agents = self.codex / "AGENTS.md"
        agents.write_text("existing instructions")
        with self.assertRaisesRegex(ValueError, "衝突"):
            self.install()
        self.assertEqual("existing instructions", agents.read_text())
        self.assertFalse(self.config.exists())
        self.assertFalse((self.home / ".agents").exists())

    def test_linked_parent_is_not_modified(self):
        other = self.home / "other-settings"
        other.mkdir()
        (self.codex / "hooks").symlink_to(other)
        with self.assertRaisesRegex(ValueError, "親ディレクトリ"):
            self.install()
        self.assertEqual([], list(other.iterdir()))
        self.assertFalse(self.config.exists())

    def test_legacy_sandbox_stops_before_writing(self):
        original = 'sandbox_mode = "workspace-write"\n'
        self.config.write_text(original)
        with self.assertRaisesRegex(ValueError, "併用できません"):
            self.install()
        self.assertEqual(original, self.config.read_text())
        self.assertFalse((self.codex / "AGENTS.md").exists())

    def test_existing_config_and_profile_conflict_preserves_both(self):
        self.config.write_text('# existing config\n')
        local = self.codex / "local.config.toml"
        local.write_text('# existing profile\n')
        with self.assertRaisesRegex(ValueError, "両方存在"):
            self.install()
        self.assertEqual('# existing config\n', self.config.read_text())
        self.assertEqual('# existing profile\n', local.read_text())
        self.assertFalse((self.codex / "AGENTS.md").exists())


if __name__ == "__main__":
    unittest.main()
