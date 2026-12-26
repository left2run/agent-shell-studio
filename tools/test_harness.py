"""Black-box checks of Studio's development tools."""

import hashlib
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from unittest.mock import patch

import deps
from deps import MAGIT, PROFILES, stage


TOOLS = Path(__file__).resolve().parent
BUILD = TOOLS.parent / ".build"
ENTRY = "agent-shell-studio"
SOURCE = """;;; agent-shell-studio.el --- Manage test workspaces  -*- lexical-binding: t; -*-

;; Author: Example Author <author@example.org>
;; Version: 0.1
;; Package-Requires: ((emacs "29.1") (agent-shell "0.84.1") (magit "4.0"))
;; URL: https://example.org/studio
;; Keywords: tools
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This fixture exercises the package build independently of the runtime.

;;; Code:

(defconst agent-shell-studio-buffer-name " *Studio fixture*"
  "Name of the test sidebar.")

(define-derived-mode agent-shell-studio-mode special-mode "Fixture"
  "Display the package smoke-test sidebar.")

;;;###autoload
(define-minor-mode agent-shell-studio-global-mode
  "Enable tracking in the smoke-test fixture."
  :global t :group 'tools
  (unless agent-shell-studio-global-mode
    (when-let* ((buffer (get-buffer agent-shell-studio-buffer-name)))
      (kill-buffer buffer))))

;;;###autoload
(defun agent-shell-studio ()
  "Return a constant."
  (interactive)
  (agent-shell-studio-global-mode 1)
  (select-window (display-buffer-in-side-window
                  (get-buffer-create agent-shell-studio-buffer-name) '((side . left))))
  (agent-shell-studio-mode)
  42)

(provide 'agent-shell-studio)
;;; agent-shell-studio.el ends here
"""


class HarnessTest(unittest.TestCase):
    def setUp(self):
        BUILD.mkdir(exist_ok=True)
        self.temp = tempfile.TemporaryDirectory(prefix="harness-", dir=BUILD)
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        (self.root / "test").mkdir()
        self.main = self.root / (ENTRY + ".el")
        self.main.write_text(SOURCE)
        (self.root / "COPYING").write_text("Fixture licence\n")
        (self.root / "README.org").write_text("[[file:prelude/walkthrough.gif]]\n")
        (self.root / "GUIDE.org").write_text("Fixture user guide\n")
        (self.root / "prelude").mkdir()
        shutil.copyfile(TOOLS.parent / "prelude/walkthrough.gif", self.root / "prelude/walkthrough.gif")

    def run_build(self, command, **env):
        result = subprocess.run(
            [sys.executable, "-B", str(TOOLS / "build.py"), command],
            cwd=self.root, env={**os.environ, **env},
            text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        return result.returncode, result.stdout

    def test_core_and_helm_keep_only_selected_dependencies(self):
        host_bin = self.root / "host-only-bin"
        host_bin.mkdir()
        fake_git = host_bin / "git"
        fake_git.write_text("#!/bin/sh\nexit 0\n")
        fake_git.chmod(0o755)
        cases = """
(ert-deftest harness-load-boundary ()
  (should (featurep 'agent-shell-studio))
  ;; This fixture deliberately does not require these runtime libraries.
  (should-not (featurep 'agent-shell))
  (should-not (featurep 'magit))
  (dolist (option '(native-comp-jit-compilation native-comp-deferred-compilation
                    native-comp-enable-subr-trampolines comp-enable-subr-trampolines
                    package-native-compile))
    (should-not (and (boundp option) (symbol-value option))))
  (cl-letf (((symbol-function 'message) (lambda (&rest _) "isolated")))
    (should (equal (message "Trampoline probe") "isolated")))
  (should-not (directory-files-recursively user-emacs-directory "\\\\.eln\\\\'"))
  (should (eq (featurep 'helm) EXPECT-HELM))
  (should (eq (not (null (locate-library "helm"))) EXPECT-HELM))
  (should-not (locate-library "ghostel"))
  (should-not (locate-library "nerd-icons"))
  (should-not (locate-library "workspace-manager"))
  (should (file-in-directory-p user-emacs-directory (getenv "HOME")))
  (should (file-in-directory-p package-user-dir user-emacs-directory))
  (should (file-in-directory-p temporary-file-directory (getenv "STUDIO_BUILD_ROOT")))
  (should-not (file-in-directory-p temporary-file-directory (getenv "HOME")))
  (should-not (string-prefix-p "~" (abbreviate-file-name temporary-file-directory)))
  (let ((default-directory (file-name-as-directory (getenv "STUDIO_BUILD_ROOT"))))
    (should-not (zerop (process-file "git" nil nil nil "rev-parse" "--git-dir"))))
  (should-not (project-current nil temporary-file-directory))
  (should-not (locate-dominating-file temporary-file-directory ".git"))
  (should-not (equal (getenv "HOME") "/invalid/ambient-home"))
  (should (file-directory-p "~/Downloads"))
  (should-not (file-exists-p "~/.emacs.d/existing-slot")))
"""
        for command in ("test", "test-helm"):
            with self.subTest(command=command):
                (self.root / "test" / "cases.el").write_text(
                    cases.replace("EXPECT-HELM", "t" if command == "test-helm" else "nil"))
                code, output = self.run_build(command, HOME="/invalid/ambient-home",
                                              TMPDIR=str(self.root), GIT_DIR=str(self.root),
                                              PATH=str(host_bin) + os.pathsep + os.environ["PATH"],
                                              EMACSNATIVELOADPATH=str(self.root),
                                              EMACSLOADPATH="/invalid/ambient-path")
                self.assertEqual(code, 0, output)
                self.assertIn("harness-load-boundary", output)
                self.assertNotIn("0 tests", output)

    def test_empty_suite_is_not_a_success(self):
        (self.root / "test" / "helper.el").write_text("(provide 'fixture-helper)\n")
        code, output = self.run_build("test")
        self.assertNotEqual(code, 0, output)
        self.assertIn("No ERT tests", output)

    def test_focused_runs_match_literal_names_without_narrowing_full_suites(self):
        (self.root / "test" / "cases.el").write_text("""
(ert-deftest harness.positive/a () (should t))
(ert-deftest harness.positive/b () (should t))
(ert-deftest harness-negative () (ert-fail "deliberate failure"))
(ert-deftest harnessXpositive/c () (ert-fail "dot was not literal"))
""")
        for command in ("test", "test-helm"):
            with self.subTest(command=command):
                code, output = self.run_build(command + "-focused", STUDIO_TEST_MATCH="harness.positive")
                self.assertEqual(code, 0, output)
                self.assertIn("Ran 2 tests", output)
                code, output = self.run_build(command, STUDIO_TEST_MATCH="harness.positive")
                self.assertNotEqual(code, 0, output)
                self.assertIn("Ran 4 tests", output)
                self.assertIn("deliberate failure", output)
        for value, expected in (("", "STUDIO_TEST_MATCH"), ("  ", "STUDIO_TEST_MATCH"),
                                ("no-such-test", "No ERT tests"),
                                ("harness-negative", "deliberate failure")):
            with self.subTest(value=value):
                code, output = self.run_build("test-focused", STUDIO_TEST_MATCH=value)
                self.assertNotEqual(code, 0, output)
                self.assertIn(expected, output)

    def test_explicit_elpa_does_not_fall_back_to_cached_runtime(self):
        elpa = self.root / "foreign-elpa"
        elpa.mkdir()
        code, output = self.run_build("doctor", STUDIO_ELPA=str(elpa), STUDIO_OFFLINE="1")
        self.assertNotEqual(code, 0, output)
        self.assertIn("agent-shell", output)
        self.assertEqual(list(elpa.iterdir()), [])

    def local_package(self, name, version, requires="()"):
        """Create an installed source package in the disposable local ELPA."""
        directory = self.root / "local" / f"{name}-{version}"
        directory.mkdir(parents=True)
        (directory / f"{name}.el").write_text(f"(provide '{name})\n")
        (directory / f"{name}-pkg.el").write_text(
            f'(define-package "{name}" "{version}" "Fixture" \'{requires})\n')
        return directory

    def local_stage(self, *groups):
        dest = self.root / "staged"
        with patch.object(deps, "CACHE", self.root / "empty-cache"):
            stage(dest, PROFILES[0], MAGIT[-1], set(groups), self.root / "local", offline=True)
        return {p.name for p in dest.iterdir()}

    def test_local_helm_can_ship_its_main_library_in_helm_core(self):
        self.local_package("agent-shell", "1.0.5")
        self.local_package("magit", "4.7.2")
        helm = self.local_package("helm", "4.0.9", '((helm-core "4.0.9"))')
        core = self.local_package("helm-core", "4.0.9")
        (helm / "helm.el").rename(core / "helm.el")
        (helm / "helm-files.el").write_text("(provide 'helm-files)\n")
        self.assertEqual(self.local_stage("helm"), {"agent-shell-1.0.5", "magit-4.7.2",
                                                    "helm-4.0.9", "helm-core-4.0.9"})

    def test_local_magit_stages_its_own_transitive_requirements(self):
        self.local_package("agent-shell", "0.84.1")
        self.local_package("magit", "4.0.0", '((magit-section "4.0") (git-commit "4.0"))')
        self.local_package("git-commit", "4.0.0")
        self.local_package("magit-section", "4.0.0", '((dash "2.19.1"))')
        self.local_package("dash", "2.20.0")
        self.local_package("cond-let", "1.1.5")  # Installed but not required.
        self.assertEqual(self.local_stage(), {"magit-4.0.0", "magit-section-4.0.0",
                                             "git-commit-4.0.0", "dash-2.20.0",
                                             "agent-shell-0.84.1"})

    def test_local_magit_does_not_stage_obsolete_dependencies(self):
        self.local_package("agent-shell", "0.98.2")
        self.local_package("magit", "4.0.0", '((dash "2.19.1"))')
        self.local_package("magit", "4.7.2", '((llama "1.0"))')
        self.local_package("llama", "1.0.6")
        self.local_package("dash", "2.20.0")
        self.assertEqual(self.local_stage(), {"magit-4.7.2", "llama-1.0.6", "agent-shell-0.98.2"})

    def test_local_magit_rejects_broken_required_package(self):
        self.local_package("agent-shell", "0.84.1")
        self.local_package("magit", "4.0.0", '((dash "2.19.1"))')
        with self.assertRaisesRegex(ValueError, "dash"):
            self.local_stage()  # Do not borrow the locked runtime.
        dash = self.local_package("dash", "2.18")
        with self.assertRaisesRegex(ValueError, "dash"):
            self.local_stage()
        (dash / "dash-pkg.el").write_text("invalid\n")
        with self.assertRaisesRegex(ValueError, "dash"):
            self.local_stage()

    def test_corrupt_cache_is_not_treated_as_an_offline_miss(self):
        cache = self.root / "downloads"
        digest = "0" * 64
        path = cache / digest / "dash-2.20.0.tar"
        path.parent.mkdir(parents=True)
        path.write_bytes(b"corrupt")
        with patch.object(deps, "CACHE", cache), patch.object(deps, "download") as fetch:
            with self.assertRaisesRegex(ValueError, "Invalid SHA256"):
                deps.archive("dash", "2.20.0", "gnu", digest, offline=True)
            fetch.assert_not_called()

    def test_corrupt_cached_builtin_cannot_backfill_local_elpa(self):
        self.local_package("agent-shell", "0.84.1")
        self.local_package("magit", "4.0.0", '((seq "2.24"))')
        lock = (TOOLS / "deps.lock").read_text().splitlines()
        _, name, version, _, digest = next(row.split() for row in lock if row.startswith("core seq "))
        cache = self.root / "downloads"
        path = cache / digest / f"{name}-{version}.tar"
        path.parent.mkdir(parents=True)
        path.write_bytes(b"corrupt")
        with patch.object(deps, "CACHE", cache), self.assertRaisesRegex(ValueError, "Invalid SHA256"):
            stage(self.root / "staged", PROFILES[0], MAGIT[-1], set(), self.root / "local", offline=True)

    def test_git_override_preflights_and_exposes_only_git(self):
        git = shutil.which("git", path=os.defpath) or os.environ["STUDIO_GIT"]
        marker = self.root / "git.log"
        chosen = self.root / "selected-git"
        chosen.write_text(f'#!/bin/sh\nprintf "%s\\n" "$*" >> "{marker}"\nexec "{git}" "$@"\n')
        chosen.chmod(0o755)
        neighbor = self.root / "studio-neighbor-canary"
        neighbor.write_text("#!/bin/sh\nexit 0\n")
        neighbor.chmod(0o755)
        (self.root / "test" / "git.el").write_text("""
(ert-deftest harness-git-override ()
  (should-not (executable-find "studio-neighbor-canary"))
  (should (zerop (process-file "git" nil nil nil "version"))))
""")
        code, output = self.run_build("test", STUDIO_GIT=str(chosen))
        self.assertEqual(code, 0, output)
        self.assertTrue(marker.exists(), "the explicit Git was never invoked")
        calls = marker.read_text().splitlines()
        self.assertEqual(calls[0], "--version")
        self.assertIn("version", calls[1:])

    def test_git_preflight_fails_before_running_tests(self):
        (self.root / "test" / "unreachable.el").write_text('(error "Started test suite")')
        for candidate in ("missing", "not-git"):
            git = self.root / candidate
            if candidate == "not-git":
                git.write_text("#!/bin/sh\necho 'not a Git version'\n")
                git.chmod(0o755)
            with self.subTest(candidate=candidate):
                code, output = self.run_build("test", STUDIO_GIT=str(git))
                self.assertNotEqual(code, 0, output)
                self.assertIn("STUDIO_GIT", output)
                self.assertNotIn("Started test suite", output)

    def test_doctor_rejects_broken_private_contracts(self):
        elpa = self.root / "borrowed"
        stage(elpa, os.getenv("STUDIO_AGENT_VERSION") or PROFILES[0],
              os.getenv("STUDIO_MAGIT_VERSION") or MAGIT[-1], set(), offline=True)
        source, = elpa.glob("agent-shell-*/agent-shell.el")
        original = source.read_text()
        for name, change in (
                ("agent-shell--shutdown", "(defun agent-shell--shutdown (required) required)"),
                ("agent-shell--emit-event", "(fmakunbound 'agent-shell--emit-event)"),
                ("agent-shell--send-request",
                 "(cl-defun agent-shell--send-request (&key state request) (list state request))"),
                ("agent-shell--display-buffer", "(defun agent-shell--display-buffer (buf extra) buf)"),
                ("agent-shell-viewport--buffer",
                 "(cl-defun agent-shell-viewport--buffer (&key shell-buffer existing-only) shell-buffer)"),
                ("agent-shell--project-files", "(defun agent-shell--project-files (dir) dir)"),
                ("agent-shell-insert", "(cl-defun agent-shell-insert (&key text shell-buffer no-focus) text)"),
                ("agent-shell--get-files-context",
                 '(defun agent-shell--get-files-context (&rest _) "wrong target")')):
            with self.subTest(name=name):
                source.write_text(original + "\n" + change + "\n")
                code, output = self.run_build("doctor", STUDIO_ELPA=str(elpa))
                self.assertNotEqual(code, 0, output)
                self.assertIn(name, output)

    def test_doctor_checks_current_magit_status_contracts(self):
        elpa = self.root / "borrowed"
        stage(elpa, os.getenv("STUDIO_AGENT_VERSION") or PROFILES[0],
              os.getenv("STUDIO_MAGIT_VERSION") or MAGIT[-1], set(), offline=True)
        source, = elpa.glob("magit-[0-9]*/magit.el")
        original = source.read_text()
        for name, required in (("magit-anything-modified-p", False),
                               ("magit-sequencer-in-progress-p", False),
                               ("magit-revert-in-progress-p", True),
                               ("magit-cherry-pick-in-progress-p", True),
                               ("magit-git-insert", True)):
            with self.subTest(name=name):
                source.write_text(original + f"\n(fmakunbound '{name})\n")
                code, output = self.run_build("doctor", STUDIO_ELPA=str(elpa))
                self.assertEqual(code == 0, not required, output)
                if required:
                    self.assertIn(name, output)

    def test_doctor_requires_relocation_contract_only_on_the_capable_pin(self):
        profile = os.getenv("STUDIO_AGENT_VERSION") or PROFILES[0]
        elpa = self.root / "borrowed"
        stage(elpa, profile, os.getenv("STUDIO_MAGIT_VERSION") or MAGIT[-1], set(), offline=True)
        source, = elpa.glob("agent-shell-*/agent-shell.el")
        original = source.read_text()
        for function, needed in (("agent-shell-status", profile != "0.84.1"),
                                 ("agent-shell--input", False)):
            with self.subTest(function=function):
                source.write_text(original + f"\n(fmakunbound '{function})\n")
                code, output = self.run_build("doctor", STUDIO_ELPA=str(elpa))
                self.assertEqual(code == 0, not needed, output)
                self.assertIn("relocation", output.lower())

    def test_lint_checks_internal_declarations_only(self):
        for name, target, expected in (
                ("agent-shell-studio-fixture-missing", "agent-shell-studio", False),
                ("agent-shell-studio-fixture-missing", "misspelled-library", False),
                ("optional-external-missing", "optional-external", True)):
            with self.subTest(name=name, target=target):
                declaration = f'(declare-function {name} "{target}" ())'
                self.main.write_text(SOURCE.replace(";;; Code:", ";;; Code:\n\n" + declaration))
                code, output = self.run_build("lint")
                self.assertEqual(code == 0, expected, output)
                if not expected:
                    self.assertIn(name, output)

    def test_borrowed_sources_and_autoloads_remain_untouched(self):
        elpa = self.root / "borrowed"
        local = os.getenv("STUDIO_ELPA")
        stage(elpa, os.getenv("STUDIO_AGENT_VERSION") or PROFILES[0],
              os.getenv("STUDIO_MAGIT_VERSION") or MAGIT[-1], set(),
              Path(local).resolve() if local else None, os.getenv("STUDIO_OFFLINE") == "1")
        agent, = elpa.glob("agent-shell-[0-9]*")
        (agent / "agent-shell-autoloads.el").write_text('(error "Used borrowed autoloads")')
        (agent / "agent-shell.elc").write_bytes(b"invalid borrowed bytecode")
        agent.chmod(0o555)
        self.addCleanup(agent.chmod, 0o755)
        (self.root / "test" / "canary.el").write_text(
            "(ert-deftest harness-real-dependency () (should (require 'agent-shell)))")

        def snapshot():
            return {p.relative_to(elpa): (p.stat().st_mtime_ns, p.stat().st_size)
                    for p in elpa.rglob("*")}

        before = snapshot()
        code, output = self.run_build("test", STUDIO_ELPA=str(elpa), STUDIO_OFFLINE="1")
        self.assertEqual(code, 0, output)
        self.assertEqual(before, snapshot())

    def test_all_three_lint_gates_are_fatal(self):
        for source, diagnostic in (
                (SOURCE.replace("  42)", "  (never-defined-xyz))"), "never-defined-xyz"),
                (SOURCE.replace("Return a constant.", "Return a constant"),
                 "punctuation"),
                (SOURCE.replace(';; Keywords: tools', ';; Keywords: toolz'),
                 "standard keywords")):
            with self.subTest(diagnostic=diagnostic):
                self.main.write_text(source)
                code, output = self.run_build("lint")
                self.assertNotEqual(code, 0, output)
                self.assertIn(diagnostic, output)
                self.assertFalse(list(self.root.glob("*.elc")))

    def write_fixture_picker(self, body=""):
        path = self.root / (ENTRY + "-picker.el")
        path.write_text(f""";;; agent-shell-studio-picker.el --- Fixture picker -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Exercise installation of the optional picker interface.

;;; Code:

{body}
(provide 'agent-shell-studio-picker)
;;; agent-shell-studio-picker.el ends here
""")

    def test_package_rejects_a_picker_that_loads_the_controller(self):
        self.write_fixture_picker("(require 'agent-shell-studio)")
        code, output = self.run_build("package")
        self.assertNotEqual(code, 0, output)
        self.assertIn("Loading the installed picker activated", output)

    def test_archive_is_installable_deterministic_and_source_only(self):
        self.write_fixture_picker()
        (self.root / "test" / "poison.el").write_text('(error "Packaged the tests")')
        (self.root / "stale.elc").write_bytes(b"not bytecode")
        code, output = self.run_build("lint")
        self.assertEqual(code, 0, output)
        checksums = []
        for _ in range(2):
            code, output = self.run_build("package")
            self.assertEqual(code, 0, output)
            archive, = (self.root / ".build" / "archive").glob("*.tar")
            with tarfile.open(archive) as tar:
                self.assertEqual({str(Path(m.name).relative_to(archive.stem)) for m in tar if m.isfile()},
                                 {ENTRY + ".el", ENTRY + "-pkg.el", ENTRY + "-picker.el",
                                  "COPYING", "README.org", "GUIDE.org", "prelude/walkthrough.gif"})
            self.assertTrue((archive.parent / "archive-contents").is_file())
            checksums.append(hashlib.sha256(archive.read_bytes()).hexdigest())
        self.assertEqual(*checksums)

    def test_package_rejects_a_missing_entry_autoload(self):
        self.main.write_text(SOURCE.replace(";;;###autoload\n", ""))
        code, output = self.run_build("package")
        self.assertNotEqual(code, 0, output)
        self.assertIn("entry autoload", output)

    def test_prepared_dependencies_work_in_an_independent_emacs(self):
        code, output = self.run_build("deps")
        self.assertEqual(code, 0, output)
        elpa, = (self.root / ".build" / "deps").iterdir()
        smoke = tempfile.TemporaryDirectory(prefix="agent-shell-studio-smoke-", dir="/tmp")
        self.addCleanup(smoke.cleanup)
        run = Path(smoke.name).resolve()
        home = run / "home"
        temp = run / "tmp"
        temp.mkdir()
        init = home / ".emacs.d"
        init.mkdir(parents=True)
        form = """(progn (require 'package)
          (setq package-directory-list (list (getenv "DEPS")) package-archives nil)
          (package-initialize t)
          (unless (and (package-activate 'agent-shell) (autoloadp (symbol-function 'agent-shell)))
            (error "Dependency autoloads unavailable"))
          (require 'agent-shell) (package-activate 'magit) (require 'magit))"""
        emacs = os.path.abspath(shutil.which(os.getenv("EMACS", "emacs")))
        result = subprocess.run(
            [emacs, "-Q", "--batch", f"--init-directory={init}", "-l", str(TOOLS / "byte-only.el"),
             "--eval", form], cwd=home,
            env={"HOME": str(home), "TMPDIR": str(temp), "PATH": os.defpath, "LANG": "en_US.UTF-8",
                 "DEPS": str(elpa)}, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        self.assertEqual(result.returncode, 0, result.stdout)


class PreludeTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.home = Path(temp.name) / "test home"
        self.home.mkdir()
        self.bundle = Path(temp.name) / "portable bundle"
        self.prelude = self.bundle / "prelude"
        self.prelude.mkdir(parents=True)
        self.launch = self.prelude / "launch"
        shutil.copy2(TOOLS.parent / "prelude/launch", self.launch)
        self.env = dict(PATH=os.environ["PATH"], EMACS=deps.emacs_executable(),
                        HOME=str(self.home), XDG_CONFIG_HOME=str(self.home / "config"),
                        XDG_DATA_HOME=str(self.home / "data"))

    def run_prelude(self, *args, answer=""):
        return subprocess.run([self.launch, *args], cwd=self.home, env=self.env,
                              text=True, input=answer, timeout=15,
                              stdout=subprocess.PIPE, stderr=subprocess.STDOUT)

    def prepare_install(self):
        source = TOOLS.parent
        shutil.copytree(source / "prelude", self.prelude, dirs_exist_ok=True,
                        ignore=shutil.ignore_patterns(".profile", "local.el", "custom.el", "*.elc"))
        for path in [*source.glob("agent-shell-studio*.el"), source / "COPYING",
                     source / "README.org", source / "GUIDE.org"]:
            shutil.copyfile(path, self.bundle / path.name)
        (self.bundle / "tools").mkdir()
        shutil.copyfile(TOOLS / "shot_agent.py", self.bundle / "tools/shot_agent.py")
        # Exercise the installed entry point without contacting package archives.
        (self.prelude / "init.el").write_text(
            ';; -*- lexical-binding: t; -*-\n(princ "Loaded the portable configuration")\n')
        self.profile = self.prelude / ".profile"
        self.profile.mkdir()

    def test_archive_excludes_personal_settings_and_session_data(self):
        self.prepare_install()
        (self.prelude / "local.el").touch()
        (self.prelude / "studio-prelude-private.el").touch()
        (self.profile / "private").touch()
        subprocess.run([sys.executable, "-B", TOOLS / "archive.py", "--prelude"],
                       cwd=self.bundle, check=True, stdout=subprocess.PIPE)
        name = "agent-shell-studio-prelude"
        with tarfile.open(self.bundle / ".build" / (name + ".tar.gz")) as archive:
            files = {str(Path(member.name).relative_to(name)): member for member in archive}
            self.assertTrue(files["prelude/launch"].mode & 0o111)
            for path in ("init.el", "studio-prelude-workspace.el", "studio-prelude-keys.el",
                         "studio-prelude-agents.el", "studio-prelude-quick-start.el",
                         "studio-prelude-install.el",
                         "lib/agent-shell-spinner.el", "lib/agent-shell-mermaid.el",
                         "studio-prelude-sample.el", "sample/test_concurrent_refresh.py.in"):
                self.assertIn("prelude/" + path, files)
            self.assertIn("tools/shot_agent.py", files)
            self.assertNotIn("prelude/local.el", files)
            self.assertNotIn("prelude/studio-prelude-private.el", files)
            self.assertFalse(any(".profile" in Path(path).parts for path in files))

    def test_install_backs_up_init_files_and_survives_removing_the_bundle(self):
        self.prepare_install()
        target = self.home / ".emacs.d"
        target.mkdir()
        (target / "init.el").write_text("old config")
        (self.home / ".emacs").symlink_to("old.el")
        (self.home / "old.el").write_text("linked config")
        (self.home / ".emacs.el").write_text("old source")
        (self.home / ".emacs.elc").write_text("compiled")
        (self.profile / "local.el").write_text("user settings")
        (self.profile / "custom.el").write_text("custom settings")
        (self.profile / "elpa/example-1.0").mkdir(parents=True)
        (self.profile / "elpa/example-1.0/example.el").touch()
        (self.profile / "elpa/archives").mkdir()
        (self.profile / "elpa/gnupg").mkdir()
        (self.profile / "cache/agent-shell").mkdir(parents=True)
        (self.profile / "cache/agent-shell/icon.png").touch()
        result = self.run_prelude("--install", answer="yes\n")
        self.assertEqual(result.returncode, 0, result.stdout)
        backup, = self.home.glob(".emacs-backup-*")
        self.assertIn(str(backup), result.stdout)
        self.assertEqual((backup / ".emacs.d/init.el").read_text(), "old config")
        self.assertEqual(os.readlink(backup / ".emacs"), "old.el")
        self.assertEqual((self.home / "old.el").read_text(), "linked config")
        self.assertEqual((backup / ".emacs.el").read_text(), "old source")
        self.assertEqual((backup / ".emacs.elc").read_text(), "compiled")
        self.assertFalse((self.home / ".emacs").is_symlink())
        self.assertEqual((target / "local.el").read_text(), "user settings")
        self.assertEqual((target / "custom.el").read_text(), "custom settings")
        self.assertTrue((target / "elpa/example-1.0/example.el").is_file())
        for path in ("elpa/archives", "elpa/gnupg", "cache"):
            self.assertFalse((target / path).exists())
        shutil.rmtree(self.bundle)
        output = subprocess.check_output(
            [self.env["EMACS"], "-Q", "--batch", "-l", target / "init.el"], env=self.env)
        self.assertIn(b"Loaded the portable configuration", output)

    def test_install_preserves_saved_work_and_times_in_an_independent_profile(self):
        self.prepare_install()
        files = {
            "agent-shell-studio/slots/auto save.eld": b"(:workspaces (auto))",
            "agent-shell-studio/slots/work.eld": b"(:workspaces (manual))",
            "agent-shell/sessions.eld": b'(((:session-id . "session-1")))',
            "agent-shell/markdown-links.eld": b"(links)",
            "agent-shell/project-0123456789/transcripts/chat.md": b"# Conversation\n",
            "agent-shell/project-0123456789/screenshots/region 1.png": b"\x89PNG\r\n\x1a\n\x00\xff",
            "agent/history": b"prompt history",
            "transient/history.el": b"menu history",
            "bookmarks": b"saved bookmarks",
            "local.el": b";; settings",
            "custom.el": b";; customisations",
        }
        for index, (name, data) in enumerate(files.items()):
            source = self.profile / name
            source.parent.mkdir(parents=True, exist_ok=True)
            source.write_bytes(data)
            stamp = 1_700_000_000 - index
            os.utime(source, (stamp, stamp))
        target = self.home / ".emacs.d"
        result = self.run_prelude("--install", answer="yes\n")
        self.assertEqual(result.returncode, 0, result.stdout)
        self.assertIn(str(self.profile), result.stdout)
        for index, (name, data) in enumerate(files.items()):
            with self.subTest(path=name):
                source, installed = self.profile / name, target / name
                self.assertEqual(source.read_bytes(), data)
                self.assertEqual(installed.read_bytes(), data)
                self.assertEqual(source.stat().st_mtime, 1_700_000_000 - index)
                self.assertEqual(installed.stat().st_mtime_ns, source.stat().st_mtime_ns)
                self.assertFalse(installed.samefile(source))
        (target / "agent-shell/sessions.eld").unlink()
        self.assertTrue((self.profile / "agent-shell/sessions.eld").is_file())
        shutil.rmtree(self.bundle)
        self.assertEqual((target / "agent/history").read_bytes(), b"prompt history")

    def test_install_uses_selected_profile_and_leaves_worktrees_and_links_in_place(self):
        self.prepare_install()
        profile = self.home / "other profile"
        self.env["STUDIO_PRELUDE_HOME"] = str(profile)
        (profile / "agent-shell/project/worktrees/topic").mkdir(parents=True)
        checkout = profile / "agent-shell/project/worktrees/topic"
        (checkout / ".git").write_text("gitdir: /existing/repo/.git/worktrees/topic")
        (checkout / "unfinished").write_text("local edits")
        (profile / "agent-shell/project/transcripts").symlink_to(self.home)
        (profile / "agent-shell/cache").mkdir()
        (profile / "agent-shell/cache/image").touch()
        (profile / "agent-shell/sessions.eld").write_text("selected profile")
        (self.profile / "local.el").write_text("wrong profile")
        target = self.home / "config/emacs"
        target.mkdir(parents=True)
        result = self.run_prelude("--install", answer="yes\n")
        self.assertEqual(result.returncode, 0, result.stdout)
        self.assertIn(str(checkout.parent), result.stdout)
        self.assertIn(str(profile / "agent-shell/project/transcripts"), result.stdout)
        self.assertFalse((target / "agent-shell/cache").exists())
        self.assertFalse((target / "local.el").exists())
        self.assertEqual((target / "agent-shell/sessions.eld").read_text(), "selected profile")
        self.assertEqual((checkout / "unfinished").read_text(), "local edits")
        for name in ("worktrees", "transcripts"):
            self.assertFalse(os.path.lexists(target / "agent-shell/project" / name))

    def test_install_respects_xdg_and_cancellation(self):
        self.prepare_install()
        self.profile.rmdir()  # Installing directly after unpacking, before first launch.
        target = self.home / "config/emacs"
        target.mkdir(parents=True)
        (target / "init.el").write_text("keep this")
        for answer in ("no\n", ""):
            result = self.run_prelude("--install", answer=answer)
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertEqual((target / "init.el").read_text(), "keep this")
            self.assertEqual(list(target.parent.iterdir()), [target])
        result = self.run_prelude("--install", answer="yes\n")
        self.assertEqual(result.returncode, 0, result.stdout)
        self.assertFalse((self.home / ".emacs.d").exists())
        self.assertFalse(self.profile.exists())
        backup, = target.parent.glob(".emacs-backup-*")
        self.assertEqual((backup / "emacs/init.el").read_text(), "keep this")
        self.assertTrue((target / "init.el").is_file())

    def test_incomplete_bundle_leaves_the_existing_config_in_place(self):
        self.prepare_install()
        (self.prelude / "studio-prelude-keys.el").unlink()
        target = self.home / ".emacs.d"
        target.mkdir()
        (target / "init.el").write_text("original")
        result = self.run_prelude("--install", answer="yes\n")
        self.assertNotEqual(result.returncode, 0, result.stdout)
        self.assertEqual((target / "init.el").read_text(), "original")
        self.assertEqual(list(self.home.iterdir()), [target])

    def test_install_rolls_back_if_the_final_rename_fails(self):
        self.prepare_install()
        (self.home / ".emacs").write_text("original")
        target = self.home / ".emacs.d"
        target.mkdir()
        (target / "init.el").write_text("old init")
        # Fail only the move into the now-vacant target. Allow the real restore.
        fault = """
(let ((rename (symbol-function 'rename-file)) failed)
  (cl-letf (((symbol-function 'rename-file)
             (lambda (old new &rest args)
               (when (and (not failed) (equal (directory-file-name new)
                                              (expand-file-name "~/.emacs.d")))
                 (setq failed t)
                 (error "Simulated activation failure"))
               (apply rename old new args))))
    (condition-case err
        (studio-prelude-install-default)
      (error
       (princ (error-message-string err))
       (kill-emacs (if failed 42 1))))))
"""
        (self.home / "fault.el").write_text(fault)
        result = subprocess.run(
            [self.env["EMACS"], "-Q", "--batch", f"--init-directory={self.profile}",
             "-L", self.prelude, "-l", "studio-prelude-install", "-l", "fault.el"],
            cwd=self.home, env=self.env, input="yes\n", text=True, timeout=15,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        self.assertEqual(result.returncode, 42, result.stdout)
        self.assertIn("Simulated activation failure", result.stdout)
        self.assertEqual((target / "init.el").read_text(), "old init")
        self.assertEqual((self.home / ".emacs").read_text(), "original")

    def test_profile_follows_launcher_when_moved_and_honors_override(self):
        (self.prelude / "init.el").write_text(
            '(write-region "x" nil (locate-user-emacs-file "visits") t)\n')
        for directory in (self.bundle, self.bundle.with_name("moved")):
            if directory != self.bundle:
                self.bundle.rename(directory)
                self.launch = directory / "prelude/launch"
            result = self.run_prelude("--batch")
            self.assertEqual(result.returncode, 0, result.stdout)
            self.assertTrue((directory / "prelude/.profile/visits").exists())
        self.assertEqual((self.launch.parent / ".profile/visits").read_text(), "xx")
        self.assertFalse((self.home / "data").exists())
        self.env["STUDIO_PRELUDE_HOME"] = str(self.home / "alternate")
        result = self.run_prelude("--batch")
        self.assertEqual(result.returncode, 0, result.stdout)
        self.assertEqual((self.home / "alternate/visits").read_text(), "x")


class ScreenshotToolTest(unittest.TestCase):
    def test_stop_preserves_an_unrelated_directory(self):
        with tempfile.TemporaryDirectory() as tmp:
            project = Path(tmp) / "project"
            project.mkdir()
            keep = project / "notes"
            keep.write_text("keep this file")
            result = subprocess.run(
                [TOOLS / "shot", "stop"], capture_output=True,
                env={"PATH": os.defpath, "HOME": tmp, "STUDIO_SHOT_ROOT": str(project)})
            self.assertTrue(keep.is_file(), "shot stop deleted an unrelated file")
            self.assertNotEqual(result.returncode, 0)

    def test_profile_propagates_emacs_failure(self):
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "emacs").symlink_to(shutil.which("false"))
            result = subprocess.run(
                [TOOLS / "shot", "profile"], capture_output=True,
                env={"PATH": tmp + os.pathsep + os.defpath, "HOME": tmp})
            self.assertNotEqual(result.returncode, 0, "shot profile hid the failed install")


if __name__ == "__main__":
    unittest.main()
