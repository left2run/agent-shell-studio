"""Black-box checks of the build entry point, not tests of the Studio runtime."""

import hashlib
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest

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
        (self.root / "README.org").write_text("Fixture documentation\n")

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

    def test_explicit_elpa_does_not_fall_back_to_cached_runtime(self):
        elpa = self.root / "foreign-elpa"
        elpa.mkdir()
        code, output = self.run_build("doctor", STUDIO_ELPA=str(elpa), STUDIO_OFFLINE="1")
        self.assertNotEqual(code, 0, output)
        self.assertIn("agent-shell", output)
        self.assertEqual(list(elpa.iterdir()), [])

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

    def test_archive_is_installable_deterministic_and_source_only(self):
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
                self.assertEqual({Path(m.name).name for m in tar if m.isfile()},
                                 {ENTRY + ".el", ENTRY + "-pkg.el", "COPYING", "README.org"})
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


if __name__ == "__main__":
    unittest.main()
