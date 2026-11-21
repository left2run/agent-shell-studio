;;; byte-only.el --- Disable native compilation in disposable builds  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Load before package.el or ERT: rebinding a primitive such as `message'
;; otherwise asks libgccjit to synthesise a trampoline, even with JIT off.

;;; Code:

(dolist (option '(native-comp-jit-compilation native-comp-deferred-compilation
                  native-comp-enable-subr-trampolines comp-enable-subr-trampolines))
  (when (boundp option) (set option nil)))
(setq package-native-compile nil)

;;; byte-only.el ends here
