;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon register-root)
  #:use-module (guix scripts build)
  #:use-module (guix store)
  #:export (register-store-root))

(define (register-store-root target root)
  "Keep store item TARGET alive for as long as GC root link ROOT exists."
  (with-store store
    (register-root store (list target) root)))

;; Run only when invoked directly as a script (`guix repl -- .../register-root.scm TARGET ROOT`),
;; never when Guix scans `-L src/guix` for modules.
(when (and (pair? (command-line))
           (string-suffix? "register-root.scm" (car (command-line)))
           (>= (length (command-line)) 3))
  (register-store-root (cadr (command-line)) (caddr (command-line))))
