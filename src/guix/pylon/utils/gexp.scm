;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon utils gexp)
  #:use-module (guix gexp)
  #:use-module (guix modules)
  #:export (with-pylon-modules))

(define (runtime-module? name)
  (or (guix-module-name? name)
      (and (pair? name) (eq? (car name) 'pylon))))

(define-syntax-rule (with-pylon-modules modules body ...)
  "Mark gexps in BODY as requiring MODULES and their pylon/guix/gnu source
dependencies."
  (with-imported-modules
      (source-module-closure modules #:select? runtime-module?)
    body ...))
