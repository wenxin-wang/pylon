;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon utils file path)
  #:export (project-root
            project-path
            guix-env-path))

(define project-root
  (let ((here (or (current-filename)
                  (%search-load-path "pylon/utils/file/path.scm"))))
    (canonicalize-path (string-append (dirname here) "/../../../../.."))))

(define (project-path relative)
  (string-append project-root "/" relative))

(define (guix-env-path relative)
  (project-path (string-append "env/guix/" relative)))
