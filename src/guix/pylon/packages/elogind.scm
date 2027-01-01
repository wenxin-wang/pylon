;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages elogind)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages freedesktop)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:export (elogind-with-shepherd-kexec))

;; elogind invokes its kexec helper without arguments.  Keep shepherd-1.0
;; explicitly: in locked Guix da9a874de, `shepherd' is still 0.10.5 (no
;; --kexec support) while `shepherd-1.0' is 1.0.9.
(define %shepherd-kexec
  (program-file "elogind-shepherd-kexec"
    #~(execl #$(file-append shepherd-1.0 "/sbin/reboot")
             "reboot" "--kexec")))

(define elogind-with-shepherd-kexec
  (let ((base (or (package-replacement elogind) elogind)))
    (package
      (inherit base)
      (replacement #f)
      (arguments
       (substitute-keyword-arguments (package-arguments base)
         ((#:configure-flags flags #~'())
          #~(map (lambda (flag)
                   (if (string-prefix? "-Dkexec-path=" flag)
                       (string-append "-Dkexec-path=" #$%shepherd-kexec)
                       flag))
                 #$flags)))))))
