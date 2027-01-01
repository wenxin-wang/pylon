;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages ssh)
  #:use-module (gnu packages kde-plasma)
  #:use-module (gnu packages qt)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (pylon utils file path)
  #:export (ksshaskpass-with-qtkeychain))

;; Locked Guix da9a874de packages ksshaskpass 6.5.5; backport QtKeychain so
;; non-KDE sessions use Secret Service (GNOME Keyring) without kwallet.
(define ksshaskpass-with-qtkeychain
  (package
    (inherit ksshaskpass)
    (version (string-append (package-version ksshaskpass) "-qtkeychain"))
    (source
     (origin
       (inherit (package-source ksshaskpass))
       (patches
        (append (origin-patches (package-source ksshaskpass))
                (list (local-file
                       (project-path
                        "src/guix/pylon/packages/patches/ksshaskpass-qtkeychain.patch")))))))
    (inputs
     (modify-inputs (package-inputs ksshaskpass)
       (replace "kwallet" qtkeychain-qt6)))
    (synopsis "SSH password prompt with Secret Service support")
    (description
     "Ksshaskpass prompts for SSH passwords and stores them through
QtKeychain (libsecret / Secret Service on non-KDE Wayland desktops).")))
