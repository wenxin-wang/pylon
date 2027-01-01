;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages audio)
  #:use-module (gnu packages linux)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (pylon utils file path)
  #:export (pipewire-with-bluez-release-fix
            wireplumber-with-bluez-release-fix))

;; Locked Guix da9a874de packages PipeWire 1.6.8 without this upstream fix.
;; Drop once upstream Guix updates past this commit.
(define pipewire-with-bluez-release-fix
  (package
    (inherit pipewire)
    (source
     (origin
       (inherit (package-source pipewire))
       (patches
        (append (origin-patches (package-source pipewire))
                (list (local-file
                       (project-path
                        "src/guix/pylon/packages/patches/pipewire-bluez-release-no-reply.patch")))))))))

;; WirePlumber loads the SPA Bluetooth plugin from its PipeWire input.
(define wireplumber-with-bluez-release-fix
  (package
    (inherit wireplumber)
    (inputs
     (modify-inputs (package-inputs wireplumber)
       (replace "pipewire" pipewire-with-bluez-release-fix)))))
