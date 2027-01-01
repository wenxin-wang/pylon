;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages libinput)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages lua)
  #:use-module (gnu packages window-management)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (pylon utils file path)
  #:export (libinput-minimal-with-lua-plugins
            niri-with-libinput-plugins))

;; Locked Guix da9a874de packages libinput-minimal 1.29.1; niri needs >= 1.30
;; with Lua plugins enabled for touchpad dead zones.
(define libinput-minimal-with-lua-plugins
  (package
    (inherit libinput-minimal)
    (version "1.32.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.freedesktop.org/libinput/libinput.git")
                    (commit version)))
              (file-name (git-file-name "libinput" version))
              (sha256
               (base32
                "10rfai8f4djpkc4m15w0ccdw3pw6z5mcwhxp554fvdzzlqbfgyww"))))
    (arguments
     (substitute-keyword-arguments (package-arguments libinput-minimal)
       ((#:configure-flags flags ''())
        `(cons "-Dlua-plugins=enabled" ,flags))))
    (inputs
     (modify-inputs (package-inputs libinput-minimal)
       (append lua-5.4)))))

;; Backports for niri 26.04: SHM screencast buffers (WebRTC/Feishu) and
;; focus-on-xdg-activate window rule.
(define niri-with-libinput-plugins
  (package
    (inherit niri)
    (source
     (origin
       (inherit (package-source niri))
       (patches
        (append (origin-patches (package-source niri))
                (list (local-file
                       (project-path
                        "src/guix/pylon/packages/patches/niri-shm-support.patch"))
                      (local-file
                       (project-path
                        "src/guix/pylon/packages/patches/niri-focus-on-xdg-activate.patch")))))))
    (inputs
     (modify-inputs (package-inputs niri)
       (replace "libinput-minimal" libinput-minimal-with-lua-plugins)))))
