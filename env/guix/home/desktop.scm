;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Independent Guix Home configuration for niri desktop environments on both
;;; Guix System (e.g. lappie) and foreign distros (e.g. Ubuntu).
;;;
;;; Evaluate/deploy independently of System:
;;;   guix time-machine -C env/guix/channels-hosts-lock.scm -- home reconfigure \
;;;     -L src/guix -L src/guile env/guix/home/desktop.scm
;;;
;;; Optional environment variables:
;;;   PYLON_PRIVATE_DIR  When set and privacy/dotfiles/niri/outputs.kdl exists,
;;;                      appends personal monitor layouts into niri/config.kdl.
;;;   PYLON_HOME_TARGET  Force "guix-system" or "foreign" (auto-detected by default).

(use-modules (gnu home)
             (gnu home services)
             (gnu packages gnome)
             (gnu services)
             (guix gexp)
             (pylon home context)
             (pylon home niri)
             (pylon packages local-resources)
             (pylon utils file path))

(define %trusted-channels-file
  (local-file (project-path "env/guix/trusted-channels.scm")
              "trusted-channels.scm"))

(parameterize ((%home-target (detect-home-target)))
  (let ((foreign? (home-target-foreign? (current-home-target))))
    (home-environment
     (packages (if foreign? '() (list network-manager-applet)))
     (services
      (append
       (list
        (simple-service 'trusted-guix-channels
                        home-files-service-type
                        `((".config/guix/trusted-channels.scm"
                           ,%trusted-channels-file))))
       (niri-desktop-home-services)
       (if (and foreign? (local-ca-certificates-available?))
           (list (simple-service 'local-ca-certs
                                 home-profile-service-type
                                 (list local-ca-certs))
                 (firefox-local-ca-certs-service))
           '()))))))
