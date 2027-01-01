;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon hardware keyboard)
  #:use-module (gnu services base)
  #:use-module (guix gexp)
  #:use-module (pylon utils file path)
  #:export (%keyboard-remap-hwdb-service))

;; Rotates physical Caps Lock -> Left Shift, Left Shift -> Left Ctrl,
;; Left Ctrl -> Caps Lock at the kernel input layer via udev hwdb.
(define %keyboard-remap-hwdb-service
  (udev-hardware-service
   'keyboard-remap
   (file->udev-hardware
    "61-keyboard-local.hwdb"
    (local-file (project-path "env/desktop/61-keyboard-local.hwdb")))))
