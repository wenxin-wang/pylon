;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Shared Btrfs root layout supporting both 6-subvolume (lappie/storie)
;;; and 5-subvolume (hypie, #:include-data? #f) hosts.
(define-module (pylon system storage)
  #:use-module (gnu)
  #:use-module (ice-9 match)
  #:use-module (pylon system base)
  #:export (btrfs-root-file-systems %nvme-swap-devices))

(define* (btrfs-root-file-systems label #:key (include-data? #t))
  "Return the standard Btrfs file-systems for partition LABEL plus EFI and /tmp.
Pass #:include-data? #f on hosts without an @data subvolume (e.g. hypie)."
  (define subvolumes
    (append '(("/" "@root")
              ("/home" "@home")
              ("/var" "@var")
              ("/gnu/store" "@gnu"))
            (if include-data? '(("/data" "@data")) '())
            '(("/snapshots" "@snapshots"))))
  (append
   (list %tmp-file-system
         (file-system
           (device (file-system-label "EFI"))
           (mount-point "/boot/efi")
           (type "vfat")))
   (map (match-lambda
          ((mount-point subvol)
           (file-system
             (device (file-system-label label))
             (mount-point mount-point)
             (type "btrfs")
             (options
              (string-append "subvol=" subvol
                             (if (string=? subvol "@snapshots")
                                 "" ",compress=zstd"))))))
        subvolumes)
   %base-file-systems))

(define %nvme-swap-devices
  (list (swap-space
          (target (file-system-label "swap"))
          (discard? #t))))
