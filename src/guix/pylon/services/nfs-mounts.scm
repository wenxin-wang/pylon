;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; On-demand NFSv4 autofs mounts parameterized by private host topology.
(define-module (pylon services nfs-mounts)
  #:use-module (gnu packages nfs)
  #:use-module (gnu services)
  #:use-module (gnu services nfs)
  #:use-module (guix gexp)
  #:use-module (srfi srfi-1)
  #:export (nfs-autofs-mounts-services))

(define (valid-share-name? name)
  (and (string? name)
       (not (string-null? name))
       (not (string-contains name "/"))
       (not (member name '("." "..")))))

(define* (nfs-autofs-mounts-services #:key server
                                     (mount-root "/mnt/nas")
                                     (legacy-mount-roots '())
                                     (shares '("core-data" "media-data")))
  "Return autofs and root-symlink services mounting SHARES on demand from
SERVER (IPv4 or hostname supplied by private host config) under MOUNT-ROOT.
Optional LEGACY-MOUNT-ROOTS lists prior autofs mount roots whose existing
/<share> symlinks may be safely migrated to MOUNT-ROOT without replacing
unrelated paths."
  (unless (and (string? server) (not (string-null? server)))
    (error "nfs-autofs-mounts-services requires a non-empty #:server"))
  (unless (and (string? mount-root) (string-prefix? "/" mount-root))
    (error "nfs-autofs-mounts-services requires an absolute #:mount-root"))
  (unless (and (list? legacy-mount-roots)
               (every (lambda (r) (and (string? r) (string-prefix? "/" r)))
                      legacy-mount-roots))
    (error "nfs-autofs-mounts-services #:legacy-mount-roots must be absolute paths"))
  (unless (and (list? shares) (pair? shares) (every valid-share-name? shares))
    (error "nfs-autofs-mounts-services requires a non-empty list of valid share names"))
  (let ((managed-prefixes
         (map (lambda (root)
                (if (string-suffix? "/" root) root (string-append root "/")))
              (cons mount-root legacy-mount-roots))))
    (list
     (simple-service 'nfs-autofs-helpers profile-service-type
                     (list nfs-utils))
     (simple-service 'nfs-autofs-links activation-service-type
                     #~(for-each
                        (lambda (share)
                          (let* ((link (string-append "/" share))
                                 (target (string-append #$mount-root "/" share))
                                 (pivot (string-append link ".pylon-nfs-link"))
                                 (st (false-if-exception (lstat link))))
                            (unless (equal? target (false-if-exception (readlink link)))
                              (cond
                               ;; Safe cases: missing, empty directory, or symlink
                               ;; already under mount-root or an explicit legacy-mount-root.
                               ((or (not st)
                                    (eq? 'directory (stat:type st))
                                    (and (eq? 'symlink (stat:type st))
                                         (let ((cur (false-if-exception (readlink link))))
                                           (and cur
                                                (let loop ((prefixes '#$managed-prefixes))
                                                  (and (pair? prefixes)
                                                       (or (string-prefix? (car prefixes) cur)
                                                           (loop (cdr prefixes)))))))))
                                (catch #t
                                  (lambda ()
                                    (when (and st (eq? 'directory (stat:type st)))
                                      (rmdir link))
                                    (let ((pst (false-if-exception (lstat pivot))))
                                      (when (and pst (eq? 'symlink (stat:type pst)))
                                        (delete-file pivot)))
                                    (symlink target pivot)
                                    (rename-file pivot link))
                                  (lambda args
                                    (format (current-error-port)
                                            "warning: cannot link ~a to ~a: ~s~%"
                                            link target args))))
                               (else
                                (format (current-error-port)
                                        "warning: refusing to replace existing non-managed path ~a~%"
                                        link))))))
                        '#$shares))
     (service autofs-service-type
       (autofs-configuration
         (timeout 300)
         (mount-wait 30)
         (negative-timeout 10)
         (mounts
          (list
           (autofs-indirect-map
             (mount-point mount-root)
             (entries
              (map (lambda (share)
                     (autofs-map-entry
                       (type "nfs4")
                       (device (string-append server ":/" share))
                       (mount-point share)
                       (options '(rw (vers . "4.2") (proto . tcp)
                                     (sec . sys) hard nosuid nodev))))
                   shares))))))))))
