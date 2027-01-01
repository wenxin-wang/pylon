;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; lappie.scm -- Guix System configuration for the ASUS Adol Book Air 14 laptop.
;;;
;;; System layer ONLY (no embedded Guix Home on installed systems).  Manage the
;;; user's desktop Home independently via `guix home reconfigure env/guix/home/desktop.scm'.
;;;
;;; Private inputs are loaded fail-closed from $PYLON_PRIVATE_DIR (never eval'd):
;;;   PYLON_PRIVATE_DIR=/path/to/private-repo guix system build -L src/guix -L src/guile env/guix/hosts/lappie.scm
;;;
;;; For synthetic fixture evaluation or dry-run CI without private inputs:
;;;   PYLON_ALLOW_EXAMPLE_PRIVATE=1 guix system build --dry-run -L src/guix -L src/guile env/guix/hosts/lappie.scm
;;;
;;; Live hardware-matched rescue ISO (minimal graphical niri Home; set ISO_CONSOLE=1 for console-only):
;;;   TO_ISO=1 PYLON_PRIVATE_DIR=/path/to/private-repo guix system image -t iso9660 -L src/guix -L src/guile env/guix/hosts/lappie.scm

(use-modules (gnu)
             (gnu bootloader)
             (gnu bootloader grub)
             (guix gexp)
             (ice-9 receive)
             (nongnu system linux-initrd)
             (pylon hardware asus)
             (pylon packages asus)
             (pylon services boxes)
             (pylon services logs)
             (pylon services nfs-mounts)
             (pylon services strongswan)
             (pylon system base)
             (pylon system desktop)
             (pylon system initrd)
             (pylon system iso)
             (pylon system private-config)
             (pylon system secrets)
             (pylon system storage)
             (srfi srfi-1)
             (srfi srfi-13)
             (srfi srfi-14))

(define (non-empty-string? v)
  (and (string? v) (not (string-null? v))))

(define (absolute-path-string? v)
  (and (string? v) (string-prefix? "/" v)))

(define (string-list? v)
  (and (list? v) (every string? v)))

(define (absolute-path-list? v)
  (and (list? v) (every absolute-path-string? v)))

(define (valid-share-list? v)
  (and (list? v) (pair? v)
       (every (lambda (s)
                (and (non-empty-string? s)
                     (not (string-contains s "/"))
                     (not (member s '("." "..")))))
              v)))

(define (valid-vpn-name? v)
  (and (non-empty-string? v)
       (string-every (lambda (c)
                       (and (char-set-contains? char-set:ascii c)
                            (or (char-alphabetic? c)
                                (char-numeric? c)
                                (memv c '(#\- #\_)))))
                     v)))

(define (sha256-hex-string? v)
  (and (string? v)
       (= (string-length v) 64)
       (string-every char-set:hex-digit v)))

(define (positive-exact-integer? v)
  (and (exact-integer? v) (positive? v)))

(define (valid-box-name? v)
  (and (string? v)
       (<= 1 (string-length v) 63)
       (string-every (string->char-set "abcdefghijklmnopqrstuvwxyz0123456789-") v)
       (not (string-prefix? "-" v))
       (not (string-suffix? "-" v))
       (not (string-contains v "--"))))

(define (valid-box-name-list? v)
  (and (list? v)
       (every valid-box-name? v)
       (equal? v (delete-duplicates v string=?))))

(define (valid-port-number? v)
  (and (exact-integer? v) (<= 1 v 65535)))

(define (false-or-alist? v)
  (or (not v) (valid-alist? v)))

(define %lappie-private-schema
  `((user #t alist
          ((name #t ,non-empty-string?)
           (comment #f ,string?)
           (uid #t ,positive-exact-integer?)))
    (ssh-public-key #t ,non-empty-string?)
    (asus-ssdt10-aml #f ,non-empty-string?)
    (asus-ssdt10-dsl #f ,non-empty-string?)
    (asus-ssdt10-sha256 #f ,sha256-hex-string?)
    (substitute-keys #f ,string-list?)
    (publish? #f ,boolean?)
    (nfs #f alist
         ((server #t ,non-empty-string?)
          (mount-root #f ,absolute-path-string?)
          (legacy-mount-roots #f ,absolute-path-list?)
          (shares #f ,valid-share-list?)))
    (vpn #f alist-list
         ((name #t ,valid-vpn-name?)
          (remote-addrs #t ,safe-swanctl-value?)
          (remote-port #f ,valid-port-number?)
          (local-id #t ,safe-swanctl-value?)
          (local-eap-id #t ,safe-swanctl-value?)
          (remote-id #t ,safe-swanctl-value?)
          (at-boot? #f ,boolean?)
          (sops-file #t ,non-empty-string?)
          (sops-key #t ,valid-sops-key-path?)))
    (pylon #f alist
           ((listen #f ,non-empty-string?)
            (auto-update? #f ,boolean?)
            (approvals? #f ,boolean?)
            (approvals-boxes #f ,valid-box-name-list?)
            (agent-connect-boxes #f ,valid-box-name-list?)
            (box-groups #f ,string-list?)))))

(define to-iso? (not (not (getenv "TO_ISO"))))
(define iso-console? (equal? (getenv "ISO_CONSOLE") "1"))

(define (validate-lappie-files-and-secrets private-dir cfg)
  "Pre-validate all referenced private files (and SOPS YAML files for installed
builds) before load-host-private-config returns host-cfg to the outer scope."
  (define (check-rel rel)
    (let ((st (private-file-path-status private-dir rel)))
      (if (eq? (car st) 'ok) 'ok st)))
  (let* ((ssh-rel (private-config-ref cfg 'ssh-public-key))
         (aml-rel (private-config-ref cfg 'asus-ssdt10-aml))
         (dsl-rel (private-config-ref cfg 'asus-ssdt10-dsl))
         (sub-rels (or (private-config-ref cfg 'substitute-keys) '()))
         (vpn-entries (if to-iso? '() (or (private-config-ref cfg 'vpn) '())))
         (vpn-names (map (lambda (e) (private-config-ref e 'name)) vpn-entries))
         (vpn-keys (map (lambda (e) (private-config-ref e 'sops-key)) vpn-entries)))
    (cond
     ((not (= (length vpn-names) (length (delete-duplicates vpn-names string=?))))
      (list 'err "Duplicate VPN connection names in host private config"))
     ((not (= (length vpn-keys) (length (delete-duplicates vpn-keys equal?))))
      (list 'err "Duplicate VPN SOPS key paths in host private config"))
     (else
      (let check-files ((rels (append (list ssh-rel)
                                      (if aml-rel (list aml-rel) '())
                                      (if dsl-rel (list dsl-rel) '())
                                      sub-rels)))
        (if (pair? rels)
            (let ((st (check-rel (car rels))))
              (if (eq? st 'ok) (check-files (cdr rels)) st))
            (let check-vpns ((entries vpn-entries))
              (if (null? entries)
                  'ok
                  (let* ((rel (private-config-ref (car entries) 'sops-file))
                         (path-st (private-file-path-status private-dir rel)))
                    (if (not (eq? (car path-st) 'ok))
                        path-st
                        (let ((yaml-st (read-and-validate-sops-yaml-status (cdr path-st))))
                          (if (eq? (car yaml-st) 'ok)
                              (check-vpns (cdr entries))
                              yaml-st))))))))))))

(receive (private-dir host-cfg)
    (load-host-private-config
     "lappie"
     #:schema %lappie-private-schema
     #:require-one-of '((asus-ssdt10-aml asus-ssdt10-dsl))
     #:post-validate validate-lappie-files-and-secrets)

  (define user-cfg (private-config-required host-cfg 'user valid-alist?))
  (define user-name (private-config-required user-cfg 'name string?))
  (define user-comment (private-config-optional user-cfg 'comment string? ""))
  (define user-uid (private-config-required user-cfg 'uid positive-exact-integer?))
  (define ssh-key-rel (private-config-required host-cfg 'ssh-public-key string?))
  (define ssh-key (local-file (private-file-path private-dir ssh-key-rel)
                              "main-user-ssh.pub"))

  ;; ASUS SSDT10 ACPI table: real host builds provide the firmware dump
  ;; (verified by SHA-256 and patched); synthetic fixture builds provide a .dsl.
  (define asus-table
    (let ((aml-rel (private-config-optional host-cfg 'asus-ssdt10-aml string? #f))
          (dsl-rel (private-config-optional host-cfg 'asus-ssdt10-dsl string? #f))
          (sha (private-config-optional host-cfg 'asus-ssdt10-sha256
                                        string?
                                        %asus-adolbook-air14-ssdt10-sha256)))
      (cond
       (aml-rel
        (make-asus-adolbook-air14-hacked-acpi-table
         #:aml-file (local-file (private-file-path private-dir aml-rel)
                                "SSDT10.aml")
         #:expected-sha256 sha))
       (dsl-rel
        (make-asus-adolbook-air14-hacked-acpi-table
         #:dsl-file (local-file (private-file-path private-dir dsl-rel)
                                "SSDT10.dsl")))
       (else
        (error "lappie private config must specify asus-ssdt10-aml or asus-ssdt10-dsl")))))

  (define substitute-key-files
    (map (lambda (rel)
           (local-file (private-file-path private-dir rel)))
         (private-config-optional host-cfg 'substitute-keys string-list? '())))

  ;; Portable laptop: guix-publish defaults to #f unless explicitly opted in.
  (define publish? (private-config-optional host-cfg 'publish? boolean? #f))

  (define main-user
    (main-user-account user-name #:comment user-comment #:uid user-uid))

  (define desktop-os
    (desktop-base-os
     main-user
     ssh-key
     #:publish? publish?
     #:console-only? (and to-iso? iso-console?)
     #:embedded-home-environment
     (if (and to-iso? (not iso-console?))
         (minimal-rescue-home-environment main-user)
         #f)))

  ;; Evaluate host-only services (NFS, pylon boxes, VPN SOPS secrets) ONLY for
  ;; installed systems so TO_ISO=1 never requires or imports SOPS secret files.
  (define host-only-services
    (if to-iso?
        '()
        (let* ((nfs-cfg (private-config-optional host-cfg 'nfs false-or-alist? #f))
               (nfs-services
                (if nfs-cfg
                    (nfs-autofs-mounts-services
                     #:server (private-config-required nfs-cfg 'server non-empty-string?)
                     #:mount-root (private-config-optional nfs-cfg 'mount-root
                                                           absolute-path-string? "/mnt/nas")
                     #:legacy-mount-roots (private-config-optional nfs-cfg 'legacy-mount-roots
                                                                   absolute-path-list? '())
                     #:shares (private-config-optional nfs-cfg 'shares valid-share-list?
                                                       '("core-data" "media-data")))
                    '()))
               (vpn-entries (private-config-optional host-cfg 'vpn list? '()))
               (vpn-connections
                (map (lambda (entry)
                       (let ((name (private-config-required entry 'name valid-vpn-name?))
                             (remote-addrs (private-config-required entry 'remote-addrs non-empty-string?))
                             (remote-port (private-config-optional entry 'remote-port valid-port-number? #f))
                             (local-id (private-config-required entry 'local-id non-empty-string?))
                             (local-eap-id (private-config-required entry 'local-eap-id non-empty-string?))
                             (remote-id (private-config-required entry 'remote-id non-empty-string?))
                             (sops-rel (private-config-required entry 'sops-file non-empty-string?))
                             (sops-key (private-config-required entry 'sops-key valid-sops-key-path?)))
                         (strongswan-connection
                           (name name)
                           (remote-addrs remote-addrs)
                           (remote-port remote-port)
                           (local-id local-id)
                           (local-eap-id local-eap-id)
                           (remote-id remote-id)
                           (secret
                            (validated-sops-secret
                             #:key sops-key
                             #:file (private-file-path private-dir sops-rel)
                             #:user "root"
                             #:group "root"
                             #:permissions #o400)))))
                     vpn-entries))
               (vpn-at-boot
                (filter-map (lambda (entry)
                              (and (private-config-optional entry 'at-boot? boolean? #f)
                                   (private-config-required entry 'name valid-vpn-name?)))
                            vpn-entries))
               (pylon-cfg (or (private-config-optional host-cfg 'pylon false-or-alist? '()) '())))
          (append
           nfs-services
           (list (simple-service 'pylon-logs service-log-service-type
                                 (list (service-log (name "pylon")))))
           (pylon-host-services
            main-user
            #:uid user-uid
            #:host-ssh-uid user-uid
            #:listen (private-config-optional pylon-cfg 'listen string? "127.0.0.1:6768")
            #:auto-update? (private-config-optional pylon-cfg 'auto-update? boolean? #t)
            #:approvals? (private-config-optional pylon-cfg 'approvals? boolean? #t)
            #:approvals-boxes (private-config-optional pylon-cfg 'approvals-boxes string-list? '())
            #:agent-connect-boxes (private-config-optional pylon-cfg 'agent-connect-boxes string-list? '())
            #:box-groups (private-config-optional pylon-cfg 'box-groups string-list?
                                                  '("cgroup" "video" "log-readers")))
           (if (pair? vpn-connections)
               (append (host-sops-services (map strongswan-connection-secret vpn-connections))
                       (strongswan-services vpn-connections
                                            #:at-boot vpn-at-boot))
               (host-sops-services '()))))))

  (define lappie-os
    (operating-system
      (inherit desktop-os)
      (host-name "lappie")
      (initrd (asus-adolbook-air14-acpi-hack
               (lambda (file-systems . rest)
                 (apply microcode-initrd file-systems
                        #:initrd zstd-zswap-initrd rest))
               asus-table))
      (kernel-arguments
       (append %default-kernel-arguments
               (list "resume=swap"
                     "zswap.enabled=1"
                     "zswap.max_pool_percent=20")
               %asus-adolbook-air14-kernel-cmdlines))
      (bootloader
       (bootloader-configuration
        (bootloader grub-efi-bootloader)
        (targets (list "/boot/efi"))))
      (file-systems (btrfs-root-file-systems "lappie"))
      (swap-devices %nvme-swap-devices)
      (services
       (append (trust-substitute-servers
                (operating-system-user-services desktop-os)
                substitute-key-files)
               host-only-services))))

  (if to-iso?
      (to-iso lappie-os)
      lappie-os))
