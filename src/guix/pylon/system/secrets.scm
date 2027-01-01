;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Per-machine SOPS identities derived from the target's Ed25519 SSH host key.
;;; Part of the `secrets' (explain) area.
(define-module (pylon system secrets)
  #:use-module (gnu packages golang-crypto)
  #:use-module (gnu packages password-utils)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (guix gexp)
  #:use-module (pylon system private-config)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (%host-sops-age-key-file
            valid-sops-key-path?
            validated-sops-secret
            host-sops-services))

(define %host-sops-age-key-file "/var/lib/sops/age/keys.txt")

(define (valid-sops-key-component? part)
  (and (string? part)
       (not (string-null? (string-trim-both part)))
       (not (member part '("." "..")))
       (not (string-index part #\/))
       (not (string-index part #\\))
       (not (string-index part #\"))
       (not (string-index part #\[))
       (not (string-index part #\]))
       (not (string-index part #\nul))))

(define (valid-sops-key-path? key)
  "Return #t iff KEY is a non-empty list of safe path components so sops-guix
always derives a secret target strictly beneath /run/secrets/."
  (and (list? key)
       (pair? key)
       (every valid-sops-key-component? key)))

(define* (validated-sops-secret #:key
                                key
                                file
                                (user "root")
                                (group "root")
                                (permissions #o400)
                                (output-type #f))
  "Validate KEY as a non-empty safe key path, read and validate FILE once via
read-verified-sops-yaml, and bind that exact validated string into an immutable
plain-file so subsequent on-disk edits cannot introduce unvalidated bytes into
/gnu/store.  Returns a <sops-secret>."
  (unless (valid-sops-key-path? key)
    (error "SOPS secret #:key must be a non-empty list of safe key components"))
  (let* ((verified-content (read-verified-sops-yaml file))
         (store-file (plain-file (basename file) verified-content)))
    (if output-type
        (sops-secret
         (key key)
         (file store-file)
         (user user)
         (group group)
         (permissions permissions)
         (output-type output-type))
        (sops-secret
         (key key)
         (file store-file)
         (user user)
         (group group)
         (permissions permissions)))))

(define* (host-sops-services #:optional (secrets '()))
  "Derive a SOPS age identity from this machine's Ed25519 SSH host key.
No target private key is read at build time; only validated SOPS ciphertexts
enter /gnu/store and are decrypted into ramfs under /run/secrets at boot."
  (let ((targets
         (map (lambda (sec)
                (let ((k (sops-secret-key sec)))
                  (unless (valid-sops-key-path? k)
                    (error "SOPS secret key must be a non-empty list of safe key components"))
                  (let ((target (sops-secret->secret-file sec))
                        (expected (string-append "/run/secrets/" (string-join k "/"))))
                    (unless (and (string-prefix? "/run/secrets/" target)
                                 (> (string-length target) (string-length "/run/secrets/"))
                                 (string=? target expected))
                      (error "SOPS secret target must stay strictly beneath /run/secrets/ and match declared key path"))
                    target)))
              secrets)))
    (unless (= (length targets) (length (delete-duplicates targets string=?)))
      (error "Duplicate SOPS secret target paths under /run/secrets/")))
  (list
   (simple-service 'host-sops-private-state activation-service-type
     #~(begin
         (for-each
          (lambda (directory)
            (unless (file-exists? directory)
              (mkdir directory #o700))
            (unless (eq? 'directory (stat:type (lstat directory)))
              (error "SOPS state path must be a directory" directory))
            (chown directory 0 0)
            (chmod directory #o700))
          '("/var/lib/sops" "/var/lib/sops/age"))))
   (simple-service 'host-sops-tools profile-service-type (list age ssh-to-age))
   (service sops-secrets-service-type
     (sops-service-configuration
       (generate-key? #t)
       (host-ssh-key "/etc/ssh/ssh_host_ed25519_key")
       (age-key-file %host-sops-age-key-file)
       (secrets secrets)))))
