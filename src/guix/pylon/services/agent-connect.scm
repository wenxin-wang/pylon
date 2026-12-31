;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon services agent-connect)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (srfi srfi-1)
  #:export (pylon-agent-connect-shepherd-service))

(define (pylon-agent-connect-shepherd-service user uid group home boxes)
  "Run one Weixin or Feishu receiver as USER for BOXES.  Listing a box here
does not grant it access.  The receiver checks the accepted policy at runtime."
  ;; Reject a bad list before switching systems.  Keep in sync with
  ;; valid_box_name in pylon.policy.box_policy.
  (define (box-name? name)
    (and (string? name) (<= 1 (string-length name) 63)
         (string-every (string->char-set "abcdefghijklmnopqrstuvwxyz0123456789-") name)
         (not (string-prefix? "-" name))
         (not (string-suffix? "-" name))
         (not (string-contains name "--"))))
  (unless (and (string? user) (not (string-null? user))
               (exact-integer? uid) (positive? uid)
               (string? group) (not (string-null? group))
               (string? home) (string-prefix? "/" home))
    (error "Expected user, positive UID, primary group and absolute home"))
  (unless (and (list? boxes) (pair? boxes) (every box-name? boxes)
               (equal? boxes (delete-duplicates boxes)))
    (error "Expected a non-empty list of distinct valid box names"))
  (let ((profile (string-append home "/.local/state/pylon/profiles/box-host"))
        (config (string-append home "/.config/pylon/agent-connect/config.toml"))
        (runtime (string-append "/run/pylon/" (number->string uid))))
    (shepherd-service
     (provision '(pylon-agent-connect))
     (requirement '(user-processes networking))
     (documentation "Receive Weixin or Feishu messages and route replies to authorized boxes.")
     (respawn-delay 2)
     (respawn-limit #~'(5 . 60))
     (start
      #~(lambda _
          (define account (getpwnam #$user))
          (define gid (group:gid (getgrnam #$group)))
          (unless (and (= (passwd:uid account) #$uid)
                       (positive? gid) (= (passwd:gid account) gid)
                       (string=? (passwd:dir account) #$home))
            (error "Unexpected agent-connect UID, primary group or home"))
          ;; Only the unprivileged child opens the profile and binding.
          ((make-forkexec-constructor
            (list #$(string-append profile "/bin/pylon")
                  "agent-connect" "serve" "--config" #$config
                  #$@(map (lambda (box) (string-append "--box=" box)) boxes))
            #:user #$uid #:group gid
            #:directory "/"
            #:file-creation-mask #o077
            #:environment-variables
            (list #$(string-append "HOME=" home)
                  #$(string-append "PYLON_RUNTIME_DIR=" runtime)
                  #$(string-append "PATH=" profile "/bin")
                  #$(string-append "SSL_CERT_FILE=" profile
                                   "/etc/ssl/certs/ca-certificates.crt"))))))
     (stop #~(make-kill-destructor)))))
