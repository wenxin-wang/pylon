;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon services approvals)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (srfi srfi-1)
  #:export (pylon-approvals-shepherd-service))

(define* (pylon-approvals-shepherd-service user uid group home #:key (boxes '()))
  "Run the host cross-box handoff approval service as USER.
When BOXES is empty, the service discovers boxes under USER's pylon state
directory automatically.  When BOXES is non-empty, only those source boxes
receive request sockets (any existing box may still be named as a handoff target)."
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
  (unless (and (list? boxes) (every box-name? boxes)
               (equal? boxes (delete-duplicates boxes)))
    (error "Expected a list of distinct valid box names"))
  (let ((profile (string-append home "/.local/state/pylon/profiles/box-host"))
        (runtime (string-append "/run/pylon/" (number->string uid))))
    (shepherd-service
     (provision '(pylon-approvals))
     (requirement '(user-processes))
     (documentation "Serve per-box handoff approval requests and execute approved handoffs.")
     (respawn-delay 2)
     (respawn-limit #~'(5 . 60))
     (start
      #~(lambda _
          (define account (getpwnam #$user))
          (define gid (group:gid (getgrnam #$group)))
          (unless (and (= (passwd:uid account) #$uid)
                       (positive? gid) (= (passwd:gid account) gid)
                       (string=? (passwd:dir account) #$home))
            (error "Unexpected approvals UID, primary group or home"))
          ((make-forkexec-constructor
            (list #$(string-append profile "/bin/pylon")
                  "approvals" "serve"
                  #$@(map (lambda (box) (string-append "--box=" box)) boxes))
            #:user #$uid #:group gid
            #:directory "/"
            #:file-creation-mask #o077
            #:environment-variables
            (list #$(string-append "HOME=" home)
                  #$(string-append "PYLON_RUNTIME_DIR=" runtime)
                  #$(string-append "PATH=" profile "/bin"))))))
     (stop #~(make-kill-destructor)))))
