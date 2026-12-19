;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon services host-ssh)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:export (pylon-host-ssh-shepherd-service))

(define (pylon-host-ssh-shepherd-service user uid group home)
  "Return a system Shepherd service that runs one pylon session per host SSH
connection as USER (with UID), primary GROUP and the account's supplementary
groups, using HOME's box-host profile."
  (unless (and (string? user) (not (string-null? user))
               (exact-integer? uid) (positive? uid)
               (string? group) (not (string-null? group))
               (string? home) (string-prefix? "/" home))
    (error "Expected user and group names, a positive UID and an absolute home"))
  (let ((id (number->string uid))
        (profile (string-append home "/.local/state/pylon/profiles/box-host")))
    (shepherd-service
     (provision '(pylon-host-ssh))
     (requirement '(user-processes))
     (documentation "Accept host SSH sessions on the dedicated Unix socket.")
     (modules (cons '(shepherd endpoints) %default-modules))
     (start
      #~(lambda _
          (define directory #$(string-append "/run/pylon-host-ssh-" id))
          (define path (string-append directory "/host.sock"))
          ;; Pin the IDs so a later account rename cannot redirect sessions.
          (define account (getpwnam #$user))
          (define user (passwd:uid account))
          (define group (group:gid (getgrnam #$group)))
          (define supplementary-groups
            (dynamic-wind
              setgrent
              (lambda ()
                (let loop ((groups '()))
                  (let ((entry (getgrent)))
                    (cond
                     ((not entry) groups)
                     ((and (not (= group (group:gid entry)))
                           (member #$user (group:mem entry)))
                      (loop (cons (group:gid entry) groups)))
                     (else (loop groups))))))
              endgrent))
          (define start
            (make-inetd-constructor
             (list #$(string-append profile "/bin/pylon")
                   "box" "--host-profile" #$profile "ssh-session")
             (list (endpoint (make-socket-address AF_UNIX path)
                             #:socket-owner 0 #:socket-group 0
                             #:socket-directory-permissions #o700))
             #:service-name-stem "pylon-host-ssh"
             #:requirements '(pylon-host-ssh)
             #:max-connections 32
             #:user user #:group group
             #:supplementary-groups supplementary-groups
             #:directory "/"
             #:environment-variables
             (list #$(string-append "HOME=" home)
                   #$(string-append "PYLON_RUNTIME_DIR=/run/pylon/" id))))
          ;; Shepherd can throw after listen but before returning a handle.
          ;; Match only this Unix listener.  Guile may include the final NUL.
          (define (close-orphan port)
            (let ((addr (false-if-exception (getsockname port))))
              (when (and addr (= AF_UNIX (sockaddr:fam addr))
                         (member (sockaddr:path addr)
                                 (list path (string-append path "\x00")))
                         (not (false-if-exception (getpeername port))))
                (close-port port))))

          (unless (and (= user #$uid) (positive? group) (= group (passwd:gid account)))
            (error "Unexpected host SSH user ID or primary group" user group))

          ;; Shepherd 1.0.9 chowns the parent and sets the socket mode to
          ;; 0666.  Keep the directory private through every bind, even on
          ;; restart when a box may still have it mounted.
          (let ((st (false-if-file-not-found (lstat directory))))
            (if st
                (unless (and (eq? 'directory (stat:type st))
                             (zero? (stat:uid st)) (zero? (stat:gid st))
                             (zero? (logand #o022 (stat:perms st))))
                  (error "Unsafe host SSH socket directory" directory))
                (mkdir directory #o700)))
          (chmod directory #o700)
          (let ((listener (with-throw-handler #t start
                            (lambda _ (port-for-each close-orphan)))))
            (catch #t
              (lambda ()
                ;; Let the accept fiber block before any cleanup.  In Shepherd
                ;; 1.0.9 it spins if its socket is closed before its first run.
                ((@ (fibers scheduler) yield-current-task))
                (chmod path #o600)
                (chown path user 0)
                (chmod directory #o711)
                listener)
              (lambda args
                ((make-inetd-destructor) listener)
                (apply throw args))))))
     (stop #~(make-inetd-destructor)))))
