;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Boot-time System Shepherd services for pylon host Paseo, boxes, approvals,
;;; agent-connect, host SSH and periodic policy auto-update.
(define-module (pylon services boxes)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system accounts)
  #:use-module (guix gexp)
  #:use-module (pylon services agent-connect)
  #:use-module (pylon services approvals)
  #:use-module (pylon services host-ssh)
  #:export (ensure-pylon-runtime-gexp
            pylon-approvals-service
            pylon-agent-connect-service
            pylon-host-services))

(define pylon-update-autostart-wait-seconds 300)
;; fast_forward defers SIGTERM across up to eight 60-second Git operations
;; on recovery paths, plus cleanup margin.
(define pylon-update-stop-grace-period 540)

(define (valid-service-suffix? suffix)
  (and (string? suffix)
       (<= 1 (string-length suffix) 32)
       (not (string=? suffix "v2")) ; reserved while Phase 1 provides paseo-host-v2
       (string-every (string->char-set "abcdefghijklmnopqrstuvwxyz0123456789-")
                     suffix)
       (not (string-prefix? "-" suffix))
       (not (string-suffix? "-" suffix))))

(define (suffixed-symbol base suffix)
  (if suffix
      (string->symbol (string-append base "-" suffix))
      (string->symbol base)))

(define (suffixed-log-file base suffix)
  (if suffix
      (string-append "/var/log/pylon/" base "-" suffix ".log")
      (string-append "/var/log/pylon/" base ".log")))

(define (ensure-pylon-runtime-gexp user)
  "Return a gexp that creates /run/pylon/<uid> owned by USER with mode 0700."
  #~(let* ((account (getpwnam #$user))
           (uid (passwd:uid account))
           (gid (passwd:gid account))
           (directory (string-append "/run/pylon/" (number->string uid))))
      (unless (file-exists? "/run/pylon")
        (mkdir "/run/pylon" #o755))
      (unless (eq? 'directory (stat:type (lstat "/run/pylon")))
        (error "Refusing non-directory /run/pylon"))
      (chown "/run/pylon" 0 0)
      (chmod "/run/pylon" #o755)
      (unless (file-exists? directory)
        (mkdir directory #o700))
      (unless (eq? 'directory (stat:type (lstat directory)))
        (error "Refusing non-directory runtime path" directory))
      (chown directory uid gid)
      (chmod directory #o700)))

(define (ensure-pylon-log-dir-gexp)
  "Return a gexp that ensures /var/log/pylon is a directory with safe ownership.
When the log-readers group exists, match service-log-service-type (root:log-readers
with setgid 02750); otherwise fall back to root:root 0750."
  #~(begin
      (unless (file-exists? "/var/log")
        (mkdir "/var/log" #o755))
      (unless (file-exists? "/var/log/pylon")
        (mkdir "/var/log/pylon" #o750))
      (unless (eq? 'directory (stat:type (lstat "/var/log/pylon")))
        (error "Refusing non-directory log path" "/var/log/pylon"))
      (let ((log-group (false-if-exception (getgrnam "log-readers"))))
        (if log-group
            (begin
              (chown "/var/log/pylon" 0 (group:gid log-group))
              (chmod "/var/log/pylon" #o2750))
            (begin
              (chown "/var/log/pylon" 0 0)
              (chmod "/var/log/pylon" #o750))))))

(define (pylon-autostart-marker-gexp user)
  "Return a gexp for USER's per-boot box autostart completion marker.
The marker lives in root-owned /run/pylon so USER cannot replace it."
  #~(let* ((account (getpwnam #$user))
           (uid (passwd:uid account)))
      (string-append "/run/pylon/boxes-autostart-"
                     (number->string uid) ".done")))

(define (auto-update-wait-gexp pylon user)
  "Return a gexp that waits for USER's boot autostart attempt, then execs PYLON."
  #~(begin
      (let* ((marker #$(pylon-autostart-marker-gexp user)))
        (let loop ((remaining #$pylon-update-autostart-wait-seconds))
          (unless (or (file-exists? marker) (zero? remaining))
            (sleep 1)
            (loop (- remaining 1)))))
      (execl #$pylon "pylon" "auto-update" "run")))

(define (auto-update-program pylon user)
  (program-file "pylon-auto-update"
                (auto-update-wait-gexp pylon user)))

(define* (wrap-shepherd-with-runtime service user #:key (provision-override #f))
  "Wrap SERVICE so /run/pylon/<uid> is created before its start thunk runs."
  (shepherd-service
   (inherit service)
   (provision (or provision-override (shepherd-service-provision service)))
   (start
    #~(lambda args
        #$(ensure-pylon-runtime-gexp user)
        (apply #$(shepherd-service-start service) args)))))

(define* (pylon-approvals-service account uid #:key (boxes '()) (service-suffix #f))
  "Return a System Shepherd simple-service running pylon approvals for ACCOUNT.
Ensures /run/pylon/<uid> exists before starting so it cannot race other pylon
services at boot."
  (when (and service-suffix (not (valid-service-suffix? service-suffix)))
    (error "Invalid service-suffix" service-suffix))
  (let* ((user (user-account-name account))
         (inner (pylon-approvals-shepherd-service
                 user uid (user-account-group account)
                 (user-account-home-directory account)
                 #:boxes boxes))
         (svc-name (suffixed-symbol "pylon-approvals" service-suffix)))
    (simple-service
     svc-name shepherd-root-service-type
     (list (wrap-shepherd-with-runtime
            inner user #:provision-override (list svc-name))))))

(define* (pylon-agent-connect-service account uid boxes #:key (service-suffix #f))
  "Return a System Shepherd simple-service running agent-connect for ACCOUNT
and BOXES independently of Paseo and box autostart."
  (when (and service-suffix (not (valid-service-suffix? service-suffix)))
    (error "Invalid service-suffix" service-suffix))
  (let* ((user (user-account-name account))
         (inner (pylon-agent-connect-shepherd-service
                 user uid (user-account-group account)
                 (user-account-home-directory account) boxes))
         (svc-name (suffixed-symbol "pylon-agent-connect" service-suffix)))
    (simple-service
     svc-name shepherd-root-service-type
     (list (wrap-shepherd-with-runtime
            inner user #:provision-override (list svc-name))))))

(define* (pylon-host-services account
                              #:key (uid #f)
                              (host-ssh-uid #f)
                              (listen #f)
                              (auto-update? #t)
                              (approvals? #f)
                              (approvals-boxes '())
                              (agent-connect-boxes '())
                              (box-groups '())
                              (service-suffix #f))
  "Return System Shepherd services running ACCOUNT's independently deployed
pylon host Paseo daemon, one-shot box autostart, and optional host SSH
listener, cross-box approvals server, agent-connect receiver, and periodic
policy auto-update.

In transition Phase 1 (when SERVICE-SUFFIX is #f), the host Paseo service
keeps its historical canonical name 'paseo-host-v2 first alongside the new
alias 'paseo-host so online `guix system reconfigure' never collides with an
already-running daemon.  Multi-user hosts pass a distinct SERVICE-SUFFIX for
secondary accounts (incompatible with HOST-SSH-UID)."
  (unless (user-account? account)
    (error "Expected a <user-account> record" account))
  (when (and service-suffix (not (valid-service-suffix? service-suffix)))
    (error "Invalid service-suffix" service-suffix))
  (when (and service-suffix host-ssh-uid)
    (error "host-ssh-uid cannot be combined with service-suffix"))
  (let* ((effective-uid (or uid host-ssh-uid))
         (_ (when (and (or approvals? (pair? agent-connect-boxes))
                       (not (and (exact-integer? effective-uid)
                                 (positive? effective-uid))))
              (error "Positive #:uid is required when approvals? or agent-connect-boxes is enabled")))
         (user (user-account-name account))
         (group (user-account-group account))
         (home (user-account-home-directory account))
         (log-groups (if (member "log-readers"
                                 (user-account-supplementary-groups account))
                         '("log-readers")
                         '()))
         (profile (string-append home "/.local/state/pylon/profiles/box-host"))
         (pylon (string-append profile "/bin/pylon"))
         (certs (string-append profile "/etc/ssl/certs"))
         (host-cmd (append (list pylon "paseo-host")
                           (if listen (list "--listen" listen) '())
                           '("run")))
         (paseo-provision
          (if service-suffix
              (list (suffixed-symbol "paseo-host" service-suffix))
              ;; Phase 1: keep old canonical name first for safe online reconfigure.
              '(paseo-host-v2 paseo-host)))
         (paseo-primary (car paseo-provision))
         (paseo-log
          (if service-suffix
              (suffixed-log-file "paseo-host" service-suffix)
              "/var/log/pylon/paseo-host-v2.log"))
         (autostart-sym (suffixed-symbol "pylon-boxes-autostart" service-suffix))
         (autostart-log (suffixed-log-file "boxes-autostart" service-suffix))
         (auto-update-sym (suffixed-symbol "pylon-auto-update" service-suffix))
         (auto-update-log (suffixed-log-file "auto-update" service-suffix))
         (autostart-requirements
          (append (list paseo-primary 'cgroups2-fs-owner)
                  (if host-ssh-uid '(pylon-host-ssh) '())))
         ;; /run/privileged/bin must precede /run/current-system/profile/bin so
         ;; rootless Podman finds setuid newuidmap/newgidmap rather than shadow's
         ;; unprivileged copies in the system profile.
         (env (list (string-append "HOME=" home)
                    (string-append "USER=" user)
                    (string-append "LOGNAME=" user)
                    "PATH=/run/privileged/bin:/run/current-system/profile/bin"))
         ;; The box-host profile provides Git, gh and CA certificates outside bwrap.
         (auto-env (list (string-append "HOME=" home)
                         (string-append "USER=" user)
                         (string-append "LOGNAME=" user)
                         (string-append "PATH=" profile "/bin:"
                                        home "/.guix-home/profile/bin:"
                                        "/run/current-system/profile/bin")
                         (string-append "SSL_CERT_DIR=" certs)
                         (string-append "SSL_CERT_FILE=" certs "/ca-certificates.crt")
                         (string-append "GIT_SSL_CAINFO=" certs "/ca-certificates.crt")))
         (core-services
          (append
           (if host-ssh-uid
               (list (pylon-host-ssh-shepherd-service user host-ssh-uid group home))
               '())
           (list
            (shepherd-service
             (provision paseo-provision)
             (documentation "Run pylon's host Paseo daemon in bubblewrap.")
             (requirement '(user-processes networking guix-daemon))
             (respawn? #t)
             (start
              #~(lambda args
                  #$(ensure-pylon-log-dir-gexp)
                  #$(ensure-pylon-runtime-gexp user)
                  (apply (make-forkexec-constructor
                          '#$host-cmd
                          #:user #$user
                          #:group #$group
                          #:supplementary-groups '#$log-groups
                          #:directory #$home
                          #:file-creation-mask #o077
                          #:environment-variables '#$env
                          #:log-file #$paseo-log)
                         args)))
             (stop #~(make-kill-destructor)))
            (shepherd-service
             (provision (list autostart-sym))
             (documentation "Start boxes listed in ~/.config/pylon/host.toml at boot.")
             (requirement autostart-requirements)
             (one-shot? #t)
             (modules '((shepherd service) (fibers channels) (ice-9 receive)))
             (start
              #~(lambda _
                  #$(ensure-pylon-log-dir-gexp)
                  #$(ensure-pylon-runtime-gexp user)
                  (let ((marker #$(pylon-autostart-marker-gexp user)))
                    (define (mark-done)
                      (call-with-output-file marker
                        (lambda (port)
                          (display "completed\n" port)))
                      (chmod marker #o644))
                    (when (file-exists? marker)
                      (delete-file marker))
                    ;; get-message suspends this fiber until autostart exits.  Do not
                    ;; use dynamic-wind: fibers run its exit guard on suspension.
                    (catch #t
                      (lambda ()
                        (receive (pid reply)
                            (start-command
                             (list #$pylon "box" "autostart")
                             #:user #$user
                             #:group #$group
                             #:supplementary-groups '#$box-groups
                             #:directory #$home
                             #:file-creation-mask #o022
                             #:environment-variables '#$env
                             #:log-file #$autostart-log)
                          (let ((ok (zero? (get-message reply))))
                            (mark-done)
                            ok)))
                      (lambda _
                        (mark-done)
                        #f)))))
             (stop #~(const #f))))
           (if auto-update?
               (list
                (shepherd-service
                 (provision (list auto-update-sym))
                 (documentation "Refresh the managed pylon checkout and agent policy every five minutes.")
                 ;; Independent Home is decoupled from System; never depend on guix-home-<user>.
                 (requirement '(user-processes networking))
                 (respawn? #t)
                 (start
                  #~(lambda args
                      #$(ensure-pylon-log-dir-gexp)
                      #$(ensure-pylon-runtime-gexp user)
                      (apply (make-forkexec-constructor
                              (list #$(auto-update-program pylon user))
                              #:user #$user
                              #:group #$group
                              #:supplementary-groups '#$log-groups
                              #:directory #$home
                              #:file-creation-mask #o077
                              #:environment-variables '#$auto-env
                              #:log-file #$auto-update-log)
                             args)))
                 (stop #~(make-kill-destructor
                          #:grace-period #$pylon-update-stop-grace-period))))
               '()))))
    (append
     (list (simple-service (suffixed-symbol "pylon-boxes" service-suffix)
                           shepherd-root-service-type
                           core-services))
     (if approvals?
         (list (pylon-approvals-service account effective-uid
                                        #:boxes approvals-boxes
                                        #:service-suffix service-suffix))
         '())
     (if (pair? agent-connect-boxes)
         (list (pylon-agent-connect-service account effective-uid
                                            agent-connect-boxes
                                            #:service-suffix service-suffix))
         '()))))
