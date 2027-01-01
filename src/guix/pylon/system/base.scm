;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Shared headless foundation for Guix System hosts in pylon.
(define-module (pylon system base)
  #:use-module (gnu)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages package-management)
  #:use-module (gnu services)
  #:use-module (gnu services avahi)
  #:use-module (gnu services base)
  #:use-module (gnu services containers)
  #:use-module (gnu services ssh)
  #:use-module (gnu services sysctl)
  #:use-module (gnu system accounts)
  #:use-module (guix base32)
  #:use-module (guix channels)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (nongnu packages linux)
  #:use-module (nongnu system linux-initrd)
  #:use-module (pylon services guix-mirrors)
  #:use-module (pylon services logs)
  #:use-module (pylon services rsyslog)
  #:use-module (pylon utils file path)
  #:use-module (srfi srfi-1)
  #:export (base-os
            main-user-account
            user-account-with-groups
            base-openssh-configuration
            %tmp-file-system
            %inotify-sysctl-service
            base-services
            trust-substitute-servers
            %greetd-console-session
            base-greetd-configuration))

(define (base-openssh-configuration main-user ssh-key)
  (openssh-configuration
   (port-number 23333)
   (authorized-keys
    (list (list (user-account-name main-user) ssh-key)
          (list "guix-deploy"
                (computed-file
                 "guix-deploy-authorized-keys"
                 #~(begin
                     (use-modules (ice-9 rdelim))
                     (call-with-output-file #$output
                       (lambda (out)
                         (call-with-input-file #$ssh-key
                           (lambda (in)
                             (let loop ((line (read-line in)))
                               (unless (eof-object? line)
                                 (unless (string-null? line)
                                   (format out "restrict ~a~%" line))
                                 (loop (read-line in)))))))))))))))

(define %deploy-user
  (user-account
    (name "guix-deploy")
    (comment "Guix remote deployment")
    (group "users")
    (password "*")
    (home-directory "/var/lib/guix-deploy")))

(define %deploy-sudoers
  (plain-file "sudoers"
    (string-append
     (plain-file-content %sudoers-specification)
     "\nDefaults:guix-deploy secure_path=\"/run/current-system/profile/bin:/run/current-system/profile/sbin\"\n"
     "guix-deploy ALL=(root) NOPASSWD: /run/current-system/profile/bin/guix repl -t machine, ^/gnu/store/[0-9a-z]{32}-guile-[^/]+/bin/guile$ --no-auto-compile *\n")))

(define %nonguix-signing-key
  (origin
    (method url-fetch)
    (uri "https://substitutes.nonguix.org/signing-key.pub")
    (sha256
     (base32 "0j66nq1bxvbxf5n8q2py14sjbkn57my0mjwq7k1qm9ddghca7177"))))

;; Share every mount recursively before Shepherd starts services so autofs and
;; rootless Podman propagate mounts reliably.
(define %shared-mounts-service
  (simple-service 'shared-mounts activation-service-type
    (with-imported-modules '((guix build syscalls))
      #~(begin
          (use-modules (guix build syscalls))
          (mount #f "/" #f (logior MS_REC MS_SHARED))))))

;; Persist elevated inotify instance limit for concurrent boxes and editors
;; (the kernel default of 128 is exhausted by multiple agent boxes).
(define %inotify-sysctl-service
  (simple-service 'pylon-inotify-sysctl sysctl-service-type
                  '(("fs.inotify.max_user_instances" . "1024"))))

(define %tmp-file-system
  (file-system
    (mount-point "/tmp")
    (device "none")
    (type "tmpfs")
    (flags '(no-suid no-dev))
    (options "mode=1777,size=16G")
    (check? #f)
    (create-mount-point? #t)))

(define* (main-user-account name #:key (comment "")
                            (uid #f)
                            (supplementary-groups '()))
  "Return the account of the main user NAME, in 'wheel' and 'log-readers'.
When UID is given, pin the account UID so host services match it on fresh installs."
  (user-account
    (name name)
    (comment comment)
    (uid uid)
    (group "users")
    ;; Initial empty password for first-boot greetd login; Guix preserves
    ;; passwords on reconfigure.
    (password "")
    (supplementary-groups
     (append '("wheel" "log-readers") supplementary-groups))))

(define (user-account-with-groups user groups)
  "Return USER additionally in GROUPS (deduplicated)."
  (user-account
    (inherit user)
    (supplementary-groups
     (delete-duplicates
      (append (user-account-supplementary-groups user) groups)))))

(define %greetd-console-session
  (greetd-agreety-session
    (command
     (greetd-user-session
       (command #~(getenv "SHELL"))))))

(define-syntax-rule (base-greetd-configuration session-command extra-field ...)
  (let ((session-for-vt session-command))
    (greetd-configuration
      (allow-empty-passwords? #t)
      (terminals
       (map (lambda (vt)
              (greetd-terminal-configuration
                (terminal-vt (number->string vt))
                (terminal-switch (= vt 1))
                (source-profile? #f)
                (default-session-command (session-for-vt vt))))
            (iota 6 1)))
      extra-field ...)))

(define (locked-host-channels)
  "Return the channels pinned by env/guix/channels-hosts-lock.scm."
  (eval (call-with-input-file (guix-env-path "channels-hosts-lock.scm") read)
        (resolve-module '(pylon system base))))

(define* (base-services main-user ssh-key services #:key (publish? #f))
  "Add shared SSH, rootless Podman, sysctl inotify limits, service-log,
rsyslog, crate mirrors, and Guix settings to SERVICES.

guix-publish is opt-in via #:publish? (default #f) so portable laptops do not
expose their local /gnu/store over untrusted Wi-Fi; trusted LAN hosts such as
storie pass #:publish? #t explicitly."
  (define user-name (user-account-name main-user))
  (define channels (locked-host-channels))
  (define guix (guix-for-channels channels))
  (append
   (list
    (service openssh-service-type
             (base-openssh-configuration main-user ssh-key))
    (service rootless-podman-service-type
             (rootless-podman-configuration
              (podman #f)
              (subuids (list (subid-range (name user-name))))
              (subgids (list (subid-range (name user-name))))))
    %shared-mounts-service
    %inotify-sysctl-service
    (service service-log-service-type)
    (simple-service
     'guix-crate-mirrors etc-service-type
     `(("guix-daemon-command" ,(guix-mirror-command guix)))))
   (if publish?
       (list (service guix-publish-service-type
                      (guix-publish-configuration
                       (host "0.0.0.0")
                       (port 8080)
                       (advertise? #t))))
       '())
   (modify-services
    (if (any (lambda (s) (eq? (service-kind s) avahi-service-type))
             services)
        (rsyslog-services services)
        (cons (service avahi-service-type) (rsyslog-services services)))
    (guix-service-type config =>
      (guix-configuration
        (inherit config)
        (guix guix)
        (channels channels)
        (environment
         (cons "GUIX=/etc/guix-daemon-command"
               (filter (lambda (entry)
                         (not (string-prefix? "GUIX=" entry)))
                       (guix-configuration-environment config))))
        (substitute-urls
         '("https://mirror.sjtu.edu.cn/guix"
           "https://mirror.sjtu.edu.cn/guix-bordeaux"
           "https://bordeaux.guix.gnu.org"
           "https://ci.guix.gnu.org"
           "https://substitutes.nonguix.org"))
        (authorized-keys
         (cons %nonguix-signing-key
               (guix-configuration-authorized-keys config))))))))

(define* (trust-substitute-servers services keys
                                   #:key (urls '()) discover?)
  "Trust substitute signing KEYS and prepend URLS on the Guix daemon."
  (define trusted
    (modify-services services
      (guix-service-type config =>
        (guix-configuration
          (inherit config)
          (substitute-urls
           (append urls (guix-configuration-substitute-urls config)))
          (authorized-keys
           (append keys (guix-configuration-authorized-keys config)))))))
  (if discover?
      (modify-services trusted
        (guix-service-type config =>
          (guix-configuration
            (inherit config)
            (discover? #t))))
      trusted))

(define* (base-os main-user ssh-key #:key (publish? #f))
  "Return the headless Guix System foundation administered by MAIN-USER."
  (operating-system
    (host-name "base")
    (bootloader (bootloader-configuration (bootloader grub-bootloader)))
    (file-systems %base-file-systems)
    (timezone "Asia/Shanghai")
    (locale "en_US.utf8")
    (kernel linux)
    (initrd microcode-initrd)
    (firmware (list linux-firmware))
    (users (cons* (user-account-with-groups main-user '("cgroup"))
                  %deploy-user %base-user-accounts))
    (sudoers-file %deploy-sudoers)
    (packages (cons btrfs-progs %base-packages))
    (services (base-services main-user ssh-key %base-services
                             #:publish? publish?))))
