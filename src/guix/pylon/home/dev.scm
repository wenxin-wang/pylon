;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon home dev)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services gnupg)
  #:use-module (gnu packages)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (pylon home dotfiles)
  #:use-module (pylon utils file path)
  #:export (dev-home-services))

(define (dev-home-packages)
  (specifications->packages
   '("gnupg"
     "pinentry-tty"
     "github-cli"
     "uv"
     "podman"
     "podman-compose"
     "ansible")))

(define %host-gpg-agent-systemd-units
  '("gpg-agent.service"
    "gpg-agent.socket"
    "gpg-agent-extra.socket"
    "gpg-agent-browser.socket"
    "gpg-agent-ssh.socket"))

(define (mask-host-gpg-agent-systemd-units)
  (simple-service
   'mask-host-gpg-agent-systemd-units
   home-activation-service-type
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils))
         (when (or (file-exists? "/usr/lib/systemd/user/gpg-agent.socket")
                   (file-exists? "/lib/systemd/user/gpg-agent.socket"))
           (let ((unit-dir (string-append (getenv "HOME")
                                          "/.config/systemd/user")))
             (mkdir-p unit-dir)
             (for-each
              (lambda (unit)
                (let* ((mask (string-append unit-dir "/" unit))
                       (st (catch 'system-error
                             (lambda () (lstat mask))
                             (lambda args #f))))
                  (unless st
                    (symlink "/dev/null" mask))))
              '#$%host-gpg-agent-systemd-units)))))))

(define home-gpg-agent/keep-ssh-auth-sock-service-type
  (service-type
   (inherit home-gpg-agent-service-type)
   (extensions
    (map (lambda (extension)
           (if (eq? (service-extension-target extension)
                    home-environment-variables-service-type)
               (service-extension
                home-environment-variables-service-type
                (lambda (config)
                  (if (home-gpg-agent-configuration-ssh-support? config)
                      '(("SSH_AUTH_SOCK"
                         . "${SSH_AUTH_SOCK:-$XDG_RUNTIME_DIR/gnupg/S.gpg-agent.ssh}"))
                      '())))
               extension))
         (service-type-extensions home-gpg-agent-service-type)))))

(define (dev-gpg-agent-service)
  (service
   home-gpg-agent/keep-ssh-auth-sock-service-type
   (home-gpg-agent-configuration
    (gnupg gnupg)
    (pinentry-program
     (local-file (project-path "env/dotfiles/dev/bin/.local/bin/pinentry-auto")
                 #:recursive? #t))
    (ssh-support? #t)
    (default-cache-ttl 3600)
    (default-cache-ttl-ssh 86400)
    (max-cache-ttl-ssh 604800)
    (extra-content "enable-ssh-support\n"))))

(define (dev-home-services)
  (append
   (list
    (simple-service 'dev-home-packages
                    home-profile-service-type
                    (dev-home-packages))
    (dev-gpg-agent-service)
    (mask-host-gpg-agent-systemd-units))
   (pylon-dotfiles-services
    (list (project-path "env/dotfiles/dev")))))
