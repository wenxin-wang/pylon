;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon home keyring)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home services xdg)
  #:use-module (gnu packages gnome)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (pylon home context)
  #:export (keyring-home-services))

(define %keyring-initialization
  (shepherd-service
   (documentation "Initialize the PAM-unlocked GNOME password service.")
   (provision '(gnome-keyring-secrets))
   (requirement '(dbus graphical-session))
   (one-shot? #t)
   (start #~(lambda _
              (zero? (system*
                      #$(file-append gnome-keyring "/bin/gnome-keyring-daemon")
                      "--start" "--components=secrets"))))
   (stop #~(const #f))))

(define (keyring-home-services)
  "Use host Secret Service on foreign distros and Guix GNOME Keyring on Guix
System, keeping GNOME/GCR SSH agents disabled on both."
  (append
   (if (home-target-foreign? (current-home-target))
       '()
       (list (simple-service 'gnome-keyring-secrets
                             home-profile-service-type
                             (list gnome-keyring))
             (simple-service 'gnome-keyring-initialization
                             home-shepherd-service-type
                             (list %keyring-initialization))))
   (list
    (simple-service 'disable-gnome-keyring-ssh
                    home-xdg-configuration-files-service-type
                    `(("autostart/gnome-keyring-ssh.desktop"
                       ,(plain-file "gnome-keyring-ssh.desktop"
                                    "[Desktop Entry]\nType=Application\nName=GNOME SSH agent (disabled)\nHidden=true\n"))))
    (simple-service
     'disable-gcr-ssh-agent
     home-activation-service-type
     (with-imported-modules '((guix build utils))
       #~(begin
           (use-modules (guix build utils))
           (let* ((config-home (getenv "XDG_CONFIG_HOME"))
                  (directory
                   (string-append
                    (if (and config-home (not (string-null? config-home)))
                        config-home
                        (string-append (getenv "HOME") "/.config"))
                    "/systemd/user")))
             (mkdir-p directory)
             (for-each
              (lambda (unit)
                (let* ((path (string-append directory "/" unit))
                       (st (false-if-exception (lstat path))))
                  (cond
                   ((not st) (symlink "/dev/null" path))
                   ((and (eq? 'symlink (stat:type st))
                         (string=? "/dev/null" (readlink path))) #t)
                   (else
                    (error "Cannot mask GCR SSH agent: existing user unit"
                           path)))))
              '("gcr-ssh-agent.socket" "gcr-ssh-agent.service")))))))))
