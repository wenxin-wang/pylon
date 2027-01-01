;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Graphical Guix System role layered on (pylon system base).
;;; Installed systems do NOT embed Guix Home (manage Home independently via
;;; `guix home reconfigure env/guix/home/desktop.scm').  Only live rescue
;;; images may pass #:embedded-home-environment.
(define-module (pylon system desktop)
  #:use-module (gnu)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages linux)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services dbus)
  #:use-module (gnu services desktop)
  #:use-module (gnu services guix)
  #:use-module (gnu services networking)
  #:use-module (gnu services security-token)
  #:use-module (gnu system nss)
  #:use-module (gnu system privilege)
  #:use-module (guix gexp)
  #:use-module (nongnu packages linux)
  #:use-module (nongnu packages mozilla)
  #:use-module (pylon hardware keyboard)
  #:use-module (pylon packages elogind)
  #:use-module (pylon packages window-managers)
  #:use-module (pylon packages wireless)
  #:use-module (pylon services desktop)
  #:use-module (pylon system base)
  #:use-module (rosenthal services base)
  #:use-module (rosenthal services desktop)
  #:export (desktop-base-os
            %desktop-tmp-file-system))

(define %desktop-tmp-file-system %tmp-file-system)

(define %desktop-network-manager-polkit-rules
  (file-union
   "desktop-network-manager-polkit-rules"
   `(("share/polkit-1/rules.d/20-network-manager-netdev.rules"
      ,(plain-file
        "20-network-manager-netdev.rules"
        "polkit.addRule(function(action, subject) {\n    if (action.id.indexOf(\"org.freedesktop.NetworkManager.\") === 0 &&\n        subject.local && subject.active && subject.isInGroup(\"netdev\")) {\n        return polkit.Result.YES;\n    }\n});\n")))))

(define* (desktop-base-os main-user ssh-key
                          #:key
                          (publish? #f)
                          (console-only? #f)
                          (embedded-home-environment #f))
  "Return the graphical Guix System role administered by MAIN-USER.
Installed systems omit embedded Guix Home so System and Home evaluate,
reconfigure, and roll back independently.  Live rescue images may pass
#:embedded-home-environment or #:console-only? #t."
  (define user
    (user-account-with-groups main-user '("netdev" "audio" "video")))
  (define user-name (user-account-name user))
  (define base (base-os user ssh-key #:publish? publish?))

  (operating-system
    (inherit base)
    (host-name "laptop")
    (name-service-switch %mdns-host-lookup-nss)
    (firmware (list linux-firmware wireless-regdb-signed))

    (packages
     (cons* firefox
            dbus
            (operating-system-packages base)))

    (privileged-programs
     (cons (privileged-program
            (program (file-append linux-pam "/sbin/unix_chkpwd"))
            (setuid? #t))
           %default-privileged-programs))

    (services
     (append
      (list
       %keyboard-remap-hwdb-service
       (service rtkit-service-type)
       bluetooth-gatt-release-service
       (backlight-schedule-service "07:30" "19:00")
       (service pcscd-service-type)
       (service gnome-keyring-service-type
                (gnome-keyring-configuration
                 (pam-services '(("greetd" . login)
                                 ("passwd" . passwd)))))
       (simple-service 'network-manager-netdev-polkit
                       polkit-service-type
                       (list %desktop-network-manager-polkit-rules))
       (service greetd-with-elogind-service-type
         (base-greetd-configuration
          (lambda (vt)
            (if (and (not console-only?) (= vt 1))
                (greetd-tuigreet-session
                 (args (list "--cmd" (niri-greetd-user-session)
                             "--time" "--user-menu" "--asterisks"
                             "--remember" "--remember-session"
                             "--power-shutdown" "loginctl poweroff"
                             "--power-reboot" "loginctl reboot")))
                %greetd-console-session))
          (greeter-supplementary-groups '("video" "input")))))
      (if embedded-home-environment
          (list (service guix-home-service-type
                         `((,user-name ,embedded-home-environment))))
          '())
      (base-services
       user ssh-key
       (modify-services %rosenthal-desktop-services/base
         (elogind-service-type config =>
           (elogind-configuration
            (inherit config)
            (elogind elogind-with-shepherd-kexec)))
         (delete modem-manager-service-type)
         (delete mingetty-service-type))
       #:publish? publish?)))))
