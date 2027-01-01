;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Turn a host operating-system into a hardware-matched live rescue installer.
(define-module (pylon system iso)
  #:use-module (gnu)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home services xdg)
  #:use-module (gnu packages)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages polkit)
  #:use-module (gnu packages version-control)
  #:use-module (gnu services base)
  #:use-module (guix gexp)
  #:use-module (nongnu packages mozilla)
  #:use-module (pylon home context)
  #:use-module (pylon packages desktop)
  #:use-module (pylon packages libinput)
  #:use-module (pylon packages window-managers)
  #:export (to-iso
            minimal-rescue-home-environment))

(define %iso-tmp-file-system
  (file-system
    (mount-point "/tmp")
    (device "none")
    (type "tmpfs")
    (flags '(no-suid no-dev))
    (options "mode=1777,size=16G")
    (check? #f)
    (create-mount-point? #t)))

(define %rescue-niri-config
  (plain-file
   "rescue-niri-config.kdl"
   (string-append
    "// Minimal graphical rescue niri configuration for TO_ISO=1 live media.\n"
    "environment {\n"
    "    XDG_CURRENT_DESKTOP \"niri\"\n"
    "    XDG_SESSION_TYPE \"wayland\"\n"
    "    DISPLAY \":1\"\n"
    "}\n"
    "spawn-at-startup \"shepherd\"\n"
    "xwayland-satellite { off; }\n"
    "binds {\n"
    "    Mod+Return { spawn \"ghostty\"; }\n"
    "    Mod+D { spawn \"noctalia\" \"msg\" \"panel-toggle\" \"launcher\"; }\n"
    "    Mod+B { spawn \"firefox\"; }\n"
    "    Mod+Q { close-window; }\n"
    "    Mod+Shift+E { quit; }\n"
    "}\n")))

(define %rescue-polkit-agent-service
  (shepherd-service
   (documentation "Run a graphical Polkit authentication agent for rescue niri.")
   (provision '(polkit-agent))
   (requirement '(dbus graphical-session))
   (modules '((shepherd support)))
   (start #~(make-forkexec-constructor
             (list #$(file-append
                      polkit-gnome
                      "/libexec/polkit-gnome-authentication-agent-1"))
             #:log-file (in-vicinity %user-log-dir "polkit-agent.log")
             #:environment-variables (environ)))
   (stop #~(make-kill-destructor))))

(define (minimal-rescue-home-environment user)
  "Return a minimal graphical rescue Home for live media (niri + ghostty +
firefox + network-manager-applet + recovery CLI), keeping daily desktop apps
out of the ISO."
  (parameterize ((%home-target (guix-system-home-target user)))
    (define log-file
      (string-append (home-state-directory) "/shepherd/niri.log"))
    (home-environment
     (packages
      (cons* niri-with-libinput-plugins
             ghostty
             firefox
             network-manager-applet
             (specifications->packages
              '("adwaita-icon-theme"
                "git"
                "wl-clipboard"
                "xdg-desktop-portal-gnome"
                "xdg-desktop-portal-gtk"
                "xorg-server-xwayland"
                "xwayland-satellite"))))
     (services
      (append
       (list
        (simple-service 'rescue-niri-session-log
                        home-environment-variables-service-type
                        `(("NIRI_SESSION_LOG_FILE" . ,log-file)))
        (simple-service 'rescue-niri-config
                        home-xdg-configuration-files-service-type
                        `(("niri/config.kdl" ,%rescue-niri-config)))
        (simple-service 'rescue-polkit-agent
                        home-shepherd-service-type
                        (list %rescue-polkit-agent-service)))
       (home-niri-noctalia-services)
       (home-niri-session-services)
       %base-home-services)))))

;; Give the initrd a .gz output name so iso9660's zisofs filter leaves it alone.
(define (iso-initrd base-initrd)
  (lambda (file-systems . rest)
    (computed-file "live-initrd.gz"
      (with-imported-modules '((guix build utils))
        #~(begin
            (use-modules (guix build utils))
            (copy-file #$(apply base-initrd file-systems rest) #$output))))))

(define* (iso-services os #:optional (key "/etc/guix/signing-key.pub"))
  (let ((host-keys (if (file-exists? key)
                       (list (local-file key "build-host-signing-key.pub"))
                       '())))
    (cons ((@@ (gnu system install) cow-store-service))
          (modify-services (operating-system-user-services os)
            (guix-service-type config =>
              (guix-configuration
                (inherit config)
                (discover? #t)
                (authorized-keys
                 (append host-keys
                         (guix-configuration-authorized-keys config)))))))))

(define (to-iso os)
  "Return a live installation/rescue image operating system derived from OS."
  (operating-system
    (inherit os)
    (initrd (iso-initrd (operating-system-initrd os)))
    (bootloader
     (bootloader-configuration
      (bootloader grub-bootloader)))
    (file-systems
     (cons %iso-tmp-file-system %base-file-systems))
    (swap-devices '())
    (pam-services (base-pam-services #:allow-empty-passwords? #t))
    (services (iso-services os))
    (packages
     (append (list git)
             (@@ (gnu system install) %installer-disk-utilities)
             (operating-system-packages os)))))
