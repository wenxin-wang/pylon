;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; One-stop independent Home configuration for a niri desktop session on both
;;; Guix System and foreign distros.
(define-module (pylon home niri)
  #:use-module (gnu home services)
  #:use-module (gnu home services admin)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home services sound)
  #:use-module (gnu home services xdg)
  #:use-module (gnu packages)
  #:use-module (gnu packages polkit)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (pylon home context)
  #:use-module (pylon home desktop)
  #:use-module (pylon packages audio)
  #:use-module (pylon packages libinput)
  #:use-module (pylon packages window-managers)
  #:use-module (pylon system private-config)
  #:use-module (pylon utils file path)
  #:use-module ((shika packages satty) #:select (satty))
  #:export (niri-desktop-home-services))

(define (niri-desktop-packages)
  (cons* satty
         niri-with-libinput-plugins
         (specifications->packages
          '("adwaita-icon-theme"
            "qtwayland"
            "wl-clipboard"
            "xdg-desktop-portal-gnome"
            "xdg-desktop-portal-gtk"
            "xorg-server-xwayland"
            "xrdb"
            "xwayland-satellite"))))

(define %niri-polkit-agent-service
  (shepherd-service
   (documentation "Run a graphical Polkit authentication agent for niri.")
   (provision '(polkit-agent))
   (requirement '(dbus graphical-session))
   (modules '((shepherd support)))
   (start #~(make-forkexec-constructor
             (list #$(file-append
                      polkit-gnome
                      "/libexec/polkit-gnome-authentication-agent-1"))
             #:log-file
             (in-vicinity %user-log-dir "polkit-agent.log")
             #:environment-variables (environ)))
   (stop #~(make-kill-destructor))))

(define (niri-config-file)
  "Compose ~/.config/niri/config.kdl from the public base config plus optional
private monitor outputs ($PYLON_PRIVATE_DIR/privacy/dotfiles/niri/outputs.kdl)."
  (let ((base (local-file (project-path "env/desktop/niri-config.kdl")
                          "niri-config-base.kdl"))
        (outputs-path (optional-private-file-path "privacy/dotfiles/niri/outputs.kdl")))
    (if outputs-path
        (let ((outputs (local-file outputs-path "niri-outputs-private.kdl")))
          (computed-file "niri-config.kdl"
            #~(begin
                (use-modules (ice-9 textual-ports))
                (call-with-output-file #$output
                  (lambda (out)
                    (display (call-with-input-file #$base get-string-all) out)
                    (newline out)
                    (display (call-with-input-file #$outputs get-string-all) out))))))
        base)))

(define* (niri-desktop-home-services
          #:key (noctalia (noctalia-for-host (current-home-target)))
                (portals (if (home-target-systemd? (current-home-target))
                             'shepherd
                             'activation)))
  "Return the Home services for a niri desktop session."
  (define log-file
    (string-append (home-state-directory) "/shepherd/niri.log"))
  (append
   (list
    (simple-service 'niri-session-env
                    home-environment-variables-service-type
                    `(("NIRI_SESSION_LOG_FILE" . ,log-file)
                      ("XDG_DATA_DIRS"
                       . "$HOME/.local/share:$XDG_DATA_DIRS")
                      ("QT_PLUGIN_PATH"
                       . "$HOME/.guix-home/profile/lib/qt6/plugins")))
    (simple-service 'niri-config
                    home-xdg-configuration-files-service-type
                    `(("niri/config.kdl" ,(niri-config-file))))
    (simple-service 'niri-log-rotation
                    home-log-rotation-service-type
                    (list log-file))
    (simple-service 'niri-desktop-packages
                    home-profile-service-type
                    (niri-desktop-packages))
    (simple-service 'niri-polkit-agent
                    home-shepherd-service-type
                    (list %niri-polkit-agent-service))
    (service home-pipewire-service-type
             (home-pipewire-configuration
              (pipewire pipewire-with-bluez-release-fix)
              (wireplumber wireplumber-with-bluez-release-fix))))
   (home-niri-noctalia-services #:noctalia noctalia)
   (if (eq? portals 'shepherd)
       (home-niri-portal-services)
       '())
   (home-niri-session-services)
   (desktop-home-services)))
