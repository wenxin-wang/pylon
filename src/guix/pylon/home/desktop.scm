;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Shared desktop Home services (packages, fcitx5/Rime, dotfiles, Emacs,
;;; keyring, camera privacy, and desktop paseo client from (pylon packages llm)).
;;; Contains ZERO v1 contained-agent / v1 paseo daemon services.
(define-module (pylon home desktop)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu home services xdg)
  #:use-module (gnu packages)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages fcitx5)
  #:use-module (gnu packages kde-internet)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (nongnu packages mozilla)
  #:use-module (pylon home base)
  #:use-module (pylon home camera)
  #:use-module (pylon home dev)
  #:use-module (pylon home dotfiles)
  #:use-module (pylon home emacs)
  #:use-module (pylon home keyring)
  #:use-module (pylon packages desktop)
  #:use-module (pylon packages input-methods)
  #:use-module (pylon packages llm)
  #:use-module (pylon packages rime)
  #:use-module (pylon packages ssh)
  #:use-module (pylon utils file path)
  #:use-module (rosenthal services desktop)
  #:export (desktop-home-services))

(define (desktop-packages)
  (cons* glibc-common-locales
         ghostty
         firefox
         feishu
         paseo                          ;paseo-desktop GUI + CLI matching box-host
         kdeconnect
         ksshaskpass-with-qtkeychain
         scrcpy
         android-platform-tools
         (specifications->packages
          '("font-jigmo"
            "font-jetbrains-mono"
            "font-sarasa-gothic"
            "font-nerd-symbols"
            "font-google-noto"
            "font-google-noto-sans-cjk"
            "font-liberation"
            "font-google-noto-emoji"
            "zbar"
            "procps"
            "pinentry-qt"
            "wireshark"
            "evtest"))))

(define (merged-terminfo-directory packages)
  (directory-union "terminfo"
                   (map (lambda (package)
                          (file-append package "/share/terminfo"))
                        packages)))

(define %kdeconnect-service
  (shepherd-service
   (documentation "Run the KDE Connect daemon in the graphical session.")
   (provision '(kdeconnect))
   (requirement '(dbus graphical-session))
   (modules '((shepherd support)))
   (start #~(make-forkexec-constructor
             (list #$(file-append kdeconnect "/bin/kdeconnectd"))
             #:log-file
             (in-vicinity %user-log-dir "kdeconnect.log")
             #:environment-variables (environ)))
   (stop #~(make-kill-destructor))))

(define rime-user-data-directory ".local/share/fcitx5/rime")

(define rime-ice-data-home-files
  (map (lambda (name)
         (list (string-append rime-user-data-directory "/" name)
               (file-append rime-ice "/share/rime-ice/" name)))
       rime-ice-data-files))

(define (rime-ice-build-refresh-service config-paths)
  (simple-service 'rime-ice-build-refresh
                  home-activation-service-type
                  (with-imported-modules '((guix build utils))
                    #~(begin
                        (use-modules (guix build utils)
                                     (ice-9 popen)
                                     (ice-9 textual-ports))
                        (define herd
                          #$(file-append shepherd-for-home "/bin/herd"))
                        (define env
                          #$(file-append coreutils "/bin/env"))
                        (define (shepherd-socket)
                          (string-append
                           (or (getenv "XDG_RUNTIME_DIR")
                               (format #f "/run/user/~a" (getuid)))
                           "/shepherd/socket"))
                        (define (fcitx5-running?)
                          (let* ((pipe (open-pipe* OPEN_READ env
                                                   "LC_ALL=C" herd
                                                   "--socket" (shepherd-socket)
                                                   "status" "fcitx5"))
                                 (output (get-string-all pipe)))
                            (close-pipe pipe)
                            (string-contains output "It is running")))
                        (let* ((home (getenv "HOME"))
                               (stamp
                                (string-append home
                                               "/.cache/pylon/rime-build.stamp"))
                               (build
                                (string-append home "/"
                                               #$rime-user-data-directory
                                               "/build"))
                               (fingerprint
                                (string-append
                                 #$(file-append rime-ice "/share/rime-ice")
                                 "\n"
                                 #$@(map (lambda (path)
                                           #~(string-append
                                              #$(local-file path)
                                              "\n"))
                                         config-paths)))
                               (previous
                                (and (file-exists? stamp)
                                     (call-with-input-file stamp
                                       get-string-all))))
                          (when (or (not (equal? previous fingerprint))
                                    (not (file-exists?
                                          (string-append build "/default.yaml"))))
                            (when (file-exists? build)
                              (delete-file-recursively build))
                            (when (and (file-exists? (shepherd-socket))
                                       (fcitx5-running?))
                              (unless (zero? (system* herd
                                                      "--socket" (shepherd-socket)
                                                      "restart" "fcitx5"))
                                (error "Failed to restart fcitx5 after clearing Rime cache")))
                            (mkdir-p (dirname stamp))
                            (call-with-output-file stamp
                              (lambda (port)
                                (display fingerprint port)))))))))

(define (desktop-home-services)
  "Return the Home services shared by desktop sessions on Guix System and
foreign distros."
  (append
   (list
    (simple-service 'desktop-packages
                    home-profile-service-type
                    (desktop-packages))

    (service home-xdg-user-directories-service-type
             (home-xdg-user-directories-configuration
              (desktop "$HOME/tmp/Desktop")
              (documents "$HOME/tmp/Documents")
              (download "$HOME/tmp/Downloads")
              (music "$HOME/tmp/Music")
              (pictures "$HOME/tmp/Pictures")
              (projects "$HOME/src")
              (publicshare "$HOME/tmp/Public")
              (templates "$HOME/tmp/Templates")
              (videos "$HOME/tmp/Videos")))

    (simple-service 'kdeconnect
                    home-shepherd-service-type
                    (list %kdeconnect-service))

    (simple-service 'terminfo
                    home-files-service-type
                    `((".terminfo"
                       ,(merged-terminfo-directory (list ghostty)))))

    (simple-service 'rime-ice-data
                    home-files-service-type
                    rime-ice-data-home-files)

    (rime-ice-build-refresh-service
     (map (lambda (name)
            (project-path
             (string-append "env/dotfiles/desktop/fcitx/.local/share/fcitx5/"
                            "rime/" name)))
          '("default.custom.yaml" "rime_ice.custom.yaml")))

    (service home-fcitx5-service-type
             (home-fcitx5-configuration
              (fcitx5 fcitx5-replace)
              (wayland-frontend? #f)
              (themes (list fcitx5-material-color-theme))
              (input-method-editors (list fcitx5-rime)))))
   (pylon-dotfiles-services (list (project-path "env/dotfiles/desktop")))
   (camera-privacy-home-services)
   (dev-home-services)
   (keyring-home-services)
   (base-home-services)
   (emacs-home-services)
   %base-home-services))
