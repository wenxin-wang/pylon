;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages window-managers)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages elf)
  #:use-module (gnu services)
  #:use-module ((gnu services base) #:select (greetd-user-session))
  #:use-module (gnu services shepherd)
  #:use-module (guix build-system trivial)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (pylon home context)
  #:use-module (pylon utils file path)
  #:use-module (srfi srfi-1)
  #:autoload (gnu packages freedesktop) (xdg-desktop-portal
                                        xdg-desktop-portal-gtk)
  #:autoload (gnu packages glib) (dbus)
  #:autoload (gnu packages gnome) (xdg-desktop-portal-gnome)
  #:autoload (gnu packages xorg) (xwayland-satellite)
  #:autoload (gnu packages window-management) (noctalia-shell)
  #:export (noctalia-for-host
            home-niri-noctalia-services
            home-niri-portal-services
            home-niri-session-services
            niri-greetd-user-session))

(define (noctalia-with-host-pam noctalia pam-libs)
  (package
    (inherit noctalia)
    (name "noctalia-with-host-pam")
    (source #f)
    (build-system trivial-build-system)
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))
          (copy-recursively #$noctalia #$output)
          (let ((wrapper (string-append #$output "/bin/noctalia"))
                (bin (string-append #$output "/bin/.noctalia-real")))
            (chmod wrapper #o755)
            (substitute* wrapper
              ((#$noctalia) #$output))
            (chmod bin #o755)
            (for-each (lambda (lib)
                        (invoke #$(file-append patchelf "/bin/patchelf")
                                "--add-needed" lib bin))
                      '#$pam-libs)))))
    (inputs (list noctalia))
    (native-inputs (list patchelf))))

(define (ubuntu-pam-libs libs)
  (map (lambda (lib)
         (string-append "/usr/lib/x86_64-linux-gnu/" lib))
       libs))

(define %ubuntu-pam-libs-22.04
  (ubuntu-pam-libs
   '("libpam.so.0"
     "libaudit.so.1"
     "libcap-ng.so.0"
     "libcap.so.2"
     "libcom_err.so.2"
     "libcrack.so.2"
     "libcrypt.so.1"
     "libecryptfs.so.1"
     "libgssapi_krb5.so.2"
     "libk5crypto.so.3"
     "libkeyutils.so.1"
     "libkrb5.so.3"
     "libkrb5support.so.0"
     "libnsl.so.2"
     "libnspr4.so"
     "libnss3.so"
     "libnssutil3.so"
     "libpam_misc.so.0"
     "libpcre2-8.so.0"
     "libplc4.so"
     "libplds4.so"
     "libpwquality.so.1"
     "libselinux.so.1"
     "libtirpc.so.3")))

(define %ubuntu-pam-libs-24.04
  (ubuntu-pam-libs
   '("libpam.so.0"
     "libaudit.so.1"
     "libcap-ng.so.0"
     "libcap.so.2"
     "libcrack.so.2"
     "libcrypt.so.1"
     "libecryptfs.so.1"
     "libkeyutils.so.1"
     "libnspr4.so"
     "libnss3.so"
     "libnssutil3.so"
     "libpam_misc.so.0"
     "libpcre2-8.so.0"
     "libplc4.so"
     "libplds4.so"
     "libpwquality.so.1"
     "libselinux.so.1")))

(define (ubuntu-pam-libs-for-version version)
  (cond ((string=? "22.04" version) %ubuntu-pam-libs-22.04)
        ((string=? "24.04" version) %ubuntu-pam-libs-24.04)
        (else #f)))

(define (host-ubuntu-pam-libs target)
  (let ((os-release (home-target-os-release target)))
    (and (home-target-foreign? target)
         (equal? "ubuntu" (assoc-ref os-release "ID"))
         (ubuntu-pam-libs-for-version
          (or (assoc-ref os-release "VERSION_ID") "")))))

(define (noctalia-for-host target)
  "Return the noctalia package for TARGET: host-PAM patched on foreign Ubuntu
22.04/24.04 when the full host PAM closure is present, plain noctalia otherwise."
  (let ((libs (host-ubuntu-pam-libs target)))
    (if (and libs (every file-exists? libs))
        (noctalia-with-host-pam noctalia-shell libs)
        noctalia-shell)))

(define (niri-noctalia-shepherd-service noctalia)
  (shepherd-service
   (documentation "Start noctalia.")
   (provision '(noctalia))
   (requirement '(dbus graphical-session))
   (modules '((shepherd support)))
   (start
    #~(lambda args
        ((make-forkexec-constructor
          (list #$(file-append noctalia "/bin/noctalia"))
          #:log-file (in-vicinity %user-log-dir "noctalia.log")
          #:environment-variables (environ))
         args)))
   (stop #~(make-kill-destructor))))

(define* (home-niri-noctalia-services
          #:key (noctalia (noctalia-for-host (current-home-target))))
  (list
   (service home-shepherd-service-type
            (home-shepherd-configuration
             (auto-start? #f)
             (daemonize? #f)))
   (simple-service 'dbus home-shepherd-service-type
                   (list (shepherd-service
                          (provision '(dbus))
                          (start #~(const #t))
                          (stop #~(const #f)))))
   (simple-service 'noctalia-profile home-profile-service-type
                   (list noctalia))
   (simple-service 'noctalia home-shepherd-service-type
                   (list (niri-noctalia-shepherd-service noctalia)))))

(define (home-niri-portal-services)
  (list
   (simple-service 'niri-portals home-shepherd-service-type
                   (list
                    (shepherd-service
                     (provision '(xdg-desktop-portal))
                     (requirement '(graphical-session))
                     (start #~(make-forkexec-constructor
                               (list #$(file-append xdg-desktop-portal
                                                    "/libexec/xdg-desktop-portal"))))
                     (stop #~(make-kill-destructor)))
                    (shepherd-service
                     (provision '(xdg-desktop-portal-gnome))
                     (requirement '(graphical-session))
                     (start #~(make-forkexec-constructor
                               (list #$(file-append xdg-desktop-portal-gnome
                                                    "/libexec/xdg-desktop-portal-gnome"))))
                     (stop #~(make-kill-destructor)))
                    (shepherd-service
                     (provision '(xdg-desktop-portal-gtk))
                     (requirement '(graphical-session))
                     (start #~(make-forkexec-constructor
                               (list #$(file-append xdg-desktop-portal-gtk
                                                    "/libexec/xdg-desktop-portal-gtk"))))
                     (stop #~(make-kill-destructor)))))))

(define (niri-xwayland-satellite-service)
  (shepherd-service
   (documentation "Run xwayland-satellite on display :1.")
   (provision '(xwayland-satellite))
   (requirement '(wayland-display))
   (respawn? #t)
   (start
    #~(lambda args
        (define spawn
          (make-forkexec-constructor
           (list #$(file-append xwayland-satellite
                                "/bin/xwayland-satellite")
                 ":1")
           #:environment-variables (environ)))
        (define (alive? process)
          (catch 'system-error
            (lambda () (kill (process-id process) 0) #t)
            (lambda _ #f)))
        (let retry ((attempt 0))
          (let ((process (spawn args)))
            (sleep 1.5)
            (cond ((alive? process) process)
                  ((< attempt 20) (retry (+ attempt 1)))
                  (else #f))))))
   (stop #~(make-kill-destructor))))

(define (niri-session-display-services)
  (list
   (shepherd-service
    (documentation "Wayland display of the session's compositor.")
    (provision '(wayland-display))
    (start #~(lambda args (getenv "WAYLAND_DISPLAY")))
    (stop #~(lambda (_)
              (unsetenv "WAYLAND_DISPLAY")
              #f)))
   (shepherd-service
    (documentation "X11 display of the session, from xwayland-satellite.")
    (provision '(x11-display))
    (requirement '(wayland-display xwayland-satellite))
    (start #~(lambda args
               (setenv "DISPLAY" ":1")
               ":1"))
    (stop #~(lambda (_)
              (unsetenv "DISPLAY")
              #f)))
   (shepherd-service
    (documentation "Service target to indicate a graphical session is ready.")
    (provision '(graphical-session))
    (requirement '(wayland-display x11-display))
    (start #~(lambda args
               (system* #$(file-append dbus
                                       "/bin/dbus-update-activation-environment")
                        "WAYLAND_DISPLAY" "DISPLAY" "XDG_CURRENT_DESKTOP"
                        "XDG_SESSION_TYPE")
               #t))
    (stop #~(const #f)))))

(define (home-niri-session-services)
  (list
   (simple-service 'niri-xwayland home-shepherd-service-type
                   (list (niri-xwayland-satellite-service)))
   (simple-service 'niri-session-display home-shepherd-service-type
                   (niri-session-display-services))))

(define (niri-system-session)
  (program-file
   "niri-system-session"
   #~(begin
       (setenv "NIRI_SESSION_HERD"
               #$(file-append shepherd-for-home "/bin/herd"))
       (execl #$(file-append dbus "/bin/dbus-run-session")
              "dbus-run-session" "--"
              #$(file-append bash "/bin/bash")
              #$(local-file (project-path "env/desktop/niri-session.sh"))))))

(define (niri-greetd-user-session)
  (greetd-user-session
   (command (file-append bash "/bin/bash"))
   (command-args (list "-l" "-c" "exec \"$0\"" (niri-system-session)))
   (xdg-session-type "wayland")))
