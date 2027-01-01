;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Headless Guix System server role (foundation for storie and future servers).
(define-module (pylon system server)
  #:use-module (gnu)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services desktop)
  #:use-module (gnu services guix)
  #:use-module (gnu services networking)
  #:use-module (pylon packages elogind)
  #:use-module (pylon services desktop)
  #:use-module (pylon system base)
  #:export (server-base-os))

(define* (server-base-os main-user ssh-key
                         #:key
                         (publish? #t)
                         (embedded-home-environment #f))
  "Return the headless Guix System server role administered by MAIN-USER.
Installed servers keep Home independent; live rescue media may pass
#:embedded-home-environment."
  (let ((base (base-os main-user ssh-key #:publish? publish?)))
    (operating-system
      (inherit base)
      (host-name "server")
      (services
       (append
        (list (service dhcpcd-service-type)
              (service elogind-service-type
                (elogind-configuration
                  (elogind elogind-with-shepherd-kexec)))
              (service greetd-with-elogind-service-type
                (base-greetd-configuration
                 (lambda (vt) %greetd-console-session))))
        (if embedded-home-environment
            (list (service guix-home-service-type
                           `((,(user-account-name main-user)
                              ,embedded-home-environment))))
            '())
        (modify-services (operating-system-user-services base)
          (delete mingetty-service-type)))))))
