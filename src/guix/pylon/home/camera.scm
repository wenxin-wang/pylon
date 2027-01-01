;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon home camera)
  #:use-module (gnu home services)
  #:use-module (gnu home services shepherd)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages video)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:export (camera-privacy-home-services))

(define (camera-privacy-notify)
  (program-file "camera-privacy-notify"
    #~(begin
        (use-modules (ice-9 ftw)
                     (ice-9 popen)
                     (ice-9 rdelim)
                     (ice-9 regex)
                     (srfi srfi-1))

        (define v4l2-ctl #$(file-append v4l-utils "/bin/v4l2-ctl"))
        (define notify-send #$(file-append libnotify "/bin/notify-send"))

        (define startup?
          (member "--startup" (cdr (command-line))))

        (define (video-nodes)
          (map (lambda (name) (string-append "/dev/" name))
               (or (scandir "/dev"
                            (lambda (name)
                              (string-match "^video[0-9]+$" name)))
                   '())))

        (define (privacy-state node)
          (let* ((port (with-error-to-file "/dev/null"
                         (lambda ()
                           (open-pipe* OPEN_READ v4l2-ctl "-d" node
                                       "-C" "privacy"))))
                 (line (read-line port)))
            (close-pipe port)
            (and (string? line)
                 (let ((match (string-match "^privacy: ([01])$" line)))
                   (and match
                        (if (string=? (match:substring match 1) "1")
                            'killed
                            'live))))))

        (define (camera-state)
          (let ((states (filter-map privacy-state (video-nodes))))
            (cond ((memq 'killed states) 'killed)
                  ((null? states) #f)
                  (else 'live))))

        (define (notify state)
          (let ((killed? (eq? state 'killed)))
            (system* notify-send "--app-name=camera"
                     (if killed? "--icon=camera-off" "--icon=camera-web")
                     (if killed? "摄像头已关闭" "摄像头已恢复")
                     (if killed?
                         "硬件开关已切断摄像头"
                         "硬件开关已放开摄像头，可以被应用使用"))))

        (define lock-file
          (string-append (or (getenv "XDG_RUNTIME_DIR") "/tmp")
                         "/camera-privacy-" (number->string (getuid))))

        (if startup?
            (when (eq? (camera-state) 'killed)
              (notify 'killed))
            (let ((port (open-file lock-file "a+")))
              (flock port LOCK_EX)
              (usleep 500000)
              (let* ((state (camera-state))
                     (previous (begin (seek port 0 SEEK_SET)
                                      (read port)))
                     (now (current-time)))
                (cond
                 ((not state)
                  (format (current-error-port)
                          "camera-privacy-notify: no camera reports a privacy control~%"))
                 ((and (pair? previous)
                       (eq? (car previous) state)
                       (< (- now (cdr previous)) 3))
                  #t)
                 (else
                  (notify state)
                  (truncate-file port 0)
                  (write (cons state now) port)
                  (force-output port))))
              (close-port port))))))

(define (camera-privacy-startup-service)
  (shepherd-service
   (documentation "Notify at login when a webcam is hardware-killed.")
   (provision '(camera-privacy))
   (requirement '(dbus graphical-session))
   (one-shot? #t)
   (modules '((shepherd support)))
   (start #~(make-forkexec-constructor
             (list #$(camera-privacy-notify) "--startup")
             #:log-file
             (in-vicinity %user-log-dir "camera-privacy.log")
             #:environment-variables (environ)))))

(define (camera-privacy-home-services)
  (list (simple-service 'camera-privacy-notify
                        home-files-service-type
                        `((".local/bin/camera-privacy-notify"
                           ,(camera-privacy-notify))))
        (simple-service 'camera-privacy
                        home-shepherd-service-type
                        (list (camera-privacy-startup-service)))))
