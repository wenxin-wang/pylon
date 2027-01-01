;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon services desktop)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services dbus)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system pam)
  #:use-module (guix gexp)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (greetd-with-elogind-service-type
            bluetooth-gatt-release-service
            backlight-schedule-service))

;; Use only with elogind-service-type: omit greetd's pam_mount transformer so
;; elogind owns /run/user/$UID cleanly.
(define greetd-with-elogind-service-type
  (service-type
    (inherit greetd-service-type)
    (extensions
     (map (lambda (extension)
            (if (eq? (service-extension-target extension)
                     pam-root-service-type)
                (service-extension
                 pam-root-service-type
                 (lambda (config)
                   (filter pam-service?
                           ((service-extension-compute extension) config))))
                extension))
          (service-type-extensions greetd-service-type)))))

(define bluetooth-gatt-release-service
  (simple-service
   'bluetooth-gatt-release dbus-root-service-type
   (list
    (file-union
     "bluetooth-gatt-release-policy"
     `(("etc/dbus-1/system.d/bluez-gatt-release.conf"
        ,(plain-file
          "bluez-gatt-release.conf"
          "<!DOCTYPE busconfig PUBLIC \"-//freedesktop//DTD D-BUS Bus Configuration 1.0//EN\"\n  \"http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd\">\n<busconfig>\n  <policy user=\"root\">\n    <allow send_type=\"method_call\"\n           send_interface=\"org.bluez.GattProfile1\"\n           send_member=\"Release\"/>\n  </policy>\n</busconfig>\n")))))))

(define (hh:mm->minutes str)
  (match (map string->number (string-split str #\:))
    (((? integer? h) (? integer? m)) (+ (* 60 h) m))
    (_ (error "backlight-schedule: invalid HH:MM time" str))))

(define (backlight-schedule-program sunrise sunset)
  (program-file "backlight-schedule"
    #~(begin
        (use-modules (ice-9 ftw)
                     (ice-9 textual-ports))

        (define sysfs "/sys/class/backlight")
        (define check-seconds 60)
        (define fade-steps 20)
        (define fade-step-us 100000)
        (define state-dir "/var/lib/backlight")

        (define (report fmt . args)
          (apply format #t fmt args)
          (newline)
          (force-output))

        (define (read-number file)
          (false-if-exception
           (string->number
            (string-trim-both (call-with-input-file file get-string-all)))))

        (define (write-number file n)
          (false-if-exception
           (call-with-output-file file
             (lambda (port) (display n port)))))

        (define sunrise #$(hh:mm->minutes sunrise))
        (define sunset #$(hh:mm->minutes sunset))

        (define (seconds-of-day)
          (let ((now (localtime (current-time))))
            (+ (* 3600 (tm:hour now)) (* 60 (tm:min now)) (tm:sec now))))

        (define (current-period)
          (let ((minutes (quotient (seconds-of-day) 60)))
            (if (if (< sunrise sunset)
                    (and (>= minutes sunrise) (< minutes sunset))
                    (not (and (>= minutes sunset) (< minutes sunrise))))
                "day"
                "night")))

        (define (seconds-until-next-check)
          (let ((now (seconds-of-day)))
            (define (until boundary)
              (let ((delta (modulo (- (* 60 boundary) now) 86400)))
                (if (zero? delta) 86400 delta)))
            (min check-seconds
                 (+ 1 (min (until sunrise) (until sunset))))))

        (define (devices)
          (or (scandir sysfs (lambda (f) (not (string-prefix? "." f))))
              '()))

        (define (device-file name file)
          (string-append sysfs "/" name "/" file))

        (define (saved-file name period)
          (string-append state-dir "/" name "." period))

        (define (fade! name from to)
          (let ((file (device-file name "brightness")))
            (let loop ((i 1))
              (when (<= i fade-steps)
                (write-number file (+ from (quotient (* (- to from) i)
                                                     fade-steps)))
                (usleep fade-step-us)
                (loop (+ i 1))))))

        (define seen (make-hash-table))

        (define (remember! name current)
          (let ((last (hash-ref seen name)))
            (when (and last (not (= current (cdr last))))
              (report "~a: remember ~a for ~a" name current (car last))
              (write-number (saved-file name (car last)) current)
              (hash-set! seen name (cons (car last) current)))))

        (define (check!)
          (let ((period (current-period)))
            (for-each
             (lambda (name)
               (let ((current (read-number (device-file name "brightness")))
                     (limit (read-number (device-file name "max_brightness"))))
                 (when (and current limit (> limit 0))
                   (remember! name current)
                   (let ((last (hash-ref seen name)))
                     (unless (and last (string=? (car last) period))
                       (let* ((saved (read-number (saved-file name period)))
                              (target (and saved
                                           (min limit
                                                (max saved
                                                     (quotient limit 20))))))
                         (if (and target (not (= target current)))
                             (begin
                               (report "~a: ~a, ~a -> ~a"
                                       name period current target)
                               (fade! name current target)
                               (hash-set! seen name (cons period target)))
                             (hash-set! seen name (cons period current)))))))))
             (devices))))

        (sigaction SIGTERM
          (lambda (signal)
            (for-each
             (lambda (name)
               (let ((current (read-number (device-file name "brightness"))))
                 (when current
                   (remember! name current))))
             (devices))
            (primitive-exit 0)))

        (let mkdir-p ((dir state-dir))
          (unless (file-exists? dir)
            (mkdir-p (dirname dir))
            (mkdir dir)))
        (let loop ()
          (check!)
          (sleep (seconds-until-next-check))
          (loop)))))

(define (backlight-schedule-service sunrise sunset)
  "Return a service that remembers per-device day and night backlight levels."
  (simple-service
   'backlight-schedule shepherd-root-service-type
   (list
    (shepherd-service
     (documentation
      "Remember day and night backlight levels and switch between them.")
     (provision '(backlight-schedule))
     (requirement '(udev file-systems))
     (start #~(make-forkexec-constructor
               (list #$(backlight-schedule-program sunrise sunset))
               #:log-file "/var/log/backlight-schedule.log"))
     (stop #~(make-kill-destructor))))))
