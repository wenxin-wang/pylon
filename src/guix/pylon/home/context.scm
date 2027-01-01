;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Target host context for independent Guix Home evaluation on both Guix
;;; System and foreign distros.
(define-module (pylon home context)
  #:use-module (gnu system accounts)
  #:use-module (guix records)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-13)
  #:export (home-target
            home-target?
            home-target-foreign?
            home-target-state-directory
            home-target-os-release
            home-target-systemd?
            guix-system-home-target
            foreign-home-target
            detect-home-target
            %home-target
            current-home-target
            home-state-directory))

(define-record-type* <home-target>
  home-target make-home-target
  home-target?
  (foreign?        home-target-foreign?)
  (state-directory home-target-state-directory)
  (os-release      home-target-os-release (default '()))
  (systemd?        home-target-systemd? (default #f)))

(define (default-state-directory home)
  (let ((state (getenv "XDG_STATE_HOME")))
    (if (and state (not (string-null? state)))
        state
        (string-append home "/.local/state"))))

(define (guix-system-home-target user-or-home)
  "Return a Guix System <home-target> for USER-OR-HOME (a <user-account> or
an absolute home directory string).  Nothing is read from the build machine."
  (let ((home (cond
               ((user-account? user-or-home)
                (user-account-home-directory user-or-home))
               ((and (string? user-or-home) (string-prefix? "/" user-or-home))
                user-or-home)
               (else
                (error "Expected <user-account> or absolute home path"
                       user-or-home)))))
    (home-target
     (foreign? #f)
     (state-directory (string-append home "/.local/state")))))

(define (read-os-release file)
  (define (strip-quotes value)
    (if (and (> (string-length value) 1)
             (char=? #\" (string-ref value 0))
             (char=? #\" (string-ref value (1- (string-length value)))))
        (substring value 1 (1- (string-length value)))
        value))
  (if (file-exists? file)
      (call-with-input-file file
        (lambda (port)
          (let loop ((line (read-line port)) (fields '()))
            (cond ((eof-object? line) (reverse fields))
                  ((string-index line #\=)
                   => (lambda (i)
                        (loop (read-line port)
                              (cons (cons (substring line 0 i)
                                          (strip-quotes (substring line (1+ i))))
                                    fields))))
                  (else (loop (read-line port) fields))))))
      '()))

(define (foreign-home-target)
  "Return a foreign-distro <home-target> detected from the local machine."
  (let ((home (or (getenv "HOME") (error "Foreign Home requires HOME"))))
    (home-target
     (foreign? #t)
     (state-directory (default-state-directory home))
     (os-release (read-os-release "/etc/os-release"))
     (systemd? (file-exists? "/run/systemd/system")))))

(define (detect-home-target)
  "Detect whether the current machine is Guix System or a foreign distro.
Honors explicit PYLON_HOME_TARGET=guix-system|foreign override for CI/testing."
  (let ((override (getenv "PYLON_HOME_TARGET"))
        (home (or (getenv "HOME") (error "Home evaluation requires HOME"))))
    (cond
     ((equal? override "guix-system")
      (guix-system-home-target home))
     ((equal? override "foreign")
      (foreign-home-target))
     ((and override (not (string-null? override)))
      (error "Unsupported PYLON_HOME_TARGET (expected guix-system or foreign)"
             override))
     ((file-exists? "/run/current-system")
      (home-target
       (foreign? #f)
       (state-directory (default-state-directory home))))
     (else
      (foreign-home-target)))))

(define %home-target (make-parameter #f))

(define (current-home-target)
  (or (%home-target)
      (error "Home services must be constructed under %home-target")))

(define (home-state-directory)
  (home-target-state-directory (current-home-target)))
