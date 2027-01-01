;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Packages and activation helpers for host-provisioned CA certificates on
;;; foreign distros (e.g. corporate PKI under /usr/local/share/ca-certificates).
(define-module (pylon packages local-resources)
  #:use-module (gnu home services)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages tls)
  #:use-module (gnu services)
  #:use-module (guix build-system trivial)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:export (local-ca-certificates-directory
            local-ca-certificates-available?
            local-ca-certs
            firefox-local-ca-certs-service))

(define local-ca-certificates-directory
  "/usr/local/share/ca-certificates")

(define (local-ca-certificates-available?)
  "Return #t when this machine has extra CA certificates under
@code{local-ca-certificates-directory}."
  (file-exists? local-ca-certificates-directory))

(define local-ca-certs
  (package
    (name "local-ca-certs")
    (version "0")
    (source #f)
    (build-system trivial-build-system)
    (arguments
     (list
      #:builder
      (with-imported-modules '((guix build utils))
        #~(begin
            (use-modules (guix build utils))
            (define certs-dir (string-append #$output "/etc/ssl/certs"))
            (mkdir-p certs-dir)
            (for-each
             (lambda (cert)
               (copy-file cert
                          (string-append certs-dir "/"
                                         (string-drop-right
                                          (basename cert) 4)
                                         ".pem")))
             (find-files #$(local-file local-ca-certificates-directory
                                       #:recursive? #t)
                         "\\.crt$"))
            (invoke (string-append #$(this-package-native-input "openssl")
                                   "/bin/openssl")
                    "rehash" certs-dir)))))
    (native-inputs (list openssl))
    (synopsis "Extra CA certificates provisioned on the local machine")
    (description
     "Exports CA certificates from @file{/usr/local/share/ca-certificates} into
a Guix profile's @file{etc/ssl/certs} bundle so Guix programs trust local PKI.")
    (home-page #f)
    (license #f)))

(define (firefox-local-ca-certs-service)
  "Return a Home activation service that imports local CA certificates into
the NSS databases of existing Firefox profiles."
  (simple-service 'firefox-local-ca-certs
                  home-activation-service-type
                  (with-imported-modules '((guix build utils))
                    #~(begin
                        (use-modules (guix build utils)
                                     (ice-9 ftw)
                                     (ice-9 popen)
                                     (ice-9 textual-ports)
                                     (srfi srfi-1)
                                     (srfi srfi-13))

                        (define certutil
                          (string-append #$nss:bin "/certutil"))
                        (define cert-directory
                          #$local-ca-certificates-directory)
                        (define home (getenv "HOME"))
                        (define temp-directory
                          (string-append
                           (or (getenv "XDG_RUNTIME_DIR") "/tmp")
                           "/pylon-firefox-certs-"
                           (number->string (getpid))))

                        (define (profile-directories)
                          (append-map
                           (lambda (root)
                             (if (file-exists? root)
                                 (map (lambda (entry)
                                        (string-append root "/" entry))
                                      (scandir
                                       root
                                       (lambda (entry)
                                         (file-exists?
                                          (string-append root "/" entry
                                                         "/cert9.db")))))
                                 '()))
                           (list (string-append home "/.mozilla/firefox")
                                 (string-append home
                                                "/.config/mozilla/firefox"))))

                        (define (certificate-blocks file)
                          (call-with-input-file file
                            (lambda (port)
                              (let loop ((line (get-line port))
                                         (block '())
                                         (blocks '()))
                                (cond
                                 ((eof-object? line)
                                  (reverse! blocks))
                                 ((string-prefix?
                                   "-----BEGIN CERTIFICATE-----" line)
                                  (loop (get-line port) (list line) blocks))
                                 ((string-prefix?
                                   "-----END CERTIFICATE-----" line)
                                  (loop (get-line port) '()
                                        (cons (string-join
                                               (reverse! (cons line block))
                                               "\n")
                                              blocks)))
                                 ((null? block)
                                  (loop (get-line port) block blocks))
                                 (else
                                  (loop (get-line port)
                                        (cons line block) blocks)))))))

                        (define nickname-prefix "local-ca-")

                        (define (nickname file index total)
                          (string-append nickname-prefix
                                         (basename file ".crt")
                                         (if (= total 1)
                                             ""
                                             (format #f "-~a" index))))

                        (define (imported-nicknames profile)
                          (let* ((pipe (open-pipe*
                                        OPEN_READ certutil
                                        "-L" "-d" (string-append "sql:" profile)))
                                 (output (get-string-all pipe)))
                            (close-pipe pipe)
                            (filter-map
                             (lambda (line)
                               (and (string-prefix? nickname-prefix line)
                                    (car (string-tokenize line))))
                             (string-split output #\newline))))

                        (define (import-certificate profile nickname block)
                          (let ((file
                                 (string-append
                                  temp-directory "/"
                                  (string-map (lambda (chr)
                                                (if (char=? chr #\/)
                                                    #\_
                                                    chr))
                                              nickname)
                                  ".pem")))
                            (call-with-output-file file
                              (lambda (port)
                                (display block port)
                                (newline port)))
                            (invoke certutil
                                    "-A"
                                    "-d" (string-append "sql:" profile)
                                    "-n" nickname
                                    "-t" "C,,"
                                    "-i" file)))

                        (let ((profiles (profile-directories))
                              (certs (if (file-exists? cert-directory)
                                         (scandir cert-directory
                                                  (lambda (file)
                                                    (string-suffix? ".crt"
                                                                    file)))
                                         '())))
                          (when (and (pair? profiles) (pair? certs))
                            (mkdir-p temp-directory)
                            (let ((imported
                                   (map (lambda (profile)
                                          (cons
                                           profile
                                           (catch #t
                                             (lambda ()
                                               (imported-nicknames profile))
                                             (lambda (key . args)
                                               (format
                                                (current-error-port)
                                                "warning: could not read the \
certificate database of the Firefox profile ~a: ~a~%"
                                                profile key)
                                               '()))))
                                        profiles))
                                  (seen '()))
                              (for-each
                               (lambda (name)
                                 (let* ((file (string-append cert-directory
                                                             "/" name))
                                        (blocks (certificate-blocks file))
                                        (total (length blocks)))
                                   (for-each
                                    (lambda (index+block)
                                      (let ((nickname (nickname file
                                                                (car index+block)
                                                                total))
                                            (block (cdr index+block)))
                                        (unless (member block seen)
                                          (set! seen (cons block seen))
                                          (for-each
                                           (lambda (profile)
                                             (unless
                                                 (member
                                                  nickname
                                                  (cdr (assoc profile
                                                              imported)))
                                               (catch #t
                                                 (lambda ()
                                                   (import-certificate
                                                    profile nickname block))
                                                 (lambda (key . args)
                                                   (format
                                                    (current-error-port)
                                                    "warning: could not \
import ~a into the Firefox profile ~a: ~a~%"
                                                    nickname profile key)))))
                                           profiles))))
                                    (map cons (iota total 1) blocks))))
                               certs))
                            (false-if-exception
                             (delete-file-recursively temp-directory))))))))
