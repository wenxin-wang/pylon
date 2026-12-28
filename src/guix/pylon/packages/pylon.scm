;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages pylon)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages python)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages version-control)
  #:use-module (guix build-system trivial)
  #:use-module (guix gexp)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:export (pylon))

(define %pylon-root
  (string-append (dirname (canonicalize-path
                           (search-path %load-path "pylon/packages/pylon.scm")))
                 "/../../../.."))

(define (python-source? file stat)
  (let ((base (basename file)))
    (not (or (string=? base "__pycache__")
             (string-suffix? ".pyc" base)))))

(define pylon-bin-source
  (local-file (string-append %pylon-root "/bin/pylon") "pylon-cli"))

(define register-root-source
  (local-file (string-append %pylon-root "/src/guix/pylon/register-root.scm")))

(define pylon-python-source
  (local-file (string-append %pylon-root "/src/python/pylon")
              "pylon-python"
              #:recursive? #t
              #:select? python-source?))

;; Keep bin/pylon and src/python/pylon in their relative layout under share/pylon
;; so `python3 -I` resolves the package cleanly without relying on PYTHONPATH.
(define-public pylon
  (package
    (name "pylon")
    (version "0.1.0")
    (source #f)
    (build-system trivial-build-system)
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils))
          (let ((bin (string-append #$output "/bin"))
                (app-bin (string-append #$output "/share/pylon/bin"))
                (app-guix (string-append #$output "/share/pylon/src/guix/pylon"))
                (app-python (string-append #$output "/share/pylon/src/python/pylon"))
                (app-skills (string-append #$output "/share/pylon/skills")))
            (mkdir-p bin)
            (mkdir-p app-bin)
            (mkdir-p app-guix)
            (copy-file #$register-root-source (string-append app-guix "/register-root.scm"))
            (mkdir-p (dirname app-python))
            (copy-file #$pylon-bin-source (string-append app-bin "/pylon"))
            (chmod (string-append app-bin "/pylon") #o555)
            (copy-recursively #$pylon-python-source app-python)
            (mkdir-p app-skills)
            ;; Install only pylon-owned box skills; agent-browser stays with browser-profile.
            (for-each (lambda (name)
                        (let ((src (string-append #$pylon-python-source "/skill/" name))
                              (dst (string-append app-skills "/" name)))
                          (unless (file-exists? (string-append src "/SKILL.md"))
                            (error "missing bundled pylon skill" src))
                          (mkdir-p dst)
                          (copy-recursively src dst)))
                      '("pylon-box" "github-credentials" "agent-connect" "schedule-guard"))
            (call-with-output-file (string-append bin "/pylon")
              (lambda (port)
                ;; Keep the update tools out of unrelated commands' PATH.
                (format port "#!~a/bin/sh
case \"$1\" in
  skills|auto-update)
    # Without an inherited PATH, Bash creates an unexported one containing '.'.
    test \"${PATH@a}\" = x || unset PATH
    export PATH=\"~a/bin:~a/bin:~a/bin${PATH:+:$PATH}\" ;;
esac
exec ~a/bin/python3 -I ~a/pylon \"$@\"
"
                        #$bash-minimal #$openssl #$git #$github-cli #$python app-bin)))
            (chmod (string-append bin "/pylon") #o555)))))
    (inputs (list bash-minimal python openssl git github-cli))
    (home-page "https://github.com/wenxin-wang/pylon")
    (synopsis "Host configs, coding-agent boxes and policy tools")
    (description
     "Pylon manages approved agent policies, per-box GitHub App credentials and
long-lived coding-agent boxes.")
    (license license:expat)))
