;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages lark)
  #:use-module (gnu packages bash)
  #:use-module (guix build-system copy)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages))

;; The release tarball ships a static Go executable (CGO_ENABLED=0) but no
;; installable skill directories.  The embedded "skills read" documentation
;; omits scripts and other resources, so install the trees from the same tag.
(define-public lark-cli
  (package
    (name "lark-cli")
    (version "1.0.102")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/larksuite/cli")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hrb728si9qrbnc22rrpbnr5ljp6fz1zd9v9lapc76ys1v3pm9wd"))))
    (build-system copy-build-system)
    (arguments
     (let* ((version (package-version this-package))
            (archive
             (origin
               (method url-fetch)
               (uri (string-append
                     "https://github.com/larksuite/cli/releases/download/v"
                     version "/lark-cli-" version "-linux-amd64.tar.gz"))
               (sha256
                (base32 "12njnd9ls3h7q0vm9daif803s3k450ck85jfdbp22i62p6vdghac")))))
       (list
        #:strip-binaries? #f
        #:install-plan
        #~'(("skills/lark-doc" "share/lark-cli/skills/")
            ("skills/lark-base" "share/lark-cli/skills/")
            ("skills/lark-sheets" "share/lark-cli/skills/")
            ("skills/lark-wiki" "share/lark-cli/skills/")
            ("skills/lark-im" "share/lark-cli/skills/")
            ("skills/lark-event" "share/lark-cli/skills/")
            ("skills/lark-shared" "share/lark-cli/skills/"))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'install 'install-binary
              (lambda* (#:key inputs #:allow-other-keys)
                (let ((real (string-append #$output "/share/lark-cli/bin/lark-cli"))
                      (launcher (string-append #$output "/bin/lark-cli")))
                  (mkdir-p (dirname real))
                  (invoke "tar" "-xzf" #$archive "-C" (dirname real) "lark-cli")
                  (chmod real #o555)
                  (mkdir-p (dirname launcher))
                  (call-with-output-file launcher
                    (lambda (port)
                      (format port "#!~a
export LARKSUITE_CLI_NO_UPDATE_NOTIFIER=\"${LARKSUITE_CLI_NO_UPDATE_NOTIFIER:-1}\"
export LARKSUITE_CLI_NO_SKILLS_NOTIFIER=\"${LARKSUITE_CLI_NO_SKILLS_NOTIFIER:-1}\"
exec ~a \"$@\"~%"
                              (search-input-file inputs "/bin/bash")
                              real)))
                  (chmod launcher #o555))))))))
    (inputs (list bash-minimal))
    (supported-systems '("x86_64-linux"))
    (home-page "https://github.com/larksuite/cli")
    (synopsis "Command-line client for Lark and Feishu")
    (description
     "This package installs the official static lark-cli executable and
matching agent skills for documents, bases, spreadsheets, wikis, messaging
and event subscriptions.")
    (license license:expat)))
