;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon home emacs)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (pylon utils file path)
  #:export (emacs-home-services))

(define (emacs-packages)
  (specifications->packages
    '("emacs-pgtk"
      "gcc-toolchain"
      "emacs-pdf-tools"
      "tree-sitter-bash"
      "tree-sitter-c"
      "tree-sitter-cpp"
      "tree-sitter-c-sharp"
      "tree-sitter-cmake"
      "tree-sitter-css"
      "tree-sitter-dockerfile"
      "tree-sitter-elisp"
      "tree-sitter-go"
      "tree-sitter-gomod"
      "tree-sitter-html"
      "tree-sitter-java"
      "tree-sitter-javascript"
      "tree-sitter-json"
      "tree-sitter-jsonnet"
      "tree-sitter-lua"
      "tree-sitter-markdown"
      "tree-sitter-nix"
      "tree-sitter-python"
      "tree-sitter-rust"
      "tree-sitter-toml"
      "tree-sitter-typescript"
      "tree-sitter-yaml"
      "emacs-lsp-booster"
      "clang"
      "ruff"
      "graphviz"
      "imagemagick"
      "poppler")))

(define minimal-emacs-repository
  "https://github.com/jamescherti/minimal-emacs.d")

(define (emacs-config-activation-service)
  (let ((git (file-append (specification->package "git") "/bin/git"))
        (overlay-directory
         (local-file (project-path "env/emacs")
                     "pylon-emacs-overlay"
                     #:recursive? #t)))
    (simple-service
     'emacs-config
     home-activation-service-type
     #~(begin
         (use-modules (ice-9 ftw))

         (define (ensure-directory path)
           (let ((path-stat (false-if-exception (stat path))))
             (cond
              ((not path-stat)
               (mkdir path))
              ((not (eq? 'directory (stat:type path-stat)))
               (error "expected a directory" path)))))

         (define (ensure-symlink source target)
           (let ((target-stat (false-if-exception (lstat target))))
             (cond
              ((not target-stat)
               (symlink source target))
              ((and (eq? 'symlink (stat:type target-stat))
                    (string=? (readlink target) source)))
              ((eq? 'symlink (stat:type target-stat))
               (delete-file target)
               (symlink source target))
              (else
               (error "refusing to replace non-symlink Emacs config"
                      target)))))

         (define (link-regular-files source-directory target-directory)
           (ensure-directory target-directory)
           (for-each
            (lambda (name)
              (let* ((source (string-append source-directory "/" name))
                     (target (string-append target-directory "/" name))
                     (source-type (stat:type (lstat source))))
                (cond
                 ((eq? source-type 'directory)
                  (link-regular-files source target))
                 ((eq? source-type 'regular)
                  (ensure-symlink source target)))))
            (scandir source-directory
                     (lambda (name)
                       (not (member name '("." "..")))))))

         (let* ((home (getenv "HOME"))
                (config-home (string-append home "/.config"))
                (emacs-home (string-append config-home "/emacs")))
           (ensure-directory config-home)
           (unless (file-exists? emacs-home)
             (unless (zero? (system* #$git "clone"
                                     #$minimal-emacs-repository
                                     emacs-home))
               (error "failed to clone minimal-emacs.d")))
           (link-regular-files #$overlay-directory emacs-home))))))

(define (emacs-home-services)
  (list
   (simple-service 'emacs-packages
                   home-profile-service-type
                   (emacs-packages))
   (emacs-config-activation-service)))
