;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon home dotfiles)
  #:use-module (gnu home services)
  #:use-module (gnu home services dotfiles)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 regex)
  #:use-module (pylon utils file path)
  #:use-module (pylon utils gexp)
  #:use-module (srfi srfi-1)
  #:export (block-in-file-activation-service
            block-in-files-activation-service
            pylon-dotfiles-services))

(define (block-template-store-name path)
  (string-append
   "block-template-"
   (string-map (lambda (chr)
                 (if (and (char-set-contains? char-set:ascii chr)
                          (char-set-contains? char-set:graphic chr)
                          (not (memv chr '(#\. #\/ #\space))))
                     chr
                     #\-))
               path)))

(define (block-template-label template-path)
  (let ((prefix (string-append project-root "/")))
    (if (string-prefix? prefix template-path)
        (string-drop template-path (string-length prefix))
        template-path)))

(define (block-template-file template-path)
  (local-file template-path
              (block-template-store-name
               (last (string-split template-path #\/)))))

(define* (block-in-file-activation-service template-path target-file-path
                                           #:key (comment-str "#")
                                           (name 'block-in-file-activation))
  (simple-service name
                  home-activation-service-type
                  (with-pylon-modules '((pylon utils file template))
                    #~(begin
                        (use-modules (pylon utils file template))
                        (ensure-template-block-in-file
                         #$(block-template-file template-path)
                         #$target-file-path
                         #:comment-str #$comment-str
                         #:label #$(block-template-label template-path))))))

(define %block-template-re
  (make-regexp "^(.+)\\.block.*\\.tmpl$"))

(define (block-template-target rel-path)
  (let* ((components (string-split rel-path #\/))
         (base (last components))
         (m (regexp-exec %block-template-re base)))
    (and m
         (string-join
          (append (drop-right (cdr components) 1)
                  (list (match:substring m 1)))
          "/"))))

(define (find-block-templates dir)
  (define prefix-length (string-length dir))
  (file-system-fold
   (lambda (path stat result) #t)
   (lambda (path stat result)
     (if (and (string-prefix? dir path)
              (> (string-length path) prefix-length))
         (let ((target (block-template-target
                        (substring path (1+ prefix-length)))))
           (if target
               (cons (cons path target) result)
               result))
         result))
   (lambda (path stat result) result)
   (lambda (path stat result) result)
   (lambda (path stat result) result)
   (lambda (path stat errno result) result)
   '()
   dir))

(define* (block-in-files-activation-service dotfiles-dir
                                            #:key (comment-str "#")
                                            (name 'block-in-file-activation))
  (let ((templates (find-block-templates dotfiles-dir)))
    (simple-service name
                    home-activation-service-type
                    (with-pylon-modules '((pylon utils file template))
                      #~(begin
                          (use-modules (pylon utils file template))
                          #$@(map (lambda (template)
                                    (let ((template-path (car template))
                                          (target-rel-path (cdr template)))
                                      #~(ensure-template-block-in-file
                                         #$(block-template-file template-path)
                                         (string-append (getenv "HOME") "/"
                                                        #$target-rel-path)
                                         #:comment-str #$comment-str
                                         #:label #$(block-template-label template-path))))
                                  templates))))))

(define (pylon-dotfiles-services source-directories)
  "Stow dotfiles from SOURCE-DIRECTORIES and activate *.block*.tmpl files."
  (append
   (map block-in-files-activation-service source-directories)
   (list (service home-dotfiles-service-type
           (home-dotfiles-configuration
            (directories source-directories)
            (layout 'stow)
            (excluded (cons "\\.tmpl$"
                            (home-dotfiles-configuration-excluded
                             (home-dotfiles-configuration)))))))))
