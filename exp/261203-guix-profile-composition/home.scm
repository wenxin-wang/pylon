(use-modules (gnu home)
             (gnu home services)
             (gnu packages base)
             (gnu packages bash)
             (gnu packages linux)
             (gnu packages nss)
             (gnu packages python)
             (gnu packages version-control)
             (gnu services)
             (guix gexp)
             (guix packages)
             (uraj packages llm))

;; The pinned Paseo package omits the ps command its terminal worker requires.
;; Keep that runtime requirement with the package, rather than the user tool list.
(define paseo-with-process-tools
  (package
    (inherit paseo)
    (propagated-inputs (cons procps (package-propagated-inputs paseo)))))

;; Python belongs to the entry point's closure, not the user's tool list.
(define paseo-home
  (program-file
   "paseo-home"
   #~(apply execl #$(file-append python "/bin/python3") "python3" "-I"
            #$(local-file "paseo-home.py") (cdr (command-line)))))

(home-environment
 (packages (list codex paseo-with-process-tools bash coreutils git nss-certs))
 ;; Override %base-home-services: this experiment has no user Shepherd.
 (services
  (list
   (simple-service 'paseo-entry home-files-service-type
                   `((".local/bin/paseo-home" ,paseo-home)
                     (".config/pylon/paseo-example.json"
                      ,(local-file "paseo-config.json")))))))
