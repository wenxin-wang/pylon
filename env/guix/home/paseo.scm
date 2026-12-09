(use-modules (gnu home)
             (gnu home services)
             (gnu packages base)
             (gnu packages bash)
             (gnu packages nss)
             (gnu packages python)
             (gnu packages version-control)
             (gnu services)
             (guix gexp)
             (pylon packages llm))

;; Python belongs to the entry point's closure, not the user's tool list.
(define paseo-home
  (program-file
   "paseo-home"
   #~(apply execl #$(file-append python "/bin/python3") "python3" "-I"
            #$(local-file "../../../src/python/pylon/agent/paseo_home.py"
                          "paseo-home.py")
            (cdr (command-line)))))

(home-environment
 (packages (list codex paseo bash coreutils git nss-certs))
 ;; Override %base-home-services: the caller supplies the service manager.
 (services
  (list
   (simple-service 'paseo-entry home-files-service-type
                   `((".local/bin/paseo-home" ,paseo-home))))))
