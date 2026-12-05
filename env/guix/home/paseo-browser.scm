(use-modules (gnu home)
             (gnu home services)
             (gnu services)
             (guix gexp)
             (pylon packages browser))

;; Keep the first example available without a browser closure.
(define base-home
  (load (string-append (dirname (current-filename)) "/paseo.scm")))

(home-environment
 (inherit base-home)
 (packages (append (list agent-browser browser-profile)
                   (home-environment-packages base-home)))
 (services
  (append
   (home-environment-user-services base-home)
   (list
    (simple-service
     'browser-skill home-files-service-type
     `((".agents/skills/agent-browser/SKILL.md"
        ,(local-file "agent-browser/SKILL.md"))))))))
