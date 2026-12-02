(use-modules (guix gexp)
             (gnu packages base)
             (gnu packages python))

;; The runner exports only committed inputs here, including provenance.json.
(define source
  (local-file "." "store-task-source" #:recursive? #t))

(computed-file
 "store-task-probe"
 #~(begin
     (use-modules (ice-9 textual-ports))
     (mkdir #$output)
     (for-each
      (lambda (name)
        (copy-file (string-append #$source "/" name)
                   (string-append #$output "/" name)))
      '("probe_support.py" "payload.txt" "provenance.json"))
     (call-with-output-file (string-append #$output "/probe")
       (lambda (port)
         (display (string-append "#!" #$(file-append python "/bin/python3")
                                 " -I\n") port)
         (call-with-input-file (string-append #$source "/task.py")
           (lambda (input) (display (get-string-all input) port)))))
     (chmod (string-append #$output "/probe") #o555)
     (call-with-output-file (string-append #$output "/runtime.json")
       (lambda (port)
         (display (string-append "{\"cat\": \""
                                 #$(file-append coreutils "/bin/cat")
                                 "\"}\n") port)))))
