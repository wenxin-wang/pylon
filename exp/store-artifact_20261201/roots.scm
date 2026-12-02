(use-modules (guix store)
             (ice-9 format))

;; Only report the requested roots, rather than exposing unrelated host paths.
(with-store store
  (let ((roots (find-roots store)))
    (for-each
     (lambda (root)
       (let ((entry (assoc root roots)))
         (unless (and entry (string=? (cdr entry) (readlink root)))
           (format (current-error-port) "GC root missing or mismatched: ~a~%" root)
           (exit 1))
         (format #t "~a -> ~a~%" (car entry) (cdr entry))))
     (cdr (command-line)))))
