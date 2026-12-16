(use-modules (guix store) (guix scripts build))

;; Keep a store item alive for as long as the supplied root link exists.
(let ((target (cadr (command-line)))
      (root (caddr (command-line))))
  (with-store store
    (register-root store (list target) root)))
