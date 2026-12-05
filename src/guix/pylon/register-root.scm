(use-modules (guix store) (guix scripts build))

;; Keep a build result alive during temporary-HOME checks without activation.
(let ((target (cadr (command-line)))
      (root (caddr (command-line))))
  (with-store store
    (register-root store (list target) root)))
