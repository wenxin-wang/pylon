;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Fail-closed loader for private host configuration and lightweight anti-footgun
;;; SOPS YAML guard.
;;; Part of the `secrets' (explain) area:
;;; - Reads privacy/hosts/<host>.scm strictly as pure data via Guile (read),
;;;   NEVER eval/load, with file-size and recursion-depth caps.
;;; - Enforces path containment inside PYLON_PRIVATE_DIR (rejects `..' and
;;;   symlink escapes).
;;; - Provides a small, human-readable anti-footgun guard on SOPS YAML files
;;;   before importing them into /gnu/store via an immutable plain-file:
;;;   * Threat model: the private config repo is maintained by the human; this
;;;     guard catches accidental unencrypted or half-encrypted files before
;;;     reconfigure, and is NOT a full YAML parser against adversarial input.
;;;   * Requires a top-level `sops:' block, at least one `ENC[...]' value
;;;     outside `sops:', and no obvious unencrypted scalars outside `sops:'.
;;; - Error messages report only file path, line number / key name, and error
;;;   category; raw input lines and private field values are never printed.
(define-module (pylon system private-config)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (pylon utils file path)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (example-private-dir
            resolve-private-dir
            read-pure-datum-file
            private-file-path
            private-file-path-status
            optional-private-file-path
            load-host-private-config
            valid-alist?
            private-config-ref
            private-config-optional
            private-config-required
            read-and-validate-sops-yaml-status
            read-verified-sops-yaml
            assert-sops-encrypted-yaml!))

(define %max-private-datum-bytes (* 1024 1024))
(define %max-datum-depth 64)

(define (example-private-dir)
  (project-path "env/guix/hosts/fixtures/example-private"))

(define (directory-exists? path)
  (let ((st (false-if-exception (stat path))))
    (and st (eq? 'directory (stat:type st)))))

(define (resolve-private-dir)
  "Resolve the private host configuration root directory (fail-closed).
Requires PYLON_PRIVATE_DIR to name an existing absolute directory unless
PYLON_ALLOW_EXAMPLE_PRIVATE=1 is explicitly set, in which case the public
synthetic fixture directory is used."
  (let ((env-dir (getenv "PYLON_PRIVATE_DIR"))
        (allow-example? (equal? (getenv "PYLON_ALLOW_EXAMPLE_PRIVATE") "1")))
    (cond
     ((and env-dir (not (string-null? env-dir)))
      (unless (string-prefix? "/" env-dir)
        (error "PYLON_PRIVATE_DIR must be an absolute path"))
      (unless (directory-exists? env-dir)
        (error "PYLON_PRIVATE_DIR does not exist or is not a directory" env-dir))
      (let ((resolved (canonicalize-path env-dir))
            (fixture (example-private-dir)))
        (when (and (not allow-example?)
                   (directory-exists? fixture)
                   (string=? resolved (canonicalize-path fixture)))
          (error "Refusing built-in synthetic fixture directory without PYLON_ALLOW_EXAMPLE_PRIVATE=1"))
        resolved))
     (allow-example?
      (let ((fixture (example-private-dir)))
        (unless (directory-exists? fixture)
          (error "Synthetic example private fixture directory is missing" fixture))
        (canonicalize-path fixture)))
     (else
      (error "PYLON_PRIVATE_DIR is required (set PYLON_ALLOW_EXAMPLE_PRIVATE=1 only for synthetic fixture evaluation)")))))

(define* (pure-datum? value #:optional (depth 0))
  "Return #t iff VALUE contains only plain data atoms and lists/pairs within
the maximum recursion depth."
  (cond
   ((> depth %max-datum-depth) #f)
   ((or (null? value) (boolean? value) (symbol? value)
        (string? value) (exact-integer? value))
    #t)
   ((pair? value)
    (and (pure-datum? (car value) (+ depth 1))
         (pure-datum? (cdr value) (+ depth 1))))
   (else #f)))

(define (read-pure-datum-status path)
  "Read and validate PATH without raising while the datum is live on stack."
  (cond
   ((not (file-exists? path))
    (list 'err "Private config file does not exist" path))
   (else
    (let ((st (lstat path)))
      (cond
       ((not (eq? 'regular (stat:type st)))
        (list 'err "Private config file must be a regular file" path))
       ((> (stat:size st) %max-private-datum-bytes)
        (list 'err "Private config file exceeds size limit" path))
       (else
        (catch #t
          (lambda ()
            (call-with-input-file path
              (lambda (port)
                (let* ((datum (read port))
                       (extra (read port)))
                  (cond
                   ((eof-object? datum)
                    (list 'err "Private config file is empty" path))
                   ((not (eof-object? extra))
                    (list 'err "Private config file must contain exactly one datum" path))
                   ((not (pure-datum? datum))
                    (list 'err "Private config file contains disallowed datum type or depth" path))
                   (else (cons 'ok datum)))))))
          (lambda _
            (list 'err "Private config file contains invalid S-expression syntax" path)))))))))

(define (read-pure-datum-file path)
  "Read a single pure S-expression datum from PATH without eval or load."
  (let ((status (read-pure-datum-status path)))
    (if (eq? (car status) 'ok)
        (cdr status)
        (apply error (cdr status)))))

(define (safe-relative-path? rel)
  (and (string? rel)
       (not (string-null? rel))
       (not (string-prefix? "/" rel))
       (not (string-suffix? "/" rel))
       (not (member "" (string-split rel #\/)))
       (not (member ".." (string-split rel #\/)))
       (not (member "." (string-split rel #\/)))))

(define (path-within-dir? root candidate)
  (let ((prefix (if (string-suffix? "/" root) root (string-append root "/"))))
    (string-prefix? prefix candidate)))

(define (private-file-path-status private-dir rel-path)
  "Resolve REL-PATH strictly inside PRIVATE-DIR without raising, returning
(ok . resolved) or (err message arg ...)."
  (cond
   ((not (safe-relative-path? rel-path))
    (list 'err "Private file path must be a clean relative path" rel-path))
   (else
    (let* ((root (canonicalize-path private-dir))
           (joined (string-append root "/" rel-path)))
      (if (not (file-exists? joined))
          (list 'err "Required private file is missing" rel-path)
          (let ((resolved (canonicalize-path joined)))
            (cond
             ((not (path-within-dir? root resolved))
              (list 'err "Private file escapes PYLON_PRIVATE_DIR" rel-path))
             ((not (eq? 'regular (stat:type (stat resolved))))
              (list 'err "Private file must be a regular file" rel-path))
             (else (cons 'ok resolved)))))))))

(define (private-file-path private-dir rel-path)
  "Resolve REL-PATH strictly inside PRIVATE-DIR, verifying it exists and does
not escape PRIVATE-DIR through `..' or symlinks."
  (let ((status (private-file-path-status private-dir rel-path)))
    (if (eq? (car status) 'ok)
        (cdr status)
        (apply error (cdr status)))))

(define (optional-private-file-path rel-path)
  "For independent Home: return resolved REL-PATH under PYLON_PRIVATE_DIR if
the variable is set and the file exists; return #f when unset or absent.
Still rejects unsafe paths or symlink escapes when PYLON_PRIVATE_DIR is set."
  (unless (safe-relative-path? rel-path)
    (error "Optional private file path must be a clean relative path" rel-path))
  (let ((env-dir (getenv "PYLON_PRIVATE_DIR")))
    (if (and env-dir (not (string-null? env-dir)))
        (begin
          (unless (and (string-prefix? "/" env-dir) (directory-exists? env-dir))
            (error "PYLON_PRIVATE_DIR must be an existing absolute directory"))
          (let* ((root (canonicalize-path env-dir))
                 (joined (string-append root "/" rel-path)))
            (if (file-exists? joined)
                (let ((resolved (canonicalize-path joined)))
                  (unless (path-within-dir? root resolved)
                    (error "Private file escapes PYLON_PRIVATE_DIR" rel-path))
                  (unless (eq? 'regular (stat:type (stat resolved)))
                    (error "Private file must be a regular file" rel-path))
                  resolved)
                #f)))
        #f)))

(define (valid-alist? datum)
  "Return #t iff DATUM is a proper list of (symbol . value) pairs with unique keys."
  (and (list? datum)
       (every (lambda (entry)
                (and (pair? entry) (symbol? (car entry))))
              datum)
       (let ((keys (map car datum)))
         (= (length keys) (length (delete-duplicates keys eq?))))))

(define (format-key-path prefix key)
  (string-join (map symbol->string (append prefix (list key))) "."))

(define (validate-schema-status alist schema cfg-path prefix)
  "Validate ALIST against SCHEMA returning 'ok or a sanitized (err ...) list."
  (if (not (valid-alist? alist))
      (list 'err "Host private config section must be a unique-key symbol alist"
            cfg-path (if (null? prefix) "<root>"
                         (string-join (map symbol->string prefix) ".")))
      (let loop ((rules schema))
        (if (null? rules)
            'ok
            (let* ((rule (car rules))
                   (key (car rule))
                   (required? (cadr rule))
                   (kind (caddr rule))
                   (pair (assq key alist))
                   (kpath (format-key-path prefix key)))
              (cond
               ((not pair)
                (if required?
                    (list 'err "Missing required key in host private config" cfg-path kpath)
                    (loop (cdr rules))))
               ((procedure? kind)
                (if (kind (cdr pair))
                    (loop (cdr rules))
                    (list 'err "Invalid value type for host private config key" cfg-path kpath)))
               ((eq? kind 'alist)
                (let ((sub-schema (cadddr rule))
                      (val (cdr pair)))
                  (if (and (not required?) (not val))
                      (loop (cdr rules))
                      (let ((sub-status (validate-schema-status
                                         val sub-schema cfg-path
                                         (append prefix (list key)))))
                        (if (eq? sub-status 'ok)
                            (loop (cdr rules))
                            sub-status)))))
               ((eq? kind 'alist-list)
                (let ((sub-schema (cadddr rule))
                      (val (cdr pair)))
                  (if (not (list? val))
                      (list 'err "Invalid value type for host private config key" cfg-path kpath)
                      (let item-loop ((items val) (idx 0))
                        (if (null? items)
                            (loop (cdr rules))
                            (let ((sub-status
                                   (validate-schema-status
                                    (car items) sub-schema cfg-path
                                    (append prefix
                                            (list (string->symbol
                                                   (string-append (symbol->string key)
                                                                  "[" (number->string idx) "]")))))))
                              (if (eq? sub-status 'ok)
                                  (item-loop (cdr items) (+ idx 1))
                                  sub-status)))))))
               (else
                (list 'err "Unknown schema rule kind" cfg-path kpath))))))))

(define (validate-require-one-of-status datum groups cfg-path)
  (let loop ((rem groups))
    (if (null? rem)
        'ok
        (let ((keys (car rem)))
          (if (any (lambda (k)
                     (let ((p (assq k datum)))
                       (and p (cdr p))))
                   keys)
              (loop (cdr rem))
              (list 'err "Host private config must specify at least one required key"
                    cfg-path (string-join (map symbol->string keys) " | ")))))))

(define (read-validated-alist-status private-dir cfg-path schema require-one-of post-validate)
  (let ((status (read-pure-datum-status cfg-path)))
    (if (not (eq? (car status) 'ok))
        status
        (let ((datum (cdr status)))
          (cond
           ((not (valid-alist? datum))
            (list 'err "Host private config must be a unique-key symbol alist" cfg-path))
           (else
            (let ((schema-status
                   (if schema
                       (validate-schema-status datum schema cfg-path '())
                       'ok)))
              (if (not (eq? schema-status 'ok))
                  schema-status
                  (let ((one-of-status
                         (validate-require-one-of-status datum require-one-of cfg-path)))
                    (if (not (eq? one-of-status 'ok))
                        one-of-status
                        (let ((post-status
                               (if post-validate
                                   (post-validate private-dir datum)
                                   'ok)))
                          (if (eq? post-status 'ok)
                              (cons 'ok datum)
                              post-status))))))))))))

(define* (load-host-private-config host-name
                                   #:key
                                   (schema #f)
                                   (require-one-of '())
                                   (post-validate #f))
  "Load and validate privacy/hosts/<HOST-NAME>.scm from the resolved private
directory.  When SCHEMA, REQUIRE-ONE-OF, or POST-VALIDATE are supplied, all
checks run before returning so callers never hold raw private alists on the
stack when an error is raised.
Returns (values private-dir alist)."
  (unless (and (string? host-name)
               (not (string-null? host-name))
               (string-every (string->char-set "abcdefghijklmnopqrstuvwxyz0123456789-")
                             host-name))
    (error "Invalid host-name for private config" host-name))
  (let* ((private-dir (resolve-private-dir))
         (cfg-path (private-file-path
                    private-dir
                    (string-append "privacy/hosts/" host-name ".scm")))
         (status (read-validated-alist-status
                  private-dir cfg-path schema require-one-of post-validate)))
    (if (eq? (car status) 'ok)
        (values private-dir (cdr status))
        (apply error (cdr status)))))

(define* (private-config-ref alist key #:optional (default #f))
  (let ((pair (assq key alist)))
    (if pair (cdr pair) default)))

(define (raise-config-error message key)
  (error message key))

(define (private-config-optional alist key pred default)
  "Lookup optional KEY in ALIST; if present, assert (PRED value) without
keeping ALIST or the rejected value on the error stack."
  (let ((pair (assq key alist)))
    (cond
     ((not pair) default)
     ((pred (cdr pair)) (cdr pair))
     ;; Proper tail call drops ALIST/pair from the stack before raising.
     (else (raise-config-error
            "Invalid value type for optional host private config key" key)))))

(define (private-config-required alist key pred)
  "Lookup required KEY in ALIST and assert (PRED value) without keeping ALIST
or the rejected value on the error stack."
  (let ((pair (assq key alist)))
    (cond
     ((not pair)
      (raise-config-error "Missing required key in host private config" key))
     ((pred (cdr pair)) (cdr pair))
     (else (raise-config-error
            "Invalid value type for required host private config key" key)))))

;;; -------------------------------------------------------------------------
;;; Lightweight anti-footgun SOPS YAML guard
;;; -------------------------------------------------------------------------
;;; Threat model: the private config repo is maintained by the human.  This
;;; check is intentionally small and readable so the human can verify it in a
;;; couple of minutes: it guards against forgetting `sops -e` or leaving a
;;; field unencrypted before `reconfigure` copies the file into /gnu/store.
;;; It is NOT an adversarial YAML parser.

(define %sops-enc-regex
  (make-regexp
   "^ENC\\[AES256_GCM,data:[A-Za-z0-9+/=]+,iv:[A-Za-z0-9+/=]+,tag:[A-Za-z0-9+/=]+,type:(str|int|float|bool|bytes)\\]$"))

(define %block-scalar-header-re
  (make-regexp "^[|>]([1-9])?([+-])?$"))

(define (strip-cr line)
  (if (string-suffix? "\r" line)
      (string-drop-right line 1)
      line))

(define (leading-spaces line)
  (let ((len (string-length line)))
    (let loop ((i 0))
      (if (and (< i len) (char=? (string-ref line i) #\space))
          (loop (+ i 1))
          i))))

(define (strip-inline-comment s)
  "Strip an inline `# ...' comment preceded by whitespace (or at column 0)."
  (let ((len (string-length s)))
    (let loop ((i 0))
      (cond
       ((>= i len) (string-trim-right s))
       ((and (char=? (string-ref s i) #\#)
             (or (= i 0) (char-whitespace? (string-ref s (- i 1)))))
        (string-trim-right (substring s 0 i)))
       (else (loop (+ i 1)))))))

(define (unquote-simple s)
  "Strip one matching pair of outer single or double quotes if present."
  (let ((len (string-length s)))
    (if (and (>= len 2)
             (or (and (char=? (string-ref s 0) #\")
                      (char=? (string-ref s (- len 1)) #\"))
                 (and (char=? (string-ref s 0) #\')
                      (char=? (string-ref s (- len 1)) #\'))))
        (substring s 1 (- len 1))
        s)))

(define (sops-enc-value? raw)
  (let ((inner (unquote-simple (string-trim-both raw))))
    (and (not (string-null? inner))
         (not (not (regexp-exec %sops-enc-regex inner))))))

(define (split-yaml-key-value s)
  "If S contains a mapping separator (`:' at EOL or followed by space/tab),
return (cons key value); otherwise return #f."
  (let ((len (string-length s)))
    (let loop ((i 0))
      (cond
       ((>= i len) #f)
       ((and (char=? (string-ref s i) #\:)
             (or (= (+ i 1) len)
                 (char-whitespace? (string-ref s (+ i 1)))))
        (cons (string-trim-both (substring s 0 i))
              (string-trim-both (substring s (+ i 1)))))
       (else (loop (+ i 1)))))))

(define (read-and-validate-sops-yaml-status path)
  "Read PATH once, run the lightweight anti-footgun SOPS check on that exact
string, and return (ok . raw-text) or (err message arg ...) without leaking
file text in errors."
  (cond
   ((not (and (string? path) (file-exists? path)
              (eq? 'regular (stat:type (lstat path)))))
    (list 'err "SOPS secret file must be an existing regular file" path))
   ((> (stat:size (lstat path)) %max-private-datum-bytes)
    (list 'err "SOPS secret file exceeds size limit" path))
   (else
    (let* ((raw-text (call-with-input-file path get-string-all))
           (lines (string-split raw-text #\newline))
           (has-sops? #f)
           (in-sops? #f)
           (enc-count 0)
           (block-indent #f)
           (block-lineno #f)
           (block-parts '()))
      (define (finish-block!)
        (let ((joined (string-concatenate (reverse block-parts)))
              (ln block-lineno))
          (set! block-indent #f)
          (set! block-lineno #f)
          (set! block-parts '())
          (if (sops-enc-value? joined)
              (begin (set! enc-count (+ enc-count 1)) 'ok)
              (list 'err "Refusing unencrypted block value in SOPS file" path ln))))

      (let loop ((rem lines) (lineno 1))
        (if (null? rem)
            (let ((blk (if block-indent (finish-block!) 'ok)))
              (cond
               ((not (eq? blk 'ok)) blk)
               ((not has-sops?)
                (list 'err "SOPS secret file is missing top-level sops metadata block" path))
               ((<= enc-count 0)
                (list 'err "SOPS secret file contains no ENC[...] values outside sops:" path))
               (else (cons 'ok raw-text))))
            (let* ((line (strip-cr (car rem)))
                   (indent (leading-spaces line))
                   (trimmed (string-trim-both line))
                   (clean (strip-inline-comment trimmed)))
              (cond
               ;; Inside a multi-line block scalar (`|' or `>') for a business value,
               ;; `# ...' lines are literal block content, not comments; only skip
               ;; truly blank lines.
               ((and block-indent (string-null? trimmed))
                (loop (cdr rem) (+ lineno 1)))
               ((and block-indent (> indent block-indent))
                (set! block-parts (cons trimmed block-parts))
                (loop (cdr rem) (+ lineno 1)))
               (block-indent
                (let ((blk (finish-block!)))
                  (if (eq? blk 'ok)
                      (loop rem lineno) ; re-process current line outside block
                      blk)))
               ;; Blank lines and comments outside block scalars.
               ((string-null? clean)
                (loop (cdr rem) (+ lineno 1)))
               ;; Skip YAML document start marker.
               ((string=? clean "---")
                (loop (cdr rem) (+ lineno 1)))
               ;; Top-level `sops:' metadata block.
               ((and (= indent 0) (string=? clean "sops:"))
                (set! has-sops? #t)
                (set! in-sops? #t)
                (loop (cdr rem) (+ lineno 1)))
               ((and in-sops? (> indent 0))
                (loop (cdr rem) (+ lineno 1)))
               (else
                (set! in-sops? #f)
                (let ((body (cond
                             ((string=? clean "-") "")
                             ((string-prefix? "- " clean)
                              (string-trim-both (substring clean 2)))
                             (else clean))))
                  (cond
                   ((string-null? body)
                    (loop (cdr rem) (+ lineno 1)))
                   ((split-yaml-key-value body)
                    => (lambda (kv)
                         (let ((val (cdr kv)))
                           (cond
                            ((string-null? val)
                             (loop (cdr rem) (+ lineno 1))) ; nested mapping container
                            ((regexp-exec %block-scalar-header-re val)
                             (set! block-indent indent)
                             (set! block-lineno lineno)
                             (set! block-parts '())
                             (loop (cdr rem) (+ lineno 1)))
                            ((sops-enc-value? val)
                             (set! enc-count (+ enc-count 1))
                             (loop (cdr rem) (+ lineno 1)))
                            (else
                             (list 'err "Refusing unencrypted value in SOPS file" path lineno))))))
                   ((regexp-exec %block-scalar-header-re body)
                    (set! block-indent indent)
                    (set! block-lineno lineno)
                    (set! block-parts '())
                    (loop (cdr rem) (+ lineno 1)))
                   ((sops-enc-value? body)
                    (set! enc-count (+ enc-count 1))
                    (loop (cdr rem) (+ lineno 1)))
                   (else
                    (list 'err "Refusing unencrypted value in SOPS file" path lineno)))))))))))))

(define (read-verified-sops-yaml path)
  "Read PATH once, run the anti-footgun SOPS guard, and return that exact
verified string without keeping rejected file text on the error stack."
  (let ((status (read-and-validate-sops-yaml-status path)))
    (if (eq? (car status) 'ok)
        (cdr status)
        (apply error (cdr status)))))

(define (assert-sops-encrypted-yaml! path)
  "Verify that PATH passes the anti-footgun SOPS YAML guard."
  (read-verified-sops-yaml path)
  #t)
