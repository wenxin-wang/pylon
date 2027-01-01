;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Fail-closed loader for private host configuration and strict SOPS YAML guard.
;;; Part of the `secrets' (explain) area:
;;; - Reads privacy/hosts/<host>.scm strictly as pure data via Guile (read),
;;;   NEVER eval/load, with file-size and recursion-depth caps.
;;; - Enforces path containment inside PYLON_PRIVATE_DIR (rejects `..' and
;;;   symlink escapes).
;;; - Validates single-document block YAML SOPS files before local-file imports
;;;   them into /gnu/store:
;;;   * Rejects multi-document YAML (`---` after content or `...`).
;;;   * Requires exactly one unquoted top-level `sops:` mapping whose direct
;;;     child keys belong to the known SOPS metadata allowlist.
;;;   * Requires every non-`sops` business leaf scalar to match a strict SOPS
;;;     `ENC[...]` ciphertext token (rejecting plaintext, null/empty, flow
;;;     collections, concatenated tokens, and mixed plaintext+ciphertext).
;;; - Error messages report only file path, line number / key name, and error
;;;   category; raw input lines and values are NEVER printed to stderr/logs.
(define-module (pylon system private-config)
  #:use-module (ice-9 rdelim)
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
      (canonicalize-path env-dir))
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
;;; Strict per-leaf SOPS YAML ciphertext validator
;;; -------------------------------------------------------------------------

;; Known top-level keys inside the SOPS `sops:` metadata block.
(define %allowed-sops-metadata-keys
  '("age"
    "pgp"
    "kms"
    "gcp_kms"
    "azure_kv"
    "hc_vault"
    "lastmodified"
    "mac"
    "unencrypted_suffix"
    "encrypted_suffix"
    "unencrypted_regex"
    "encrypted_regex"
    "version"
    "shamir_threshold"
    "mac_only_encrypted"
    "key_groups"))

(define %sops-enc-regex
  (make-regexp
   "^ENC\\[AES256_GCM,data:[A-Za-z0-9+/=]+,iv:[A-Za-z0-9+/=]+,tag:[A-Za-z0-9+/=]+,type:(str|int|float|bool|bytes)\\]$"))

(define (disallowed-yaml-break-char? ch)
  (let ((cp (char->integer ch)))
    (or (= cp 0)        ; NUL
        (= cp #x0d)     ; bare CR (after CRLF stripping)
        (= cp #x85)     ; Unicode NEL
        (= cp #x2028)   ; Unicode Line Separator
        (= cp #x2029)))) ; Unicode Paragraph Separator

(define (yaml-doc-start-marker? trimmed)
  (or (string=? trimmed "---")
      (string-prefix? "--- " trimmed)
      (string-prefix? "---\t" trimmed)))

(define (yaml-doc-end-marker? trimmed)
  (or (string=? trimmed "...")
      (string-prefix? "... " trimmed)
      (string-prefix? "...\t" trimmed)))

(define (strip-cr line)
  (if (string-suffix? "\r" line)
      (string-drop-right line 1)
      line))

(define (count-leading-spaces line)
  "Return leading space count, or #f if a tab character is used for indentation."
  (let ((len (string-length line)))
    (let loop ((i 0))
      (cond
       ((>= i len) i)
       ((char=? (string-ref line i) #\space) (loop (+ i 1)))
       ((char=? (string-ref line i) #\tab) #f)
       (else i)))))

(define (strip-yaml-comment raw)
  "Strip an unquoted trailing # comment from a single YAML value string."
  (let ((len (string-length raw)))
    (let loop ((i 0) (quote-char #f))
      (cond
       ((>= i len) (string-trim-right raw))
       (quote-char
        (let ((ch (string-ref raw i)))
          (cond
           ((and (char=? quote-char #\") (char=? ch #\\) (< (+ i 1) len))
            (loop (+ i 2) quote-char))
           ((and (char=? quote-char #\') (char=? ch #\')
                 (< (+ i 1) len) (char=? (string-ref raw (+ i 1)) #\'))
            (loop (+ i 2) quote-char))
           ((char=? ch quote-char)
            (loop (+ i 1) #f))
           (else (loop (+ i 1) quote-char)))))
       (else
        (let ((ch (string-ref raw i)))
          (cond
           ((or (char=? ch #\") (char=? ch #\'))
            (loop (+ i 1) ch))
           ((and (char=? ch #\#)
                 (or (= i 0) (char-whitespace? (string-ref raw (- i 1)))))
            (string-trim-right (substring raw 0 i)))
           (else (loop (+ i 1) #f)))))))))

(define (extract-single-quoted-or-plain-scalar raw)
  "If RAW is a single balanced quoted scalar (with no internal unescaped quotes
or trailing tokens) or a plain unquoted scalar, return its inner string;
otherwise return #f."
  (let ((s (string-trim-both raw)))
    (cond
     ((string-null? s) #f)
     ((char=? (string-ref s 0) #\")
      (and (>= (string-length s) 2)
           (char=? (string-ref s (- (string-length s) 1)) #\")
           (let ((inner (substring s 1 (- (string-length s) 1))))
             ;; SOPS ENC[...] tokens never contain quotes or backslashes.
             (and (not (string-index inner #\"))
                  (not (string-index inner #\\))
                  inner))))
     ((char=? (string-ref s 0) #\')
      (and (>= (string-length s) 2)
           (char=? (string-ref s (- (string-length s) 1)) #\')
           (let ((inner (substring s 1 (- (string-length s) 1))))
             ;; Reject doubled/embedded single quotes.
             (and (not (string-index inner #\'))
                  inner))))
     (else s))))

(define (sops-enc-token? raw)
  "Return #t iff RAW is a single strict SOPS ENC[...] ciphertext scalar."
  (let ((inner (extract-single-quoted-or-plain-scalar raw)))
    (and (string? inner)
         (not (not (regexp-exec %sops-enc-regex inner))))))

(define %block-scalar-header-re
  (make-regexp "^[|>]([1-9])?([+-])?$"))

(define (yaml-block-scalar-header? val)
  (and (string? val)
       (not (not (regexp-exec %block-scalar-header-re val)))))

(define (split-yaml-mapping-line trimmed)
  "If TRIMMED is `key: value' or `key:', return (list key quoted? val), else #f.
Strips unquoted # comments BEFORE locating the mapping separator so a colon
inside an end-of-line comment can never split a plaintext scalar into key:value."
  (let* ((uncommented (strip-yaml-comment trimmed))
         (len (string-length uncommented)))
    (if (= len 0)
        #f
        (let ((starts-quoted? (or (char=? (string-ref uncommented 0) #\")
                                  (char=? (string-ref uncommented 0) #\'))))
          (let loop ((i 0) (quote-char #f))
            (cond
             ((>= i len) #f)
             (quote-char
              (let ((ch (string-ref uncommented i)))
                (cond
                 ((and (char=? quote-char #\") (char=? ch #\\) (< (+ i 1) len))
                  (loop (+ i 2) quote-char))
                 ((and (char=? quote-char #\') (char=? ch #\')
                       (< (+ i 1) len) (char=? (string-ref uncommented (+ i 1)) #\'))
                  (loop (+ i 2) quote-char))
                 ((char=? ch quote-char) (loop (+ i 1) #f))
                 (else (loop (+ i 1) quote-char)))))
             (else
              (let ((ch (string-ref uncommented i)))
                (cond
                 ((or (char=? ch #\") (char=? ch #\'))
                  (loop (+ i 1) ch))
                 ((and (char=? ch #\:)
                       (or (= (+ i 1) len)
                           (char-whitespace? (string-ref uncommented (+ i 1)))))
                  (let* ((raw-key (string-trim-both (substring uncommented 0 i)))
                         (key (extract-single-quoted-or-plain-scalar raw-key))
                         (val (string-trim-both (substring uncommented (+ i 1)))))
                    (and (string? key) (not (string-null? key))
                         (list key starts-quoted? val))))
                 (else (loop (+ i 1) #f)))))))))))

(define (split-yaml-lines-checked raw-text path)
  "Split RAW-TEXT on LF into ((lineno . line) ...), stripping at most one
trailing CR only on LF-terminated lines (CRLF), and reject bare CR, NUL, or
Unicode line breaks."
  (let* ((ends-with-lf? (string-suffix? "\n" raw-text))
         (raw-lines (string-split raw-text #\newline))
         (lines (if (and ends-with-lf?
                         (pair? raw-lines)
                         (string-null? (last raw-lines)))
                    (drop-right raw-lines 1)
                    raw-lines)))
    (let loop ((rem lines) (lineno 1) (acc '()))
      (if (null? rem)
          (cons 'ok (reverse acc))
          (let* ((has-lf? (or (pair? (cdr rem)) ends-with-lf?))
                 (line (if has-lf? (strip-cr (car rem)) (car rem))))
            (if (string-any disallowed-yaml-break-char? line)
                (list 'err "Refusing non-standard line break or control character in SOPS file"
                      path lineno)
                (loop (cdr rem) (+ lineno 1)
                      (cons (cons lineno line) acc))))))))

(define (read-and-validate-sops-yaml-status path)
  "Read PATH once, validate that exact string as single-document block-YAML
SOPS ciphertext, and return (ok . raw-text) or (err message arg ...), never
throwing while file text is live on the stack."
  (cond
   ((not (and (string? path) (file-exists? path)
              (eq? 'regular (stat:type (lstat path)))))
    (list 'err "SOPS secret file must be an existing regular file" path))
   ((> (stat:size (lstat path)) %max-private-datum-bytes)
    (list 'err "SOPS secret file exceeds size limit" path))
   (else
    (let* ((raw-text (call-with-input-file path get-string-all))
           (split-res (split-yaml-lines-checked raw-text path)))
      (if (not (eq? (car split-res) 'ok))
          split-res
          (let ((numbered-lines (cdr split-res))
                (seen-doc-start? #f)
                (seen-content? #f)
                (has-sops-section? #f)
                (business-leaf-count 0)
                (in-sops-section? #f)
                (sops-indent 0)
                (sops-child-indent #f))
            (define (read-block-scalar rest parent-indent)
              (let loop ((rem rest) (parts '()))
                (if (null? rem)
                    (cons (string-trim-both (string-join (reverse parts) "")) '())
                    (let* ((entry (car rem))
                           (ln-num (car entry))
                           (ln (cdr entry))
                           (trimmed (string-trim-both ln)))
                      (if (string-null? trimmed)
                          (loop (cdr rem) parts)
                          (let ((ind (count-leading-spaces ln)))
                            (cond
                             ((not ind) (cons (list 'err "Tabs are not allowed for YAML indentation in SOPS files" path ln-num) '()))
                             ((> ind parent-indent) (loop (cdr rem) (cons trimmed parts)))
                             (else (cons (string-trim-both (string-join (reverse parts) "")) rem)))))))))

            (define (next-content-indent rest)
              (let loop ((rem rest))
                (if (null? rem)
                    -1
                    (let* ((entry (car rem))
                           (ln (cdr entry))
                           (trimmed (string-trim-both ln)))
                      (cond
                       ((or (string-null? trimmed) (string-prefix? "#" trimmed))
                        (loop (cdr rem)))
                       ((or (yaml-doc-start-marker? trimmed)
                            (yaml-doc-end-marker? trimmed))
                        -1)
                       (else (or (count-leading-spaces ln) -1)))))))

            (let loop ((rem numbered-lines))
              (if (null? rem)
                  (cond
                   ((not has-sops-section?)
                    (list 'err "SOPS secret file is missing top-level sops metadata section" path))
                   ((<= business-leaf-count 0)
                    (list 'err "SOPS secret file contains no encrypted business fields" path))
                   (else (cons 'ok raw-text)))
                  (let* ((entry (car rem))
                         (lineno (car entry))
                         (line (cdr entry))
                         (rest (cdr rem))
                         (trimmed (string-trim-both line)))
                    (cond
                     ((or (string-null? trimmed) (string-prefix? "#" trimmed))
                      (loop rest))
                     ((yaml-doc-start-marker? trimmed)
                      (if (or seen-content? seen-doc-start?)
                          (list 'err "Refusing multi-document YAML in SOPS file" path lineno)
                          (begin
                            (set! seen-doc-start? #t)
                            (loop rest))))
                     ((yaml-doc-end-marker? trimmed)
                      (list 'err "Refusing YAML document-end marker in SOPS file" path lineno))
                     (else
                      (set! seen-content? #t)
                      (let ((indent (count-leading-spaces line)))
                        (if (not indent)
                            (list 'err "Tabs are not allowed for YAML indentation in SOPS files" path lineno)
                            (begin
                              (when (and in-sops-section? (<= indent sops-indent))
                                (set! in-sops-section? #f))
                              (cond
                               (in-sops-section?
                                (unless sops-child-indent
                                  (set! sops-child-indent indent))
                                (cond
                                 ((< indent sops-child-indent)
                                  (list 'err "Refusing inconsistent indentation inside sops metadata section"
                                        path lineno))
                                 ((= indent sops-child-indent)
                                  (let ((kv (split-yaml-mapping-line trimmed)))
                                    (if (and kv
                                             (not (cadr kv))
                                             (member (car kv) %allowed-sops-metadata-keys))
                                        (loop rest)
                                        (list 'err "Refusing unknown key inside sops metadata section"
                                              path lineno))))
                                 (else (loop rest))))
                               ;; Sequence item
                               ((or (string=? trimmed "-")
                                    (string-prefix? "- " trimmed))
                                (let* ((after-dash (if (string=? trimmed "-")
                                                       ""
                                                       (substring trimmed 2)))
                                       (extra-spaces (or (count-leading-spaces after-dash) 0))
                                       (item-col (+ indent 2 extra-spaces))
                                       (item (strip-yaml-comment
                                              (string-trim-both after-dash))))
                                  (cond
                                   ((string-null? item)
                                    (if (> (next-content-indent rest) indent)
                                        (loop rest)
                                        (list 'err "Refusing empty YAML sequence item in SOPS file" path lineno)))
                                   ((yaml-block-scalar-header? item)
                                    (let* ((res (read-block-scalar rest indent))
                                           (val (car res)))
                                      (cond
                                       ((and (pair? val) (eq? (car val) 'err)) val)
                                       ((sops-enc-token? val)
                                        (set! business-leaf-count (+ business-leaf-count 1))
                                        (loop (cdr res)))
                                       (else (list 'err "Refusing unencrypted block scalar in SOPS file" path lineno)))))
                                   ((split-yaml-mapping-line item)
                                    => (lambda (kv)
                                         (let ((val (caddr kv)))
                                           (cond
                                            ((string-null? val)
                                             ;; Child of `- key:' must be strictly more indented than `key'.
                                             (if (> (next-content-indent rest) item-col)
                                                 (loop rest)
                                                 (list 'err "Refusing empty mapping value in SOPS file" path lineno)))
                                            ((yaml-block-scalar-header? val)
                                             (let* ((res (read-block-scalar rest indent))
                                                    (bval (car res)))
                                               (cond
                                                ((and (pair? bval) (eq? (car bval) 'err)) bval)
                                                ((sops-enc-token? bval)
                                                 (set! business-leaf-count (+ business-leaf-count 1))
                                                 (loop (cdr res)))
                                                (else (list 'err "Refusing unencrypted block scalar in SOPS file" path lineno)))))
                                            ((sops-enc-token? val)
                                             (set! business-leaf-count (+ business-leaf-count 1))
                                             (loop rest))
                                            (else (list 'err "Refusing unencrypted scalar in SOPS file" path lineno))))))
                                   ((sops-enc-token? item)
                                    (set! business-leaf-count (+ business-leaf-count 1))
                                    (loop rest))
                                   (else (list 'err "Refusing unencrypted sequence scalar in SOPS file" path lineno)))))
                               ;; Mapping entry
                               ((split-yaml-mapping-line trimmed)
                                => (lambda (kv)
                                     (let ((key (car kv))
                                           (quoted-key? (cadr kv))
                                           (val (caddr kv)))
                                       (cond
                                        ((and (= indent 0) (string=? key "sops"))
                                         (cond
                                          (quoted-key?
                                           (list 'err "Top-level sops metadata key must not be quoted" path lineno))
                                          (has-sops-section?
                                           (list 'err "Duplicate top-level sops metadata section" path lineno))
                                          ((not (string-null? val))
                                           (list 'err "Top-level sops metadata must be a mapping" path lineno))
                                          ((<= (next-content-indent rest) indent)
                                           (list 'err "Top-level sops metadata section is empty" path lineno))
                                          (else
                                           (set! has-sops-section? #t)
                                           (set! in-sops-section? #t)
                                           (set! sops-indent indent)
                                           (set! sops-child-indent #f)
                                           (loop rest))))
                                        ((string-null? val)
                                         (if (> (next-content-indent rest) indent)
                                             (loop rest)
                                             (list 'err "Refusing empty/null business key in SOPS file" path lineno)))
                                        ((yaml-block-scalar-header? val)
                                         (let* ((res (read-block-scalar rest indent))
                                                (bval (car res)))
                                           (cond
                                            ((and (pair? bval) (eq? (car bval) 'err)) bval)
                                            ((sops-enc-token? bval)
                                             (set! business-leaf-count (+ business-leaf-count 1))
                                             (loop (cdr res)))
                                            (else (list 'err "Refusing unencrypted block scalar in SOPS file" path lineno)))))
                                        ((sops-enc-token? val)
                                         (set! business-leaf-count (+ business-leaf-count 1))
                                         (loop rest))
                                        (else
                                         (list 'err "Refusing unencrypted business scalar in SOPS file" path lineno))))))
                               (else
                                (list 'err "Refusing unsupported or unparseable YAML syntax in SOPS file"
                                      path lineno)))))))))))))))))

(define (read-verified-sops-yaml path)
  "Read PATH once, verify it as single-document block-YAML SOPS ciphertext,
and return that exact verified string.  File contents are never live on the
stack when raising so even full Guile backtraces cannot leak rejected plaintext."
  (let ((status (read-and-validate-sops-yaml-status path)))
    (if (eq? (car status) 'ok)
        (cdr status)
        (apply error (cdr status)))))

(define (assert-sops-encrypted-yaml! path)
  "Verify that PATH is a single-document block-YAML SOPS file."
  (read-verified-sops-yaml path)
  #t)
