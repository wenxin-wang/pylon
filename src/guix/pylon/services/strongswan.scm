;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; On-demand or at-boot IKEv2 strongSwan connections.
;;; Three-way separation:
;;; 1. Public protocol template (env/strongswan/road-warrior-all-tunnel.conf.tmpl)
;;; 2. B-class runtime private topology (PRIVATE-CONFIG-DIR/<name>.conf, root:root 0600,
;;;    NEVER copied into /gnu/store: remote_addrs, remote_port, local.id, local.eap_id, remote.id)
;;; 3. SOPS credential secret (/run/secrets/..., root:root 0400: secrets.eap-* password only)
(define-module (pylon services strongswan)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages vpn)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (pylon services logs)
  #:use-module (pylon utils file path)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-14)
  #:export (strongswan-services))

(define (strongswan-daemon-configuration)
  (mixed-text-file "strongswan.conf"
    "charon {
  # Keeping the virtual IP on lo survives NetworkManager link flaps on suspend.
  install_virtual_ip_on = lo
  load = random nonce aes sha1 sha2 md4 hmac kdf pem pkcs1 pkcs8 x509 constraints pubkey openssl kernel-netlink socket-default vici resolve eap-identity eap-mschapv2 eap-md5 eap-tls eap-ttls eap-peap
  plugins {
    vici {
      socket = unix:///run/strongswan-charon.vici
    }
    resolve {
      resolvconf {
        path = \"" (file-append openresolv "/sbin/resolvconf") " -x\"
        iface = lo.strongswan-charon
      }
    }
  }
  filelog {
    stderr {
      default = 1
      ike_name = yes
    }
  }
  syslog {
    daemon {
      default = -1
    }
    auth {
      default = -1
    }
  }
}\n"))

(define charon-log-file "/var/log/strongswan/charon.log")

(define (strongswan-public-connections names)
  (let ((template
         (local-file (project-path "env/strongswan/road-warrior-all-tunnel.conf.tmpl"))))
    (computed-file "strongswan-connections.conf"
      #~(begin
          (use-modules (ice-9 textual-ports) (ice-9 string-fun))
          (let ((text (call-with-input-file #$template get-string-all)))
            (call-with-output-file #$output
              (lambda (port)
                (for-each
                 (lambda (name)
                   (display (string-replace-substring text "@NAME@" name) port))
                 '#$names))))))))

(define* (strongswan-services connections
                              #:key
                              (at-boot '())
                              (private-config-dir "/etc/pylon-private/strongswan"))
  "CONNECTIONS is an alist of public connection names to root-only SOPS secrets.
Each connection merges three files at swanctl load time (in include order):
  1. The public road-warrior template (defaults)
  2. PRIVATE-CONFIG-DIR/<name>.conf (B-class runtime private topology, root:root 0600,
     outside /gnu/store, overrides defaults)
  3. The SOPS-decrypted secret file under /run/secrets (root:root 0400).
Set PRIVATE-CONFIG-DIR to #f only for legacy full-config SOPS secrets."
  (let* ((names (map car connections))
         (files (map (lambda (entry) (sops-secret->secret-file (cdr entry)))
                     connections))
         (private-files
          (map (lambda (name)
                 (and private-config-dir
                      (string-append private-config-dir "/" name ".conf")))
               names))
         (swanctl (file-append strongswan "/sbin/swanctl"))
         (sh (file-append bash-minimal "/bin/sh"))
         (getent (file-append glibc "/bin/getent"))
         (daemon-config (strongswan-daemon-configuration))
         (config
          (mixed-text-file "swanctl.conf"
            "authorities {\n  isrg-x1 {\n    cacert = "
            (file-append nss-certs "/etc/ssl/certs/ISRG_Root_X1.pem")
            "\n  }\n  isrg-x2 {\n    cacert = "
            (file-append nss-certs "/etc/ssl/certs/ISRG_Root_X2.pem")
            "\n  }\n}\n"
            ;; Load public defaults first so B-class runtime private topology and
            ;; SOPS secrets override defaults cleanly (matching swanctl include semantics).
            "include " (strongswan-public-connections names) "\n"
            (string-concatenate
             (filter-map (lambda (pfile)
                           (and pfile (string-append "include " pfile "\n")))
                         private-files))
            (string-concatenate
             (map (lambda (file) (string-append "include " file "\n")) files))))
         (uri "unix:///run/strongswan-charon.vici"))
    (when (and private-config-dir
               (not (and (string? private-config-dir)
                         (string-prefix? "/" private-config-dir))))
      (error "private-config-dir must be an absolute path or #f"))
    (unless (and (= (length names) (length (delete-duplicates names)))
                 (every (lambda (name)
                          (and (string? name) (positive? (string-length name))
                               (string-every
                                (lambda (c)
                                  (char-set-contains? char-set:ascii c)) name)
                               (string-every
                                (lambda (c) (or (char-alphabetic? c)
                                                (char-numeric? c)
                                                (memv c '(#\- #\_)))) name)))
                        names))
      (error "VPN names must be unique ASCII letters, digits, hyphens or underscores"))
    (unless (every (lambda (name) (member name names)) at-boot)
      (error "Boot VPN names must name connections"))
    (for-each
     (lambda (entry)
       (let ((secret (cdr entry)))
         (unless (and (string=? (sops-secret-user secret) "root")
                      (string=? (sops-secret-group secret) "root")
                      (= (sops-secret-permissions secret) #o400))
           (error "VPN secrets must be root:root 0400"))))
     connections)
    (list
     (simple-service 'strongswan-tools profile-service-type
                     (list strongswan openresolv))
     (simple-service 'strongswan-on-demand shepherd-root-service-type
       (cons
        (shepherd-service
         (provision '(strongswan-charon))
         (requirement '(user-processes networking))
         (auto-start? #f)
         (respawn? #f)
         (documentation "On-demand strongSwan VICI daemon.")
         (start #~(make-forkexec-constructor
                   (list #$(file-append strongswan "/libexec/ipsec/charon"))
                   #:environment-variables
                   (list (string-append "STRONGSWAN_CONF=" #$daemon-config))
                   #:log-file #$charon-log-file))
         (stop #~(make-kill-destructor)))
        (map
         (lambda (name file pfile)
           (define boot? (and (member name at-boot) #t))
           (shepherd-service
            (provision (list (string->symbol (string-append "vpn-" name))))
            (requirement '(strongswan-charon sops-secrets))
            (auto-start? boot?)
            (respawn? #f)
            (documentation
             (string-append (if boot? "Connect VPN " "Manually connect VPN ")
                            name "."))
            (modules '((ice-9 textual-ports) (ice-9 popen) (ice-9 regex)
                       (srfi srfi-13)))
            (start
             #~(lambda _
                 (define (run . args)
                   (zero? (apply system* #$swanctl
                                 (append args (list "--uri" #$uri)))))
                 (define (assert-root-private-dir dir)
                   (unless (file-exists? dir)
                     (error "Missing B-class runtime strongSwan private directory" dir))
                   (let ((st (lstat dir)))
                     (unless (and (eq? 'directory (stat:type st))
                                  (zero? (stat:uid st))
                                  (zero? (stat:gid st))
                                  (zero? (logand #o022 (stat:perms st))))
                       (error "B-class strongSwan private directory must be root:root without group/other write"
                              dir))))
                 (define (assert-root-private-file path)
                   (assert-root-private-dir (dirname path))
                   (unless (file-exists? path)
                     (error "Missing B-class runtime strongSwan private config" path))
                   (let ((st (lstat path)))
                     (unless (and (eq? 'regular (stat:type st))
                                  (zero? (stat:uid st))
                                  (zero? (stat:gid st))
                                  (zero? (logand #o077 (stat:perms st))))
                       (error "B-class strongSwan private config must be root:root 0600/0400 regular file"
                              path))))
                 ;; Validate EVERY private file included by swanctl.conf before
                 ;; loading connections/creds so multi-connection setups cannot
                 ;; ingest an unverified peer config.
                 (for-each assert-root-private-file
                           '#$(filter identity private-files))
                 (when (string-contains (call-with-input-file #$file get-string-all)
                                        "REPLACE_WITH_PASSWORD")
                   (error "Set the VPN password with SOPS before starting" #$name))
                 (let wait ((remaining 50))
                   (unless (file-exists? "/run/strongswan-charon.vici")
                     (if (zero? remaining)
                         (error "Timed out waiting for charon")
                         (begin (usleep 100000) (wait (- remaining 1))))))
                 ;; Wait for DNS on at-boot connections, reading remote_addrs from
                 ;; the B-class runtime config first (falling back to SOPS secret).
                 (when #$boot?
                   (let* ((extract-host
                           (lambda (path)
                             (and path (file-exists? path)
                                  (let ((m (string-match
                                            "remote_addrs[ \t]*=[ \t]*\"?([^ \t\n,\"]+)"
                                            (call-with-input-file path get-string-all))))
                                    (and m (match:substring m 1))))))
                          (host (or (extract-host #$pfile)
                                    (extract-host #$file)))
                          (deadline (+ (current-time) 600)))
                     (define (resolves?)
                       (zero? (system* #$sh "-c" "\"$0\" ahosts \"$1\" >/dev/null 2>&1"
                                       #$getent host)))
                     (when (and host (not (resolves?)))
                       (format #t "VPN ~a: waiting for its server name to resolve~%"
                               #$name)
                       (let wait ()
                         (when (< (current-time) deadline)
                           (sleep 5)
                           (unless (resolves?) (wait)))))))
                 (and (run "--load-creds" "--noprompt" "--file" #$config)
                      (run "--load-authorities" "--file" #$config)
                      (run "--load-conns" "--file" #$config)
                      (or (run "--initiate" "--child" #$name "--timeout" "30")
                          #$boot?
                          (begin
                            (run "--terminate" "--ike" #$name "--timeout" "10")
                            #f)))))
            (stop
             #~(lambda _
                 (if (zero? (system* #$swanctl "--terminate" "--ike" #$name
                                     "--timeout" "10" "--uri" #$uri))
                     #f
                     (let* ((port (open-pipe* OPEN_READ #$swanctl "--list-sas"
                                              "--ike" #$name
                                              "--uri" #$uri))
                            (output (get-string-all port))
                            (status (close-pipe port)))
                       (not (and (zero? status)
                                 (string-null? (string-trim-both output))))))))))
         names files private-files)))
     (simple-service 'strongswan-log service-log-service-type
                     (list (service-log (name "strongswan")))))))
