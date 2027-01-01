;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; On-demand or at-boot IKEv2 strongSwan connections.
;;; Clean two-way privacy/secret separation:
;;; 1. Public protocol template (env/strongswan/road-warrior-all-tunnel.conf.tmpl)
;;; 2. Declarative private topology (from $PYLON_PRIVATE_DIR/privacy/hosts/<host>.scm,
;;;    generated into swanctl.conf at build time: remote_addrs, remote_port,
;;;    local.id, local.eap_id, remote.id)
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
  #:use-module (guix records)
  #:use-module (pylon services logs)
  #:use-module (pylon utils file path)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-14)
  #:export (strongswan-connection
            strongswan-connection?
            strongswan-connection-name
            strongswan-connection-secret
            strongswan-connection-remote-addrs
            strongswan-connection-remote-port
            strongswan-connection-local-id
            strongswan-connection-local-eap-id
            strongswan-connection-remote-id
            safe-swanctl-value?
            strongswan-services))

(define-record-type* <strongswan-connection>
  strongswan-connection make-strongswan-connection
  strongswan-connection?
  (name         strongswan-connection-name)
  (secret       strongswan-connection-secret)
  (remote-addrs strongswan-connection-remote-addrs (default #f))
  (remote-port  strongswan-connection-remote-port (default #f))
  (local-id     strongswan-connection-local-id (default #f))
  (local-eap-id strongswan-connection-local-eap-id (default #f))
  (remote-id    strongswan-connection-remote-id (default #f)))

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

(define (safe-swanctl-value? val)
  "Reject newlines, control chars, braces, quotes, backslashes, `#', and `;' so
declarative topology values cannot break or inject swanctl.conf syntax."
  (and (string? val)
       (not (string-null? (string-trim-both val)))
       (string-every
        (lambda (ch)
          (let ((cp (char->integer ch)))
            (and (>= cp 33) (<= cp 126)
                 (not (memv ch '(#\{ #\} #\" #\\ #\# #\;))))))
        val)))

(define (valid-port? port)
  (and (exact-integer? port) (<= 1 port 65535)))

(define (first-remote-host remote-addrs)
  "Extract the first hostname/IP from a comma-separated remote_addrs string."
  (and (string? remote-addrs)
       (let* ((parts (string-split remote-addrs #\,))
              (first (and (pair? parts) (string-trim-both (car parts)))))
         (and first (not (string-null? first)) first))))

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

(define (format-connection-topology conn)
  "Render declarative topology overrides for CONN as a swanctl.conf snippet."
  (let ((name (strongswan-connection-name conn))
        (remote-addrs (strongswan-connection-remote-addrs conn))
        (remote-port (strongswan-connection-remote-port conn))
        (local-id (strongswan-connection-local-id conn))
        (local-eap-id (strongswan-connection-local-eap-id conn))
        (remote-id (strongswan-connection-remote-id conn)))
    (if (not (or remote-addrs remote-port local-id local-eap-id remote-id))
        ""
        (string-append
         "  " name " {\n"
         (if remote-addrs (string-append "    remote_addrs = " remote-addrs "\n") "")
         (if remote-port
             (string-append "    remote_port = " (number->string remote-port) "\n")
             "")
         (if (or local-id local-eap-id)
             (string-append
              "    local {\n"
              (if local-id (string-append "      id = " local-id "\n") "")
              (if local-eap-id (string-append "      eap_id = " local-eap-id "\n") "")
              "    }\n")
             "")
         (if remote-id
             (string-append
              "    remote {\n"
              "      id = " remote-id "\n"
              "    }\n")
             "")
         "  }\n"))))

(define (strongswan-topology-file connections)
  (let ((body (string-concatenate (map format-connection-topology connections))))
    (plain-file "strongswan-topology.conf"
                (if (string-null? body)
                    ""
                    (string-append "connections {\n" body "}\n")))))

(define (validate-connection! conn)
  (unless (strongswan-connection? conn)
    (error "Expected a <strongswan-connection> record"))
  (let ((name (strongswan-connection-name conn))
        (secret (strongswan-connection-secret conn))
        (remote-addrs (strongswan-connection-remote-addrs conn))
        (remote-port (strongswan-connection-remote-port conn))
        (local-id (strongswan-connection-local-id conn))
        (local-eap-id (strongswan-connection-local-eap-id conn))
        (remote-id (strongswan-connection-remote-id conn)))
    (unless (and (string? name) (positive? (string-length name))
                 (string-every
                  (lambda (c)
                    (and (char-set-contains? char-set:ascii c)
                         (or (char-alphabetic? c)
                             (char-numeric? c)
                             (memv c '(#\- #\_)))))
                  name))
      (error "VPN names must be ASCII letters, digits, hyphens or underscores"))
    (unless (and (string=? (sops-secret-user secret) "root")
                 (string=? (sops-secret-group secret) "root")
                 (= (sops-secret-permissions secret) #o400))
      (error "VPN secrets must be root:root 0400" name))
    (for-each
     (lambda (field-and-val)
       (let ((field (car field-and-val))
             (val (cdr field-and-val)))
         (when (and val (not (safe-swanctl-value? val)))
           (error "Invalid strongSwan declarative topology field" name field))))
     `((remote-addrs . ,remote-addrs)
       (local-id . ,local-id)
       (local-eap-id . ,local-eap-id)
       (remote-id . ,remote-id)))
    (when (and remote-port (not (valid-port? remote-port)))
      (error "Invalid strongSwan remote-port (expected 1..65535)" name))))

(define* (strongswan-services connections #:key (at-boot '()))
  "CONNECTIONS is a list of <strongswan-connection> records.
Each connection merges three files at swanctl load time (in include order):
  1. The public road-warrior template (defaults)
  2. Declarative private topology generated from $PYLON_PRIVATE_DIR
  3. The SOPS-decrypted credential secret under /run/secrets (root:root 0400)."
  (for-each validate-connection! connections)
  (let* ((names (map strongswan-connection-name connections))
         (files (map (lambda (c)
                       (sops-secret->secret-file (strongswan-connection-secret c)))
                     connections))
         (boot-hosts (map (lambda (c)
                            (first-remote-host (strongswan-connection-remote-addrs c)))
                          connections))
         (swanctl (file-append strongswan "/sbin/swanctl"))
         (sh (file-append bash-minimal "/bin/sh"))
         (getent (file-append glibc "/bin/getent"))
         (daemon-config (strongswan-daemon-configuration))
         (topology-config (strongswan-topology-file connections))
         (config
          (mixed-text-file "swanctl.conf"
            "authorities {\n  isrg-x1 {\n    cacert = "
            (file-append nss-certs "/etc/ssl/certs/ISRG_Root_X1.pem")
            "\n  }\n  isrg-x2 {\n    cacert = "
            (file-append nss-certs "/etc/ssl/certs/ISRG_Root_X2.pem")
            "\n  }\n}\n"
            ;; Load public defaults, then declarative topology, then SOPS credentials.
            "include " (strongswan-public-connections names) "\n"
            "include " topology-config "\n"
            (string-concatenate
             (map (lambda (file) (string-append "include " file "\n")) files))))
         (uri "unix:///run/strongswan-charon.vici"))
    (unless (= (length names) (length (delete-duplicates names string=?)))
      (error "VPN names must be unique"))
    (unless (every (lambda (name) (member name names)) at-boot)
      (error "Boot VPN names must name connections"))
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
         (lambda (name file boot-host)
           (define boot? (and (member name at-boot) #t))
           (shepherd-service
            (provision (list (string->symbol (string-append "vpn-" name))))
            (requirement '(strongswan-charon sops-secrets))
            (auto-start? boot?)
            (respawn? #f)
            (documentation
             (string-append (if boot? "Connect VPN " "Manually connect VPN ")
                            name "."))
            (modules '((ice-9 textual-ports) (ice-9 popen) (srfi srfi-13)))
            (start
             #~(lambda _
                 (define (run . args)
                   (zero? (apply system* #$swanctl
                                 (append args (list "--uri" #$uri)))))
                 (when (string-contains (call-with-input-file #$file get-string-all)
                                        "REPLACE_WITH_PASSWORD")
                   (error "Set the VPN password with SOPS before starting" #$name))
                 (let wait ((remaining 50))
                   (unless (file-exists? "/run/strongswan-charon.vici")
                     (if (zero? remaining)
                         (error "Timed out waiting for charon")
                         (begin (usleep 100000) (wait (- remaining 1))))))
                 ;; Wait for DNS on at-boot connections using the declared remote_addrs.
                 (when (and #$boot? #$boot-host)
                   (let ((deadline (+ (current-time) 600)))
                     (define (resolves?)
                       (zero? (system* #$sh "-c" "\"$0\" ahosts -- \"$1\" >/dev/null 2>&1"
                                       #$getent #$boot-host)))
                     (when (not (resolves?))
                       (format #t "VPN ~a: waiting for its server name to resolve~%"
                               #$name)
                       (let wait ()
                         (when (< (current-time) deadline)
                           (sleep 5)
                           (unless (resolves?) (wait)))))))
                 ;; For at-boot connections, keep the Shepherd service started even if
                 ;; initial --initiate times out so charon continues background retries
                 ;; (keyingtries = 0) and `herd stop vpn-<name>' can still tear it down.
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
         names files boot-hosts)))
     (simple-service 'strongswan-log service-log-service-type
                     (list (service-log (name "strongswan")))))))
