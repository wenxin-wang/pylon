;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon hardware asus)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (guix modules)
  #:export (asus-adolbook-air14-acpi-hack
            %asus-adolbook-air14-kernel-cmdlines
            %asus-adolbook-air14-panel-replay-service))

(define %asus-adolbook-air14-kernel-cmdlines
  (list
   ;; DC_DISABLE_PSR | DC_DISABLE_REPLAY before amdgpu probes.
   "amdgpu.dcdebugmask=0x410"))

(define (import-module? module)
  (and (guix-module-name? module)
       (not (equal? module '(guix store deduplication)))))

(define (asus-adolbook-air14-acpi-hack base-initrd acpi-table-package)
  "Return an initrd maker extending BASE-INITRD with an uncompressed early cpio
archive containing kernel/firmware/acpi/SSDT10.aml from ACPI-TABLE-PACKAGE."
  (lambda (file-systems . rest)
    (let ((base (apply base-initrd file-systems rest)))
      (computed-file "asus-adolbook-air14-initrd.gz"
        (with-imported-modules (source-module-closure
                                '((gnu build linux-initrd)
                                  (guix build utils))
                                #:select? import-module?)
          #~(begin
              (use-modules (gnu build linux-initrd)
                           (guix build utils))

              (mkdir-p "kernel/firmware/acpi")
              (copy-file #$(file-append acpi-table-package
                                        "/usr/share/acpi/SSDT10.aml")
                         "kernel/firmware/acpi/SSDT10.aml")
              (write-cpio-archive "acpi_override" "kernel" #:compress? #f)

              (call-with-output-file #$output
                (lambda (port)
                  (for-each (lambda (file)
                              (call-with-input-file file
                                (lambda (input)
                                  (dump-port input port))))
                            (list "acpi_override" #$base)))
                #:binary #t)))))))

(define (asus-adolbook-air14-panel-replay-script)
  (program-file "asus-adolbook-air14-panel-replay-fix"
    #~(begin
        (define debugfs "/sys/kernel/debug")
        (define replay-knob
          (string-append debugfs "/dri/0/eDP-1/disallow_edp_enter_replay"))
        (define (write-value file value)
          (call-with-output-file file
            (lambda (port)
              (display value port))))
        (define (wait-for-driver)
          (let loop ((tries 0))
            (cond ((file-exists? replay-knob) #t)
                  ((>= tries 90)
                   (format (current-error-port)
                           "asus-adolbook-air14-panel-replay: ~a never appeared~%"
                           replay-knob)
                   #f)
                  (else
                   (sleep 1)
                   (loop (+ tries 1))))))
        (when (wait-for-driver)
          (write-value replay-knob "1")
          (write-value (string-append debugfs "/dri/0/eDP-1/disallow_edp_enter_psr")
                       "1")
          (write-value "/sys/class/graphics/fb0/blank" "4")
          (sleep 2)
          (write-value "/sys/class/graphics/fb0/blank" "0")))))

(define %asus-adolbook-air14-panel-replay-service
  (simple-service 'asus-adolbook-air14-panel-replay
                  shepherd-root-service-type
                  (list (shepherd-service
                         (provision '(asus-adolbook-air14-panel-replay))
                         (one-shot? #t)
                         (start #~(make-forkexec-constructor
                                   (list #$(asus-adolbook-air14-panel-replay-script))))
                         (documentation
                          "Disable Panel Replay on the Adol Book Air 14 eDP panel.")))))
