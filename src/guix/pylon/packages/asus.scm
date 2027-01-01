;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages asus)
  #:use-module (gnu packages admin)       ;acpica (iasl)
  #:use-module (gnu packages base)        ;coreutils, patch
  #:use-module (guix build-system trivial)
  #:use-module (guix gexp)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (pylon utils file path)
  #:export (%asus-adolbook-air14-ssdt10-sha256
            make-asus-adolbook-air14-hacked-acpi-table))

(define %asus-adolbook-air14-ssdt10-sha256
  "91114b70f98961d7437368e8302a6a5a9dd39e295a7837f77b1b8ddd28337d01")

(define %ssdt10-fix
  (local-file (project-path "env/hardware/asus-adolbook-air14/acpi/SSDT10.patch")))

(define* (make-asus-adolbook-air14-hacked-acpi-table
          #:key
          (aml-file #f)
          (expected-sha256 %asus-adolbook-air14-ssdt10-sha256)
          (dsl-file #f))
  "Return a package producing /usr/share/acpi/SSDT10.aml for the ASUS Adol Book
Air 14.

In real host builds, pass AML-FILE (a file-like object pointing to the
unmodified firmware dump stored in the private host config repo); the builder
verifies its SHA-256 against EXPECTED-SHA256, disassembles it with iasl,
applies the public SSDT10.patch, and re-assembles it.

In public fixture tests, pass DSL-FILE (a synthetic ASL source file) instead
so the initrd override pipeline can be evaluated and built without the
unlicensed firmware dump."
  (when (and aml-file dsl-file)
    (error "Specify at most one of #:aml-file or #:dsl-file"))
  (unless (or aml-file dsl-file)
    (error "One of #:aml-file or #:dsl-file is required"))
  (when aml-file
    (unless (and (string? expected-sha256)
                 (= (string-length expected-sha256) 64)
                 (string-every (string->char-set "0123456789abcdefABCDEF")
                               expected-sha256))
      (error "asus SSDT10 #:aml-file requires a 64-character hex #:expected-sha256")))
  (package
    (name "asus-adolbook-air14-hacked-acpi-table")
    (version "1")
    (source (or aml-file dsl-file))
    (build-system trivial-build-system)
    (native-inputs (list acpica coreutils patch))
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      (if dsl-file
          #~(begin
              (use-modules (guix build utils))
              (let ((iasl #$(file-append acpica "/bin/iasl")))
                (copy-file #$dsl-file "SSDT10.dsl")
                (make-file-writable "SSDT10.dsl")
                (invoke iasl "-tc" "-p" "SSDT10" "SSDT10.dsl")
                (install-file "SSDT10.aml"
                              (string-append #$output "/usr/share/acpi"))))
          #~(begin
              (use-modules (guix build utils)
                           (ice-9 popen)
                           (ice-9 rdelim))
              (let ((iasl #$(file-append acpica "/bin/iasl"))
                    (patch-bin #$(file-append patch "/bin/patch"))
                    (sha256sum #$(file-append coreutils "/bin/sha256sum")))
                (copy-file #$aml-file "SSDT10.aml")
                (make-file-writable "SSDT10.aml")
                (when #$expected-sha256
                  (let* ((port (open-pipe* OPEN_READ sha256sum "SSDT10.aml"))
                         (line (read-line port))
                         (status (close-pipe port))
                         (actual (and (string? line)
                                      (car (string-tokenize line)))))
                    (unless (and (zero? status)
                                 (string? actual)
                                 (string-ci=? actual #$expected-sha256))
                      (error "SSDT10.aml SHA-256 mismatch"
                             actual #$expected-sha256))))
                (invoke iasl "-d" "SSDT10.aml")
                (invoke patch-bin "-p1" "-i" #$%ssdt10-fix)
                (invoke iasl "-tc" "-p" "SSDT10" "SSDT10.dsl")
                (install-file "SSDT10.aml"
                              (string-append #$output "/usr/share/acpi")))))))
    (home-page #f)
    (synopsis "Patched AOD ACPI table for the ASUS Adol Book Air 14")
    (description
     "Builds a patched SSDT10 ACPI table from a privately supplied firmware
dump (or a synthetic ASL fixture for tests) so Linux's initrd ACPI table
override avoids the acpi_init panic on the ASUS Adol Book Air 14.")
    (license license:expat)))
