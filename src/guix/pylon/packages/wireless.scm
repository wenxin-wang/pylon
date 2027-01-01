;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages wireless)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages tls)
  #:use-module (guix build-system linux-module)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:export (wireless-regdb-signed
            mt7921u-linux-module))

;; Nonguix Linux requires a signed regdb; Guix's wireless-regdb rebuilds
;; without the signature, so retain and verify the upstream release pair.
(define wireless-regdb-signed
  (package
    (inherit wireless-regdb)
    (name "wireless-regdb-signed")
    (version "2026.09.03")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://www.kernel.org/pub/software/network/wireless-regdb/"
             "wireless-regdb-" version ".tar.xz"))
       (sha256
        (base32 "13gmrcsbnkp98b20vqd50d8klxsvl60ydaw0qb8hr0kv480hjbmj"))))
    (native-inputs (list openssl))
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (delete 'build)
          (replace 'check
            (lambda _
              (invoke "openssl" "cms" "-verify" "-binary" "-inform" "DER"
                      "-in" "regulatory.db.p7s" "-content" "regulatory.db"
                      "-certfile" "wens.x509.pem" "-nointern" "-noverify"
                      "-out" "/dev/null")))
          (replace 'install
            (lambda _
              (let ((firmware (string-append #$output "/lib/firmware")))
                (install-file "regulatory.db" firmware)
                (install-file "regulatory.db.p7s" firmware)))))))))

;; Out-of-tree build of mt7921u.ko from LINUX's own source tree (needed by
;; hosts with USB MT7921 adapters such as hypie).
(define (mt7921u-linux-module linux)
  (package
    (name "mt7921u-linux-module")
    (version (package-version linux))
    (source (package-source linux))
    (build-system linux-module-build-system)
    (arguments
     (list #:linux linux
           #:tests? #f
           #:source-directory "drivers/net/wireless/mediatek/mt76/mt7921"
           #:make-flags #~(list "CONFIG_MT7921U=m"
                                "CONFIG_MT7921_COMMON="
                                "CONFIG_MT7921E="
                                "CONFIG_MT7921S=")))
    (home-page (package-home-page linux))
    (synopsis "Linux driver for USB MediaTek MT7921 Wi-Fi adapters")
    (description "Provides the @code{mt7921u} kernel module built from Linux's
own sources for kernels configured without @code{CONFIG_MT7921U}.")
    (license (package-license linux))))
