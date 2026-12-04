;;; Portions adapted from uraj 1e434fd433fb872225f2d20cca9df174ff278d77.
;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See uraj-license.txt in this directory for the permission notice.

(define-module (pylon packages llm)
  #:use-module (gnu packages linux)
  #:use-module (guix build-system copy)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (nonguix build-system chromium-binary)
  #:use-module (pylon packages chromium-binary)
  #:export (codex paseo))

;; Both archives are static musl executables.  Their versions and hashes belong
;; here together: Codex discovers the Code Mode host beside its own executable.
(define-public codex
  (package
    (name "codex")
    (version "0.174.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/openai/codex/releases/download/rust-v"
             version "/codex-x86_64-unknown-linux-musl.tar.gz"))
       (sha256
        (base32 "18dcakdfdmpqw63dvl3w4vdsmmxi2pga7m7pskj2ri790hr4097p"))))
    (build-system copy-build-system)
    (supported-systems '("x86_64-linux"))
    (inputs
     `(("code-mode-host"
        ,(origin
           (method url-fetch)
           (uri (string-append
                 "https://github.com/openai/codex/releases/download/rust-v"
                 version "/codex-code-mode-host-x86_64-unknown-linux-musl.tar.gz"))
           (sha256
            (base32 "0x0ys4ikdxvcz2qyl8qrsidj64h5h8hrwsl5c6mpqbpp6q7k3pcw"))))))
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan #~'(("codex-x86_64-unknown-linux-musl" "bin/codex"))
      #:phases
      #~(modify-phases %standard-phases
          ;; A single-file archive leaves the build directory as cwd.  The
          ;; default license scan of its parent is not allowed on some builders.
          (delete 'install-license-files)
          (add-after 'install 'install-code-mode-host
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((archive (assoc-ref inputs "code-mode-host"))
                     (host "codex-code-mode-host-x86_64-unknown-linux-musl")
                     (bin (string-append (assoc-ref outputs "out") "/bin")))
                (invoke "tar" "-xzf" archive host)
                (install-file host bin)
                (rename-file (string-append bin "/" host)
                             (string-append bin "/codex-code-mode-host"))))))))
    (home-page "https://github.com/openai/codex")
    (synopsis "Command-line coding agent")
    (description
     "Codex runs coding tasks from a terminal or its app-server interface.
This package installs the upstream static executable and matching Code Mode host.")
    (license license:asl2.0)))

;; Repackage the upstream desktop bundle: its CLI uses the bundled Electron
;; executable as Node, and the native addons need the same runtime libraries.
(define-public paseo
  (package
    (name "paseo")
    (version "0.19.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/getpaseo/paseo/releases/download/v" version
             "/Paseo-" version "-amd64.deb"))
       (sha256
        (base32 "16yjr462m8g3zzqav51vid9w640a471n6myp3ahdra2sy5w0w91p"))))
    (build-system chromium-binary-build-system)
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:wrapper-plan
      #~(map (lambda (file) (string-append "opt/Paseo/" file))
         ;; Include daemon addons and speech libraries, excluding unused musl
         ;; addons and statically linked esbuild executables.
         '("Paseo.bin"
           "chrome-sandbox"
           "chrome_crashpad_handler"
           "libffmpeg.so"
           "libvulkan.so.1"
           "libvk_swiftshader.so"
           "resources/app.asar.unpacked/node_modules/node-pty/prebuilds/linux-x64/pty.node"
           "resources/app.asar.unpacked/node_modules/@msgpackr-extract/msgpackr-extract-linux-x64/node.abi115.glibc.node"
           "resources/app.asar.unpacked/node_modules/@msgpackr-extract/msgpackr-extract-linux-x64/node.napi.glibc.node"
           "resources/app.asar.unpacked/node_modules/sherpa-onnx-linux-x64/sherpa-onnx.node"
           "resources/app.asar.unpacked/node_modules/sherpa-onnx-linux-x64/libsherpa-onnx-c-api.so"
           "resources/app.asar.unpacked/node_modules/sherpa-onnx-linux-x64/libsherpa-onnx-cxx-api.so"
           "resources/app.asar.unpacked/node_modules/sherpa-onnx-linux-x64/libonnxruntime.so"))
      #:install-plan
      #~'(("opt/Paseo/" "share/paseo/")
          ("usr/share/applications/" "share/applications/")
          ("usr/share/icons/" "share/icons/"))
      #:phases
      (isolate-chromium-wrapper-environment
       #~(modify-phases %standard-phases
           (add-after 'patchelf 'patch-sandbox-probe
             (lambda* (#:key inputs #:allow-other-keys)
               ;; The wrapper does not prefix PATH with util-linux.
               (substitute* "opt/Paseo/Paseo"
                 (("\\$\\((unshare|findmnt) " _ command)
                  (string-append
                   "$("
                   (search-input-file inputs (string-append "bin/" command))
                   " ")))))
           (add-after 'patchelf 'restore-origin-runpath
             (lambda _
               ;; Keep Electron and speech libraries next to their dependencies.
               (for-each
                (lambda (file)
                  (invoke "patchelf" "--add-rpath" "$ORIGIN" file))
                (cons "opt/Paseo/Paseo.bin"
                      (find-files "opt/Paseo/resources/app.asar.unpacked"
                                  "sherpa-onnx.*\\.(node|so)$")))))
           (add-before 'install 'patch-desktop-entry
             (lambda _
               (substitute* "usr/share/applications/Paseo.desktop"
                 (("/opt/Paseo/Paseo")
                  (string-append #$output "/bin/paseo-desktop")))))
           (add-before 'install-wrapper 'install-launchers
             (lambda _
               (let ((bin (string-append #$output "/bin"))
                     (app (string-append #$output "/share/paseo")))
                 (mkdir-p bin)
                 ;; Retain upstream's user-namespace sandbox probe for the GUI.
                 (symlink (string-append app "/Paseo")
                          (string-append bin "/paseo-desktop"))
                 (symlink (string-append app "/resources/bin/paseo")
                          (string-append bin "/paseo")))))))))
    (inputs (list util-linux))
    ;; The daemon's terminal worker discovers process identity with ps.
    (propagated-inputs (list procps))
    (supported-systems '("x86_64-linux"))
    (home-page "https://paseo.sh")
    (synopsis "Desktop interface and local daemon for coding agents")
    (description
     "Paseo manages coding agents through a desktop interface and a local daemon.
The upstream application bundle supplies the desktop program and command-line
client.  Run paseo-desktop for the GUI or paseo for the CLI.")
    (license license:asl2.0)))
