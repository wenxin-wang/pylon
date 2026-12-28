;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages llm)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages virtualization)
  #:use-module (guix build-system copy)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (nonguix build-system chromium-binary)
  #:use-module ((nonguix licenses) #:prefix nonguix-license:)
  #:use-module (pylon packages chromium-binary)
  #:export (antigravity-cli cc-connect claude-code codex opencode paseo qoder-cli))

(define-public cc-connect
  (package
    (name "cc-connect")
    (version "1.5.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/chenhg5/cc-connect/releases/download/v"
             version "/cc-connect-v" version "-linux-amd64.tar.gz"))
       (sha256
        (base32 "0khi7y15s7709l8an0c83wjhy8ik3mzgki53dwfcqrw1jclmgk4g"))))
    (build-system copy-build-system)
    (supported-systems '("x86_64-linux"))
    (arguments
     (list
      #:strip-binaries? #f
      #:install-plan
      #~'((#$(string-append "cc-connect-v" version "-linux-amd64")
           "bin/cc-connect"))
      #:phases
      #~(modify-phases %standard-phases
          ;; The archive contains only the static Go executable.
          (delete 'install-license-files)
          (add-after 'install 'check-version
            (lambda _
              (invoke (string-append #$output "/bin/cc-connect") "--version"))))))
    (home-page "https://github.com/chenhg5/cc-connect")
    (synopsis "Connect messaging platforms to local coding agents")
    (description
     "CC-Connect routes chat messages to command-line agents such as Codex
and Google Antigravity.  Install the selected agents separately on PATH.")
    ;; Upstream declares MIT in README.md and npm/package.json.
    (license license:expat)))

(define-public antigravity-cli
  (package
    (name "antigravity-cli")
    (version "1.5.30")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://storage.googleapis.com/antigravity-public/antigravity-cli/"
             version "-6546581994995712/linux-x64/cli_linux_x64.tar.gz"))
       (sha256
        (base32 "0q300gdmlacc6jjrp4gn071n3y77rhwww6x789mwp4hlqzrllvvi"))))
    (build-system copy-build-system)
    (supported-systems '("x86_64-linux"))
    (arguments
     (list
      #:strip-binaries? #f
      ;; Guix checks ld-linux in DT_NEEDED against RUNPATH.  Use the
      ;; patched glibc loader itself to check all dependencies instead.
      #:validate-runpath? #f
      #:install-plan #~'(("antigravity" "bin/agy"))
      #:phases
      #~(modify-phases %standard-phases
          ;; The archive contains a single executable, with no source directory.
          (delete 'install-license-files)
          (add-after 'install 'patch-and-wrap
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((agy (string-append #$output "/bin/agy"))
                    (ld (search-input-file inputs "/lib/ld-linux-x86-64.so.2")))
                (invoke "patchelf" "--set-interpreter" ld agy)
                (invoke ld "--list" agy)
                (wrap-program agy
                  '("AGY_CLI_DISABLE_AUTO_UPDATE" = ("true")))))))))
    (native-inputs (list patchelf))
    (inputs (list bash-minimal glibc))
    (home-page "https://antigravity.google/")
    (synopsis "Google Antigravity coding agent for the terminal")
    (description
     "The agy command runs Google Antigravity interactively or as an Agent
Client Protocol server.  This package disables the built-in updater.")
    (license (nonguix-license:nonfree "https://antigravity.google/terms/"))))

;; Both archives are static musl executables.  Their versions and hashes belong
;; here together: Codex discovers the Code Mode host beside its own executable.
;; Before updating, verify the SessionStart limit and full workshop text
;; with test/python/pylon/box/check_workshop_hooks.py (docs/skills.md).
(define-public codex
  (package
    (name "codex")
    (version "0.177.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/openai/codex/releases/download/rust-v"
             version "/codex-x86_64-unknown-linux-musl.tar.gz"))
       (sha256
        (base32 "06hr7v4dcylnqbn93a7fa9r8cl8vfk6fr1ky50vggki50lm3z65x"))))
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
            (base32 "1khj4l9ijsixpxq17bf1yzsg8c4qyidzvr05pfkrcdq9pdn6v87k"))))))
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
    ;; The Linux workspace sandbox invokes bwrap through the runtime PATH.
    (propagated-inputs (list bubblewrap))
    (home-page "https://github.com/openai/codex")
    (synopsis "Command-line coding agent")
    (description
     "Codex runs coding tasks from a terminal or its app-server interface.
This package installs the upstream static executable and matching Code Mode host.")
    (license license:asl2.0)))

;; Standalone Bun executable from Anthropic's release bucket.  Patch only the
;; ELF interpreter so Bun's appended payload stays intact and child processes
;; inherit a clean dynamic-linker environment without LD_LIBRARY_PATH.
(define-public claude-code
  (package
    (name "claude-code")
    (version "2.1.348")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://storage.googleapis.com/claude-code-dist-"
             "86c565f3-f756-42ad-8dfa-d59b1c096819/claude-code-releases/"
             version "/linux-x64/claude"))
       (sha256
        (base32 "0msjrk7h9kv10dk2a51qicmvhf4qlnaai5y70rykcqgy772937ab"))))
    (build-system copy-build-system)
    (supported-systems '("x86_64-linux"))
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan #~'(("claude" "bin/claude-unwrapped"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'install-license-files)
          (add-after 'install 'patch-and-wrap
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((bin (string-append #$output "/bin/claude-unwrapped"))
                    (wrapper (string-append #$output "/bin/claude")))
                (chmod bin #o755)
                (invoke "patchelf"
                        "--set-interpreter"
                        (search-input-file inputs "/lib/ld-linux-x86-64.so.2")
                        bin)
                (call-with-output-file wrapper
                  (lambda (port)
                    (format port "#!~a~%export DISABLE_AUTOUPDATER=1~%export DISABLE_INSTALLATION_CHECKS=1~%exec ~a \"$@\"~%"
                            (search-input-file inputs "/bin/bash")
                            bin)))
                (chmod wrapper #o555)))))))
    (native-inputs (list patchelf))
    (inputs (list bash-minimal glibc))
    (home-page "https://www.anthropic.com/claude-code")
    (synopsis "Agentic command-line coding tool by Anthropic")
    (description
     "Claude Code is an agentic command-line coding tool.  This package
installs the official standalone Linux binary with auto-updates disabled.")
    (license (nonguix-license:nonfree "https://www.anthropic.com/legal/commercial-terms"))))

;; Standalone Bun executable from OpenCode's GitHub releases.  Patch only the
;; ELF interpreter without wrapping LD_LIBRARY_PATH.
;; Before updating, verify workshop placement and fallback with
;; test/python/pylon/box/check_workshop_hooks.py (docs/skills.md).
(define-public opencode
  (package
    (name "opencode")
    (version "2.5.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/anomalyco/opencode/releases/download/v"
             version "/opencode-linux-x64.tar.gz"))
       (sha256
        (base32 "1vqx55j7p1kgp29d7bxgd57h8lk907ybbxd18bm9h731vsrrzys4"))))
    (build-system copy-build-system)
    (supported-systems '("x86_64-linux"))
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan #~'(("opencode" "bin/opencode"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'install-license-files)
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((bin (string-append #$output "/bin/opencode")))
                (chmod bin #o755)
                (invoke "patchelf"
                        "--set-interpreter"
                        (search-input-file inputs "/lib/ld-linux-x86-64.so.2")
                        bin)))))))
    (native-inputs (list patchelf))
    (inputs (list glibc))
    (home-page "https://opencode.ai")
    (synopsis "Open-source AI coding agent for the terminal")
    (description
     "OpenCode is an open-source AI coding agent that runs in the terminal or
as an HTTP/ACP server.  This package installs the official Linux executable.")
    (license license:expat)))

;; Repackage the upstream desktop bundle: its CLI uses the bundled Electron
;; executable as Node, and the native addons need the same runtime libraries.
(define-public paseo
  (package
    (name "paseo")
    (version "0.21.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/getpaseo/paseo/releases/download/v" version
             "/Paseo-" version "-amd64.deb"))
       (sha256
        (base32 "1s0aacb5kvi6ggzapfq5lnina25ddhjm908xmgqxwcr9n13wh0nz"))))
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
    ;; Runtime commands are provided by the selected profile's PATH: ps for the
    ;; terminal worker, and unshare/findmnt for the desktop sandbox probe.
    (propagated-inputs (list procps util-linux))
    (supported-systems '("x86_64-linux"))
    (home-page "https://paseo.sh")
    (synopsis "Desktop interface and local daemon for coding agents")
    (description
     "Paseo manages coding agents through a desktop interface and a local daemon.
The upstream application bundle supplies the desktop program and command-line
client.  Run paseo-desktop for the GUI or paseo for the CLI.")
    (license license:asl2.0)))

;; Standalone Bun executable from Qoder's release bucket.  Patch only the ELF
;; interpreter so Bun's appended payload stays intact without LD_LIBRARY_PATH.
(define-public qoder-cli
  (package
    (name "qoder-cli")
    (version "1.1.113")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://qoder-ide.oss-accelerate.aliyuncs.com/qodercli/releases/"
             version "/qodercli-linux-x64.tar.gz"))
       (sha256
        (base32 "05xkzqp5n1wa40hyp3wvzf4z1ph09ag6318y78gccdhmxkp3kbfr"))))
    (build-system copy-build-system)
    (supported-systems '("x86_64-linux"))
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:install-plan #~'(("qodercli" "bin/qodercli"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'install-license-files)
          (add-after 'install 'patch-elf
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((bin (string-append #$output "/bin/qodercli"))
                    (ld (search-input-file inputs "/lib/ld-linux-x86-64.so.2")))
                (chmod bin #o755)
                (invoke "patchelf" "--set-interpreter" ld bin)
                (invoke ld "--list" bin)))))))
    (native-inputs (list patchelf))
    (inputs (list glibc))
    (home-page "https://qoder.com")
    (synopsis "Qoder AI coding agent for the terminal")
    (description
     "Qoder CLI runs Qoder interactively or as an Agent Client Protocol server.
This package installs the official standalone Linux executable.")
    (license (nonguix-license:nonfree "https://qoder.com"))))
