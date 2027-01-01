;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

;;; Desktop packages maintained directly in pylon so hosts do not need the
;;; pantherx, small-guix, or gocix third-party channels.
(define-module (pylon packages desktop)
  #:use-module (gnu packages android)
  #:use-module (gnu packages base)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gnupg)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages libusb)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages regex)
  #:use-module (gnu packages sdl)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages video)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xorg)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system trivial)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (nonguix build-system binary)
  #:use-module (nonguix build-system chromium-binary)
  #:use-module ((nonguix licenses) #:prefix nonguix-license:)
  #:export (glibc-common-locales
            ghostty
            scrcpy
            feishu
            android-platform-tools))

(define glibc-common-locales
  (make-glibc-utf8-locales
   glibc
   #:locales (list "en_US" "zh_CN" "zh_TW" "ja_JP")
   #:name "glibc-common-locales"))

;; Repackages dariogriffo's Debian build (>= +4 links system fontconfig so
;; font cache refreshes during `guix home reconfigure' do not crash GTK4/pango).
(define-public ghostty
  (package
    (name "ghostty")
    (version "1.3.1-6")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/dariogriffo/ghostty-debian/releases/download/"
             "1.3.1%2B6/ghostty_1.3.1-6.trixie_amd64.deb"))
       (file-name (string-append name "-" version ".deb"))
       (sha256
        (base32 "09c94rv3py0kinydn8iqp2jzbviy15mmgc7xq2x6lxa06q8yf4nh"))))
    (supported-systems '("x86_64-linux"))
    (build-system binary-build-system)
    (arguments
     (list
      #:validate-runpath? #f
      #:patchelf-plan
      #~'(("usr/bin/ghostty"
           ("gtk" "glib" "libadwaita" "gtk4-layer-shell" "wayland" "libx11"
            "fontconfig-minimal" "freetype" "harfbuzz" "oniguruma" "gcc"))
          ("usr/lib/libghostty-vt.so.0.1.0"
           ("gcc")))
      #:install-plan
      #~'(("usr/bin" "bin")
          ("usr/lib" "lib")
          ("usr/include" "include")
          ("usr/share/applications" "share/applications")
          ("usr/share/bash-completion" "share/bash-completion")
          ("usr/share/fish" "share/fish")
          ("usr/share/zsh" "share/zsh")
          ("usr/share/icons" "share/icons")
          ("usr/share/locale" "share/locale")
          ("usr/share/man" "share/man")
          ("usr/share/metainfo" "share/metainfo")
          ("usr/share/pkgconfig" "share/pkgconfig")
          ("usr/share/terminfo" "share/terminfo")
          ("usr/share/nvim" "share/nvim")
          ("usr/share/vim" "share/vim")
          ("usr/share/bat" "share/bat")
          ("usr/share/kio" "share/kio")
          ("usr/share/dbus-1" "share/dbus-1")
          ("usr/share/systemd" "share/systemd")
          ("usr/share/nautilus-python" "share/nautilus-python")
          ("usr/share/ghostty" "share/ghostty"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'fix-desktop-file
            (lambda _
              (substitute* (string-append
                            #$output "/share/applications/"
                            "com.mitchellh.ghostty.desktop")
                (("/usr/bin/ghostty")
                 (string-append #$output "/bin/ghostty"))))))))
    (inputs
     (list fontconfig
           freetype
           `(,gcc "lib")
           glib
           gtk
           gtk4-layer-shell
           harfbuzz
           libadwaita
           libx11
           oniguruma
           wayland))
    (home-page "https://ghostty.org/")
    (synopsis "Fast, native terminal emulator")
    (description
     "Ghostty is a terminal emulator using platform-native UI and GPU
acceleration.  This package repackages the Debian binary build from
@url{https://github.com/dariogriffo/ghostty-debian}.")
    (license license:expat)))

;; Android screen mirroring client built from upstream source with the
;; official prebuilt scrcpy-server DEX (requires Android SDK otherwise).
(define %scrcpy-version "4.1")

(define %scrcpy-server
  (origin
    (method url-fetch)
    (uri (string-append
          "https://github.com/Genymobile/scrcpy/releases/download/v"
          %scrcpy-version "/scrcpy-server-v" %scrcpy-version))
    (file-name (string-append "scrcpy-server-v" %scrcpy-version))
    (sha256
     (base32 "1bhchnwdazq4x4bn4mni63mn0hbvwh3pkp7zc18p2295xn8vkb6y"))))

(define-public scrcpy
  (package
    (name "scrcpy")
    (version %scrcpy-version)
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Genymobile/scrcpy")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1gm1jz428lkfw96fs1gxsa8fy3lrwi7v02v67s17b2vm2hvh5cn7"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list (string-append "-Dprebuilt_server=" #$%scrcpy-server)
              "-Dportable=false"
              "-Dv4l2=true"
              "-Dusb=true")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'default-adb-path
            (lambda* (#:key inputs #:allow-other-keys)
              ;; Respect ADB env override at runtime while defaulting to working platform-tools.
              (substitute* "app/src/adb/adb.c"
                (("strdup\\(\"adb\"\\)")
                 (string-append "strdup(\""
                                (search-input-file inputs "/bin/adb")
                                "\")")))))
          (add-after 'unpack 'enable-tests
            (lambda _
              ;; Guix uses buildtype=debugoptimized; enable meson unit tests outside release.
              (substitute* "app/meson.build"
                (("get_option\\('buildtype'\\) == 'debug'")
                 "get_option('buildtype') != 'release'")))))))
    (native-inputs (list pkg-config))
    ;; sdl3.pc requires libdecor without propagating it; use android-platform-tools
    ;; instead of Guix's broken adb 7.1.2.
    (inputs (list android-platform-tools ffmpeg libdecor libusb sdl3))
    (home-page "https://scrcpy.org")
    (synopsis "Display and control Android devices from the desktop")
    (description
     "scrcpy mirrors and controls Android devices over USB or TCP/IP using
the C client built from source and the official prebuilt server binary.")
    (license license:asl2.0)))

;; Feishu (Lark) Linux desktop client repackaged from ByteDance's official deb.
(define-public feishu
  (package
    (name "feishu")
    (version "7.72.23")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://sf3-cn.feishucdn.com/obj/ee-appcenter/fc38d53a/"
             "Feishu-linux_x64-" version ".deb"))
       (sha256
        (base32 "04vf56zwvzz9zjkpi08pwgfqkcscns49f2gws3c517z207hlqx3w"))))
    (build-system chromium-binary-build-system)
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:patch-shebangs? #f
      #:modules
      '((nonguix build chromium-binary-build-system)
        (guix build utils))
      #:install-plan
      #~'(("opt/bytedance/feishu/" "opt/bytedance/feishu/")
          ("usr/share/" "share/"))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'patch-source-shebangs)
          (delete 'install-wrapper)
          (add-after 'binary-unpack 'patch-launcher
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "opt/bytedance/feishu/bytedance-feishu"
                (("^#!/bin/bash")
                 (string-append
                  "#!" (assoc-ref inputs "bash-minimal") "/bin/bash")))))
          (replace 'patchelf
            (lambda* (#:key inputs #:allow-other-keys)
              (define (input-lib-directories)
                (map (lambda (input)
                       (string-append (cdr input) "/lib"))
                     (filter (lambda (input)
                               (and (not (member (car input)
                                                 '("libc32" "source")))
                                    (file-exists?
                                     (string-append (cdr input) "/lib"))))
                             inputs)))
              (let* ((nss (assoc-ref inputs "nss"))
                     (interpreter
                      (car (find-files (assoc-ref inputs "libc")
                                       "ld-linux.*\\.so")))
                     (rpath (string-join
                             (append (list "$ORIGIN"
                                           (string-append nss "/lib/nss"))
                                     (input-lib-directories))
                             ":")))
                (for-each
                 (lambda (file)
                   (unless (string-contains file ".so")
                     (invoke "patchelf" "--set-interpreter" interpreter
                             file))
                   (invoke "patchelf" "--set-rpath" rpath file))
                 (find-files "opt/bytedance/feishu"
                             (lambda (file stat)
                               (and (eq? 'regular (stat:type stat))
                                    (elf-file? file))))))))
          (add-after 'install 'install-launchers
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((bin (string-append #$output "/bin"))
                     (real (string-append #$output
                                          "/opt/bytedance/feishu/bytedance-feishu"))
                     (wrapper (string-append bin "/feishu"))
                     (bash (assoc-ref inputs "bash-minimal"))
                     (coreutils (assoc-ref inputs "coreutils"))
                     (nss-lib (string-append (assoc-ref inputs "nss")
                                             "/lib/nss")))
                (mkdir-p bin)
                (symlink real (string-append bin "/bytedance-feishu"))
                (call-with-output-file wrapper
                  (lambda (port)
                    (display
                     (string-append
                      "#!" bash "/bin/bash\n"
                      "set -eu\n"
                      "export LD_LIBRARY_PATH=\""
                      nss-lib
                      "${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"\n"
                      "flags=()\n"
                      "if [ -n \"${WAYLAND_DISPLAY:-}\" ]; then\n"
                      "  flags+=(--ozone-platform=wayland\n"
                      "          --disable-features=WaylandFractionalScaleV1\n"
                      "          --enable-wayland-ime\n"
                      "          --wayland-text-input-version=3)\n"
                      "fi\n"
                      "if [ -t 2 ]; then\n"
                      "  exec \"" real "\" \"${flags[@]}\" \"$@\"\n"
                      "fi\n"
                      "log_dir=\"${XDG_STATE_HOME:-$HOME/.local/state}/feishu\"\n"
                      coreutils "/bin/mkdir -p \"$log_dir\"\n"
                      "logs=(\"$log_dir\"/feishu-*.log)\n"
                      "if [ -e \"${logs[0]}\" ] && [ ${#logs[@]} -ge 10 ]; then\n"
                      "  " coreutils "/bin/rm -f -- "
                      "\"${logs[@]:0:${#logs[@]}-9}\"\n"
                      "fi\n"
                      "printf -v stamp '%(%Y%m%d-%H%M%S)T' -1\n"
                      "exec >>\"$log_dir/feishu-$stamp-$$.log\" 2>&1 </dev/null\n"
                      "printf '%(%F %T)T start: %s\\n' -1 \"$*\"\n"
                      "\"" real "\" \"${flags[@]}\" \"$@\" &\n"
                      "pid=$!\n"
                      "trap 'kill -TERM $pid 2>/dev/null' TERM INT HUP\n"
                      "set +e\n"
                      "while :; do\n"
                      "  wait $pid; status=$?\n"
                      "  kill -0 $pid 2>/dev/null || break\n"
                      "done\n"
                      "if [ $status -gt 128 ]; then\n"
                      "  printf '%(%F %T)T exit: signal %d\\n' -1 $((status - 128))\n"
                      "else\n"
                      "  printf '%(%F %T)T exit: status %d\\n' -1 $status\n"
                      "fi\n"
                      "exit $status\n")
                     port)))
                (chmod wrapper #o755))))
          (add-after 'install 'patch-desktop-entry
            (lambda _
              (substitute* (string-append
                            #$output
                            "/share/applications/bytedance-feishu.desktop")
                (("Exec=/usr/bin/bytedance-feishu-stable")
                 (string-append "Exec=" #$output "/bin/feishu")))))
          (add-after 'install 'install-icons
            (lambda _
              (let ((icons (string-append #$output "/share/icons/hicolor")))
                (for-each
                 (lambda (size)
                   (let ((directory
                          (string-append icons "/" size "x" size "/apps")))
                     (mkdir-p directory)
                     (symlink (string-append
                               #$output "/opt/bytedance/feishu/product_logo_"
                               size ".png")
                              (string-append directory
                                             "/bytedance-feishu.png"))))
                 '("16" "24" "32" "48" "64" "128" "256"))))))))
    (inputs
     (list gdk-pixbuf gnutls libgcrypt pipewire pixman))
    (supported-systems '("x86_64-linux"))
    (home-page "https://www.feishu.cn/")
    (synopsis "Feishu (Lark) collaboration suite")
    (description
     "Repackaged official ByteDance Linux x64 Feishu desktop client with
Wayland IME and integer buffer scaling flags.")
    (license (nonguix-license:nonfree "https://www.feishu.cn/en/terms"))))

;; Prebuilt Google Android SDK Platform-Tools (Guix's adb 7.1.2 aborts).
(define-public android-platform-tools
  (package
    (name "android-platform-tools")
    (version "36.0.0")
    (source (origin
              (method url-fetch)
              (uri (string-append
                    "https://dl.google.com/android/repository/platform-tools_r"
                    version "-linux.zip"))
              (sha256
               (base32
                "1s7vrckwnv1zappfybnz8d7wxi393igqzjnc3xq7kzizjhn69b8f"))))
    (build-system trivial-build-system)
    (arguments
     (list
      #:modules '((guix build utils))
      #:builder
      #~(begin
          (use-modules (guix build utils) (ice-9 ftw))
          (let* ((out #$output)
                 (tree (string-append out "/libexec/platform-tools"))
                 (bin (string-append out "/bin"))
                 (patchelf #$(file-append patchelf "/bin/patchelf"))
                 (rpath (string-append #$glibc "/lib:" #$gcc:lib "/lib:"
                                       tree "/lib64")))
            (invoke #$(file-append unzip "/bin/unzip") "-q" #$source
                    "-d" (getenv "TMPDIR"))
            (copy-recursively (string-append (getenv "TMPDIR")
                                             "/platform-tools")
                              tree)
            (for-each
             (lambda (file)
               (when (elf-file? file)
                 (invoke patchelf "--set-rpath" rpath file)))
             (find-files tree))
            (mkdir-p bin)
            (for-each
             (lambda (name)
               (let ((file (string-append tree "/" name)))
                 (when (and (elf-file? file) (executable-file? file))
                   (invoke patchelf "--set-interpreter"
                           #$(file-append glibc "/lib/ld-linux-x86-64.so.2")
                           file)
                   (symlink file (string-append bin "/" name)))))
             (scandir tree (lambda (name)
                             (not (member name '("." ".."))))))))))
    (native-inputs (list patchelf unzip))
    (inputs (list glibc `(,gcc "lib")))
    (supported-systems '("x86_64-linux"))
    (home-page "https://developer.android.com/tools/releases/platform-tools")
    (synopsis "Android SDK platform tools: adb, fastboot and image tools")
    (description
     "Google's prebuilt Android SDK Platform-Tools patched for Guix.")
    (license (nonguix-license:nonfree
              "https://developer.android.com/studio/terms"))))
