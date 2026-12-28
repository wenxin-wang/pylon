;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; Adapted from public uraj 1e434fd433fb872225f2d20cca9df174ff278d77.

(define-module (pylon packages browser)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages chromium)
  #:use-module (gnu packages fonts)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages python)
  #:use-module (gnu packages window-management)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system trivial)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (srfi srfi-1))

;;; The release binary is statically linked against musl and needs no
;;; patching.  `agent-browser skills get' serves version-matched content from
;;; ../skills and ../skill-data next to the canonicalized executable, so the
;;; tagged checkout supplies those directories and the binary sits beside them
;;; under share/.  The launcher defaults to ungoogled-chromium in place of the
;;; Chrome for Testing that `agent-browser install' downloads, which cannot run
;;; on Guix System.
(define-public agent-browser
  (package
    (name "agent-browser")
    (version "0.45.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/vercel-labs/agent-browser")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06mfpa557n8kj0hvl4xsxj0i4vybm7fiilkwdvaw1lsj09slcb99"))))
    (build-system copy-build-system)
    (arguments
     (let ((binary
            (origin
              (method url-fetch)
              (uri (string-append
                    "https://github.com/vercel-labs/agent-browser/releases/download/v"
                    (package-version this-package)
                    "/agent-browser-linux-musl-x64"))
              (sha256
               (base32 "1csqk1p4wi5cja1qrdypw5fy5zrkhakzz3mrp2acmypmvij6sm1g")))))
       (list
        #:install-plan
        #~'(("skills" "share/agent-browser/")
            ("skill-data" "share/agent-browser/"))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'install 'install-binary
              (lambda* (#:key inputs #:allow-other-keys)
                (let ((real (string-append #$output
                                           "/share/agent-browser/bin/agent-browser"))
                      (launcher (string-append #$output "/bin/agent-browser")))
                  (mkdir-p (dirname real))
                  (copy-file #$binary real)
                  (chmod real #o555)
                  (mkdir-p (dirname launcher))
                  (call-with-output-file launcher
                    (lambda (port)
                      (format port "#!~a
# Dashboard API commands reuse sessions without supplying their --profile.
# Keep launch defaults out of commands targeting an existing browser.
if [ \"${1-}\" = dashboard ]; then
  unset AGENT_BROWSER_HEADED AGENT_BROWSER_EXECUTABLE_PATH AGENT_BROWSER_ARGS
else
  export AGENT_BROWSER_EXECUTABLE_PATH=\"${AGENT_BROWSER_EXECUTABLE_PATH:-~a}\"
fi
exec ~a \"$@\"~%"
                              (search-input-file inputs "/bin/bash")
                              (search-input-file inputs "/bin/chromium")
                              real)))
                  (chmod launcher #o555))))))))
    (inputs (list bash-minimal ungoogled-chromium))
    (supported-systems '("x86_64-linux"))
    (home-page "https://agent-browser.dev")
    (synopsis "Browser automation command-line tool for AI agents")
    (description
     "agent-browser drives Chrome or Chromium over the DevTools protocol and
prints accessibility-tree snapshots with compact element references, for use by
AI coding agents.  This package repackages the official static Linux binary
together with its version-matched agent skills.")
    (license license:asl2.0)))

(define %browser-fonts
  (list font-google-noto font-google-noto-sans-cjk font-google-noto-emoji
        font-liberation))

(define browser-fontconfig
  (apply mixed-text-file "fonts.conf"
         "<?xml version=\"1.0\"?>
<!DOCTYPE fontconfig SYSTEM \"fonts.dtd\">
<fontconfig>
"
         (append
          (append-map (lambda (font) (list "  <dir>" font "/share/fonts</dir>\n"))
                      %browser-fonts)
          (list "  <cachedir prefix=\"xdg\">fontconfig</cachedir>
</fontconfig>
"))))

;;; Mesa's hardware Vulkan drivers, without lavapipe.
(define %browser-vulkan-drivers
  '("intel" "intel_hasvk" "radeon" "nouveau" "virtio"))

;;; Like the OpenClaw sandbox's sandbox-chromium, run headed Chromium in a
;;; private cage on wlroots' headless backend: headless mode changes what
;;; sites see.  cage exits with Chromium.  With a render node, compositing
;;; and WebGL use it and software rendering stays refused, so a broken GPU
;;; path shows; without one, allow SwiftShader, which agent-browser enables
;;; only in headless mode.
(define private-chromium-script
  (apply mixed-text-file "private-chromium"
         "#!" bash-minimal "/bin/sh
set -eu
export XDG_RUNTIME_DIR=${BROWSER_PROFILE_ROOT:-$HOME/.local/state/agent-browser}/runtime
" coreutils "/bin/mkdir -m 700 -p \"$XDG_RUNTIME_DIR\"
# agent-browser reads stderr only once the browser is up, but cage logs more
# than a pipe holds before it starts Chromium, and would block for good.
exec 2>\"$XDG_RUNTIME_DIR/browser-$$.log\"
export WLR_BACKENDS=headless WLR_LIBINPUT_NO_DEVICES=1
render=
for node in /dev/dri/renderD*; do
  if [ -c \"$node\" ]; then render=$node; break; fi
done
if [ -n \"$render\" ]; then
  export WLR_RENDERER=vulkan WLR_RENDER_DRM_DEVICE=$render
  # Without Chromium's own SwiftShader driver.
  export VK_DRIVER_FILES="
         (append
          (cdr (append-map (lambda (driver)
                             (list ":" mesa "/share/vulkan/icd.d/"
                                   driver "_icd.x86_64.json"))
                           %browser-vulkan-drivers))
          (list "
  for arg do
    shift
    case \"$arg\" in
      --enable-unsafe-swiftshader) ;;
      *) set -- \"$@\" \"$arg\" ;;
    esac
  done
else
  export WLR_RENDERER=pixman
  set -- --enable-unsafe-swiftshader \"$@\"
fi
exec " cage "/bin/cage -- " ungoogled-chromium
"/bin/chromium --ozone-platform=wayland \"$@\"
"))))


;; Resolve maintained Python next to this package module, never from exp/.
(define browser-profile-source
  (local-file
   (string-append (dirname (canonicalize-path
                           (search-path %load-path "pylon/packages/browser.scm")))
                  "/../../../python/pylon/skill/browser_profile.py")
   "browser-profile.py"))

(define browser-box-skill
  (local-file
   (string-append (dirname (canonicalize-path
                           (search-path %load-path "pylon/packages/browser.scm")))
                  "/../../../python/pylon/skill/agent-browser/SKILL.md")
   "SKILL.md"))

(define-public browser-profile
  (package
    (name "browser-profile")
    (version (package-version agent-browser))
    (source #f)
    (build-system trivial-build-system)
    (arguments
     (list
      #:builder
      #~(begin
          (mkdir #$output)
          (mkdir (string-append #$output "/bin"))
          (for-each
           (lambda (program)
             (let ((target (string-append #$output "/bin/" (car program))))
               (copy-file (cadr program) target)
               (chmod target #o555)))
           (list
            (list "private-chromium" #$private-chromium-script)
            (list "browser-profile"
                  #$(mixed-text-file
                     "browser-profile"
                     "#!" bash-minimal "/bin/sh
set -eu
export BROWSER_PROFILE_ROOT=${BROWSER_PROFILE_ROOT:-$HOME/.local/state/agent-browser}
export BROWSER_PROFILE_PUBLISHED=${BROWSER_PROFILE_PUBLISHED:-$BROWSER_PROFILE_ROOT/published}
export AGENT_BROWSER_SOCKET_DIR=$BROWSER_PROFILE_ROOT/daemons
export AGENT_BROWSER_HEADED=1
export AGENT_BROWSER_EXECUTABLE_PATH=${0%/*}/private-chromium
export AGENT_BROWSER_ARGS=--disable-blink-features=AutomationControlled,--password-store=basic,--enable-gpu,--use-gl=angle,--use-angle=vulkan
export AGENT_BROWSER_IDLE_TIMEOUT_MS=1800000
export FONTCONFIG_FILE=" browser-fontconfig "
export PATH=" agent-browser "/bin:$PATH
exec " python "/bin/python3 " browser-profile-source " \"$@\"
"))))
          (let ((skill-dir (string-append #$output "/share/browser-profile/skills/agent-browser")))
            (mkdir (string-append #$output "/share"))
            (mkdir (string-append #$output "/share/browser-profile"))
            (mkdir (string-append #$output "/share/browser-profile/skills"))
            (mkdir skill-dir)
            (copy-file #$browser-box-skill (string-append skill-dir "/SKILL.md"))
            (chmod (string-append skill-dir "/SKILL.md") #o444)))))
    (home-page (package-home-page agent-browser))
    (synopsis "Private browser display, login snapshots and task profiles")
    (description
     "This browser-profile runs headed Chromium on a private display, forks
independent tasks from user-published login snapshots, and exposes agent-browser's
loopback dashboard. Task changes never modify the published snapshot. Profiles
remain in the user's state directory until explicitly finished.")
    (license license:expat)))
