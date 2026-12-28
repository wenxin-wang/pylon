;; Guest-side profile for contained-agent v2 (~/.local/state/pylon/profiles/box-guest).
;; Build with:
;;   guix time-machine -C env/guix/channels-lock.scm -- package -L src/guix \
;;     -p ~/.local/state/pylon/profiles/box-guest -m env/guix/manifests/box-guest.scm
(use-modules (gnu packages admin)
             (gnu packages base)
             (gnu packages bash)
             (gnu packages containers)
             (gnu packages file-systems)
             (gnu packages less)
             (gnu packages linux)
             (gnu packages nss)
             (gnu packages python)
             (gnu packages rust-apps)
             (gnu packages ssh)
             (gnu packages version-control)
             (gnu packages virtualization)
             (guix profiles)
             (pylon packages browser)
             (pylon packages lark)
             (pylon packages llm)
             (pylon packages pylon))

(packages->manifest
 (list pylon
       antigravity-cli
       claude-code
       codex
       opencode
       paseo
       lark-cli
       agent-browser
       browser-profile
       github-cli
       git
       openssh
       podman
       passt
       fuse-overlayfs
       shadow
       libcap
       util-linux
       python
       bash
       coreutils
       findutils
       grep
       less
       which
       ripgrep
       bubblewrap
       nss-certs))
