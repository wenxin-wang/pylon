;; Guest-side profile for contained-agent v2 (~/.local/state/pylon/profiles/box-guest).
;; Build with:
;;   guix time-machine -C env/guix/channels-lock.scm -- package -L src/guix \
;;     -p ~/.local/state/pylon/profiles/box-guest -m env/guix/manifests/box-guest.scm
(use-modules (gnu packages base)
             (gnu packages bash)
             (gnu packages nss)
             (gnu packages python)
             (gnu packages rust-apps)
             (gnu packages ssh)
             (gnu packages version-control)
             (gnu packages virtualization)
             (guix profiles)
             (pylon packages llm)
             (pylon packages pylon))

(packages->manifest
 (list pylon
       codex
       paseo
       github-cli
       git
       openssh
       python
       bash
       coreutils
       findutils
       ripgrep
       bubblewrap
       nss-certs))
