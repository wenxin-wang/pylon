;; Guest-side profile for contained-agent v2 (~/.local/state/pylon/profiles/box-guest).
;; Build with:
;;   guix time-machine -C env/guix/channels-lock.scm -- package -L src/guix \
;;     -p ~/.local/state/pylon/profiles/box-guest -m env/guix/manifests/box-guest.scm
(use-modules (gnu packages admin)
             (gnu packages base)
             (gnu packages bash)
             (gnu packages compression)
             (gnu packages containers)
             (gnu packages file-systems)
             (gnu packages gcc)
             (gnu packages less)
             (gnu packages linux)
             (gnu packages nss)
             (gnu packages package-management)
             (gnu packages python)
             (gnu packages rust-apps)
             (gnu packages ssh)
             (gnu packages version-control)
             (gnu packages virtualization)
             (guix profiles)
             (pylon packages browser)
             (pylon packages llm)
             (pylon packages pylon))

(packages->manifest
 (list pylon
       paseo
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
       ;; Guix's regular loader ignores /etc/ld.so.cache outside the store.
       glibc-for-fhs
       (list gcc "lib")
       zlib
       guix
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
