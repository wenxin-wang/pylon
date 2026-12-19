;; Host-side profile for contained-agent v2 (~/.local/state/pylon/profiles/box-host).
;; Build with:
;;   guix time-machine -C env/guix/channels-lock.scm -- package -L src/guix \
;;     -p ~/.local/state/pylon/profiles/box-host -m env/guix/manifests/box-host.scm
(use-modules (gnu packages base)
             (gnu packages bash)
             (gnu packages containers)
             (gnu packages linux)
             (gnu packages nss)
             (gnu packages python)
             (gnu packages ssh)
             (gnu packages tls)
             (gnu packages version-control)
             (gnu packages virtualization)
             (guix profiles)
             (pylon packages llm)
             (pylon packages pylon))

(packages->manifest
 (list pylon
       paseo
       bash
       bubblewrap
       podman
       passt
       nftables
       util-linux
       openssh
       openssl
       git
       github-cli
       python
       coreutils
       nss-certs))
