;; Standalone Lark CLI profile (~/.local/state/pylon/profiles/lark-cli).
;; Build with:
;;   guix time-machine -C env/guix/channels-lock.scm -- package -L src/guix \
;;     -p ~/.local/state/pylon/profiles/lark-cli -m env/guix/manifests/lark-cli.scm
(use-modules (gnu packages nss)
             (guix profiles)
             (pylon packages lark))

(packages->manifest (list lark-cli nss-certs))
