;; Agent clients for running boxes (~/.local/state/pylon/profiles/box-harnesses).
;; Build with:
;;   guix time-machine -C env/guix/channels-lock.scm -- package -L src/guix \
;;     -p ~/.local/state/pylon/profiles/box-harnesses -m env/guix/manifests/box-harnesses.scm
(use-modules (guix profiles)
             (pylon packages llm))

(packages->manifest (list antigravity-cli claude-code codex opencode))
