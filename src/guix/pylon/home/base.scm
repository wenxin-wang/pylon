;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon home base)
  #:use-module (gnu home)
  #:use-module (gnu home services)
  #:use-module (gnu home services shells)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (pylon home dotfiles)
  #:use-module (pylon utils file path)
  #:export (base-home-services))

(define (base-home-packages)
  (specifications->packages
   '("bash-completion"
     "tmux"
     "direnv"
     "fd"
     "fswatch"
     "git"
     "git-lfs"
     "ripgrep"
     "rsync"
     "vim"
     "zip"
     "unzip"
     "7zip"
     "bind:utils"
     "tcpdump"
     "netcat-openbsd"
     "iproute2"
     "iputils"
     "traceroute"
     "mtr"
     "curl"
     "wget"
     "age"
     "bubblewrap"
     "password-store"
     "sshpass"
     "htop"
     "ncdu"
     "inotify-tools"
     "nss-certs"
     "python-wrapper"
     "pv"
     "xdg-utils")))

(define (base-home-services)
  (append
   (list
    (simple-service 'base-home-packages
                    home-profile-service-type
                    (base-home-packages))
    (simple-service 'profile-d
                    home-shell-profile-service-type
                    (list (plain-file "profile-d.sh" "\
for profile in \"$HOME\"/.profile.d/*.sh; do
    [ -r \"$profile\" ] && . \"$profile\"
done
unset profile
")))
    (simple-service 'writable-gitconfig
                    home-activation-service-type
                    #~(let* ((home (getenv "HOME"))
                             (file (string-append home "/.gitconfig"))
                             (target (false-if-exception (readlink file))))
                        (when (and target
                                   (or (string-prefix? "/gnu/store/" target)
                                       (string-prefix?
                                        (string-append home "/.guix-home/")
                                        target)))
                          (delete-file file))
                        (unless (false-if-exception (lstat file))
                          (close-port (open-file file "a"))))))
   (pylon-dotfiles-services
    (list (project-path "env/dotfiles/common")))))
