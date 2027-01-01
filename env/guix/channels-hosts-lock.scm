;; Host-layer channel lock for pylon Guix System and independent Home.
;; Shares the exact guix and nonguix baseline pinned in env/guix/channels-lock.scm
;; and adds only the three host-layer channels needed by desktop/system hosts
;; (rosenthal, sops-guix, shikanox).  pantherx, small-guix and gocix are dropped.
(list (channel
       (name 'guix)
       (url "https://codeberg.org/guix/guix.git")
       (branch "master")
       (commit "da9a874de3854c5511cf55de371bae2eb70f5d6e")
       (introduction
        (make-channel-introduction
         "9edb3f66fd807b096b48283debdcddccfea34bad"
         (openpgp-fingerprint
          "BBB0 2DDF 2CEA F6A8 0D1D  E643 A2A0 6DF2 A33A 54FA"))))
      (channel
       (name 'nonguix)
       (url "https://gitlab.com/nonguix/nonguix")
       (branch "master")
       (commit "2bd10bd1021455050cd0889e265ed715b9c872d6")
       (introduction
        (make-channel-introduction
         "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
         (openpgp-fingerprint
          "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))
      (channel
       (name 'rosenthal)
       (url "https://codeberg.org/hako/rosenthal.git")
       (branch "trunk")
       (commit "a7073acb3964baafad4ef48bdab19f9b92170552")
       (introduction
        (make-channel-introduction
         "7677db76330121a901604dfbad19077893865f35"
         (openpgp-fingerprint
          "13E7 6CD6 E649 C28C 3385  4DF5 5E5A A665 6149 17F7"))))
      (channel
       (name 'sops-guix)
       (url "https://github.com/fishinthecalculator/sops-guix.git")
       (branch "main")
       (commit "c53e27e533836ea8595626ba6796dee5362f8c4a")
       (introduction
        (make-channel-introduction
         "0bbaf1fdd25266c7df790f65640aaa01e6d2dbc9"
         (openpgp-fingerprint
          "8D10 60B9 6BB8 292E 829B  7249 AED4 1CC1 93B7 01E2"))))
      (channel
       (name 'shikanox)
       (url "https://codeberg.org/ch4og/shikanox.git")
       (branch "main")
       (commit "9f23b8148e0b4e3c0fcd4849e40411ec02bb5173")
       (introduction
        (make-channel-introduction
         "fe3b5f72aa676c69f4d43507bdd18fb051906917"
         (openpgp-fingerprint
          "7C9E 7EBA 828C 58DF DACE  5BED 4DCC 7AB7 FC75 319B")))))
