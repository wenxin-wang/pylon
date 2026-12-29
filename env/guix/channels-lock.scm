;; Paired Guix/Nonguix checkouts verified at
;; https://cuirass.nonguix.org/eval/14574 (2026-12-28) and dry-run checked
;; against box-host, box-guest, lark-cli and paseo-browser manifests/Home.
;; Local packages still need building.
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
          "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5")))))
