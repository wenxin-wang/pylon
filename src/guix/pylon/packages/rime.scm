;;; Copyright (c) 2026 Wenxin Wang.  SPDX-License-Identifier: MIT
;;; See LICENSE at the repository root for the permission notice.

(define-module (pylon packages rime)
  #:use-module (guix build-system copy)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:export (rime-ice
            rime-ice-data-files))

(define rime-ice-data-files
  '("cn_dicts"
    "en_dicts"
    "opencc"
    "lua"
    "default.yaml"
    "squirrel.yaml"
    "weasel.yaml"
    "rime_ice.schema.yaml"
    "rime_ice.dict.yaml"
    "t9.schema.yaml"
    "double_pinyin.schema.yaml"
    "double_pinyin_abc.schema.yaml"
    "double_pinyin_mspy.schema.yaml"
    "double_pinyin_sogou.schema.yaml"
    "double_pinyin_flypy.schema.yaml"
    "double_pinyin_ziguang.schema.yaml"
    "double_pinyin_jiajia.schema.yaml"
    "symbols_v.yaml"
    "symbols_caps_v.yaml"
    "radical_pinyin.schema.yaml"
    "radical_pinyin.dict.yaml"
    "melt_eng.schema.yaml"
    "melt_eng.dict.yaml"
    "custom_phrase.txt"))

(define-public rime-ice
  (package
    (name "rime-ice")
    (version "2026.06.30")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/iDvel/rime-ice")
             (commit "6810e8916d160498620a16fef2135956fecbd485")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jvnwaaykr78917y4sl8mg8f2f1yn1z0354xm4hxmpx1i0aq25qx"))))
    (build-system copy-build-system)
    (arguments
     (list #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'fix-luajit-pin-cand-patterns
                 (lambda _
                   (substitute* "lua/pin_cand_filter.lua"
                     (("\"\\[\\^\" \\.\\. delimiter \\.\\. \"\\]\\+\"")
                      "\"[^%z]+\"")))))
           #:install-plan
           #~(quote #$(map (lambda (file)
                             (list file (string-append "share/rime-ice/" file)))
                           rime-ice-data-files))))
    (home-page "https://github.com/iDvel/rime-ice")
    (synopsis "Rime schemas, dictionaries and plugins for Pinyin input")
    (description
     "Rime-ice data files (dictionaries, OpenCC transforms, Lua plugins and
Simplified Chinese Pinyin schemas) for fcitx5-rime.")
    (license license:gpl3)))
