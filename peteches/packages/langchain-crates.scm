;;; GNU Guix --- Functional package management for GNU
;;; peteches/packages/langchain-crates.scm
;;;
;;; Crate sources for the Rust-backed LangChain-family packages
;;; (python-ormsgpack, python-uuid-utils, python-meteorjson), generated with
;;;
;;;   guix import crate -f <sdist>/Cargo.lock <crate>
;;;
;;; on 2026-12-30 from the PyPI sdists of those versions.  The cargo build
;;; system consumes these as plain crate-source origins: cargo reads each
;;; package's own Cargo.lock and builds the graph, so these inputs only have
;;; to *provide* every crate source into the build environment (the
;;; 'unpack-rust-crates' phase does that).  No per-crate package and no
;;; 'requires' edge is needed -- that is the post-2025 rust-crates.scm model
;;; this channel pins (see gnu/packages/rust-crates.scm in the channel).

(define-module (peteches packages langchain-crates)
  #:use-module (guix download)
  #:use-module ((guix build-system cargo)
                #:select (crate-source define-cargo-inputs))
  #:export (lookup-cargo-inputs))
(define rust-ahash-0.8.12
  (crate-source "ahash" "0.8.12"
                "0xbsp9rlm5ki017c0w6ay8kjwinwm8knjncci95mii30rmwz25as"))
(define rust-associative-cache-3.0.1
  (crate-source "associative-cache" "3.0.1"
                "007b5n4x0n0syag8bzk5pj4m1m0z6sbqqdam7i93a0bxvkmlz2qk"))
(define rust-autocfg-1.5.0
  (crate-source "autocfg" "1.5.0"
                "1s77f98id9l4af4alklmzq46f21c980v13z2r1pcxx6bqgw0d1n0"))
(define rust-autocfg-1.5.1
  (crate-source "autocfg" "1.5.1"
                "0lqasy5i30flcgih1b50kvsk6z32g09r1q4ql7q81pj6228jy0zj"))
(define rust-bitflags-2.13.2
  (crate-source "bitflags" "2.13.2"
                "01hbgjwvid66850fzi76mvn5f2bqycx6sf165ng1kfjqq9bl1v9x"))
(define rust-block-buffer-0.10.4
  (crate-source "block-buffer" "0.10.4"
                "0w9sa2ypmrsqqvc20nhwr75wbb5cjr4kkyhpjm1z1lv2kdicfy1h"))
(define rust-bumpalo-3.20.4
  (crate-source "bumpalo" "3.20.4"
                "1nrq69ym33pmydashsxw1447a0r3v1q87drch9xzpchyzmkcz847"))
(define rust-bytecount-0.6.9
  (crate-source "bytecount" "0.6.9"
                "0pinq0n8zza8qr2lyc3yf17k963129kdbf0bwnmvdk1bpvh14n0p"))
(define rust-cc-1.11.2
  (crate-source "cc" "1.11.2"
                "0i8xv6psbly5zn2vpmv283cnl402jwlw3x6gjmx5r92lh4z9xvrk"))
(define rust-cfg-aliases-0.2.2
  (crate-source "cfg_aliases" "0.2.2"
                "09rm3dv28gbsal7w6q76lg2nfyn8wp789ska9b8vr1w750xfhygh"))
(define rust-cfg-if-1.0.4
  (crate-source "cfg-if" "1.0.4"
                "008q28ajc546z5p2hcwdnckmg0hia7rnx52fni04bwqkzyrghc4k"))
(define rust-cfg-if-1.0.5
  (crate-source "cfg-if" "1.0.5"
                "0026j56901nzjraap3da0a8njw42j66zcxnn6s2s9aa5bcblhxjf"))
(define rust-chacha20-0.10.2
  (crate-source "chacha20" "0.10.2"
                "01hvvbgdmqkcgs2s4f12s9wa5h2gbq05rqvypv61azlwd55mxhv5"))
(define rust-chrono-0.4.45
  (crate-source "chrono" "0.4.45"
                "09rkcgk6is2sdhqs9142zv8xqnj8ryx8m9hknllqwyv9wxi9x9qs"))
(define rust-core-detect-1.0.0
  (crate-source "core_detect" "1.0.0"
                "0j0xp1j6f9lrp4ybylc3d0zdg8jq2hkmr1122qyil14qk84q13vz"))
(define rust-cpufeatures-0.3.1
  (crate-source "cpufeatures" "0.3.1"
                "0rkm1l35jy1z1yfg723fddsxc7vr0gc1hhfvc138hnqiwc58p8jw"))
(define rust-crunchy-0.2.4
  (crate-source "crunchy" "0.2.4"
                "1mbp5navim2qr3x48lyvadqblcxc1dm0lqr0swrkkwy2qblvw3s6"))
(define rust-crypto-common-0.1.7
  (crate-source "crypto-common" "0.1.7"
                "02nn2rhfy7kvdkdjl457q2z0mklcvj9h662xrq6dzhfialh2kj3q"))
(define rust-digest-0.10.7
  (crate-source "digest" "0.10.7"
                "14p2n6ih29x81akj097lvz7wi9b6b9hvls0lwrv7b6xwyy0s5ncy"))
(define rust-encoding-rs-0.8.44
  (crate-source "encoding_rs" "0.8.44"
                "1xb9w64hibnyh68sfh9qll8h43k3716j5nzr0jdqdaq4wxsk29c9"))
(define rust-find-msvc-tools-0.1.15
  (crate-source "find-msvc-tools" "0.1.15"
                "0j5sh4lb7g8xh6kd67s0vz037ah5hlp9f2rbgbg9f41rqmf92rhw"))
(define rust-futures-core-0.3.34
  (crate-source "futures-core" "0.3.34"
                "0pjgv4fx0np6hrs5sz5a2phabwv0z70yr51v03injbi44bjrkmlj"))
(define rust-futures-task-0.3.34
  (crate-source "futures-task" "0.3.34"
                "1zfilqs8nwlfqz4prk7ihvpp5avvzins87ibzlxzq5fhs7ipshfd"))
(define rust-futures-util-0.3.34
  (crate-source "futures-util" "0.3.34"
                "1g3r9ghzq7c2fh34lis43i72xavk9p84npgfwgb5vfpqcwjajl0d"))
(define rust-generic-array-0.14.7
  (crate-source "generic-array" "0.14.7"
                "16lyyrzrljfq424c3n8kfwkqihlimmsg5nhshbbp48np3yjrqr45"))
(define rust-getrandom-0.4.3
  (crate-source "getrandom" "0.4.3"
                "16b0202fkdwz3p2cyll82dv24ljbn0wiyy829v4lwbkbflyqh3ih"))
(define rust-gimli-0.34.0
  (crate-source "gimli" "0.34.0"
                "047xmabk4x75a2i47m860d7z9p8bryrbz5jk7di1iia9ngqclcqh"))
(define rust-half-2.7.1
  (crate-source "half" "2.7.1"
                "0jyq42xfa6sghc397mx84av7fayd4xfxr4jahsqv90lmjr5xi8kf"))
(define rust-heck-0.5.0
  (crate-source "heck" "0.5.0"
                "1sjmpsdl8czyh9ywl3qcsfsq9a307dg4ni2vnlwgnzzqhc4y0113"))
(define rust-itoa-1.0.18
  (crate-source "itoa" "1.0.18"
                "10jnd1vpfkb8kj38rlkn2a6k02afvj3qmw054dfpzagrpl6achlg"))
(define rust-itoap-1.0.1
  (crate-source "itoap" "1.0.1"
                "1f48gsd18kbvskwbnwszhqjpk1l4rdmahh7kaz86b432cj9g8a4h"))
(define rust-jiff-core-1.0.1
  (crate-source "jiff-core" "1.0.1"
                "1f5p6kk6cxlwkb2rhnasjl2cl95z4qah4cb2v56n6x4qb886md5n"))
(define rust-js-sys-0.3.107
  (crate-source "js-sys" "0.3.107"
                "0fjdb084avbdxqb6n14lzszwn91wg88npasfym7bz2q9ahhrvh4d"))
(define rust-libc-0.2.180
  (crate-source "libc" "0.2.180"
                "1z2n7hl10fnk1xnv19ahhqxwnb4qi9aclnl6gigim2aaahw5mhxw"))
(define rust-libc-0.2.189
  (crate-source "libc" "0.2.189"
                "1whjfs375vlng2q6yrbzs73cvp5lm3w1n2gfqajb2vgf7zg3xbry"))
(define rust-libc-0.2.191
  (crate-source "libc" "0.2.191"
                "02i4j7pjh129y92rijaia4576131fa2xjsii1dc3c1fnlv4qgkb5"))
(define rust-mac-address-1.2.1
  (crate-source "mac_address" "1.2.1"
                "1093ipzb04xvz6692ykcap6cy9cb3mxvhazx7b36jnf4fld5il7k"))
(define rust-md-5-0.10.6
  (crate-source "md-5" "0.10.6"
                "1kvq5rnpm4fzwmyv5nmnxygdhhb2369888a06gdc9pxyrzh7x7nq"))
(define rust-memoffset-0.9.1
  (crate-source "memoffset" "0.9.1"
                "12i17wh9a9plx869g7j4whf62xw68k5zd4k0k5nh6ys5mszid028"))
(define rust-multiversion-no-op-1.0.0
  (crate-source "multiversion_no_op" "1.0.0"
                "03d2k7xk7vky38q48h08miw4jca34ymckggnrqggn60vlddvagvl"))
(define rust-nix-0.31.4
  (crate-source "nix" "0.31.4"
                "1xz7bg7jb612vcn77vz43rkaw96qrl8iz0fsfhr4yfwd2kl1rj1b"))
(define rust-no-panic-0.1.37
  (crate-source "no-panic" "0.1.37"
                "18a4v6kkgy6razk1mh4nj4kgxjryxrs38g3y67x8zwj48l5kg07w"))
(define rust-num-traits-0.2.19
  (crate-source "num-traits" "0.2.19"
                "0h984rhdkkqd4ny9cif7y2azl3xdfb7768hb9irhpsch4q3gq787"))
(define rust-once-cell-1.21.3
  (crate-source "once_cell" "1.21.3"
                "0b9x77lb9f1j6nqgf5aka4s2qj0nly176bpbrv6f9iakk5ff3xa2"))
(define rust-once-cell-1.21.4
  (crate-source "once_cell" "1.21.4"
                "0l1v676wf71kjg2khch4dphwh1jp3291ffiymr2mvy1kxd5kwz4z"))
(define rust-pin-project-lite-0.2.18
  (crate-source "pin-project-lite" "0.2.18"
                "0li7lxjqidvbksliq1jc7vl5izypdkcr0fsms1gncbam35bh2f69"))
(define rust-portable-atomic-1.13.0
  (crate-source "portable-atomic" "1.13.0"
                "0l79rf3pzlxmmrylr1c4k61qn8hzs6hzz69yk738pdcvsvj7d5zq"))
(define rust-portable-atomic-1.15.0
  (crate-source "portable-atomic" "1.15.0"
                "11csag858ndk5w4yz17h91vy53ynh67r2903gwwdn2cnilzbdj05"))
(define rust-proc-macro2-1.0.105
  (crate-source "proc-macro2" "1.0.105"
                "1rvgs5qdznlrqrgicmv24nybnrnv8kyvk2vi7s52ddna1q71hpak"))
(define rust-proc-macro2-1.0.107
  (crate-source "proc-macro2" "1.0.107"
                "1nb6ly8kp65f724kj73ippc7lvydss24sm2vagk6qpklpg4pwplq"))
(define rust-pyo3-0.30.1
  (crate-source "pyo3" "0.30.1"
                "1r0d5vj3cq0v049876j92qs535ydpxsvj6mqhwa0vfqmi8xs3712"))
(define rust-pyo3-build-config-0.30.1
  (crate-source "pyo3-build-config" "0.30.1"
                "0027wbdfv0i29j8sfbvsz905rjk1jm16l0l8hyd5ivnidlmhw4vh"))
(define rust-pyo3-ffi-0.30.1
  (crate-source "pyo3-ffi" "0.30.1"
                "1i6i0hm3qb2z1wb5zgb19wy9fnl4vbxybrsc5lhnsa2walygfzsy"))
(define rust-pyo3-macros-0.30.1
  (crate-source "pyo3-macros" "0.30.1"
                "0q0vd5d3q08xq5a42y246j9rki53vl9zffdnwc3q5fy7c9c2wvf4"))
(define rust-pyo3-macros-backend-0.30.1
  (crate-source "pyo3-macros-backend" "0.30.1"
                "16svl8w0gabsx43fxbdz1r209lgwl9y57lajxwm2mrradw39zf1q"))
(define rust-quote-1.0.43
  (crate-source "quote" "1.0.43"
                "02n41mlr81qmczac7m5kjy51y8b7yrb8ym4ncmjycampjjjxjx6w"))
(define rust-quote-1.0.47
  (crate-source "quote" "1.0.47"
                "00ch0yyzvv6s671ik0kcsbw8nigdaj2g3fr61kcahwx48aqlvgqz"))
(define rust-r-efi-6.0.0
  (crate-source "r-efi" "6.0.0"
                "1gyrl2k5fyzj9k7kchg2n296z5881lg7070msabid09asp3wkp7q"))
(define rust-rand-0.10.4
  (crate-source "rand" "0.10.4"
                "04cv998yj3apwm1hcizych49yl6bhbzc613g8s8aavkyqrvs4vwg"))
(define rust-rand-core-0.10.1
  (crate-source "rand_core" "0.10.1"
                "0s9wiacxrr100icl7i41308gcj85nlcclrc5jx1jd6p10dhigf33"))
(define rust-rustversion-1.0.23
  (crate-source "rustversion" "1.0.23"
                "07z2a843fs80fawwflj9jwn49k9b0bd0dhhbvy0ar69vaxd72m6g"))
(define rust-scopeguard-1.2.0
  (crate-source "scopeguard" "1.2.0"
                "0jcz9sd47zlsgcnm1hdw0664krxwb5gczlif4qngj2aif8vky54l"))
(define rust-serde-1.0.229
  (crate-source "serde" "1.0.229"
                "1fp04fq4a79bpm61xz1zy0pbz4kpc7d771zii1k3inmszq55jj21"))
(define rust-serde-bytes-0.11.19
  (crate-source "serde_bytes" "0.11.19"
                "1a1y1v0r9akqyvprxnmpgc0i8wybqqpvgi01mi8qxn3rkrq41m55"))
(define rust-serde-core-1.0.229
  (crate-source "serde_core" "1.0.229"
                "0j1ajiha76h3nmd976il9li6975k121xa7jb39ws8n0yqp4s5p37"))
(define rust-serde-derive-1.0.229
  (crate-source "serde_derive" "1.0.229"
                "0j4k63i7h1bikxwz2c89ig0hrwbnl9mz1czn85xx99x5cc9dg9g7"))
(define rust-sha1-smol-1.0.1
  (crate-source "sha1_smol" "1.0.1"
                "0pbh2xjfnzgblws3hims0ib5bphv7r5rfdpizyh51vnzvnribymv"))
(define rust-shlex-2.0.1
  (crate-source "shlex" "2.0.1"
                "1fjsll1cd7d2bcpdij9kd6w62rpbc7qqzvydvs021vsmr1cxvypq"))
(define rust-simdutf8-0.1.5
  (crate-source "simdutf8" "0.1.5"
                "0vmpf7xaa0dnaikib5jlx6y4dxd3hxqz6l830qb079g7wcsgxag3"))
(define rust-slab-0.4.12
  (crate-source "slab" "0.4.12"
                "1xcwik6s6zbd3lf51kkrcicdq2j4c1fw0yjdai2apy9467i0sy8c"))
(define rust-smallvec-1.16.4
  (crate-source "smallvec" "1.16.4"
                "1j772prjisi2872lxry7d9fkss3dfbjwl16jmsvvp2qvk2qx9mfh"))
(define rust-syn-2.0.114
  (crate-source "syn" "2.0.114"
                "0akw62dizhyrkf3ym1jsys0gy1nphzgv0y8qkgpi6c1s4vghglfl"))
(define rust-syn-3.0.10
  (crate-source "syn" "3.0.10"
                "0ygaz8ccgap0vb0faifk1xv1p2sayg490r038fab1c57lfzcrsaa"))
(define rust-syn-3.0.2
  (crate-source "syn" "3.0.2"
                "18w7g5b9c585jw2rgvhygqdli8hq7w2jcds4h05lgz5plbbdc1x2"))
(define rust-syn-3.0.3
  (crate-source "syn" "3.0.3"
                "18srnql3cd39j9q6hf1az02p67rlr1rf6njx9zx4vxj9i3jvmsak"))
(define rust-target-lexicon-0.13.4
  (crate-source "target-lexicon" "0.13.4"
                "1fnh3md1p3bsxviyydvg9qk5q9i9x5a5s5f7ygi6f84ahpmhgpdi"))
(define rust-target-lexicon-0.13.5
  (crate-source "target-lexicon" "0.13.5"
                "1jm6lmf9hsn7ri2d6v9gg6fy24lylhskh6pbxh71f82wdxd97dmd"))
(define rust-target-lexicon-0.13.6
  (crate-source "target-lexicon" "0.13.6"
                "1nliw82yf6wixhv7pqkdhrrjhsxx01kcb00nv6r89ymblbipni4c"))
(define rust-typenum-1.20.1
  (crate-source "typenum" "1.20.1"
                "086s9ly0906kw5yw41249fba97w5zfxf03pyfwdkffvcprqfixdn"))
(define rust-unicode-ident-1.0.22
  (crate-source "unicode-ident" "1.0.22"
                "1x8xrz17vqi6qmkkcqr8cyf0an76ig7390j9cnqnk47zyv2gf4lk"))
(define rust-unicode-ident-1.0.24
  (crate-source "unicode-ident" "1.0.24"
                "0xfs8y1g7syl2iykji8zk5hgfi5jw819f5zsrbaxmlzwsly33r76"))
(define rust-unicode-ident-1.0.27
  (crate-source "unicode-ident" "1.0.27"
                "0qv54hz0sxmspjyr162z3435pnyylzjjhx3j4k1s359pqgb59ix2"))
(define rust-unwinding-0.2.11
  (crate-source "unwinding" "0.2.11"
                "1fpnsgmf3z2klidicjh5dps3yf2cfazjzgc0gfm5jhnc4x7cw38y"))
(define rust-uuid-1.29.3
  (crate-source "uuid" "1.29.3"
                "0r1v5bh3xrdqgrywfmg9yqplyjm018a5gs0345qvvx52zxfv251w"))
(define rust-version-check-0.9.5
  (crate-source "version_check" "0.9.5"
                "0nhhi4i5x89gm911azqbn7avs9mdacw2i3vcz3cnmz3mv4rqz4hb"))
(define rust-wasm-bindgen-0.2.130
  (crate-source "wasm-bindgen" "0.2.130"
                "071xi9mqha1vdrxsjgndjgcf0azkl8g5yahkn2qbiiynvla1q650"))
(define rust-wasm-bindgen-macro-0.2.130
  (crate-source "wasm-bindgen-macro" "0.2.130"
                "1ncfybmdiczbsjz8a257a13k8n7dnl15khvgjrkbzgcslc11m4vf"))
(define rust-wasm-bindgen-macro-support-0.2.130
  (crate-source "wasm-bindgen-macro-support" "0.2.130"
                "0fm58fh6gkhlmi15rhzvcgz35x5s6kkvi9ik3s1vsmg4h11bb91c"))
(define rust-wasm-bindgen-shared-0.2.130
  (crate-source "wasm-bindgen-shared" "0.2.130"
                "17iq85zyk1z7hq533c0apj5ix0y0ks35fbszxv31cl3jk0vrq7rv"))
(define rust-windows-link-0.2.1
  (crate-source "windows-link" "0.2.1"
                "1rag186yfr3xx7piv5rg8b6im2dwcf8zldiflvb22xbzwli5507h"))
(define rust-windows-sys-0.61.2
  (crate-source "windows-sys" "0.61.2"
                "1z7k3y9b6b5h52kid57lvmvm05362zv1v8w0gc7xyv5xphlp44xf"))
(define rust-xxhash-rust-0.8.21
  (crate-source "xxhash-rust" "0.8.21"
                "1mgs121s7ji96jgqb39pzj55g4ni1a203v311p0bqgjjpcyi5pj0"))
(define rust-zerocopy-0.8.33
  (crate-source "zerocopy" "0.8.33"
                "1z9d6z8p1ndf0yrvw99jr5zcjnd4270kv4rivqqyi7hbs5l533v6"))
(define rust-zerocopy-derive-0.8.33
  (crate-source "zerocopy-derive" "0.8.33"
                "1wbh4bil3kqfmiwxlpzhxba6fyh09nsy87k7idk8b1hadfr64y9c"))
(define rust-zmij-1.0.23
  (crate-source "zmij" "1.0.23"
                "06zwri21nnrl34rwinmvbciap8yk1mrl8qfg9pff7lgspc56sri9"))

;;; The lookup table (cargo-inputs NAME #:module MODULE) always consults.
;;; Note the fixed name: it looks up 'lookup-cargo-inputs' in MODULE.
(define-cargo-inputs
 lookup-cargo-inputs
 (python-ormsgpack =>
        (list rust-ahash-0.8.12
              rust-autocfg-1.5.0
              rust-cfg-if-1.0.4
              rust-chrono-0.4.45
              rust-crunchy-0.2.4
              rust-half-2.7.1
              rust-heck-0.5.0
              rust-itoa-1.0.18
              rust-libc-0.2.180
              rust-num-traits-0.2.19
              rust-once-cell-1.21.3
              rust-portable-atomic-1.13.0
              rust-proc-macro2-1.0.105
              rust-pyo3-0.30.1
              rust-pyo3-build-config-0.30.1
              rust-pyo3-ffi-0.30.1
              rust-pyo3-macros-0.30.1
              rust-pyo3-macros-backend-0.30.1
              rust-quote-1.0.43
              rust-serde-1.0.229
              rust-serde-bytes-0.11.19
              rust-serde-core-1.0.229
              rust-serde-derive-1.0.229
              rust-simdutf8-0.1.5
              rust-smallvec-1.16.4
              rust-syn-2.0.114
              rust-syn-3.0.2
              rust-target-lexicon-0.13.4
              rust-unicode-ident-1.0.22
              rust-version-check-0.9.5
              rust-zerocopy-0.8.33
              rust-zerocopy-derive-0.8.33)
        )
 (python-uuid-utils =>
        (list rust-autocfg-1.5.1
              rust-bitflags-2.13.2
              rust-block-buffer-0.10.4
              rust-bumpalo-3.20.4
              rust-cfg-aliases-0.2.2
              rust-cfg-if-1.0.5
              rust-chacha20-0.10.2
              rust-cpufeatures-0.3.1
              rust-crypto-common-0.1.7
              rust-digest-0.10.7
              rust-futures-core-0.3.34
              rust-futures-task-0.3.34
              rust-futures-util-0.3.34
              rust-generic-array-0.14.7
              rust-getrandom-0.4.3
              rust-heck-0.5.0
              rust-js-sys-0.3.107
              rust-libc-0.2.191
              rust-mac-address-1.2.1
              rust-md-5-0.10.6
              rust-memoffset-0.9.1
              rust-nix-0.31.4
              rust-once-cell-1.21.4
              rust-pin-project-lite-0.2.18
              rust-portable-atomic-1.15.0
              rust-proc-macro2-1.0.107
              rust-pyo3-0.30.1
              rust-pyo3-build-config-0.30.1
              rust-pyo3-ffi-0.30.1
              rust-pyo3-macros-0.30.1
              rust-pyo3-macros-backend-0.30.1
              rust-quote-1.0.47
              rust-r-efi-6.0.0
              rust-rand-0.10.4
              rust-rand-core-0.10.1
              rust-rustversion-1.0.23
              rust-sha1-smol-1.0.1
              rust-slab-0.4.12
              rust-syn-3.0.10
              rust-target-lexicon-0.13.6
              rust-typenum-1.20.1
              rust-unicode-ident-1.0.27
              rust-uuid-1.29.3
              rust-version-check-0.9.5
              rust-wasm-bindgen-0.2.130
              rust-wasm-bindgen-macro-0.2.130
              rust-wasm-bindgen-macro-support-0.2.130
              rust-wasm-bindgen-shared-0.2.130
              rust-windows-link-0.2.1
              rust-windows-sys-0.61.2)
        )
 (python-meteorjson =>
        (list rust-associative-cache-3.0.1
              rust-bytecount-0.6.9
              rust-cc-1.11.2
              rust-cfg-if-1.0.4
              rust-core-detect-1.0.0
              rust-encoding-rs-0.8.44
              rust-find-msvc-tools-0.1.15
              rust-gimli-0.34.0
              rust-itoap-1.0.1
              rust-jiff-core-1.0.1
              rust-libc-0.2.189
              rust-multiversion-no-op-1.0.0
              rust-no-panic-0.1.37
              rust-once-cell-1.21.4
              rust-proc-macro2-1.0.107
              rust-pyo3-build-config-0.30.1
              rust-pyo3-ffi-0.30.1
              rust-quote-1.0.47
              rust-rustversion-1.0.23
              rust-scopeguard-1.2.0
              rust-shlex-2.0.1
              rust-simdutf8-0.1.5
              rust-syn-3.0.3
              rust-target-lexicon-0.13.5
              rust-unicode-ident-1.0.24
              rust-unwinding-0.2.11
              rust-xxhash-rust-0.8.21
              rust-zmij-1.0.23)
        )
 )
