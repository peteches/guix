(define-module (peteches packages ai-bots)
  #:use-module (guix packages)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix build-system copy)
  #:use-module (gnu packages node)
  #:use-module (gnu packages pdf)
  #:use-module (gnu packages video)
  #:use-module (peteches packages pi-coding-agent))

;;; Commentary:
;;;
;;; The area_51 AI bots — Tiffany first (@peteches_pa_bot on Telegram), and whatever else
;;; lands under bots/ in the aiBots repository.  Everything there is plain Node ESM: src/lib
;;; reimplements what we need on top of node:sqlite, node:http and Intl, so there is no npm install,
;;; nothing to compile and no package-lock.json to honour — which is why this package can be a
;;; copy-build-system with two extra phases instead of a hand-built dependency tree like rules-lawyer
;;; needs.
;;;
;;; One thing it does have since the pi-durable work (aiBots docs/rearchitecture-on-pi-durable.md):
;;; bots/Tiffany/host.mjs imports @earendil-works/pi-durable, /chord/context and pi-ai/models as bare
;;; specifiers, and ESM ignores NODE_PATH.  So the package installs a node_modules farm next to the
;;; code — symlinks into store paths of Guix-packaged packages from
;;; peteches/packages/pi-coding-agent.scm (the 1.6.0 line from 0.4.0 on; the 1.5.2 line is still packaged
;;; beside it, but nothing in here points at it any more).  Symlinks are enough because each of those
;;; carries its whole npm closure inside itself as real directories (npm --install-links; checked
;;; against the built output), which is also why none of the realpath-vs-symlink trouble described at
;;; length in that file applies here: nothing resolves out of a symlink into a bare store path.
;;; openai (7.59.0 at this line) and partial-json need no entry: re-measured on the built 1.6.0 output, pi-ai's
;;; only remaining declared dependencies are absolute file:///gnu/store paths, and those trees sit inside pi-ai's
;;; own store path as real directories (find … -name openai answers type 'd' with no link target).
;;;
;;; Source comes from gitolite over plain HTTPS, the same way rules-lawyer does it:
;;;
;;;   https://git.ts.peteches.co.uk/ai-bots.git/     the form our packages already use
;;;   ssh://<you>@git.ts.peteches.co.uk/ai-bots.git  where you push from (gitolite ACLs)
;;;
;;; What gets installed:
;;;
;;;   $out/share/aibots/src/lib/*.mjs   the shared libraries every bot shares
;;;   $out/share/aibots/bots/<Bot>/     code, config.json, persona.json, prompt/, workflows/
;;;   $out/share/aibots/docs/           design docs and the dependency pin file (index.mjs status
;;;                                     reads docs/dependencies.json next to its own file)
;;;   $out/share/aibots/node_modules/   symlinks for the durable host's bare specifiers
;;;   $out/bin/<bot>                    exec node $out/share/aibots/bots/<Bot>/index.mjs "$@"
;;;
;;; bots/<Bot>/data/ is deliberately NOT installed.  A store path is read-only and a running
;;; bot writes sqlite databases, transcripts, inbound voice notes and generated pictures; the
;;; service sets TIFFANY_DATA_DIR to /var/lib/<bot> rather than letting it fall back to
;;; bots/<Bot>/data next to the code (see services/ai-bots.scm).  persona.json, prompt/system.md
;;; and config.json are read-only inputs and do belong in the store.
;;;
;;; node is propagated because the wrapper execs it.  ffmpeg (+ffprobe) is propagated because
;;; the voice pipeline shells out to it: Telegram only accepts ogg/opus for voice notes, so a
;;; synthesized .wav has to be transcoded before it can be sent.  src/lib/system.mjs looks on
;;; PATH first and then scans /gnu/store, so having ffmpeg in the profile is enough either way.
;;;
;;; Updating the pin: set ai-bots-commit to the commit you pushed — read it from `git log -1 --format=%H' rather
;;; than from memory, and confirm it is actually published, because guix fetches over plain HTTPS from
;;; ai-bots-repo-url and a commit that only exists in someone's working tree is unfetchable (the anonymous ref
;;; listing at <url>/info/refs?service=git-upload-pack answers without credentials here).  Then poison the
;;; sha256 below and build through a manifest, because two more convenient forms do not work in this tree:
;;;   printf '(use-modules (peteches packages ai-bots))\n(packages->manifest (list ai-bots))' >/tmp/manifest-ai-bots.scm
;;;   guix build -L . -m /tmp/manifest-ai-bots.scm
;;; Guix answers "expected hash: <poison> / actual hash: <new>" — copy that string verbatim, and re-measure it
;;; with `guix hash -rx <the …-ai-bots-<version>-checkout> path the message names' before trusting it.  What does
;;; NOT work here, each measured: `guix build -f peteches/packages/ai-bots.scm' (the file ends in define-public,
;;; which evaluates to #<unspecified>, so -f reports "not something we can build"), the spec form
;;; MODULE.scm:ai-bots:source ("unknown package"), and a digest poisoned to literal all-zeros (it fails to load).
;;; Commit and hash move together; a fresh commit with a stale hash is the half-update that eats a
;;; build before it errors.

(define-public ai-bots-repo-url "https://git.ts.peteches.co.uk/ai-bots.git/")

;; Pinned commit of the aiBots repository: 816e973 (docs note + AGENTS for the silent research turn), on top of 13489c2
;; ("fix(tiffany): search survives DDG's scheme-less wrapper, and a turn that runs out of rounds is continued"), on top of 92b05b6/70d8e6a/3564fda
;; (the approval gate and its two fixes) and 3788a3d (deps → 1.6.0, which re-pinned docs/dependencies.json — that JSON is read at RUNTIME by
;; `bots/Tiffany/index.mjs status`, so the installed source has to carry it or she reports the wrong pinned versions).  Why this one matters packaged:
;; DuckDuckGo is Tiffany's only search provider on this box (no SEARXNG_URL, no BRAVE_API_KEY), and its result wrappers are written
;; protocol-relative now (`href="//duckduckgo.com/l/?uddg=…"`), which the old `^https?:`-anchored pattern left on every URL — so a packaged
;; search returned "no results" for queries the live page had ten real hits for, and at 11:14 today a research turn burned six of its eight tool
;; rounds retrying queries and then hit durable's turn limit without an answer. Packaged too: `agent.maxSteps` 8 → 20 (the same number is
;; durable's conversation maxTurns) and the continuation in `bots/Tiffany/host.mjs`, so a run that spends its budget gets one more round on the
;; results it already has instead of answering "that came back empty".  The version stays at
;; 0.4.0 on purpose: what is deployed is already 0.4.0, so only the store path's hash moves.  Bump the commit together with the sha256
;; below: commit and hash move as one, and a fresh commit on a stale hash silently reuses the old checkout.
;; Pinned commit 39e8296: silent-by-default pictures + caption is her choice (39e8296), on top of
;; f18fba9 (smaller generations, Telegram-safe sends), edbc0b0, a19590d, 990543c.
;; Pinned commit 86f9678: the rules-lawyer bot as an ai-bot — bots/RulesLawyer (Discord transport,
;; hybrid RAG retrieval, durable memory, empty-index startup warning, corrected config notes),
;; src/lib/discord.mjs, the repaired rag-worker/storage pair, scripts/rag-ingest.mjs and
;; docs/notes/rag-ingest-2026-12-09.md, on top of f80e8b3/9f161e9 and 39e8296.
;; Pinned commit d2511ae (0.5.12): the rules-lawyer Discord reconnect-loop fix — op 7/op 9 close
;; the socket before reconnecting, stale closes no longer clear the current heartbeat, and a fatal
;; close exits loudly through onFatalClose. The loop connected 1255 times in 27 hours until Discord
;; reset the token for >1000 connections (measured 2026-12-11, /var/log/ruleslawyer-ai.log).
;; Pinned commit e3e8c26 (0.5.13): the slow-turn notice — a RulesLawyer turn still running at
;; durable.slowNoticeMs posts "still working" into its answer thread and waits for the doubled
;; waitTimeoutMs cap (600 s), because a real answer committed 39 s after the old 300 s cap
;; reported timed_out (measured 2026-12-11, docs/notes/slow-turn-notice-2026-12-11.md). The wait
;; seam itself is src/lib/turn-watch.mjs, with six unit tests.
;; Pinned commit 92866f8 (0.5.14): the idle wait cap — Tiffany's waitTimeoutMs aborted a turn whose bots_wait was
;; parked on a delegated job (the 2026-12-12 battlefronts turn reported "that turn came back empty (timed_out)"
;; while the job ran on); settle() now re-arms on every tool result and park, onToolPark is finally forwarded to
;; registrations, and bots_start/pi_run/pi_continue ping his chat that a job has started (notifyChat), with real
;; handler timeouts for the long tools (the durable wrapper capped everything at 120 s).
;; Pinned commit 6400330 (0.5.15): make_video — the h3-long-video workflow vendored into the
;; package (bots/Tiffany/skills/) and wired as a first-class Tiffany tool over src/lib/video.mjs,
;; so video takes no longer go through a pi session. On top of 92866f8 (the idle wait cap).
;; Pinned commit fc8f320 (0.5.16): the GURPS library and the RAG ingest fixes. The whole
;; ~/area_51/40kCampaign/gurps tree (203 PDFs) is extracted and cleaned into
;; bots/RulesLawyer/library/gurps, which matters *because the package ships bots/ wholesale*:
;; before this the deployed rules-lawyer could embed GURPS into its index but its grep, read_file
;; and list_dir still saw only wh40k, so a hit it quoted could not be read back. Two bugs in
;; src/lib/rag-storage.mjs came out of the same ingest and are fixed in edfd7da — syncFts()
;; interpolated chunk text into SQL, so one U+0000 in a Pyramid extraction ended the statement and
;; rolled the batch back (95 of 127 chunks), and its plain FTS5 INSERT made any re-ingest of an
;; indexed document fail with "constraint failed" (0 of 127). Both are pinned by unit tests.
;; Pinned commit 7ca409e (0.5.18): the RulesLawyerPy research-loop bounds — round cap,
;; repeat detector, doc-id-prefix collection filtering, late-answer delivery (the
;; 2026-12-31 Votann incident).  This commit is what the sibling
;; (peteches packages ruleslawyer-py) fetches from the same origin — the two pins move together,
;; which is why ai-bots-checkout-hash below is now a shared define-public instead of an inline
;; literal.  On top of f43ba08 (0.5.17).
;; Pinned commit 1b59cfa (0.5.19): the collection tagging pass — src/lib/rag-collections.mjs,
;; scripts/tag-collections.mjs (idempotent metadata back-fill) and rag-ingest.mjs tagging every
;; new chunk.  scripts/ ships in this package (see the install-plan note below), which is why the
;; pin has to move for a change that only touches an operator script.  On top of 7ca409e (0.5.18).
(define-public ai-bots-commit "1b59cfab3b06e2b7afbaa9e51e6b32b4520b8032")

;; The checkout digest for ai-bots-commit above, shared with (peteches packages ruleslawyer-py),
;; which pins the same commit of the same origin.  The ritual is unchanged — poison THIS value
;; (one character of the trailing base32, not the leading '0'), build through
;; /tmp/manifest-ai-bots.scm once, and copy the "actual hash" Guix reports verbatim; every
;; commit bump needs it, a version bump alone does not move the digest.  See the long comment
;; inside the package's origin below for the measured traps (base32 alphabet, all-zero poison,
;; stale-hash silent reuse).
(define-public ai-bots-checkout-hash "0bv3xxrc87vaqmfgc90i9ij2h3931mz0rmkvcj1jxi9xfnp3v9an")

(define-public ai-bots
  (package
    (name "ai-bots")
    ;; 0.4.0 because the engine line moves, not just the source: pi-durable 1.6.0 changes restart semantics
    ;; (a parked tool call is re-asked after a crash instead of answered with a synthetic error).  The version
    ;; names the store path — …-ai-bots-<version>/bin/tiffany — and that path is what shepherd compares, so
    ;; bumping here is also how the running service gets forced to notice.  Never goes backwards or stays put.
    ;; 0.5.17: the RulesLawyerPy commit (f43ba08) — additive for Tiffany (her code is untouched),
    ;; but the version must move so the pinned commit and the store path move together.
    (version "0.5.19")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference (url ai-bots-repo-url) (commit ai-bots-commit)))
       (file-name (git-file-name name version))
      ;; Hash for the commit above, obtained by the ritual: poison it (a literal all-zeros digest does not load
      ;; in this Guix — flip a character instead), build once, copy the
      ;; hash Guix reports.  A stale hash here reuses last week's checkout instead of failing.
      ;; The trap is nix-base32's alphabet, not hex: the digits are 0123456789abcdfghijklmnpqrsvwxyz, so a leading
      ;; '0' and any 'x' (this digest has two: …617669x1q0a… and …xrz2s4mpmy) are ordinary characters, not a "0x" prefix Guix
      ;; added.  Read it as hex anyway, strip the apparent prefix, left-pad back to the 52 characters Guix wants,
      ;; and the file loads, decodes and round-trips while describing a digest differing from the real one only in
      ;; its last byte (measured once on this box: …d500 against …d574) — so it fails as "hash mismatch", which
      ;; looks nothing like the padding mistake it was.  Copy what Guix prints; never re-format a digest by hand.
      ;; Copy the reported string verbatim; `guix hash -rx --format=base16 <checkout>' plus a converter is
      ;; how I confirmed which one was right when Guix's own message misled me.  Every bump repeats the ritual
      ;; (poison one character, build once, copy Guix's "actual hash"): this value came from 0.4.0 at 92b05b6, poisoned
      ;; …yqly → …yqlz, and `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: <the poison>   actual hash: 19vsnzrp65nylzldnf2vs617669x1q0a2if5m0yhg7xrz2s4mpmy
      ;; for the checkout it had just fetched (/gnu/store/v487ypdmnjgrq383ifyf45w08wf9fp1w-ai-bots-0.4.0-checkout);
      ;; pasted back verbatim, the same command built /gnu/store/zgdjhcq1955kqbp976l5yhf4c54c99cq-ai-bots-0.4.0.
      ;; Same ritual at 816e973: poisoned …mpmy → …mpmz, and `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: 19vsnzrp65nylzldnf2vs617669x1q0a2if5m0yhg7xrz2s4mpmz
      ;;   actual hash:   0lrl19aga7a476r6dw6hyk03qrj45gkkxjcpk880vh3xw2lvj290
      ;; for /gnu/store/xx05sy8xb2lghq33frs5mi1siqj43jj2-ai-bots-0.4.0-checkout, whose own `guix hash -rx' agrees character for character —
      ;; and that digest really does begin with the digit '0', which is why this one looks like a hex prefix and is not one.
      ;; Two things do NOT work on this box, both learned doing it: a literal all-zeros digest fails to *load*
      ;; ("guix/base32.scm:237:27 … bytevector-u8-ref: Argument 2 out of range: 28", so poison the last character
      ;; instead — 51 zeros and a '1' loads fine), and the spec `peteches/packages/ai-bots.scm:ai-bots:source'
      ;; answers "unknown package" here, so build through a manifest holding (packages->manifest (list ai-bots))
      ;; and let the source derivation fail early; that is just as cheap, since nothing else builds.
      ;; Note a nix-base32 digest may legitimately start with '0' — it is a digit, not a "0x" prefix.
      ;; Same ritual at 1cea272 (the stale-model no_model fix): poisoned …123i → …123j, and
      ;; `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: 0y4pqqbhc8id7ssvi67683hdlnsm2xp0pdhbb9lxg2h016ss123j
      ;;   actual hash:   15nh2p6da4vh4lwxgxa7581q6i43j4pm83q8vaj7mm71md9dva6g
      ;; for /gnu/store/gnd0g3a1rwj6qylvdgxy9k3ssdg0ym0r-ai-bots-0.4.0-checkout; pasted back verbatim it built
      ;; /gnu/store/a304rpz32mvy6ryz9hxj56psyh22fgml-ai-bots-0.4.0.
      ;; Same ritual at 990543c (generate_image + reference library, archiving the retired workflows):
      ;; poisoned …dva6g → …dva6h, and `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: 15nh2p6da4vh4lwxgxa7581q6i43j4pm83q8vaj7mm71md9dva6h
      ;;   actual hash:   11aln0xi62xb1h38c0a347am5gxqq186gizlcmq1ymkvkh9xna4x
      ;; for /gnu/store/cm2gsq1lpdbcqzmf4j2h8fm1ldvb9c4m-ai-bots-0.4.0-checkout; pasted back verbatim below.
      ;; Same ritual at a19590d (character-sheet reference): poisoned …9xna4x → …9xna4y, and
      ;; `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: 11aln0xi62xb1h38c0a347am5gxqq186gizlcmq1ymkvkh9xna4y
      ;;   actual hash:   1k3dbdqhib95j4ga0nyxnxgdbpim42vq8vvqc51gd70jgzwnryb5
      ;; pasted back verbatim below.
      ;; Same ritual at edbc0b0 (two-reference loader fix): poisoned …ryb5 → …ryb6, and
      ;; `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: 1k3dbdqhib95j4ga0nyxnxgdbpim42vq8vvqc51gd70jgzwnryb6
      ;;   actual hash:   1yc58l0m61i6hp9zc1974wpn3jwhqqqcz9dwv7ml5qfapd48mcxw
      ;; pasted back verbatim below.
      ;; Same ritual at f18fba9 (smaller generations, Telegram-safe sends): poisoned …cxw → …cxx,
      ;; and `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: 1yc58l0m61i6hp9zc1974wpn3jwhqqqcz9dwv7ml5qfapd48mcxx
      ;;   actual hash:   1f782raw0p23fwayakvrywrwnx2jnay8l0860yznd5qchlnjl30m
      ;; pasted back verbatim below.
      ;; Same ritual at 39e8296 (silent-by-default pictures): poisoned …l30m → …l30n,
      ;; and `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
      ;;   expected hash: 1f782raw0p23fwayakvrywrwnx2jnay8l0860yznd5qchlnjl30n
      ;;   actual hash:   00qjv3fms7yppb467z0zcmmx8lhii7s70dw95klx31gppcxxlhvr
      ;; pasted back verbatim below.
       ;; Same ritual at f80e8b3 (rules-lawyer ai-bot, version bump 0.4.0 → 0.5.0): poisoned …lhvr → …lhvs,
       ;; and `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
       ;;   expected hash: 00qjv3fms7yppb467z0zcmmx8lhii7s70dw95klx31gppcxxlhvs
       ;;   actual hash:   15x3g8by3kqazrb1wb5wc3bavsdkxg61z3fnswfgl8nr3yccfvfx
       ;; pasted back verbatim below.
       ;; Same ritual at 9f161e9 (empty-index startup warning): poisoned …ccfvfx → …ccfvfy, and
       ;; `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
       ;;   expected hash: 15x3g8by3kqazrb1wb5wc3bavsdkxg61z3fnswfgl8nr3yccfvfy
       ;;   actual hash:   02rnz5jw9lpiaaqrnas9xik53r5647529c6fq978inyvarxkjjy7
       ;; pasted back verbatim below.  This digest legitimately begins with the digit '0'.
       ;; Same ritual at 86f9678 (config notes + sops fallback path): poisoned …kjjy7 → …kjjy8, and
       ;; `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
       ;;   expected hash: 02rnz5jw9lpiaaqrnas9xik53r5647529c6fq978inyvarxkjjy8
       ;;   actual hash:   1x4pxps05zryb5x1y10fi1hb2v7hp31s1qrg13bjj6xwda58szbc
       ;; pasted back verbatim below.
       ;; Note: the poison at 0.5.1 (…szbc → …szbd) came back with the SAME digest — the hash
       ;; covers the fetched checkout, so a version bump or an install-plan change that leaves the
       ;; commit alone does NOT move it.  Only commit bumps need the ritual.
       ;; Ritual at fbcbe49 (discord typing-indicator + message-logging fixes): poisoned …szbc →
       ;; …szbd and the build answered actual hash 050082lkamigkn95l02qx09by831xaqgp8kqprywpk4chwcym2cy,
       ;; pasted back verbatim.  (A version bump that leaves the commit alone does NOT move this
       ;; digest — the 0.5.1 poison came back unchanged; only commit bumps need the ritual.)
       ;; Same ritual at 7a5ef99 (role-mention detection): poisoned …ym2cy → …ym2cz, the build
       ;; answered actual hash 0m7jp2hcckx53kfs5i34ahfaaiv4kslv4pgfl2xpc4n3kinrppf0, pasted back
       ;; verbatim below.
       ;; Same ritual at 1028bee (members/{userId} role-lookup fix): poisoned …ppf0 → …ppf1,
       ;; the build answered actual hash 0f60c0kkisx052si2z6sknw1z8z7m0n9zlkgiachxkb903wvgh1q,
       ;; pasted back verbatim below.
       ;; Same ritual at 085f5ae (content-based role-mention fallback): poisoned …gh1q → …gh1r,
       ;; the build answered actual hash 1cw0klp3kb7d5sh9gd6q59ad7nbfpjrfknffa5gfvc4sld0xqccy,
       ;; pasted back verbatim below.
       ;; Same ritual at 8d723e6 (threads for answers): poisoned …qccy → …qccz, the build
       ;; answered actual hash 0rcajy04xpks3dhi0qsbzc5rh8ppc4f71yzks64822vhh2yg25yf, pasted
       ;; back verbatim below.
       ;; Same ritual at 8b9d254 (drop the in-channel thread pointer): poisoned …25yf → …25yg,
       ;; the build answered actual hash 0zy1bbglpq8l5z10an10v95k0b6z0drxckdbpvp0wc3g8m4lybq2,
       ;; pasted back verbatim below.
       ;; Same ritual at a2ad3d1 (typing indicator only while composing): poisoned …ybq2 → …ybq3,
       ;; the build answered actual hash 0wh2rwqcna1xn01rv016fsls23mnrkxvxjlgi9arvnynzifyqpxk,
       ;; pasted back verbatim below.
       ;; Same ritual at 65bab21 (cleaned 40k corpus, bench 4/8 → 8/8): poisoned …qpxk → …qpxl,
       ;; the build answered actual hash 0zcbhy3s2yq4x6mnbbz521g1cbd0xk3h199kx7z1hg8jqgs6lkk5,
       ;; pasted back verbatim below.
       ;; Same ritual at 4fed9c5 (corpus rebuilt from the PDFs with PyMuPDF): poisoned …lkk5 →
       ;; …lkk6, the build answered actual hash
       ;; 1j68xxbs7mw033xqrckr549jqdgn7laadzzdsbl94y9xbcw4s7rr, pasted back verbatim below.
       ;; Same ritual at 1d61179 (extract-pdfs.py self-locates pymupdf; python-pymupdf is now a
       ;; propagated-input — it lives in (gnu packages pdf), NOT python-xyz or engineering):
       ;; poisoned …s7rr → …s7rs, the build answered actual hash
       ;; 1q1r7qb3nyqmn1qzhji4qigpr360h6azyiiqphv16349fia70mk6, pasted back verbatim below.
       ;; 0.5.12 bump (d2511ae, the discord reconnect-loop fix): poisoned …mk6 → …mk7, the build
       ;; answered actual hash 0kh52v6yqbw8gv3wfqx3nhmla50zn0qzrr2ba8iz60r3jfhb0x12, pasted back
       ;; verbatim below.
       ;; Same ritual at e3e8c26 (0.5.13, the slow-turn notice): poisoned …0x12 → …0x13, the build
       ;; answered actual hash
       ;; 0mz888mpq95cgyqbnjsia5ir63vhaxppcw9aavg0vp82hjbwhsii, pasted back verbatim below.
       ;; Same ritual at 92866f8 (0.5.14, the idle wait cap): poisoned 0mz8… → 1mz8… (leading digit
       ;; is a base32 digit, not a hex prefix — see above), the build answered actual hash
       ;; 1hd32lr3arjb0dzw0samagd9vphvcs6flaqqwwwpi3bqcrzsi8sh, re-measured with `guix hash -rx`
       ;; and pasted back verbatim below.
       ;; Ritual at 6400330 (0.5.15, make_video): poisoned …si8sh → …si8sj, the build answered
       ;; actual hash 1m1jnq7yajjymxynbrx51k2gsw0752qb7l5ssg955cq0k9rjm7c4, re-measured with
       ;; `guix hash -rx` and pasted back verbatim below.
       ;; Same ritual at fc8f320 (0.5.16, the GURPS library + rag-storage fixes; guix commit
       ;; 612c004): poisoned …7c4 → …7c5, the build answered actual hash
       ;; 0y49f5bnxcv995g7z4ribc2y9nq2359psg86fg044jp0q00224an (recorded in that commit message,
       ;; never pasted into this comment block until 2026-12-31 — keep the file and the message
       ;; in step next time).
       ;; Same ritual at f43ba08 (0.5.17, the RulesLawyerPy rewrite; this is the digest the
       ;; sibling ruleslawyer-py package shares): poisoned …24an → …24ap, and
       ;; `guix build -L . -m /tmp/manifest-ai-bots.scm' answered
       ;;   expected hash: 0y49f5bnxcv995g7z4ribc2y9nq2359psg86fg044jp0q00224ap
       ;;   actual hash:   0cg3g9s37m1cc3jq66v99xiwaa3f4sl81ld4iybw0g5djj6c3idh
       ;; for /gnu/store/1ijs7s9ldqqbhch67vynzmvq9gmm3vci-ai-bots-0.5.17-checkout; pasted back
       ;; verbatim below.
       ;; ai-bots-checkout-hash above is the single source of truth for this digest now: the
       ;; sibling ruleslawyer-py package fetches the same commit from the same origin and must
       ;; not be able to drift from it.
       (sha256 (base32 ai-bots-checkout-hash))))
    (build-system copy-build-system)
    ;; Nothing is compiled: node and ffmpeg are wanted at run time by the installed bots, so they
    ;; propagate instead of being build-only inputs.  The @earendil-works packages propagate too:
    ;; they are what the installed node_modules farm points at, and naming them here keeps
    ;; `guix install ai-bots` from looking like it installs a bot that cannot import its own engine.
    ;; python-pymupdf propagates for scripts/extract-pdfs.py, the operator-facing PDF → text
    ;; extractor that rebuilds the rules-lawyer library (2026-12-10: the corpus is now extracted
    ;; with it; the script locates the profile's site-packages itself, so no PYTHONPATH ritual).
    (propagated-inputs (list node ffmpeg python-pymupdf
                  node-earendil-works-pi-durable-1.6.0
                  node-earendil-works-chord-1.6.0
                  node-earendil-works-pi-ai-1.6.0
                  node-earendil-works-pi-schema-1.6.0
                  node-earendil-works-pi-telemetry-1.6.0))
    (arguments
     (list
      ;; tests/ is fast and network-free but assumes a writable checkout (it drops fake
      ;; executables into a temp dir and resolves ffmpeg through the store).  Run the suites in
      ;; the repo — see `npm test` — rather than inside this build.
      #:tests? #f
      #:install-plan
      #~'(("src/" "share/aibots/src/")
          ("bots/" "share/aibots/bots/")
          ("docs/" "share/aibots/docs/")
          ;; scripts/ ships too: the deployed rules-lawyer's data dir starts with an empty RAG
          ;; index and the bot's startup warning tells the operator to run scripts/rag-ingest.mjs
          ;; against it — a message pointing at a path the package does not contain is a bug
          ;; (measured 2026-12-10: the first deploy told operators to run a script that was not
          ;; installed, and the ingest had to be run from the git checkout instead).
          ("scripts/" "share/aibots/scripts/")
          ("package.json" "share/aibots/")
          ("README.md" "share/aibots/")
          ("AGENTS.md" "share/aibots/"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'assert-node-floor
            (lambda _
              ;; pi-durable 1.6.0 declares engines.node >=22.19 — re-read from the built package.json, same
              ;; node:sqlite APIs from that line, so check the version of the binary the launchers
              ;; actually exec instead of trusting a comment.  This phase's body compiles into the
              ;; builder script, not this file's module, so declare what it uses: (ice-9 popen) for
              ;; open-pipe*/close-pipe — Guile does not put them in default scope, which is how the first
              ;; attempt at this phase died with "Unbound variable: open-pipe*" — and (ice-9 rdelim) for
              ;; read-line.
              (use-modules (guix build utils) (ice-9 popen) (ice-9 rdelim))
              (let* ((pipe (open-pipe* OPEN_READ (string-append #$node "/bin/node") "--version"))
                     ;; read-line's answer, not close-pipe's: `begin' returns its LAST expression, so the
                     ;; first version of this line bound raw to close-pipe's exit status (a fixnum) and
                     ;; string-ref answered "Wrong type argument in position 1 (expecting string): 0".
                     (raw (let ((line (read-line pipe))) (close-pipe pipe) line))
                     (s (if (char=? (string-ref raw 0) #\v) (substring raw 1) raw))
                     (dot1 (string-index s #\.))
                     (major (string->number (substring s 0 dot1)))
                     (after (substring s (+ dot1 1)))
                     (dot2 (string-index after #\.))
                     (minor (string->number (if dot2 (substring after 0 dot2) after))))
                (format #t "node for the launchers: ~a (floor is >=22.19 for pi-durable)~%" raw)
                (when (not (or (> major 22) (and (= major 22) (>= minor 19))))
                  (error "node version does not satisfy pi-durable's engines floor of >=22.19" raw)))))
          (add-after 'assert-node-floor 'link-durable-node-modules
            (lambda _
              ;; Answer Tiffany's bare specifiers from a node_modules directory next to the code,
              ;; because ESM ignores NODE_PATH: symlink each packaged store package's own install dir.
              ;; Nothing else is needed — every one of them carries its full npm closure inside itself
              ;; as real directories (verified against the built output: pi-durable's inner
              ;; chord/pi-ai and pi-ai's inner openai/partial-json are directories, not symlinks — re-checked on the
              ;; 1.6.0 build), so
              ;; transitive imports resolve from wherever Node's realpath lands.  That is also why the
              ;; jiti/mlly "symlink realpaths out of its closure" problem documented in
              ;; peteches/packages/pi-coding-agent.scm does not bite here.
              (use-modules (guix build utils) (ice-9 format))
              (let* ((share (string-append #$output "/share/aibots"))
                     (scoped (string-append share "/node_modules/@earendil-works"))
                     (pkgs (list
                            (cons "pi-durable"
                                  (string-append #$node-earendil-works-pi-durable-1.6.0
                                                 "/lib/node_modules/@earendil-works/pi-durable"))
                            (cons "chord"
                                  (string-append #$node-earendil-works-chord-1.6.0
                                                 "/lib/node_modules/@earendil-works/chord"))
                            (cons "pi-ai"
                                  (string-append #$node-earendil-works-pi-ai-1.6.0
                                                 "/lib/node_modules/@earendil-works/pi-ai"))
                            (cons "pi-schema"
                                  (string-append #$node-earendil-works-pi-schema-1.6.0
                                                 "/lib/node_modules/@earendil-works/pi-schema"))
                            (cons "pi-telemetry"
                                  (string-append #$node-earendil-works-pi-telemetry-1.6.0
                                                 "/lib/node_modules/@earendil-works/pi-telemetry")))))
                (mkdir-p scoped)
                (for-each (lambda (entry)
                            (format #t "linking @earendil-works/~a -> ~a~%" (car entry) (cdr entry))
                            (symlink (cdr entry) (string-append scoped "/" (car entry))))
                          pkgs))))
          (add-after 'install 'strip-state-and-generate-launchers
            (lambda _
              ;; (ice-9 format) is not re-exported by (guix build utils), and this phase writes
              ;; the launchers with format; ftw was never used.
              (use-modules (guix build utils) (ice-9 format))
              (let ((share (string-append #$output "/share/aibots"))
                    (bindir (string-append #$output "/bin")))
                ;; Anything a running bot writes must not come out of the store.
                ;; Generated media is pruned by extension below, so bots/<Bot>/avatar/*.png goes
                ;; while the script that produced it stays in the store.
                (for-each delete-file-recursively
                          (find-files share "^data$" #:directories? #t))
                (for-each delete-file
                          (append (find-files share "\\.(sqlite3?|sqlite3?-wal|sqlite3?-shm|png|jpg|jpeg|wav|ogg|opus)$")
                                  (find-files share "telegram-offset\\.json$")))
                ;; Launchers: one per bot, i.e. per directory under bots/ that ships an index.mjs.
                ;; Scan bots/ itself rather than the whole store output — find-files matches its
                ;; pattern against the BASE name (guix/build/utils.scm's file-name-predicate), so a
                ;; path-shaped pattern silently matches nothing, and scanning from `share` also
                ;; picked up src/index.mjs, which is the shared library entry point and not a bot.
                ;; The store path of node is baked into each wrapper so it runs under any PATH.
                (mkdir-p bindir)
                (for-each
                  (lambda (entry)
                    (let* ((bot-dir-name (basename (dirname entry)))
                           (launcher (string-append bindir "/" (string-downcase bot-dir-name))))
                      (format #t "writing launcher ~a for bots/~a~%" launcher bot-dir-name)
                      (call-with-output-file launcher
                        (lambda (port)
                          (format port "#!/bin/sh\n# launcher for bots/~a — run as a service (see peteches/services/ai-bots.scm)\nexec ~a/bin/node \"~a/bots/~a/index.mjs\" \"$@\"\n"
                                  bot-dir-name #$node share bot-dir-name)))
                      (chmod launcher #o755)
                      ;; The index.mjs files carry shebangs; keep them executable so
                      ;; ./bots/Tiffany/index.mjs works straight out of the store too.
                      (for-each (lambda (mjs) (chmod mjs #o755))
                                (find-files (string-append share "/bots/" bot-dir-name) "\\.mjs$"))))
                  (sort (find-files (string-append share "/bots") "^index\\.mjs$") string<))))))))
    (synopsis "Telegram-connected AI assistants for the area_51 fleet")
    (description
     "Node.js assistant bots written for Peteches' area_51 machines.  Each bot is a directory
under @code{bots/} with its own persona, tool wiring and configuration, sharing the libraries in
@code{src/lib}: a Telegram Bot API client with HTML escaping and chunking, a calendar with RRULE
recurrence, DST-safe wall-clock reminders and ICS import/export, SQLite memory with FTS5 recall,
an OpenAI-compatible client for the strata inference gateway, ComfyUI workflow generation, AllTalk
text-to-speech, WhisperX transcription, and wrappers around herdr and pi.  Tiffany is the first of
them; this package installs one launcher per bot.")
    (home-page "https://git.ts.peteches.co.uk/ai-bots")
    (license license:asl2.0)))
