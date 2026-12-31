(define-module (peteches packages ruleslawyer-py)
  #:use-module (guix packages)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix search-paths)
  #:use-module (guix build-system copy)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-web)
  #:use-module (peteches packages ai-bots)
  #:use-module (peteches packages langchain)
  #:export (ruleslawyer-py))

;;; Commentary:
;;;
;;; The Guix package for bots/RulesLawyerPy — the LangGraph rewrite of the
;;; RulesLawyer Discord bot (plan §9,
;;; docs/notes/ruleslawyer-langgraph-plan-2026-12-30.md).  It is a SIBLING of
;;; (peteches packages ai-bots), not a change to it: it fetches the SAME
;;; commit of the SAME origin — the origin block is duplicated but the digest
;;; and commit are the shared `ai-bots-commit' / `ai-bots-checkout-hash'
;;; defines, so the two packages cannot drift apart — and installs only the
;;; Python bot's tree plus the one Node-side persona file it quotes.
;;;
;;; What makes this package different from the ai-bots one is how the Python
;;; closure reaches the process.  The Node bots get their dependencies through
;;; a node_modules farm of symlinks; Python has no such mechanism, and a
;;; shepherd service has no profile, so nothing merges the propagated inputs
;;; into the environment the way `guix package -i' would.  The mechanism below
;;; is the one Guix itself uses for python console scripts, measured on this
;;; box:
;;;
;;; 1. copy-build-system inherits gnu-build-system's %standard-phases, whose
;;;    third phase is `set-paths' (guix/build/gnu-build-system.scm).  With a
;;;    #:search-paths entry for GUIX_PYTHONPATH, set-paths computes that
;;;    variable from every build input's `lib/python3.12/site-packages' and
;;;    exports it for the whole build.
;;; 2. Guix flattens the TRANSITIVE propagated-input closure into a package's
;;;    build inputs (measured: python-httpx-0.28.1's builder %build-inputs
;;;    carries h11, sniffio, certifi and the rest — none of them httpx's
;;;    direct inputs).  The whole langchain family is `propagated-inputs'
;;;    (see peteches/packages/langchain.scm), so one entry here pulls the
;;;    closure and set-paths turns it into one colon-separated string.
;;; 3. python's sitecustomize.py (python-3.12.15's own site-packages) honours
;;;    GUIX_PYTHONPATH by running site.addsitedir() on each entry — but ONLY
;;;    entries ending in lib/pythonX.Y/site-packages.  So the closure goes in
;;;    GUIX_PYTHONPATH and the bot's own src/ tree goes in plain PYTHONPATH,
;;;    which the interpreter respects even under -sP.
;;; 4. The generated bin/ruleslawyerpy bakes both values in at build time,
;;;    exactly like the GUIX_PYTHONPATH wrapper guix bakes into
;;;    python-httpx's bin/httpx (measured: that wrapper is `export
;;;    GUIX_PYTHONPATH="…"' plus `exec -a "$0" …/.httpx-real' under a
;;;    `python -sP' shebang).  The service then runs under any PATH.
;;;
;;; The launcher's flags are guix's own console-script flags: -s keeps
;;; ~/.local/lib/python3.12/site-packages off the path (the service runs as
;;; `peteches', whose home profile could otherwise shadow a package), -P keeps
;;; the working directory off sys.path (the service's cwd is
;;; $out/share/aibots, which holds no python code — see the stub below).
;;;
;;; Install layout (mirrors the source tree; the trailing-slash convention is
;;; ai-bots' — contents of the source directory land under the target):
;;;
;;;   share/ruleslawyer-py/            <- bots/RulesLawyerPy/ (src, prompts,
;;;                                        config.json, evals, tests)
;;;   share/RulesLawyer/prompt/system.md
;;;     The Node bot's persona file, which config.json quotes as
;;;     "../RulesLawyer/prompt/system.md".  src/ruleslawyer/config.py resolves
;;;     a relative personaFile against the BOT directory
;;;     (Path(__file__).resolve().parents[2]), so from share/ruleslawyer-py
;;;     the sibling resolves to share/RulesLawyer/prompt/system.md — that is
;;;     why this file is installed beside the Python tree, not inside it.
;;;   share/aibots/README
;;;     peteches/services/ai-bots.scm hardcodes the shepherd service's
;;;     working directory to <package>/share/aibots (ai-bots.scm's
;;;     #:directory), so the directory has to exist even though this package
;;;     keeps its code elsewhere.  A stub README says exactly that.
;;;
;;; python-wrapper is propagated for its bin/python: it is a real ELF whose
;;; RPATH points into python-3.12.15's lib, and it deliberately carries NO
;;; site-packages of its own (measured), so set-paths skips it and the
;;; closure list stays clean.  python-websockets is named explicitly because
;;; src/ruleslawyer/transport/discord.py imports it directly (the sync gateway
;;; client, websockets 16.0) even though today it only reaches the closure
;;; transitively through langgraph-sdk; the module's own header asks §9 to
;;; expose it.
;;;
;;; Versioning: this package tracks ai-bots' pinned commit, so a commit bump
;;; moves `ai-bots-commit' and `ai-bots-checkout-hash' in
;;; (peteches packages ai-bots) — the hash ritual lives in that file's
;;; comments — and should bump this version too, same as ai-bots, so the
;;; change is visible in the store path name.  A version bump alone does not
;;; move the digest; only commit bumps need the ritual.
;;;
;;; Known gaps recorded rather than pip-installed (plan §9 ground rule):
;;; nothing.  The closure below is complete as of 2026-12-31 — every import
;;; the bot makes resolves from it (verified by running the bot's own imports
;;; under python-wrapper with a GUIX_PYTHONPATH built from a reference
;;; profile's manifest: langgraph.graph, langchain_core, langchain_openai,
;;; aiosqlite, sqlite_vec, websockets, openai, pydantic,
;;; langgraph.checkpoint.sqlite all imported clean).

(define-public ruleslawyer-py
  (package
    (name "ruleslawyer-py")
    (version "0.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference (url ai-bots-repo-url) (commit ai-bots-commit)))
       (file-name (git-file-name name version))
       ;; The shared digest — see (peteches packages ai-bots) for the ritual
       ;; and the measured base32 traps.  It covers the fetched checkout, so
       ;; it moves with the commit and not with this version.
       (sha256 (base32 ai-bots-checkout-hash))))
    (build-system copy-build-system)
    (arguments
     (list
      ;; The bot's tests need a live LLM endpoint or a built index; the
      ;; network-free ones live under bots/RulesLawyerPy/tests and are run
      ;; from a checkout, not from the store.
      #:tests? #f
      #:install-plan
      #~'(("bots/RulesLawyerPy/" "share/ruleslawyer-py/")
          ("bots/RulesLawyer/prompt/system.md" "share/RulesLawyer/prompt/"))
      ;; set-paths turns every input's site-packages into GUIX_PYTHONPATH for
      ;; the build; the launcher phase below bakes the result in.  The record
      ;; form is what (gnu packages ansible) and guix's own
      ;; guix-pythonpath-search-path helper emit (measured: the helper is
      ;; private to (gnu packages python), so the record is spelled out here).
      #:search-paths
      (list (search-path-specification
             (variable "GUIX_PYTHONPATH")
             (files '("lib/python3.12/site-packages"))))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'strip-state-and-write-launcher
            (lambda _
              ;; (ice-9 format) is not re-exported by (guix build utils) —
              ;; same trap as the ai-bots launcher phase, same fix.
              (use-modules (guix build utils) (ice-9 format))
              (let* ((share (string-append #$output "/share"))
                     (bot-dir (string-append share "/ruleslawyer-py"))
                     (bindir (string-append #$output "/bin"))
                     (python (string-append #$python-wrapper "/bin/python"))
                     (guiex-pythonpath (or (getenv "GUIX_PYTHONPATH") ""))
                     (src (string-append bot-dir "/src")))
                ;; (1) Anything a running bot writes must not come out of the
                ;; store.  The git checkout carries neither, but
                ;; install-file-list copies whatever it finds, and a developer
                ;; building from a dirty tree should not ship stray state.
                (for-each delete-file-recursively
                          (find-files bot-dir "^(data|__pycache__)$"
                                       #:directories? #t))
                (for-each delete-file
                          (find-files bot-dir
                                      "\\.(sqlite3?|sqlite3?-wal|sqlite3?-shm|png|pyc)$"))
                ;; (2) The working directory the shepherd service chdirs into
                ;; (peteches/services/ai-bots.scm, #:directory).  It must
                ;; exist; this package keeps its code under share/ruleslawyer-py
                ;; instead, so the directory only carries this note.
                (let ((stub (string-append share "/aibots")))
                  (mkdir-p stub)
                  (call-with-output-file (string-append stub "/README")
                    (lambda (port)
                      (format port
                              "Working directory for the ai-bots shepherd services.~%\
This package installs its code under ../ruleslawyer-py; \
peteches/services/ai-bots.scm hardcodes #:directory to this path, so the \
directory has to exist for the service to spawn.~%"))))
                ;; (3) The launcher.  GUIX_PYTHONPATH is read from the build
                ;; environment, where set-paths has already computed it from
                ;; every input's site-packages (see the module commentary);
                ;; the value is baked in because a shepherd service has no
                ;; profile to merge it at run time.  Store paths cannot
                ;; contain a single quote (base32 plus hyphens), so
                ;; single-quoting is safe.
                (mkdir-p bindir)
                (let ((launcher (string-append bindir "/ruleslawyerpy")))
                  (format #t "writing launcher ~a~%" launcher)
                  (call-with-output-file launcher
                    (lambda (port)
                      (format port
                              "#!/bin/sh
# Launcher for the RulesLawyerPy Discord bot — bots/RulesLawyerPy in the
# aiBots repo.  Generated by the ruleslawyer-py Guix package
# (peteches/packages/ruleslawyer-py.scm); the shepherd service that runs it
# is aibots-ruleslawyerpy (peteches/services/ai-bots.scm).
#
# WHY THE PATHS ARE BAKED IN: a shepherd service has no profile, so nothing
# merges this package's propagated inputs into its environment the way
# `guix package -i' would.  Guix's own python console scripts solve the same
# problem by baking a GUIX_PYTHONPATH wrapper into the store package at build
# time (measured on python-httpx-0.28.1's bin/httpx); this does the same for
# `python -m ruleslawyer.main'.
#
# GUIX_PYTHONPATH is consumed by python's sitecustomize.py (python-3.12.15),
# which site.addsitedir()s each entry — but only entries ending in
# lib/pythonX.Y/site-packages.  That is why the bot's own src/ tree rides on
# plain PYTHONPATH instead.  The value below is the build environment's
# GUIX_PYTHONPATH: the set-paths phase computes it from every input, and
# guix flattens the transitive propagated-input closure into the build
# environment (measured on the python-httpx-0.28.1 builder's %build-inputs).
#
# -s  keeps ~/.local/lib/python3.12/site-packages off the path — the service
#     runs as `peteches', whose home profile could otherwise shadow a guix
#     package.
# -P  keeps the working directory off sys.path (the service's cwd is
#     $out/share/aibots, which holds no python code).
#
# Verb dispatch is ruleslawyer.main's: `run' (the Discord daemon — what the
# service passes via command-args), `once \"question\"', `status'.
GUIX_PYTHONPATH='~a'
PYTHONPATH='~a'
export GUIX_PYTHONPATH PYTHONPATH
exec '~a' -sP -m ruleslawyer.main \"$@\"
"
                              guiex-pythonpath src python)))
                  (chmod launcher #o755))))))))
    (propagated-inputs
     (list python-wrapper
           python-websockets
           python-langgraph
           python-langchain-core
           python-langchain-openai
           python-langgraph-checkpoint-sqlite
           python-openai-2.54
           python-sqlite-vec))
    (synopsis "Warhammer 40,000 rules lawyer for Discord (LangGraph rewrite)")
    (description
     "The LangGraph rewrite of Peteches' RulesLawyer Discord bot: answers
rules questions from the extracted rulebook library (hybrid sqlite-vec +
FTS5 retrieval, grep and read_file over the corpus) with a plan / research /
verify / answer graph, a durable sqlite checkpointer, and citations to the
file and rule text it used.  Installed from bots/RulesLawyerPy in the aiBots
repo; it shares the aiBots checkout pin with the ai-bots package, and the
Node bot's persona file is installed beside it because config.json quotes it
by relative path.")
    (home-page "https://git.ts.peteches.co.uk/ai-bots")
    (license license:asl2.0)))