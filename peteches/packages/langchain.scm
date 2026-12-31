(define-module (peteches packages langchain)
  #:use-module (guix packages)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix utils)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system trivial)
  #:use-module ((guix build-system cargo)
                #:select (cargo-triplet cargo-inputs %cargo-build-system-modules))
  #:use-module (gnu packages base)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages commencement)
  #:use-module (gnu packages databases)
  #:use-module (gnu packages digest)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages sqlite)
  #:export (python-langsmith
            python-uuid-utils
            python-langchain-protocol
            python-meteorjson
            python-ormsgpack
            python-sqlite-vec
            python-langgraph-checkpoint
            python-langgraph-prebuilt
            python-langgraph-sdk
            python-langgraph-checkpoint-sqlite
            python-langchain-core
            python-langchain-openai
            python-langgraph
            python-openai-2.54))

;;; Commentary:
;;;
;;; The Python LangChain/LangGraph family for bots/RulesLawyerPy (plan §9,
;;; decision by Peter 2026-12-30: build Guix packages, no pip-at-runtime).
;;;
;;; The channel (guix @ 75f5915409) already carries most of the closure:
;;; python-pydantic 2.12.5, python-httpx 0.28.1, python-httpx2 2.4.0,
;;; python-openai, python-tiktoken, python-tenacity, python-jsonpatch,
;;; python-jsonpointer, python-certifi, python-anyio, python-sniffio,
;;; python-websockets, python-aiosqlite, python-typing-extensions,
;;; python-pyyaml, python-packaging, python-distro,
;;; python-requests-toolbelt, python-xxhash, python-zstandard, python-tqdm,
;;; python-jiter, python-hatchling.  What it lacked was the langchain family
;;; itself plus six support packages; those are defined here.
;;;
;;; Versions pinned to what PyPI served on 2026-12-30 (recorded, not floated,
;;; per bots/RulesLawyerPy/pyproject.toml):
;;;
;;;   langgraph 1.3.6, langchain-core 1.9.8, langchain-openai 1.8.11,
;;;   langgraph-checkpoint 4.4.2, langgraph-checkpoint-sqlite 3.2.0,
;;;   langgraph-prebuilt 1.2.0, langgraph-sdk 0.4.17, langsmith 0.18.4,
;;;   uuid-utils 1.3.0, langchain-protocol 0.0.22, meteorjson 3.13.0,
;;;   ormsgpack 1.13.1, sqlite-vec 0.1.9.
;;;
;;; Known pin mismatches against the channel (not enforced at runtime; Guix
;;; does not run pip's resolver): langchain-core 1.9.8 declares
;;; certifi>=2026.10.19 while the channel carries certifi 2026.05.20 (it is
;;; only used as a CA bundle, certifi.where()).  Everything else satisfies.
;;;
;;; python-openai is bumped to 2.54.0 because langchain-openai 1.8.11
;;; declares openai>=2.45.0 and the channel carries 2.42.0.  The latest
;;; openai 3.x would need httpx2>=2.12 (channel has 2.4.0), so the last
;;; httpx-based release, 2.54.0, is the right target.  Its tests are off:
;;; the 2.54 tree reorganised its suite and the channel's test flags no
;;; longer match.
;;;
;;; The three Rust packages (ormsgpack, uuid-utils, meteorjson) follow the
;;; python-pydantic-core pattern from the channel: pyproject-build-system
;;; with the cargo phases spliced in after unpack, maturin + rust + cargo as
;;; native inputs, and the crate sources from langchain-crates.scm as
;;; inputs.  sqlite-vec ships no sdist on PyPI (wheels only), so it is built
;;; from the git tag: sqlite-vec.c compiled against the channel's sqlite
;;; headers, plus a generated sqlite-vec.h (the repo ships a .tmpl filled by
;;; envsubst in its Makefile) and an __init__.py assembled the way the
;;; upstream wheel builds it (loader header + bindings/python/extra_init.py).

(define* (langchain-pypi-package name pypi-name version sha256-b32 inputs
                                 #:key (native-inputs '()) (tests? #f))
  "Build a pure-Python LangChain-family package from its PyPI sdist.
PYPI-NAME is the PyPI project name (which may differ from NAME by
underscores); SHA256-B32 is the base32 sha256 of that sdist.  INPUTS is the
list of propagated-inputs.  Tests default off: the upstream suites need
network or fixtures we do not ship."
  (package
    (name name)
    (version version)
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri pypi-name version))
       (sha256 (base32 sha256-b32))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? tests?))
    (propagated-inputs inputs)
    (native-inputs (append (list python-hatchling) native-inputs))
    (home-page (string-append "https://pypi.org/project/" pypi-name "/"))
    (synopsis (string-append "LangChain family package " pypi-name))
    (description
     "Package @code{PYPI-NAME} @var{version} of the LangChain/LangGraph
family, built from the PyPI sdist for bots/RulesLawyerPy.")
    (license license:expat)))

(define* (langchain-rust-package name pypi-name version sha256-b32 crate-symbol
                                 inputs)
  "Build a maturin/Rust LangChain-family package from its PyPI sdist,
following the channel's python-pydantic-core pattern: the cargo phases
(unpack-rust-crates, configure, check-for-pregenerated-files,
patch-cargo-checksums) run after unpack, then the ordinary pyproject build
drives the maturin PEP 517 backend.  CRATE-SYMBOL is the key under which
langchain-crates.scm's lookup table stores this package's crate sources."
  (package
    (name name)
    (version version)
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri pypi-name version))
       (sha256 (base32 sha256-b32))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:tests? #f
      #:imported-modules `(,@%cargo-build-system-modules
                           ,@%pyproject-build-system-modules)
      #:modules '(((guix build cargo-build-system) #:prefix cargo:)
                  (guix build pyproject-build-system)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'prepare-cargo-build-system
            (lambda args
              (for-each
               (lambda (phase)
                 (format #t "Running cargo phase: ~a~%" phase)
                 (apply (assoc-ref cargo:%standard-phases phase)
                        #:cargo-target #$(cargo-triplet)
                        args))
               '(unpack-rust-crates
                 configure
                 check-for-pregenerated-files
                 patch-cargo-checksums)))))))
    ;; append, not cons*: cons* splices only its LAST argument, which would
    ;; nest the crate list inside the inputs tuple.
    (inputs
     (append (list maturin)
             (cargo-inputs crate-symbol
                           #:module '(peteches packages langchain-crates))
             inputs))
    (native-inputs
     (list python-wrapper
           rust
           `(,rust "cargo")))
    (home-page (string-append "https://pypi.org/project/" pypi-name "/"))
    (synopsis (string-append "LangChain family package " pypi-name " (Rust)"))
    (description
     "Package @code{PYPI-NAME} @var{version} of the LangChain/LangGraph
family (Rust extension built with maturin), for bots/RulesLawyerPy.")
    (license license:expat)))

;;; ---------------------------------------------------------------------------
;;; Support packages missing from the channel.
;;; ---------------------------------------------------------------------------

(define-public python-uuid-utils
  (langchain-rust-package "python-uuid-utils" "uuid_utils" "1.3.0"
   ;; 1c190a164ffaddfeb3ed5c2b01903b57330dd8857be7a63e05eda4e7c10c66b2
   "1ck61k0yg97d0lzadrvvhpc0scsp7f802aswxnrzxpgs9wb0l68w"
   'python-uuid-utils
   '()))

(define-public python-langchain-protocol
  (langchain-pypi-package "python-langchain-protocol" "langchain_protocol"
   "0.0.22"
   ;; 61267bc9f478c9df35ccdafd9fdf556b2698435232d59def54b3809bb02585bb
   "1fw54nq9p05kakprvm9ja91rh9kbapgrzzfsrhsxzjbqyk4pn9k1"
   '()))

(define-public python-meteorjson
  (langchain-rust-package "python-meteorjson" "meteorjson" "3.13.0"
   ;; 0e88f4df859e88580cda521e9c84a22260f35cddd94fe9be91b2938e6ba35cdd
   "1pawldmqx4xjj6zfjkyrvmfg6q12la29q7jjv865i24yhpgz920f"
   'python-meteorjson
   '()))

(define-public python-ormsgpack
  (langchain-rust-package "python-ormsgpack" "ormsgpack" "1.13.1"
   ;; 803143ae0ab68e55baa14967595332e5c372b7f27f1ddf1b5b115329b17ccc41
   "0hfcgjqjjlqibcdxy7bzyavp5hz5699mjrs9l6x5b3mn1ap46cc0"
   'python-ormsgpack
   '()))

(define-public python-langsmith
  (langchain-pypi-package "python-langsmith" "langsmith" "0.18.4"
   ;; 6e93c726b8abeb7155afbbdd48bfe78aec750ebf1eadf824d7ac5e9a14ed33c3
   "1hrkxla9lpmcswjgib8ypw77bv4awyzlipdvmxap3sxbp0kcg4vf"
   (list python-anyio
         python-distro
         python-httpx2
         python-meteorjson
         python-packaging
         python-pydantic
         python-requests
         python-requests-toolbelt
         python-sniffio
         python-typing-extensions
         python-uuid-utils
         python-websockets
         python-xxhash
         python-zstandard)
   ;; langsmith's pyproject declares a dynamic readme produced by
   ;; hatch-fancy-pypi-readme; the channel has that plugin, so the PEP 517
   ;; backend resolves.
   #:native-inputs (list python-hatch-fancy-pypi-readme)))

(define-public python-sqlite-vec
  (package
    (name "python-sqlite-vec")
    (version "0.1.9")
    (source
     (origin
       (method git-fetch)               ;no sdist exists on PyPI, wheels only
       (uri (git-reference
             (url "https://github.com/asg017/sqlite-vec.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256 (base32 "130agvynyq1c4v3l7xcfg9pbmlprlf7rbjji0n5g9q1wq9hhikbc"))))
    (build-system trivial-build-system)
    (arguments
     (list
      #:modules '((guix build utils) (ice-9 rdelim))
      #:builder
      #~(begin
          (use-modules (guix build utils)
                       (ice-9 rdelim)
                       (srfi srfi-1)
                       (srfi srfi-26))
          (let* ((out   #$output)
                 (site  (string-append out "/lib/"
                                       #$(string-append
                                          "python"
                                          (version-major+minor
                                           (package-version python-wrapper)))
                                       "/site-packages/sqlite_vec"))
                 (vec0  (string-append site "/vec0.so")))
            ;; trivial-build-system IGNORES the source field (its `lower`
            ;; puts it in host-inputs but never unpacks it -- measured:
            ;; substitute* on "sqlite-vec.h.tmpl" stat-failed in an empty
            ;; cwd).  Reference the checkout via #$source and copy it into
            ;; the writable build dir before editing anything.
            ;; The guix daemon leaves PATH UNSET for trivial builds (measured:
            ;; "PATH=/path-not-set") -- unlike nix, guix expects the build
            ;; system's set-paths phase to construct it, and trivial-build
            ;; has no phases.  gcc then could not spawn `as'.
            (setenv "PATH"
              (string-join
               (list #$(file-append gcc-toolchain "/bin")
                     #$(file-append binutils "/bin")
                     #$(file-append coreutils "/bin"))
               ":"))
            (copy-recursively #$source "src")
            (chdir "src")
            (mkdir-p site)
            ;; sqlite-vec.h is generated from the .tmpl by envsubst in the
            ;; upstream Makefile; fill the same variables with sed instead.
            ;; Order matters: the VERSION rule's "\\$\\{?VERSION\\}?" also
            ;; matches the "${VERSION" prefix of "${VERSION_MAJOR}" (measured:
            ;; it left "0.1.9_MAJOR}" behind and gcc called it "too many
            ;; decimal points"), so the suffixed rules must run first.
            (substitute* "sqlite-vec.h.tmpl"
              (("\\$\\{?VERSION_MAJOR\\}?")
               (first (string-split #$version #\.)))
              (("\\$\\{?VERSION_MINOR\\}?")
               (second (string-split #$version #\.)))
              (("\\$\\{?VERSION_PATCH\\}?")
               (third (string-split #$version #\.)))
              (("\\$\\{?VERSION\\}?") #$version)
              (("\\$\\{?DATE\\}?") "1970-01-01T00:00:00Z")
              (("\\$\\{?SOURCE\\}?") "guix"))
            (copy-file "sqlite-vec.h.tmpl" "sqlite-vec.h")
            ;; Compile the loadable extension against the channel's sqlite
            ;; headers (sqlite3.h / sqlite3ext.h); symbols resolve from the
            ;; host process (python's _sqlite3) at load time.
            (invoke (string-append
                     #$(file-append gcc-toolchain "/bin") "/gcc")
                    "-fPIC" "-shared" "-Wall" "-O3" "-lm"
                    (string-append "-I"
                                   #$(file-append sqlite "/include"))
                    ;; glibc's errno.h pulls in <linux/errno.h>; the channel's
                    ;; gcc-toolchain does not carry kernel headers in its glibc
                    ;; include tree (measured: fatal error: linux/errno.h).
                    (string-append "-I"
                                   #$(file-append linux-libre-headers
                                                  "/include"))
                    "-I" "."
                    "sqlite-vec.c" "-o" vec0)
            ;; The upstream wheel's __init__.py is a loader header followed
            ;; verbatim by bindings/python/extra_init.py (sqlite-dist.toml's
            ;; pip target).  Reproduce both halves.
            (call-with-output-file (string-append site "/__init__.py")
              (lambda (port)
                (display
                 (string-append
                  "from os import path\n"
                  "import sqlite3\n"
                  "\n"
                  "__version__ = \"" #$version "\"\n"
                  "__version_info__ = tuple(__version__.split(\".\"))\n"
                  "\n"
                  "def loadable_path():\n"
                  "  \"\"\" Returns the full path to the sqlite-vec loadable "
                  "SQLite extension bundled with this package \"\"\"\n"
                  "\n"
                  "  loadable_path = path.join(path.dirname(__file__), "
                  "\"vec0\")\n"
                  "  return path.normpath(loadable_path)\n"
                  "\n"
                  "def load(conn: sqlite3.Connection)  -> None:\n"
                  "  \"\"\" Load the sqlite-vec SQLite extension into the "
                  "given database connection. \"\"\"\n"
                  "\n"
                  "  conn.load_extension(loadable_path())\n"
                  "\n")
                  port)
                (display
                 (call-with-input-file "bindings/python/extra_init.py"
                   (cut read-string <>))
                 port)))))))
    (native-inputs
     (list binutils        ;gcc shells out to `as`; not on PATH by default
           gcc-toolchain
           linux-libre-headers
           python-wrapper
           sqlite))
    (home-page "https://github.com/asg017/sqlite-vec")
    (synopsis "Vector search SQLite extension, Python bindings")
    (description
     "sqlite-vec is a SQLite extension that provides vector storage and
k-nearest-neighbour search, with Python bindings (@code{sqlite_vec}) used by
langgraph-checkpoint-sqlite's store backends.")
    ;; MIT OR Apache-2.0 upstream; either licence permits this packaging.
    (license license:expat)))

;;; ---------------------------------------------------------------------------
;;; The langchain/langgraph family itself.
;;; ---------------------------------------------------------------------------

(define-public python-langchain-core
  (langchain-pypi-package "python-langchain-core" "langchain_core" "1.9.8"
   ;; 2dbc5bd7a895a6d701fe2f8e000dc7c11427d92d33c59df7e1475389ea7a0867
   "0rq8gbm8jls7w7vrvi9k5pcjf561qw6h13igzq0xg9lmm3bmpg1d"
   (list python-certifi
         python-httpx
         python-jsonpatch
         python-jsonpointer
         python-langchain-protocol
         python-langsmith
         python-packaging
         python-pydantic
         python-pyyaml
         python-tenacity
         python-typing-extensions
         python-uuid-utils)))

(define-public python-langgraph-checkpoint
  (langchain-pypi-package "python-langgraph-checkpoint" "langgraph_checkpoint"
   "4.4.2"
   ;; 7d2ed8f29b3432cec5051bb6980ba0c317849abd00e720f1b3ef81ba5e8fd680
   "106nixgbm0ggngqj1rq0pnd885y3l05ridhv0p2wwcilkgrdhbkx"
   (list python-langchain-core
         python-ormsgpack)))

(define-public python-langgraph-prebuilt
  (langchain-pypi-package "python-langgraph-prebuilt" "langgraph_prebuilt"
   "1.2.0"
   ;; be81b0cc2784ab3d67be52e3c1d63bcaceaff96d8545f67891b80ed4e90cf601
   "00gn1klx83mqj5wgcic5dpwszkna7gbc3qsjprkkvaw44z6b10dy"
   (list python-langchain-core
         python-langgraph-checkpoint)))

(define-public python-langgraph-sdk
  (langchain-pypi-package "python-langgraph-sdk" "langgraph_sdk" "0.4.17"
   ;; aab5b3e41c06c98f3d5e226506f7acb8605e88386c1c5289e57c51e5d425d4fa
   "1ynl4pafalbwwn4m473c7245wq5qmkvhcr92bqyqzj863kjb7dda"
   (list python-httpx
         python-langchain-core
         python-langchain-protocol
         python-meteorjson
         python-websockets)))

(define-public python-langgraph-checkpoint-sqlite
  (langchain-pypi-package "python-langgraph-checkpoint-sqlite"
   "langgraph_checkpoint_sqlite" "3.2.0"
   ;; bd72610e87ffd2249a38f2ffc5f3ce9e457ce46cf5a020f96fbac96daffb0422
   "08h4zfpnvjdsdzwj187mdkj7qicyrvrwbzzj72d29lpzhw762wmx"
   (list python-aiosqlite
         python-langgraph-checkpoint
         python-meteorjson
         python-sqlite-vec)))

;;; ---------------------------------------------------------------------------
;;; openai bump: langchain-openai 1.8.11 declares openai>=2.45.0 and the
;;; channel carries 2.42.0.  2.54.0 is the last httpx-based release (3.x
;;; wants httpx2>=2.12, the channel has 2.4.0).  Same git-fetch shape as the
;;; channel's python-openai; tests off because the 2.54 suite layout moved
;;; and the channel's test flags no longer match.

(define-public python-openai-2.54
  (package
    (inherit python-openai)
    (name "python-openai")   ;with inherit, `name` is not otherwise bound
    (version "2.54.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/openai/openai-python")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256 (base32 "12h1z1bnis2j2nnnlggciygr6s952fqz2d9sanzd99mrpsl1knj9"))))
    (arguments (list #:tests? #f))
    (synopsis "Python client library for the OpenAI API (2.54 bump)")
    (description
     "This package provides a Python client library for the OpenAI API,
bumped past the channel's 2.42.0 because langchain-openai 1.8.11 requires
openai>=2.45.0.  2.54.0 is the last release that still speaks plain httpx;
openai 3.x requires httpx2>=2.12, which the channel does not carry yet.")))

(define-public python-langchain-openai
  (langchain-pypi-package "python-langchain-openai" "langchain_openai"
   "1.8.11"
   ;; 5d7c6f546685d3c6226d0fee2ed1ee979b9c3562ede93f24d691aa69392e2a9d
   "179a5qwnkalisqj3zsgdc8srr6wpxv8jxvhgdlicdlw5cra6yz2x"
   (list python-certifi
         python-langchain-core
         python-openai-2.54
         python-tiktoken)))

(define-public python-langgraph
  (langchain-pypi-package "python-langgraph" "langgraph" "1.3.6"
   ;; 4e9efa2168ce3e9412f3f407c6c684d8a0356225a479a04f2359a41e377bb181
   "10digcvix92r4d7s0yd44mi3b86qhk3cc1zlyc998gnfd0hzm7jf"
   (list python-langchain-core
         python-langgraph-checkpoint
         python-langgraph-prebuilt
         python-langgraph-sdk
         python-pydantic
         python-xxhash)))

;;; ---------------------------------------------------------------------------

