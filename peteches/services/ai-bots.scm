(define-module (peteches services ai-bots)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (gnu services base)
  #:use-module (gnu system shadow)
  #:use-module ((gnu packages admin) #:select (shadow))
  #:use-module (gnu packages node)
  #:use-module (gnu packages video)
  #:use-module (peteches packages ai-bots)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (ai-bots-service-type
            ai-bots-configuration
            ai-bots-configuration?
            ai-bots-configuration-bots
            <ai-bot>
            ai-bot ai-bot?
            ai-bot-name ai-bot-dir ai-bot-package ai-bot-user ai-bot-group
            ai-bot-data-dir ai-bot-log-file ai-bot-environment ai-bot-secrets
            ai-bot-allowed-chats ai-bot-command-args ai-bot-documentation
            ai-bot-requirement ai-bot-home ai-bot-extra-paths ai-bot-manage-account?
            ;; Exported so a system config can pick apart the pieces — and so the modules can be
            ;; exercised in Guile without instantiating a whole operating system.
            ai-bots-accounts ai-bots-activation ai-bots-profile ai-bot-shepherd-service
            %tiffany-bot))

;;; Commentary:
;;;
;;; Runs the bots packaged by (peteches packages ai-bots) as shepherd services.  Each entry in
;;; the `bots' list is one bot: it gets a system user and group, a writable state directory, its
;;; own log file, its package in the system profile, and a service that execs bin/<bot> from the
;;; store under node.
;;;
;;; ── What the service hands each bot ────────────────────────────────────────────────────────
;;;
;;; Environment variables are derived from the bot's name uppercased, because a packaged bot's
;;; config.json lives in the read-only store and cannot be edited at deploy time:
;;;
;;;   TIFFANY_DATA_DIR       default /var/lib/tiffany.  The sqlite databases, transcripts,
;;;                         inbound voice notes, generated pictures and telegram-offset.json all
;;;                         go there.  bots/Tiffany/config.json spells every path as
;;;                         ${TIFFANY_DATA_DIR:-data}/… , which is what gets them out of the store.
;;;   TIFFANY_ALLOWED_CHATS  from `allowed-chats'.  Empty means she polls and answers nobody, so
;;;                         set it — chat ids are not secrets.
;;;   anything else          pass through in `environment' (STRATA_MODEL, COMFYUI_URL, ...).
;;;
;;; `secrets' entries are "VAR=/run/secrets/file" strings, read INSIDE the start lambda: reading
;;; them at configure time, or from an activation snippet, races the sops decryption one-shot that
;;; 'sops-secrets provides.  services/rules-lawyer.scm documents that trap in detail; this service
;;; takes the same shape on purpose.  A declared secret file that is missing prints a message
;;; naming the path (the thing to fix in the system's #:sops-secrets list) instead of pretending to
;;; work — but it does not stop the process, so she can still serve CLI commands from the shell.
;;;
;;; PATH leads with node and ffmpeg.  The launcher bakes in node's absolute path so it runs under
;;; any PATH, but the voice pipeline shells out to ffmpeg (Telegram accepts only ogg/opus for a
;;; voice note) and src/lib/system.mjs checks PATH before scanning /gnu/store; putting them first
;;; is what makes voice replies deterministic.
;;;
;;; ── Wiring it up on a box ──────────────────────────────────────────────────────────────────
;;;
;;;   (service ai-bots-service-type
;;;     (ai-bots-configuration
;;;       (bots (list (ai-bot (inherit %tiffany-bot)
;;;                 (allowed-chats '("1234567890")))))))
;;;
;;; plus the secret, in that box's #:sops-secrets list:
;;;
;;;   (sops-secret (key '("telegram_bot_token"))
;;;                (file (local-file "../../secrets/hosts/agents/tiffany-bot.yaml"))
;;;                (user "tiffany") (group "tiffany") (permissions #o400)
;;;                (path "/run/secrets/tiffany-telegram-token"))
;;;
;;; The secret's user/group has to match the bot's account, otherwise she cannot read her own
;;; token: every other secret on these boxes is root-owned mode 400 only because its consumer runs
;;; as root.

;; ── Bot definition ───────────────────────────────────────────────────────────────────────────

(define-record-type* <ai-bot>
  ai-bot make-ai-bot ai-bot?
  (name ai-bot-name                       ; "tiffany": launcher name, service tag, account stem
         (default "tiffany"))
  (dir ai-bot-dir                         ; which bots/<Dir> this refers to; the package derives
        (default #f))                     ; bin/<name> from whatever is actually installed
  (package ai-bot-package (default ai-bots))
  (user ai-bot-user (default #f))         ; defaults to the bot's name
  (group ai-bot-group (default #f))       ; defaults to the bot's name
  (data-dir ai-bot-data-dir (default #f)) ; defaults to /var/lib/<bot>
  (log-file ai-bot-log-file (default #f)) ; defaults to /var/log/<bot>.log
  (environment ai-bot-environment         ; plain "KEY=value" strings — NOT secrets
                (default '()))
  (secrets ai-bot-secrets                 ; "VAR=/run/secrets/file", read when the service starts
           (default '()))
  (allowed-chats ai-bot-allowed-chats     ; Telegram chat ids or @usernames she may talk to
                 (default '()))
  (command-args ai-bot-command-args       ; what the launcher is invoked with; 'run is the daemon
                (default '("run")))
  (requirement ai-bot-requirement         ; shepherd prerequisites.  Drop 'sops-secrets on a box
               (default '(networking file-systems sops-secrets))) ; that decrypts nothing at boot
                                        ; and uses `environment' for tokens instead.
  (home ai-bot-home                       ; HOME for the process -- pi reads ~/.pi and herdr finds its
   (default #f))                          ; socket through ~/.config/herdr, so this is where a bot's
                                        ; "whose dotfiles" answer lives.  Defaults to data-dir.
  (extra-paths ai-bot-extra-paths         ; directories prepended to PATH (after the pinned node and
   (default '()))                         ; ffmpeg).  For binaries in no system profile at all, e.g.
                                        ; another account's ~/.guix-home/profile/bin.
  (manage-account? ai-bot-manage-account? ; #f when the bot runs as an existing login: then this
   (default #t))                          ; service creates no group and no user for it -- see
                                        ; %account-managed-bots for why that matters.
  (documentation ai-bot-documentation (default "area_51 AI bot.")))

(define-record-type* <ai-bots-configuration>
  ai-bots-configuration make-ai-bots-configuration ai-bots-configuration?
  (bots ai-bots-configuration-bots (default '())))

;; ── Derived defaults ─────────────────────────────────────────────────────────────────────────
;;;
;;; Every one of these depends on the bot's name, and a record default cannot refer to another
;;; field — so they stay #f in the record and are resolved here.

(define (%bot-id b) (string-downcase (ai-bot-name b)))
(define (%bot-user b) (or (ai-bot-user b) (%bot-id b)))
(define (%bot-group b) (or (ai-bot-group b) (%bot-id b)))
(define (%bot-data-dir b) (or (ai-bot-data-dir b) (string-append "/var/lib/" (%bot-id b))))
(define (%bot-log-file b) (or (ai-bot-log-file b) (string-append "/var/log/" (%bot-id b) ".log")))
;; HOME, unlike the account's home-directory, is something a bot may want pointed somewhere other
;; than its state directory: running as someone else's login means using that login's dotfiles.
(define (%bot-home b) (or (ai-bot-home b) (%bot-data-dir b)))

(define (%bot-launcher b) (file-append (ai-bot-package b) "/bin/" (%bot-id b)))

;;; The env-var prefix a bot's config.json is written against: tiffany gives TIFFANY_DATA_DIR and
;;; TIFFANY_KEEP_ALLOWED_CHATS.  Keep bot names lowercase, single-word, or the names turn ugly.
(define (%bot-env-prefix b) (string-upcase (%bot-id b)))

;; ── Accounts ─────────────────────────────────────────────────────────────────────────────────

(define (%account-managed-bots config)
  ;; Only the bots whose account this service owns.  A bot with manage-account? #f is deliberately
  ;; pointed at somebody else's login, and a generated user-account carries this module's idea of
  ;; home-directory plus a nologin shell: emitting one for "peteches" would move his home and take
  ;; away his login shell.  Groups are skipped with the same vote.
  (filter (lambda (b) (ai-bot-manage-account? b)) (ai-bots-configuration-bots config)))

(define (%bot-users config)
  ;; Deduped by user name: several bots may deliberately share one account, in which case the
  ;; first one's home directory wins.
  (let loop ((bots (%account-managed-bots config)) (seen '()) (out '()))
    (if (null? bots)
        (reverse out)
        (let* ((b (car bots))
               (u (%bot-user b)))
          (if (member u seen string=)
              (loop (cdr bots) seen out)
              (loop (cdr bots) (cons u seen)
                    (cons (user-account
                           (name u)
                           (group (%bot-group b))
                           (system? #t)
                           (comment (string-append "ai-bots service account for " (%bot-id b)))
                           (home-directory (%bot-home b))
                           (shell (file-append shadow "/sbin/nologin")))
                          out)))))))

(define (ai-bots-accounts config)
  ;; Guix's group record is `user-group' and its fields are name, password, id and system? only
  ;; — there is no comment field to fill in here.
  (append (map (lambda (g) (user-group (name g) (system? #t)))
               (delete-duplicates (map %bot-group (%account-managed-bots config)) string=))
          (%bot-users config)))

;; ── Activation: the state directories, which are deliberately not in the store ───────────────

(define (ai-bots-activation config)
  ;; Plain (dir user) data computed at configure time; the gexp only iterates it.
  (let ((specs (delete-duplicates
                (map (lambda (b) (list (%bot-data-dir b) (%bot-user b)))
                     (ai-bots-configuration-bots config))
                (lambda (a b) (string= (car a) (car b))))))
    #~(begin
        (use-modules (guix build utils) (srfi srfi-1))
        ;; '#$specs emits (quote (("/var/lib/tiffany" "tiffany") ...)): data in code position.
        ;; A bare #$specs splices the list unquoted, which reads as a call of the string
        ;; "/var/lib/tiffany" on the strings after it and dies with "Wrong type to apply".
        (for-each (lambda (spec)
                    (let* ((dir (first spec))
                           (uname (second spec))
                           (pw (getpwnam uname)))
                      (mkdir-p dir)
                      ;; Accounts are activated before this: the shepherd services require
                      ;; file-systems, and account-service-type runs earlier in the order.
                      (if pw
                          (begin
                            (chown dir (passwd:uid pw) (passwd:gid pw))
                            (chmod dir #o750)
                            ;; Re-pointing a bot at a different account leaves everything it already
                            ;; wrote owned by the old uid, and a sqlite database its service cannot
                            ;; write is worse than no service at all -- so ownership follows the
                            ;; account all the way down, not just onto the directory.
                            (for-each (lambda (path)
                                        (chown path (passwd:uid pw) (passwd:gid pw)))
                                      (find-files dir "" #:directories? #t)))
                          (format #t "ai-bots: user ~a is missing, leaving ~a root-owned~%"
                                  uname dir))))
                  '#$specs))))

;; ── Shepherd services ────────────────────────────────────────────────────────────────────────

(define (%parse-secret-spec spec)
  ;; "VAR=/run/secrets/file" -> ("VAR" "/run/secrets/file").  Split on the FIRST '=', since both
  ;; paths and values can contain more of them.
  (let ((i (string-index spec #\=)))
    (unless i
      (error "ai-bots: a secrets entry wants VAR=/run/secrets/file, got" spec))
    (list (string-take spec i) (string-drop spec (+ 1 i)))))

(define (%chat-id-string c)
  ;; Supergroup ids genuinely begin with a dash ("-1001234567890"), and numeric ids are usually
  ;; written as numbers in the system config; both have to arrive at her as text.
  ;; Guile's `string' takes CHARACTERS, so calling it on a chat id that is already a string
  ;; throws "Wrong type (expecting character)" -- which is precisely what this helper exists to
  ;; keep away.  Accept the two shapes people actually write and reject anything else loudly.
  (cond ((string? c) c)
        ((number? c) (number->string c))
        (else (error "chat id is neither a string nor a number" c))))

(define (ai-bot-shepherd-service b)
  (let* ((pkg (ai-bot-package b))
         (prefix (%bot-env-prefix b))
         (command-args (ai-bot-command-args b))
         (secret-pairs (map %parse-secret-spec (ai-bot-secrets b)))
         ;; Configure-time values go in as plain strings; the secrets are read at start instead.
         ;; PATH is NOT here — it needs store references, and those only work inside a gexp (see
         ;; #:environment-variables below).
         (static-env
          (append
           ;; Shepherd does not add HOME when we hand it #:environment-variables (it only does
           ;; that through user-environment-variables, which nothing in this chain calls), so set
           ;; it to the account's home — the same directory activation creates as data-dir.
           (list (string-append prefix "_DATA_DIR=" (%bot-data-dir b))
                 (string-append "HOME=" (%bot-home b)))
           (let ((chats (ai-bot-allowed-chats b)))
             (if (null? chats)
                 '()
                 (list (string-append prefix "_ALLOWED_CHATS="
                                      (string-join (map %chat-id-string chats) " ")))))
           (ai-bot-environment b))))
    (shepherd-service
     (provision (list (symbol-append 'aibots- (string->symbol (%bot-id b)))))
     (documentation (ai-bot-documentation b))
     (requirement (ai-bot-requirement b))
     (start
      ;; A lambda and not a bare constructor, so the secret reads happen at start.  Note the two
      ;; quotes on '#$static-env: they emit (quote ("TIFFANY_DATA_DIR=..." ...)), a list literal.
      ;; Unquoted, those strings land in call position and blow up with "Wrong type to apply".
      #~(begin
          ;; This body is written into the generated shepherd service file, whose module scope is
          ;; Guix's %default-modules: (shepherd service), (guix build utils) and (guix build
          ;; syscalls).  fold/first/second come from SRFI-1 and string-trim-both from SRFI-13; they
          ;; are not guaranteed to be visible there, so declare them.  The use-modules has to run at
          ;; LOAD time in the service file's own module, NOT inside the lambda: a use-modules in the
          ;; lambda body only executes when shepherd calls the procedure, and it then binds the names
          ;; in the ambient current-module (guile-user) while the lambda's own references to fold
          ;; were already resolved against the file's module, so they stay unbound and the service
          ;; dies at start with "Unbound variable: fold".  Measured 2026-12-17: the deployed 0.5.16
          ;; file declares them inside the lambda and both aibots-tiffany and aibots-ruleslawyer
          ;; fail to start; hoisting them into a begin ahead of the lambda fixes it.
          (use-modules (srfi srfi-1) (srfi srfi-13))
          (lambda _
            (let ((secret-env
                 (fold (lambda (pair acc)
                         (let ((var (first pair))
                               (file (second pair)))
                           (if (file-exists? file)
                               ;; Trim the trailing newline the sops one-shot leaves behind and
                               ;; nothing else: a token is exactly what the file holds.
                               (cons (string-append var "="
                                                    (string-trim-both
                                                     (call-with-input-file file
                                                       (@ (ice-9 textual-ports) get-string-all))))
                                                   acc)
                               (begin
                                 (format (current-error-port)
                                         "ai-bots: secret ~a not found at ~a~%" var file)
                                 acc))))
                       '()
                       '#$secret-pairs)))
            ((make-forkexec-constructor
              ;; cons* splices the quoted list of extra arguments onto the launcher path.
              (cons* #$(%bot-launcher b) '#$command-args)
              #:directory #$(file-append pkg "/share/aibots")
              ;; HOME is set explicitly in the environment list above: shepherd only injects it via
              ;; user-environment-variables, which this chain does not call.  The directory itself
              ;; comes from the account's home-directory, which activation just made and chowned.
              #:user #$(%bot-user b)
              #:group #$(%bot-group b)
              ;; PATH is assembled here, inside the gexp.  #$node and #$ffmpeg are store
              ;; references; outside a #~ the reader produces (ungexp node), which Guile reports as
              ;; an unbound variable at configure time.
              ;; cons* splices only its LAST argument: (cons* "PATH=…" secret-env '("A=2")) puts
              ;; the whole secret list into the environment as ONE element, and shepherd's
              ;; list-of-strings? guard then rejects the lot —
              ;;   value (...) of argument 'environment-variables has the wrong type
              ;; — so the service never spawns anything.  cons + append is flat.
              ;; extra-paths lands after the pinned node and ffmpeg but before the system profile: it
              ;; is for binaries in no profile at all (another account's ~/.guix-home/profile/bin).  The
              ;; splice is quoted so it reads as a list literal, not a call of its first string.
              #:environment-variables
              (cons (string-append "PATH=" #$node "/bin:" #$ffmpeg "/bin"
                                   (let ((extra '#$(ai-bot-extra-paths b)))
                                     (if (null? extra) ""
                                         (string-append ":" (string-join extra ":"))))
                                   ;; /run/setuid-programs goes BEFORE the system profile dirs,
                                   ;; not after: Guix store binaries are not setuid -- activation
                                   ;; copies the setuid programs to /run/privileged/bin and
                                   ;; symlinks them from /run/setuid-programs -- so a bot that
                                   ;; shells out to `sudo' with the profile dirs first resolves
                                   ;; the non-setuid store copy and dies with "must be owned by
                                   ;; uid 0 and have the setuid bit set".  Not hypothetical for
                                   ;; the agents bots, which run as `peteches' and drive `herd'
                                   ;; through passwordless sudo.  Same ordering as (peteches
                                   ;; services herdr), (peteches services tailscale) and
                                   ;; (peteches services caddy).
                                   ":/run/setuid-programs"
                                   ":/run/current-system/profile/bin"
                                   ":/run/current-system/profile/sbin")
                    (append secret-env '#$static-env))
              #:log-file #$(%bot-log-file b)))))))
     (stop #~(make-kill-destructor)))))

;; ── Profile: enabling the service installs the bots ──────────────────────────────────────────

(define (ai-bots-profile config)
  (delete-duplicates (map ai-bot-package (ai-bots-configuration-bots config))))

;; ── Service type ─────────────────────────────────────────────────────────────────────────────

(define-public ai-bots-service-type
  (service-type
   (name 'ai-bots)
   (description
    "Run the area_51 AI bots (Tiffany and whoever joins her) as shepherd services, each with its
own unprivileged account, state directory under /var/lib, log file and package in the system
profile.")
   (extensions
    (list (service-extension account-service-type ai-bots-accounts)
          (service-extension activation-service-type ai-bots-activation)
          (service-extension shepherd-root-service-type
                             (lambda (config)
                               (map ai-bot-shepherd-service
                                    (ai-bots-configuration-bots config))))
          (service-extension profile-service-type ai-bots-profile)))
   ;; Empty by default: enabling the module on a box with no bots listed must create no accounts
   ;; and start nothing.
   (default-value (ai-bots-configuration))))

;; ── A ready-made definition for Tiffany ──────────────────────────────────────────────────────

(define-public %tiffany-bot
  (ai-bot
   (name "tiffany")
   (dir "Tiffany")
   (documentation
    "Tiffany - Peteches' Telegram assistant (@peteches_pa_bot): keeps his calendar with DST-safe
reminders and prep nudges, remembers facts about him, researches on the web, speaks through
AllTalk, draws herself in ComfyUI, and drives herdr and pi sessions on this box.")
   ;; Read at service start.  Decrypt it to a file this bot's account can read — see commentary.
   (secrets '("TIFFANY_TELEGRAM_BOT_TOKEN=/run/secrets/tiffany-telegram-token"))
   ;; Endpoints come from bots/Tiffany/config.json with ${VAR:-default} fallbacks; override the
   ;; ones you want pinned here.  Chat ids belong in `allowed-chats', not in this list.
   (environment '("LLM_URL=https://llm.ts.peteches.co.uk/v1"
                  "LLM_MODEL=qwen4-35B-A3B-uncensored"
                  "LLM_KEY=local"))))
