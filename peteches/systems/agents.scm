;; agents.scm — "agents" VM: hosts the ai-bots fleet (tiffany, ruleslawyer) and
;; sillytavern (LLM roleplay frontend).  Both bots' LLM backend is the
;; llama-server instance on the comfyui box (Intel Arc B70, Qwen4-35B-A3B-
;; abliterated Q4_K_M via llama.cpp/Vulkan, proxied via caddy as
;; llm.ts.peteches.co.uk); sillytavern picks its own backend in its web UI
;; (see below).  The backend used to be the strata MoE engine
;; (strata.ts.peteches.co.uk), retired from comfyui 2026-11-27.
;;
;; 2026-12-10: the OLD standalone rules-lawyer service (peteches services
;; rules-lawyer, a discord.js bot over grep/read_file) was stopped and its
;; stanza removed at Pete's word.  Its replacement is the ruleslawyer ai-bot
;; below — same Discord application and token, pi-durable memory, and RAG
;; retrieval over the extracted rulebook library.  (peteches services
;; rules-lawyer) and (peteches packages rules-lawyer) stay in the tree as
;; history; nothing on this system references them any more.
;;
;; Services:
;;   ruleslawyer  — Discord rules lawyer (ai-bots fleet), uses
;;                  llm.ts.peteches.co.uk (llama-server on comfyui) as its LLM
;;   sillytavern  — LLM roleplay web frontend on :8001, basic-auth protected
;;   artifacts    — static file server (nginx) on :8080 over /srv/artifacts,
;;                  published externally as artifacts.ts.peteches.co.uk via
;;                  the caddy vhost in caddy.scm.  Any pi session (or human)
;;                  publishes a file by copying it into /srv/artifacts; see
;;                  the global `publish' pi skill (~/.pi/agent/skills/publish).
;;   tailscale    — MagicDNS mesh connectivity
;;   guix-home    — ONE home environment, `peteches', from
;;                  peteches/home/configs/agents-peteches.scm: the box's agent
;;                  account (`pi' + the shared configs/pi/defaults, git, ssh,
;;                  proxychains, pinned channels, plus the store-served herdr
;;                  binary that lets the desktop client attach here).  It exists so
;;                  `ssh agents "pi …"' has a real pi to run under a real
;;                  account; headless VMs have no login shell that would
;;                  otherwise give an agent CLI anywhere to live.  No Claude
;;                  Code anywhere on this box — that is the whole point of
;;                  the agents/vm-jumpbox split (see that config's header).
;;                  Since 2026-11-05 it also carries the FLEET DEPLOY IDENTITY:
;;                  `Host * -> IdentityFile /run/secrets/peteches-automation-ssh-key',
;;                  the private half of the automation keypair every VM
;;                  authorizes for the peteches login, moved here from
;;                  claude-workstation when that box stopped being a deploy
;;                  origin.  So scripts/deploy.scm / the deploy-vms skill can
;;                  run from here as well as from the desktops -- %deploy-identity
;;                  in peteches/machines.scm resolves to that path on whatever
;;                  box it is evaluated on, and it now exists here. The other
;;                  half of "can this box deploy" is not an SSH key at all:
;;                  this box's own guix-daemon signing key has to be in
;;                  %authorize-coordinator-key (peteches/systems/common.scm),
;;                  or the last deploy step -- the live
;;                  upgrade-shepherd-services archive send -- fails with
;;                  `unauthorized public key' (docs/fleet-deployment.org §4).
;;
;; DEPLOY ORIGIN, and the honest caveats attached to it: holding the
;; automation key makes a deploy FROM this box possible, not sufficient. Two
;; things are still missing on the live box as of 2026-11-05: no ~/area_51/guix
;; checkout for scripts/deploy.scm to run from (~/ here is empty of repos),
;; and no critical-grind deploy key in an ssh-agent, so that one channel cannot
;; be pulled here. Deploys therefore still run from the desktops until someone
;; clones the repo here -- see the deploy-vms skill, which documents the repo
;; root as its working directory.
;;   herdr-server -- the box's agent-session server, run as `peteches' so pi
;;                  sessions survive disconnects AND reboots.  Supervised HERE,
;;                  at the system layer, not by home-shepherd as the retired
;;                  (peteches home modules claude-workstation) did: a headless
;;                  VM never runs a login shell, so user shepherd never starts
;;                  on it -- confirmed on this box, where `herd status' fails
;;                  with /run/user/1000/shepherd/socket missing.  See the long
;;                  note in (peteches services herdr).  The client half lives
;;                  on dagon, whose herdr-mx sidebar attaches over SSH; the
;;                  store binary in this account's home profile is what makes
;;                  that attach see an already-installed remote instead of
;;                  trying to seed one (and ~/.local/bin/herdr must stay
;;                  absent -- it is what those failed seedings left behind).
;;                  Unix-socket only, so nothing is opened in the firewall:
;;                  the attach rides the already-open ssh port.
;;
;; Secrets (SOPS-decrypted at boot):
;;   /run/secrets/rules-lawyer-discord-token  — Discord bot token
;;   /run/secrets/tiffany-telegram-token       — Tiffany's Telegram bot token; she runs as peteches,
;;                                             so it is his to read (see her service stanza below)
;;   /run/secrets/sillytavern-password        — sillytavern basic-auth password
;;   /run/secrets/restic-password             — restic backup password
;;   /run/secrets/restic-ssh-key              — restic backup SSH key
;;   /run/secrets/guix-offload-key            — guix build-offload SSH key
;;   /run/secrets/peteches-automation-ssh-key — private half of the fleet-wide
;;     peteches automation keypair, i.e. this box's deploy identity (moved
;;     here from claude-workstation on 2026-11-05; only this box and the
;;     operator's PGP key can decrypt it)
;;
;; FIRST-BOOT TODO:
;;   * age-keys/agents.pub + a .sops.yaml creation rule
;;   * create + encrypt secrets/hosts/agents/rules-lawyer.yaml (Discord token)
;;   * create + encrypt secrets/hosts/agents/sillytavern.yaml (basic-auth pw)
;;   * create + encrypt secrets/hosts/agents/restic.yaml (restic creds)
;;   * create + encrypt secrets/hosts/agents/guix-build.yaml (offload key)
;; See AGENTS.md "Adding a New VM" for the remaining fleet-integration files.

(define-module (peteches systems agents)
  #:use-module (guix gexp)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu system)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system keyboard)
  #:use-module (gnu services)
  #:use-module (gnu services guix)           ;; guix-home-service-type
  #:use-module (gnu services web)            ;; nginx-service-type
  #:use-module (peteches systems vm-base)
  #:use-module (peteches home configs agents-peteches)
  #:use-module (peteches packages ruleslawyer-py)
  #:use-module (peteches services ai-bots)
  #:use-module (peteches services alloy)
  #:use-module (peteches services firewall)
  #:use-module (peteches services herdr)
  #:use-module (peteches services restic)
  #:use-module (peteches services sillytavern)
  #:use-module (peteches services tailscale)
  #:use-module (sops secrets)
  #:export (agents-os))

(define-public agents-os
  (operating-system
   (inherit
    (make-vm-os
     #:host-name "agents.peteches.co.uk"
     #:ipv4-address "192.168.51.208/23"
     #:ipv6-address "2a10:d582:ef59::108/64"
     #:bootloader
     (bootloader-configuration
      (bootloader grub-efi-removable-bootloader)
      (targets '("/boot/efi"))
      (keyboard-layout (keyboard-layout "us")))
     #:file-systems
     (list
      (file-system
       (mount-point "/boot/efi")
       (device (file-system-label "GNU-ESP"))
       (type "vfat"))
      (file-system
       (mount-point "/")
       (device "/dev/vda2")
       (type "ext4")))
     #:restic-config
     (restic-vm-backup-configuration
      (vm-name "agents")
      (synology-host "nas.peteches.co.uk")
      (backup-paths '("/var/lib/ruleslawyer-ai" "/var/lib/sillytavern" "/var/lib/tiffany"))
      (password-file "/run/secrets/restic-password")
      (ssh-key-file "/run/secrets/restic-ssh-key"))
     #:sops-secrets
     (list
      ;; SillyTavern compares this string verbatim, so whatever SOPS decrypts
      ;; to IS the login password -- quote characters included.  Rotated on
      ;; 2026-11-12 because the old value began with a literal '"', which made
      ;; SOPS emit it as a block scalar and made the quote part of the secret.
      ;; Keep it a plain scalar that does not start with a YAML indicator.
      (sops-secret
       (key '("basic-auth-password"))
       (file (local-file "../../secrets/hosts/agents/sillytavern.yaml"))
       (path "/run/secrets/sillytavern-password")
       (permissions #o400))
      (sops-secret
       (key '("password"))
       (file (local-file "../../secrets/hosts/agents/restic.yaml"))
       (path "/run/secrets/restic-password"))
      (sops-secret
       (key '("ssh-key"))
       (file (local-file "../../secrets/hosts/agents/restic.yaml"))
       (path "/run/secrets/restic-ssh-key")
       (permissions #o400))
      (sops-secret
       (key '("ssh-private-key"))
       (file (local-file "../../secrets/hosts/agents/guix-build.yaml"))
       (path "/run/secrets/guix-offload-key")
       (permissions #o400))
      ;; Private half of the peteches automation SSH keypair, moved here from
      ;; claude-workstation on 2026-11-05 -- its public half is decrypted on
      ;; EVERY vm by vm-base's %automation-authorized-key-secret and authorized
      ;; for the peteches login by that module's sshd Match block, so holding
      ;; this file is what lets one key open every VM in the fleet. Read
      ;; (user "peteches") because two consumers need it and both run as that
      ;; user: the `Host *' IdentityFile in
      ;; peteches/home/configs/agents-peteches.scm, and %deploy-identity in
      ;; peteches/machines.scm when a deploy is run from here. Only this box
      ;; decrypts it -- the file is age-encrypted for `agents' key plus the
      ;; operator's PGP key (see .sops.yaml's hosts/agents rule), which is
      ;; also why claude-workstation, whose age key was the sole age recipient
      ;; before this move, can no longer read it at all.
      (sops-secret
       (key '("private-key"))
       (file (local-file "../../secrets/hosts/agents/peteches-automation-ssh.yaml"))
       (user "peteches")
       (group "users")
       (permissions #o400)
       (path "/run/secrets/peteches-automation-ssh-key"))
      ;; Tiffany's Telegram bot token.  Owned user/group peteches/users because the process that
      ;; reads it IS peteches -- see her service stanza below.  (user …)/(group …) are fields of the
      ;; record, and the automation-key entry above is the precedent for pointing them at a real
      ;; login instead of root: whatever the consumer's uid can't read might as well not exist.
      (sops-secret
       (key '("telegram_bot_token"))
       (file (local-file "../../secrets/hosts/agents/tiffany-bot.yaml"))
       (user "peteches")
       (group "users")
       (permissions #o400)
       (path "/run/secrets/tiffany-telegram-token"))
      ;; The rules-lawyer AI-BOT's Discord token, 2026-12-09.  It
      ;; decrypts to a peteches-owned path because the ai-bot service runs the bot as peteches
      ;; (the old standalone rules-lawyer service, which read a root-owned copy as the
      ;; `rules-lawyer' account, was retired 2026-12-10).  The yaml carries two keys with the
      ;; same value: the second was added by re-encrypting in place with the box's age key
      ;; (/etc/age/keys.txt, root) via SOPS_EDITOR — same value under `discord-token-ai', which
      ;; is what this record reads.  Deleting this record and the ai-bot below together rolls
      ;; the whole thing back.
      (sops-secret
       (key '("discord-token-ai"))
       (file (local-file "../../secrets/hosts/agents/rules-lawyer.yaml"))
       (user "peteches")
       (group "users")
       (permissions #o400)
       (path "/run/secrets/ruleslawyer-ai-discord-token")))
     #:extra-services
     (list
      ;; One home environment for this box's agent account -- see
      ;; peteches/home/configs/agents-peteches.scm for what it contains and
      ;; what it deliberately leaves out (no Claude Code, no anvil, no MCP
      ;; servers -- the herdr *server* is supervised at the system level above,
      ;; this profile only carries the binary the ssh PATH probe has to find).
      ;; `guix-home-peteches' owns ~/.gitconfig, ~/.ssh/config,
      ;; ~/.profile and ~/.config/guix/channels.scm as managed symlinks, so a
      ;; hand-edited dotfile in this account gets replaced on the next
      ;; activation -- that is the trade this box makes for having an
      ;; agent-capable account at all.  Nothing here needs XDG_RUNTIME_DIR:
      ;; (peteches home modules vm-jumpbox) sets no runtime directory, and
      ;; home-pi-service-type only writes files under ~/.pi.
      (service guix-home-service-type
               `(("peteches" ,agents-peteches-home)))
      ;; This account's herdr server.  The configuration record's defaults are
      ;; what this box needs: it requires the `guix-home-peteches' one-shot
      ;; first so the home profile PATH points at really exists, and its log
      ;; lands in /var/log where alloy ships it to Loki (next block below).
      ;; PATH has to name the home profile by hand because herdr's pane shells
      ;; are not login shells on Linux -- see (peteches services herdr).
      (service herdr-server-service-type
               (herdr-server-configuration
                (user "peteches")
                (group "users")))
      ;; tiffany — the aiBots fleet's first bot: Peteches' Telegram assistant
      ;; @peteches_pa_bot.  Code comes from the pushed ai-bots repo through
      ;; (peteches packages ai-bots), so a deploy only ever sees the commit pinned
      ;; there; state lives in /var/lib/tiffany and logs under /var/log, which
      ;; alloy ships to Loki below.
      ;;
      ;; She runs AS peteches, because that is where her job actually lives: herdr's client socket
      ;; is under /home/peteches (mode 700), pi and herdr are in his home profile rather than any
      ;; system profile, and only he has passwordless sudo for herd -- so on a dedicated
      ;; unprivileged account she could not list a Pi session, let alone start one.  That trades
      ;; away the privilege separation, which is why manage-account? stays #f: a generated
      ;; user-account carries this module's idea of home-directory plus a nologin shell, and
      ;; emitting one for "peteches" would move his home and take away his login shell.  HOME has
      ;; to be his real home too (pi reads ~/.pi; herdr finds its socket through ~/.config/herdr)
      ;; while her state stays in /var/lib/tiffany via TIFFANY_DATA_DIR.  extra-paths is where
      ;; herdr and pi come from, and TIFFANY_WORKSPACE points delegated Pi work at a writable
      ;; checkout rather than the read-only store copy.  Chat ids belong in `allowed-chats', not in
      ;; `environment' -- they are not secret, but they decide which chats she answers at all
      ;; (7642100300 = Pete's DM, private chat).
      (service ai-bots-service-type
               (ai-bots-configuration
                (bots (list (ai-bot (inherit %tiffany-bot)
                                    (allowed-chats '("7642100300"))
                                    (user "peteches")
                                    (group "users")
                                    (manage-account? #f)
                                    (home "/home/peteches")
                                    (extra-paths '("/home/peteches/.guix-home/profile/bin"
                                                   "/home/peteches/.guix-home/profile/sbin"))
                                    (environment '("LLM_URL=https://llm.ts.peteches.co.uk/v1"
                                                   "LLM_MODEL=qwen4-35B-A3B-uncensored"
                                                   "TIFFANY_WORKSPACE=/home/peteches/area_51/aiBots"
                                                   ;; The engine she answers on (bots/Tiffany/host.mjs +
                                                   ;; docs/rearchitecture-on-pi-durable.md §6 Phase 1). `durable` makes
                                                   ;; the daemon hold ONE pi-durable Harness over
                                                   ;; $TIFFANY_DATA_DIR/harness.sqlite3 for its whole life and listen on
                                                   ;; tiffany-control.sock, so a CLI verb asks her instead of opening a
                                                   ;; second owner of that file (durable has no cross-process write lock).
                                                   ;; Roll back by deleting this line: the legacy loop is still there and
                                                   ;; still the safer of the two until Phase 2 finishes.
                                                   "TIFFANY_BACKEND=durable")))
                                   ;; ruleslawyer — the Discord bot rewritten as an ai-bot
                                   ;; 2026-12-09 (bots/RulesLawyer in the pinned commit): same
                                   ;; llama-server backend, pi-durable memory, the RAG library
                                   ;; for retrieval, and a dependency-free Discord client.  It
                                   ;; replaced the old standalone rules-lawyer service the same
                                   ;; week (stopped and removed 2026-12-10); during the short
                                   ;; parallel run both held the same bot token and a mention
                                   ;; got two answers.  Its state is /var/lib/ruleslawyer-ai;
                                   ;; the old service's /var/lib/rules-lawyer is left on disk
                                   ;; unbacked-up and can be deleted by hand.
                                   ;; name must be the directory name lowercased with NO hyphen:
                                   ;; the package derives bin/<id> from bots/<Dir> (string-downcase
                                   ;; of the directory), and the service execs bin/<ai-bot-name>.
                                   ;; "rules-lawyer" execed bin/rules-lawyer and died with ENOENT on
                                   ;; 2026-12-10 until this was pinned to "ruleslawyer".
                                   (ai-bot (inherit %tiffany-bot)
                                           (name "ruleslawyer")
                                           (dir "RulesLawyer")
                                           (documentation
                                            "RulesLawyer - Peteches' Discord rules lawyer: answers Warhammer 40,000 rules questions from the extracted rulebook library (hybrid semantic + full-text search, grep, read_file), citing the file and rule text it used.")
                                           (secrets '("DISCORD_TOKEN=/run/secrets/ruleslawyer-ai-discord-token"))
                                           (environment '("LLM_URL=https://llm.ts.peteches.co.uk/v1"
                                                          "LLM_MODEL=qwen4-35B-A3B-uncensored"
                                                          "LLM_KEY=local"
                                                          "RULESLAWYER_DATA_DIR=/var/lib/ruleslawyer-ai"))
                                           (data-dir "/var/lib/ruleslawyer-ai")
                                           (log-file "/var/log/ruleslawyer-ai.log")
                                           (user "peteches")
                                           (group "users")
                                           (manage-account? #f)
                                           (home "/home/peteches"))
                                   ;; ruleslawyerpy — the same Discord bot rewritten on LangGraph (plan §9,
                                   ;; bots/RulesLawyerPy in the pinned commit), packaged by (peteches packages
                                   ;; ruleslawyer-py): that package fetches the SAME ai-bots commit as the ai-bots
                                   ;; package (shared commit and digest defines) and installs only the Python tree
                                   ;; plus the Node persona file config.json quotes.  It shares this bot's dataDir,
                                   ;; so both write the SAME /var/lib/ruleslawyer-ai/rag-index.sqlite3 —
                                   ;; consistency is structural, not configured — and the SAME Discord token, which
                                   ;; is why only one of the two services may run at a time: two consumers on one
                                   ;; token answer every mention twice (the Discord equivalent of the Telegram 409
                                   ;; above).  Cutover: both stanzas coexist in this config; the Node service is
                                   ;; stopped by hand once this one verifies, and rollback is `herd stop
                                   ;; aibots-ruleslawyerpy && herd start aibots-ruleslawyer'.
                                   ;; name is the directory name lowercased with NO hyphen for the same reason as
                                   ;; above — here it also picks the launcher (ruleslawyer-py/bin/ruleslawyerpy) and
                                   ;; the env-var prefix, which would be RULESLAWYERPY_ — so RULESLAWYER_DATA_DIR is
                                   ;; set explicitly in `environment': the Python bot's config.json reads
                                   ;; RULESLAWYER_DATA_DIR, and the service's auto-derived prefix
                                   ;; (RULESLAWYERPY_DATA_DIR) is not what it reads.
                                   (ai-bot (inherit %tiffany-bot)
                                           (name "ruleslawyerpy")
                                           (dir "RulesLawyerPy")
                                           (package ruleslawyer-py)
                                           (documentation
                                            "RulesLawyerPy - Peteches' Discord rules lawyer, LangGraph rewrite: answers rules questions from the extracted rulebook library (hybrid semantic + full-text search, grep, read_file), citing the file and rule text it used.")
                                           (secrets '("DISCORD_TOKEN=/run/secrets/ruleslawyer-ai-discord-token"))
                                           (environment '("LLM_URL=https://llm.ts.peteches.co.uk/v1"
                                                               "LLM_MODEL=qwen4-35B-A3B-uncensored"
                                                               "LLM_KEY=local"
                                                               "RULESLAWYER_DATA_DIR=/var/lib/ruleslawyer-ai"))
                                           (data-dir "/var/lib/ruleslawyer-ai")
                                           (log-file "/var/log/ruleslawyerpy.log")
                                           (user "peteches")
                                           (group "users")
                                           (manage-account? #f)
                                           (home "/home/peteches"))))))
      ;; sillytavern — LLM roleplay web frontend on :8001, basic-auth
      ;; protected. LLM backend (koboldcpp) is configured through the
      ;; SillyTavern web UI after first start, not via service config.
      ;; (host "0.0.0.0") rather than the 127.0.0.1 default: caddy's
      ;; upstream for sillytavern.ts.peteches.co.uk is
      ;; agents.spaniel-cordylus.ts.net:8001 — it connects over Tailscale,
      ;; so the bind has to cover the tailscale interface, exactly as
      ;; guix-build.scm and comfyui.scm do for the same reason. Off-box
      ;; exposure stays gated: --whitelist false plus
      ;; SILLYTAVERN_HOSTWHITELIST_HOSTS below rejects any Host header
      ;; outside the two names, and basic auth is on.
      (service sillytavern-service-type
               (sillytavern-configuration
                (host "0.0.0.0")
                (port 8001)
                (basic-auth? #t)
                (basic-auth-username "peteches")
                (basic-auth-password-file "/run/secrets/sillytavern-password")
                (allowed-hosts '("agents.spaniel-cordylus.ts.net" "sillytavern.ts.peteches.co.uk"))))
      ;; Open the firewall for sillytavern.
      (simple-service 'sillytavern-firewall firewall-service-type
                      (nftables-rules
                       (input (list "tcp dport 8001 accept comment \"sillytavern\""))))
      ;; artifacts — the fleet's static file publish point.  nginx serves
      ;; /srv/artifacts with a directory listing on :8080; caddy forwards
      ;; artifacts.ts.peteches.co.uk to agents.spaniel-cordylus.ts.net:8080
      ;; (see caddy.scm), so anything dropped here gets a URL behind caddy.
      ;; The directory is peteches-owned so any session -- this box's own pi
      ;; sessions, or one scp'ing in from a desktop -- can publish by
      ;; copying; nginx's worker only ever reads.  Files keep whatever mode
      ;; scp/cp gives them (umask 022 => world-readable, which is what the
      ;; nginx worker needs).
      (service nginx-service-type
               (nginx-configuration
                (server-blocks
                 (list (nginx-server-configuration
                        (listen '("8080"))
                        (server-name '("agents.spaniel-cordylus.ts.net"
                                       "artifacts.ts.peteches.co.uk"))
                        (root "/srv/artifacts")
                        (index '())
                        (locations
                         (list (nginx-location-configuration
                                (uri "/")
                                (body '("autoindex on;"
                                        "autoindex_exact_size off;"
                                        "autoindex_localtime on;"))))))))))
      ;; Create and own the publish directory.  Activation runs as root on
      ;; this box, so getpw resolves peteches here (uid 1000); mkdir-p makes
      ;; the service idempotent across redeploys.
      (simple-service 'artifacts-directory activation-service-type
                      #~(begin
                          (use-modules (guix build utils))
                          (mkdir-p "/srv/artifacts")
                          (let ((pw (getpw "peteches")))
                            (chown "/srv/artifacts"
                                   (passwd:uid pw)
                                   (passwd:gid pw))
                            (chmod "/srv/artifacts" #o755))))
      ;; Open the firewall for artifacts.
      (simple-service 'artifacts-firewall firewall-service-type
                      (nftables-rules
                       (input (list "tcp dport 8080 accept comment \"artifacts\""))))
      ;; Tailscale — MagicDNS mesh connectivity.
      (service tailscale-service-type
               (list (tailscale-instance-configuration
                      (name "peteches"))))
      ;; Alloy — telemetry collector.
      (service alloy-service-type
               (alloy-configuration
                (hostname "agents.peteches.co.uk")
                (log-files (list (cons "/var/log/messages" "syslog")
                                 (cons "/var/log/prometheus-node-exporter.log" "node-exporter")
                                 (cons "/var/log/herdr-server.log" "herdr")
                                 (cons "/var/log/tiffany.log" "ai-bots")
                                 (cons "/var/log/alloy.log" "alloy")
                                  (cons "/var/log/tailscaled-*.log" "tailscale"))))))))))

agents-os
