;; peteches/systems/caddy.scm — Caddy HTTPS reverse proxy on a Proxmox QEMU/KVM VM.
;; Terminates TLS for prometheus, grafana, git, jellyfin, and pihole using
;; deSEC DNS-01 ACME challenges.  EFI bootloader, virtio root on vda2 with
;; ESP on vda1, static networking.

(define-module (peteches systems caddy)
  #:use-module (guix gexp)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu services)
  #:use-module (gnu system)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system keyboard)
  #:use-module (peteches systems vm-base)
  #:use-module (peteches services alloy)
  #:use-module (peteches services caddy)
  #:use-module (peteches services restic)
  #:use-module (peteches services tailscale)
  #:use-module (sops secrets)
  #:export (caddy-os))

(define-public caddy-os
  (operating-system
   (inherit
    (make-vm-os
     #:host-name "caddy.peteches.co.uk"
     #:ipv4-address "192.168.51.193/23"
     #:ipv6-address "2a10:d582:ef59::106/64"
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
      (vm-name "caddy")
      (synology-host "nas.peteches.co.uk")
      (schedule "50 2 * * *")
      (backup-paths '("/var/lib/caddy"))
      (password-file "/run/secrets/restic-password")
      (ssh-key-file "/run/secrets/restic-ssh-key"))
     #:sops-secrets
     (list
      (sops-secret
       (key '("token"))
       (file (local-file "../../secrets/hosts/caddy/desec.yaml"))
       (path "/run/secrets/desec-token")
       (permissions #o400))
      (sops-secret
       (key '("password"))
       (file (local-file "../../secrets/hosts/caddy/restic.yaml"))
       (path "/run/secrets/restic-password"))
      (sops-secret
       (key '("ssh-key"))
       (file (local-file "../../secrets/hosts/caddy/restic.yaml"))
       (path "/run/secrets/restic-ssh-key")
       (permissions #o400))
      (sops-secret
       (key '("ssh-private-key"))
       (file (local-file "../../secrets/hosts/caddy/guix-build.yaml"))
       (path "/run/secrets/guix-offload-key")
       (permissions #o400)))
     #:extra-services
     (list
      (service tailscale-service-type
               (list (tailscale-instance-configuration
                      (name "peteches"))))
      (service caddy-service-type
               (caddy-configuration
                (dns-target "caddy.spaniel-cordylus.ts.net")
                (dns-zone   "ts.peteches.co.uk")
                (email "desec@peteches.co.uk")
               (tls-subjects '("*.ts.peteches.co.uk"))
                (virtual-hosts
                 (list
                  (caddy-reverse-proxy
                   (domain "prometheus.ts.peteches.co.uk")
                   (upstream "prometheus.spaniel-cordylus.ts.net:9090"))
		  (caddy-reverse-proxy
		   (domain "proxmox1.ts.peteches.co.uk")
		   (upstream "proxmox1.spaniel-cordylus.ts.net:8006")
		   (tls-backend? #t)
		   (tls-insecure-skip-verify? #t))
                  (caddy-reverse-proxy
                   (domain "grafana.ts.peteches.co.uk")
                   (upstream "grafana.spaniel-cordylus.ts.net:3000"))
                  (caddy-reverse-proxy
                   (domain "git.ts.peteches.co.uk")
                   (upstream "git.spaniel-cordylus.ts.net:80"))
                  (caddy-reverse-proxy
                   (domain "jellyfin.ts.peteches.co.uk")
                   (upstream "jellyfin.spaniel-cordylus.ts.net:8096"))
                  ;; colibri and sillytavern retired along with the rest of
                  ;; nug's local-LLM experiments -- see comfyui.scm's module
                  ;; comment.
                  (caddy-reverse-proxy
                   (domain "comfyui.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:8188"))
                  ;; koboldcpp-service-type on comfyui.scm -- off by default
                  ;; (auto-start? #f), shares the VM's one RTX 4090 with
                  ;; ComfyUI, so this proxies to nothing whenever the model
                  ;; server itself isn't running (`herd start koboldcpp`).
                  (caddy-reverse-proxy
                   (domain "koboldcpp.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:5001"))
                  ;; ovms-rerank on comfyui.scm -- the bge-reranker-v2-m3-int8-ov
                  ;; reranker on port 8095, formerly tailnet-only.  Exposed now
                  ;; because an external LLM client (not fleet-internal) needs
                  ;; TLS-terminated reranking; POST /v3/rerank, COHERE-shaped
                  ;; API.  No TLS backend on the proxy side: the connection
                  ;; between caddy and comfyui is already encrypted over the
                  ;; tailnet, and ovms-rerank speaks plain HTTP.
                  (caddy-reverse-proxy
                   (domain "rerank.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:8095"))
                  ;; llama-server-service-type on comfyui.scm — the fleet's
                  ;; LLM endpoint.  Auto-starts and binds 0.0.0.0:8093, so
                  ;; this proxy reaches Qwen4-35B-A3B Q4_K_M (with its
                  ;; mmproj vision tower) on the Arc B70 (the same VM as
                  ;; ComfyUI/koboldcpp).
                  ;;
                  ;; The DOMAIN AND PORT ARE THE ONLY STABLE PARTS OF THIS
                  ;; ROUTE.  Behind 8093 the backend has moved several times:
                  ;; the hand-written openvino-server.py shim serving
                  ;; LFM2.5-24B-A2B int8, then Intel's OpenVINO Model Server
                  ;; on the same model, then (2026-11-26) OVMS on Qwen3.6,
                  ;; then (2026-12-07) llama.cpp serving
                  ;; Qwen4-35B-A3B-abliterated-UD-Q4_K_M; the ovms-qwen36
                  ;; instance was removed entirely on 2026-12-09 and
                  ;; llama-server (already serving this model since
                  ;; 2026-12-08) became the permanent backend.
                  ;; Nothing here changed for any of those, which is the
                  ;; point of pinning the vhost to a port rather than to a
                  ;; service.  Clients pin the MODEL ID instead, in
                  ;; configs/pi/defaults/models.json, and that has to move
                  ;; with the service's `model-name'.
                  ;;
                  ;; This REPLACES the strata.ts.peteches.co.uk route that
                  ;; used to proxy to comfyui:8000.  Anything still dialling
                  ;; the old strata.ts name will fail DNS/502 rather than
                  ;; silently reach a dead engine — at the time of that
                  ;; switch it was rules-lawyer's llm-base-url
                  ;; (peteches/systems/agents.scm) and SillyTavern, both of
                  ;; which were already down with strata stopped.
                  ;;
                  ;; NOTE (superseded 2026-11-26, kept for the shape of the
                  ;; argument): the retired shim serialised every request on
                  ;; a threading.Lock and ran the whole generation before
                  ;; emitting one chunk, which made it a weak multi-agent
                  ;; backend — see (peteches home modules pi).  OVMS runs a
                  ;; Continuous Batching servable instead and streams for
                  ;; real, so that objection no longer applies to this
                  ;; route.
                  (caddy-reverse-proxy
                   (domain "llm.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:8093"))
                  ;; Second ovms-service-type instance on comfyui.scm — the
                  ;; embeddings endpoint: OpenVINO/Qwen3-Embedding-0.6B-int8-ov
                  ;; served under OVMS's `--task embeddings' at
                  ;; /v3/embeddings, client-visible model id "embeddings".
                  ;; Same always-on Arc Pro B70 tenant as llm.ts above (both
                  ;; auto-start? #t), different port; measured combined VRAM
                  ;; 18.54 of 31.9 GiB.  NV-Embed-v2 was the original target
                  ;; and is architecturally unservable by OVMS — see that
                  ;; block in comfyui.scm before proposing it again.
                  (caddy-reverse-proxy
                   (domain "embeddings.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:8094"))
                  ;; alltalk-service-type on comfyui.scm — auto-starts at
                  ;; boot, shares the RTX 4090 with ComfyUI (XTTS v2,
                  ;; ~2-4GB resident vs koboldcpp's 20.47GB).  Two vhosts:
                  ;;   :7851 (alltalk)     — the TTS API.  SillyTavern's native
                  ;;                       AllTalk provider calls this
                  ;;                       directly (single-origin: POSTs
                  ;;                       <this>/api/tts-generate, fetches
                  ;;                       <this>/audio/<f>.wav back).
                  ;;   :7852 (alltalk-ui)  — the Gradio management UI (voice
                  ;;                       library, engine settings, test
                  ;;                       generation).
                  ;; The UI can be proxied over https because the alltalk
                  ;; service patches script.py to build every API/audio URL
                  ;; from ALLTALK_API_URL=https://alltalk.ts.peteches.co.uk
                  ;; (see (peteches services alltalk)'s api-public-url) rather
                  ;; than AllTalk's default http://<browser-Host-header>:7851.
                  ;; Without that patch the proxied UI would POST to
                  ;; <proxy-host>:7851 (routes nowhere -> 3-minute retry hang)
                  ;; and mix http audio into an https page.  The UI's own
                  ;; gradio event queue is same-origin (alltalk-ui -> :7852);
                  ;; only the API/audio URLs cross to the alltalk vhost, which
                  ;; the API's CORS allow_origins=[*] permits.
                  (caddy-reverse-proxy
                   (domain "alltalk.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:7851"))
                  (caddy-reverse-proxy
                   (domain "alltalk-ui.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:7852"))
                  ;; transcriber-service-type on comfyui.scm — WhisperX
                  ;; (transcription + speaker diarization) on the 4090,
                  ;; lazy-loaded so it only holds VRAM during a request.
                  ;; Single-origin FastAPI app (upload UI + POST /transcribe
                  ;; + /health on :8787), so plain reverse-proxying works
                  ;; with no AllTalk-style URL-rewriting concerns.
                  (caddy-reverse-proxy
                   (domain "transcribe.ts.peteches.co.uk")
                   (upstream "comfyui.spaniel-cordylus.ts.net:8787"))
                  (caddy-reverse-proxy
                   (domain "sillytavern.ts.peteches.co.uk")
                   (upstream "agents.spaniel-cordylus.ts.net:8001"))
                  (caddy-reverse-proxy
                   (domain "pihole.ts.peteches.co.uk")
                   (upstream "pihole.spaniel-cordylus.ts.net:80/admin"))
                  (caddy-reverse-proxy
                   (domain "prowlarr.ts.peteches.co.uk")
                   (upstream "prowlarr.spaniel-cordylus.ts.net:9696"))
                  (caddy-reverse-proxy
                   (domain "seerr.ts.peteches.co.uk")
                   (upstream "jellyfin.spaniel-cordylus.ts.net:5055"))
                  (caddy-reverse-proxy
                   (domain "sonarr.ts.peteches.co.uk")
                   (upstream "arr.spaniel-cordylus.ts.net:8989"))
                  (caddy-reverse-proxy
                   (domain "radarr.ts.peteches.co.uk")
                   (upstream "arr.spaniel-cordylus.ts.net:7878"))
                  (caddy-reverse-proxy
                   (domain "lidarr.ts.peteches.co.uk")
                   (upstream "arr.spaniel-cordylus.ts.net:8686"))
                  (caddy-reverse-proxy
                   (domain "nzbget.ts.peteches.co.uk")
                   (upstream "downloads.spaniel-cordylus.ts.net:6789"))
                  (caddy-reverse-proxy
                   (domain "concourse.ts.peteches.co.uk")
                   (upstream "concourse-web01.spaniel-cordylus.ts.net:8080"))
		  (caddy-reverse-proxy
		   (domain "minio.ts.peteches.co.uk")
		   (upstream "petechesnas.spaniel-cordylus.ts.net:9000"))
		  (caddy-reverse-proxy
		   (domain "minio-console.ts.peteches.co.uk")
		   (upstream "petechesnas.spaniel-cordylus.ts.net:9001"))
		  (caddy-reverse-proxy
		   (domain "immich.ts.peteches.co.uk")
		   (upstream "petechesnas.spaniel-cordylus.ts.net:2283"))
		  (caddy-reverse-proxy
		   (domain "vault.ts.peteches.co.uk")
		   (upstream "vault.spaniel-cordylus.ts.net:8200"))
		  (caddy-reverse-proxy
		   (domain "nas.ts.peteches.co.uk")
		   (upstream "petechesnas.spaniel-cordylus.ts.net:5001")
		   (tls-backend? #t)
		   (tls-insecure-skip-verify? #t))
			  (caddy-reverse-proxy
			   (domain "registry.ts.peteches.co.uk")
			   (upstream "petechesnas.spaniel-cordylus.ts.net:5050"))
		  (caddy-reverse-proxy
		   (domain "outline.ts.peteches.co.uk")
		   (upstream "critical-grind-outline.spaniel-cordylus.ts.net:3000"))
		  (caddy-reverse-proxy
		   (domain "plane.ts.peteches.co.uk")
		   (upstream "plane.spaniel-cordylus.ts.net:80"))
		  (caddy-reverse-proxy
		   (domain "battlefronts.ts.peteches.co.uk")
		   (upstream "critical-grind-campaign.spaniel-cordylus.ts.net:8080"))
		  ;; Static file publish point on the agents box -- nginx serves
		  ;; /srv/artifacts with a directory listing (see agents.scm), and
		  ;; this vhost makes it reachable as
		  ;; artifacts.ts.peteches.co.uk.  The deSEC CNAME for this vhost
		  ;; must exist before caddy can serve it: caddy-ensure-cnames may
		  ;; create it on this deploy, but if it is missing, add it by hand
		  ;; via the deSEC API (caddy-new-vhost skill, pitfall 1).
		  (caddy-reverse-proxy
		   (domain "artifacts.ts.peteches.co.uk")
		   (upstream "agents.spaniel-cordylus.ts.net:8080"))))))      (service alloy-service-type
               (alloy-configuration
                (hostname "caddy.peteches.co.uk")
                (log-files (list (cons "/var/log/messages" "syslog")
                                 (cons "/var/log/prometheus-node-exporter.log" "node-exporter")
                                 (cons "/var/log/ntpd.log" "ntpd")
                                 (cons "/var/log/alloy.log" "alloy")
                                 (cons "/var/log/tailscaled-*.log" "tailscale")
                                 (cons "/var/log/caddy.log" "caddy"))))))))))

caddy-os
