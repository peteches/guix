;; jellyfin.scm — Jellyfin media server on a Proxmox QEMU/KVM VM.
;; Serves media over HTTP (port 8096) via Tailscale.
;; EFI bootloader, virtio root on vda2 with ESP on vda1, static networking.

(define-module (peteches systems jellyfin)
  #:use-module (guix gexp)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu services)
  #:use-module (gnu system)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system keyboard)
  #:use-module (peteches systems vm-base)
  #:use-module (peteches services alloy)
  #:use-module (peteches services jellyfin)
  #:use-module (peteches services media-normalise)
  #:use-module (peteches services restic)
  #:use-module (peteches services seerr)
  #:use-module (peteches services tailscale)
  #:use-module (sops secrets)
  #:export (jellyfin-os))

(define-public jellyfin-os
  (operating-system
   (inherit
    (make-vm-os
     #:host-name "jellyfin.peteches.co.uk"
     #:ipv4-address "192.168.51.192/23"
     #:ipv6-address "2a10:d582:ef59::104/64"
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
        (type "ext4"))
      (file-system
        (device "//nas.peteches.co.uk/media")
        (mount-point "/media")
        (type "cifs")
        (mount? #t)
        (check? #f)
        (mount-may-fail? #f)
        (create-mount-point? #t)
        (shepherd-requirements '(sops-secrets networking))
        (options "credentials=/run/secrets/media-smb-credentials,file_mode=0664,dir_mode=0775,vers=3.1.1,cache=loose,actimeo=1800,rsize=1048576,wsize=65536,serverino,iocharset=utf8,noperm,nobrl")))
     #:restic-config
     (restic-vm-backup-configuration
      (vm-name "jellyfin")
      (synology-host "nas.peteches.co.uk")
      (backup-paths '("/var/lib/jellyfin" "/var/lib/seerr"))
      (password-file "/run/secrets/restic-password")
      (ssh-key-file "/run/secrets/restic-ssh-key"))
     #:sops-secrets
     (list
      (sops-secret
       (key '("password"))
       (file (local-file "../../secrets/hosts/jellyfin/restic.yaml"))
       (path "/run/secrets/restic-password"))
      (sops-secret
       (key '("ssh-key"))
       (file (local-file "../../secrets/hosts/jellyfin/restic.yaml"))
       (path "/run/secrets/restic-ssh-key")
       (permissions #o400))
      (sops-secret
       (key '("credentials"))
       (file (local-file "../../secrets/groups/media/smb.yaml"))
       (path "/run/secrets/media-smb-credentials")
       (permissions #o400))
      (sops-secret
       (key '("ssh-private-key"))
       (file (local-file "../../secrets/hosts/jellyfin/guix-build.yaml"))
       (path "/run/secrets/guix-offload-key")
       (permissions #o400))
      ;; Arr API keys for the nightly media normaliser.  The arr apps themselves
      ;; read theirs on the arr VM; these are jellyfin's copies, used only to call
      ;; the APIs (find the item that owns a folder, ask it to rescan, register and
      ;; remove files).  Age-only recipients (no pgp), so only this VM can decrypt them.
      ;;
      ;; NOTE: no (path ...) here, and it must stay that way.  sops-guix already
      ;; writes each secret to <secrets-dir>/<key-name>, i.e. exactly
      ;; /run/secrets/radarr-api-key and /run/secrets/sonarr-api-key -- which is
      ;; where media-normalise reads them from (its defaults).  Setting (path ...) to
      ;; that same location makes the activation symlink a file onto itself, which
      ;; dies with `In procedure symlink: File exists' (sops/build/activation.scm).
      ;; That failed service drags down the whole sops-secrets aggregate, and
      ;; file-system-/media declares (shepherd-requirements '(sops-secrets networking)),
      ;; so the NAS CIFS share never mounted at boot: /media came up empty, Jellyfin
      ;; could not find a single file, and every transcode died with
      ;; `FFmpeg exited with code 254'.  Seen on the 2026-12-25 reboot.
      (sops-secret
       (key '("radarr-api-key"))
       (file (local-file "../../secrets/hosts/jellyfin/arr-api-keys.yaml"))
       (permissions #o400))
      (sops-secret
       (key '("sonarr-api-key"))
       (file (local-file "../../secrets/hosts/jellyfin/arr-api-keys.yaml"))
       (permissions #o400)))
     #:with-nvidia? #t
     ;; RTX 2060 (Turing) is well clear of the 590+ pre-Turing GPU cutoff
     ;; that bit dagon's Pascal-based GTX 1060 — see (peteches systems
     ;; vm-base)'s nvidia-packages-for-version.
     #:nvidia-driver-version '595
     #:extra-services
     (list
      (service tailscale-service-type
               (list (tailscale-instance-configuration
                      (name "peteches"))))
      (service seerr-service-type
	       (seerr-configuration))
      (service jellyfin-service-type
               (jellyfin-configuration
                (hardware-accel 'nvenc)))
      ;; Nightly offline re-encode + Radarr/Sonarr re-import so clients
      ;; direct-play instead of transcoding on the fly.  Runs as root, which is
      ;; what writing to the /media CIFS share requires (the mount maps everything
      ;; to uid=0); the API keys come from the sops secrets added above.
      ;; TEMPORARY: the nightly is parked while the apply path is piloted by hand
      ;; on operator-selected titles.  "0 0 1 1 *" fires once a year and the next
      ;; occurrence (2027-01-01) is well past the pilot, so nothing unattended runs
      ;; in between.  RESTORE the default schedule ("17 4 * * *") — i.e. drop this
      ;; override — once the pilot reports back.
      (service media-normalise-service-type
               ;; Live nightly again since the run bounds itself: MAX_VIDEO_GIB in the generated
               ;; config caps one invocation at a fixed amount of source video, biggest items first,
               ;; and the rest is picked up by later runs (self-balancing resume — no cursor).  The
               ;; one-shot below stays stopped-on-boot exactly as before.
               (media-normalise-configuration
                (schedule "17 4 * * *")))
      (service alloy-service-type
               (alloy-configuration
                (hostname "jellyfin.peteches.co.uk")
                (log-files (list (cons "/var/log/messages" "syslog")
                                 (cons "/var/log/prometheus-node-exporter.log" "node-exporter")
                                 (cons "/var/log/ntpd.log" "ntpd")
                                 (cons "/var/log/alloy.log" "alloy")
                                 (cons "/var/log/tailscaled-*.log" "tailscale")
                                 (cons "/var/log/jellyfin/startup.log" "jellyfin")
				 (cons "/var/log/seerr.log" "seerr"))))))))))

jellyfin-os
