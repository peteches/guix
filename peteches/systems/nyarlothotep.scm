;; nyarlothotep.scm — nyarlothotep.peteches.co.uk, the laptop.
;;
;;   sudo guix system -L . reconfigure peteches/systems/nyarlothotep.scm
;;
;; Reconfigured locally, not deployed — desktops are absent from
;; (peteches machines) by design.  Built on make-base-os from
;; (peteches systems base); see that module for what each flag does.
;;
;; Host specifics:
;;   - AMD, so #:intel-cpu? #f — this drops intel-microcode and the
;;     intel_iommu kernel args, which dagon takes by default.
;;   - #:laptop? #t enables TLP (thermald is Intel-only and stays off).
;;   - LUKS container → LVM (guix-root + guix-swap).  `mapped-devices' is
;;     bound once and reused: the file-systems and swap-space records both
;;     need it in their `dependencies' so Shepherd unlocks before mounting.
;;   - Unlike dagon (which has no offload keypair yet, see dagon.scm's header)
;;     it runs the sops key generator + sops-secrets, giving it a
;;     guix-offload key so it can act as a deploy coordinator
;;     (both are trusted by %authorize-coordinator-key).
;;
;; The file evaluates to a bare `operating-system' record as its last
;; expression, which is what `guix system' consumes.

(define-module (peteches systems nyarlothotep)
  #:use-module (gnu)
  #:use-module (guix gexp)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services desktop)
  #:use-module (gnu packages base)           ; glibc-locales
  #:use-module (nongnu packages linux)
  #:use-module (peteches systems base)
  #:use-module (peteches services tailscale)
  #:use-module (peteches systems network-mounts)
  #:use-module (peteches services sops-key-generator)
  #:use-module (sops secrets)
  #:use-module (sops services sops))

(use-service-modules base linux cups desktop networking ssh xorg)

(define mapped-devices
      (list
      (mapped-device
        (source  (uuid "57aa62d0-75b0-4721-9715-84b04c85b575"))
        (target "cryptroot")
        (type luks-device-mapping))
      (mapped-device
       (source "guix")
       (targets (list "guix-swap" "guix-root"))
       (type lvm-device-mapping))))

(operating-system
  (inherit
   (make-base-os
    #:host-name "nyarlothotep"
    #:kernel linux
    #:firmware (list linux-firmware)
    #:bootloader
    (bootloader-configuration
      (bootloader grub-efi-bootloader)
      (targets '("/boot/efi"))
      (keyboard-layout (keyboard-layout "us")))

    ;; LUKS mapping (use the *container* UUID)
    #:mapped-devices
    mapped-devices

    ;; Filesystems (root via mapper; EFI unencrypted)
    #:file-systems
    (append
     (list
      (file-system
        (mount-point "/")
        (device "/dev/mapper/guix-root")
        (type "ext4")
	(dependencies mapped-devices))
      (file-system
       (mount-point "/boot/efi")
        (device (uuid "4763-DCEB" 'fat32))
        (type "vfat")
        (flags '())))
     (list scoreplay-cifs-mount))

    ;; Host-specific packages
    #:extra-packages (list glibc-locales)

    #:extra-services (list
     (service sops-key-generator-service-type)
     (service sops-secrets-service-type
              (sops-service-configuration
               (age-key-file "/etc/age/keys.txt")
               (secrets
                (list
                 (sops-secret
                  (key '("ssh-private-key"))
                  (file (local-file "../../secrets/hosts/nyarlothotep/guix-build.yaml"))
                  (path "/run/secrets/guix-offload-key")
                  (permissions #o400))
                 ;; Deepgram Nova-3 API key, consumed by the DMS Dictate plugin
                 ;; (configs/dms/plugins/dictate/dictate-stream.py reads
                 ;; /run/secrets/deepgram-api-key when DEEPGRAM_API_KEY is not in
                 ;; the shell's environment -- it is not: DMS is started from
                 ;; Hyprland with a bare session environment).  Mode 0400
                 ;; peteches-only, same as claude-workstation's copy; the file is
                 ;; shared with claude-workstation, see the
                 ;; secrets/shared/deepgram\.yaml$ creation rule in .sops.yaml.
                 (sops-secret
                  (key '("deepgram-api-key"))
                  ;; No (path ...): it names the very location sops already
                  ;; writes to (<secrets-dir>/<key-name>), so the activation
                  ;; would symlink the file onto itself and die with
                  ;; `In procedure symlink: File exists'.  See the note on the
                  ;; arr-api-key secrets in peteches/systems/jellyfin.scm.
                  (file (local-file "../../secrets/shared/deepgram.yaml"))
                  (user "peteches")
                  (group "users")
                  (permissions #o400)))))))

    ;; Flags
    #:laptop? #t
    #:intel-cpu? #f
    #:with-bluetooth? #t
    #:with-printing? #f
    #:with-nonguix? #t
    #:with-docker? #t
    #:with-nvidia? #f))
  (swap-devices
   (list (swap-space
	  (target "/dev/mapper/guix-swap")
	  (dependencies mapped-devices)))))
