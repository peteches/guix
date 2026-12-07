;; vm-base.scm — stripped-down base OS for Proxmox QEMU/KVM virtual machines.
;; No desktop services, no display manager, no libvirt, no GPU drivers.
;; Intended to be composed via make-vm-os, analogous to make-base-os in
;; (peteches systems base), which serves the desktop/laptop machines.
;;
;; Every VM system config in peteches/systems/ is a thin wrapper around
;; make-vm-os.  The house style is:
;;
;;   (define-public <name>-os
;;     (operating-system (inherit (make-vm-os …))))
;;   <name>-os          ; ← bare final expression, see below
;;
;; The trailing bare `<name>-os' matters: `guix system build FILE' evaluates
;; the file and uses its last value, while `guix deploy' imports the module
;; and reads the exported variable.  Omit it and `guix system build' fails.
;;
;; make-vm-os keyword arguments
;; ----------------------------
;;   #:host-name          (required) FQDN, e.g. "loki.peteches.co.uk".
;;   #:bootloader         (required) always grub-efi-removable-bootloader here.
;;   #:file-systems       (required) machine-specific mounts; %base-file-systems
;;                        is appended internally, so list only your own.
;;   #:mapped-devices     LUKS/LVM mappings.  Unused by the VMs.
;;   #:kernel             defaults to linux-libre.  Note: linux-libre has no
;;                        overlayfs/FUSE here, which is why the Podman hosts
;;                        (plane) pin the vfs storage driver.
;;   #:firmware           defaults to '() — VMs need no blobs.
;;   #:users-extra        extra user-accounts appended to %vm-peteches-user.
;;   #:extra-services     the main composition point.
;;   #:extra-packages     prepended to %vm-base-packages.
;;   #:ipv4-address       CIDR string, e.g. "192.168.51.190/23".  When set,
;;                        static-networking-service-type is used; when #f the
;;                        VM falls back to dhcpcd (only bootstrap.scm does).
;;   #:ipv6-address       CIDR string; only added when ipv4-address is also set.
;;   #:nameservers        defaults to %vm-nameservers (the pihole VM).
;;   #:restic-config      a restic-vm-backup-configuration, or #f for no backups.
;;   #:sops-secrets       list of sops-secret records decrypted at boot into
;;                        /run/secrets/ using the VM's own age key (baked into
;;                        the image at /etc/age/keys.txt by CI; see note below).
;;   #:with-nonguix?      register the nonguix substitute server.
;;   #:with-nug-offload?  DEFAULT #t — adds guix-build (nug's build-offload
;;                        successor) as a build machine.  This
;;                        requires a private key at /run/secrets/guix-offload-key,
;;                        so a VM enabling it must also declare a sops-secret
;;                        writing that path (conventionally from
;;                        secrets/hosts/<name>/guix-build.yaml), AND its
;;                        guix-offload public key must be listed in
;;                        peteches/systems/guix-build.scm's authorized_keys
;;                        service.
;;   #:with-nvidia?       nonguix NVIDIA driver + CUDA (jellyfin, for NVENC).
;;                        The nvidia firmware is routed through the OS
;;                        #:firmware field (shared directory-union with the
;;                        Intel GPU firmware), not the service's own
;;                        activation — see the #:firmware note below.
;;   #:with-intel-gpu?    adds (peteches packages intel-gpu-firmware)'s ~13MiB
;;                        i915/+xe/ subset to #:firmware, for a passed-through
;;                        Intel Arc card driven by `xe'.  Also installs
;;                        `igt-gpu-tools' for monitoring: `intel_gpu_top' does
;;                        not support `xe' driver devices, so use the same
;;                        package's `gputop' for the Arc card.  REQUIRES a
;;                        non-deblobbed kernel: linux-libre strips the firmware
;;                        filenames out of the in-tree xe/i915 drivers, so the
;;                        blobs can never be requested and the probe fails with
;;                        -ENOENT.  Pass #:kernel (nongnu packages linux)'s
;;                        `linux' alongside it — this is enforced below, not
;;                        left to chance.  NVIDIA needs no such switch because
;;                        nvidia.ko is out-of-tree and keeps its own strings.
;;                        Switching the kernel does NOT break #:with-nvidia?:
;;                        Guix rebuilds every kernel-loadable-modules entry
;;                        against the OS's actual kernel via package-for-kernel
;;                        (gnu/services.scm), so nvidia-module is recompiled for
;;                        whichever kernel is selected.  dagon is the existing
;;                        proof of nonfree-kernel + NVIDIA.
;;   #:with-swap?         DEFAULT #t — a /swapfile on the root filesystem,
;;                        created (fallocate + mkswap) by a one-shot
;;                        activation service the first time it's missing.
;;                        Sized to match the VM's total RAM, read from
;;                        /proc/meminfo AT ACTIVATION TIME (not from any
;;                        number in this repo) -- so it tracks whatever
;;                        Terraform actually gave the VM with no separate
;;                        value to keep in sync. Pass #:swap-size-mb to
;;                        override with a fixed size instead.
;;                        A VM memory resize does NOT resize an existing
;;                        file -- delete /swapfile and reconfigure to pick
;;                        up the new size.
;;   #:swap-size-mb       DEFAULT #f (match RAM, see #:with-swap? above).
;;   #:with-generation-gc? DEFAULT #t — a weekly local mcron job (see
;;                        scripts/generation-gc, packaged as
;;                        (peteches packages generation-gc)) that deletes
;;                        all but the most recent #:generation-gc-keep
;;                        system generations and runs `guix gc`. Written
;;                        after diagnosing jellyfin's dead guix-daemon:
;;                        unchecked generations accumulate forever and
;;                        eventually exhaust the filesystem's inode table,
;;                        which then blocks every guix operation -- including
;;                        the cleanup that would fix it. Runs entirely
;;                        locally as root; no SSH, no automation key, no
;;                        fleet-wide coordination needed.
;;   #:generation-gc-keep DEFAULT 4 — generations to retain (see above).
;;   #:generation-gc-schedule DEFAULT "23 3 * * 0" (Sundays 03:23,
;;                        deliberately off :00/:30) — vixie-cron string
;;                        passed straight to mcron's `job`.
;;
;; Baseline every VM gets: openssh (key-only, dagon + nyarlothotep enrolled),
;; ntpd, qemu-guest-agent, nftables firewall (%vm-base-firewall: ssh + 9100
;; + icmp only), cifs-client, prometheus-node-exporter, and
;; %authorize-coordinator-key (trusts the deploy coordinators -- dagon,
;; nyarlothotep, agents -- to push store items, and registers guix-build's
;; guix-publish as a substitute server).
;;
;; The age key sops uses to decrypt #:sops-secrets is baked into each VM's
;; image by the CI build-vm-image pipeline (debugfs-written to
;; /etc/age/keys.txt), so the base no longer runs sops-key-generator to make
;; one on first boot -- doing so would fail, since age-keygen refuses to
;; overwrite the injected key.  The two non-pipeline paths that build
;; UN-injected images still add that service themselves: bootstrap.scm (the
;; legacy Proxmox template) and nyarlothotep.scm (a bare-metal desktop).
;;
;; Opening a port means extending firewall-service-type from #:extra-services;
;; see git.scm or rustdesk.scm for the `simple-service' pattern.
;;
;; See AGENTS.md "Adding a New VM" for the other files that must be updated
;; in the same change (pihole hosts, ssh config, machines.scm, monitored-hosts,
;; terraform, age-keys).

(define-module (peteches systems vm-base)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (gnu system)
  #:use-module (gnu system accounts)
  #:use-module (gnu system shadow)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system keyboard)
  #:use-module (gnu system nss)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services networking)
  #:use-module (gnu services ssh)
  #:use-module (gnu services monitoring)
  #:use-module (gnu services virtualization)
  #:use-module (gnu services mcron)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages linux)
  #:use-module (peteches systems common)
  #:use-module (peteches services firewall)
  #:use-module (peteches services restic)
  #:use-module (peteches services cifs)
  #:use-module (peteches services nvidia)
  #:use-module (peteches packages generation-gc)
  #:use-module (peteches packages intel-gpu-firmware)
  #:use-module (sops secrets)
  #:use-module (sops services sops)
  #:use-module (gnu services linux)
  #:use-module (nongnu services nvidia)
  #:use-module (nongnu packages nvidia)
  #:use-module (guix-science-nonfree packages cuda-modules)
  #:export (make-vm-os
            %vm-peteches-user
            %vm-peteches-authorized-keys))

;; Console-login user for the VMs.  `password' is a pre-hashed crypt(3)
;; string, needed because these are headless clones with no interactive
;; install step — it exists for Proxmox console recovery only.  Day-to-day
;; access is SSH key-only (see the openssh-configuration below), and this
;; user gets passwordless sudo via the sudoers-file set in make-vm-os.
(define %vm-peteches-user
  (user-account
   (name "peteches")
   (comment "Pete McCabe")
   (group "users")
   (home-directory "/home/peteches")
   (supplementary-groups '("wheel" "netdev"))
   (password "$6$yk5pnJr/ECPPOvGv$/HoWZNE7fWDslHHIVHAcaxk0AyhnthoHGhs3RrXaXqvVL8W5UI9OUVHndx4RfSqnWnnPw/.q2KhkfrPRKkw.11")))

;; The admin SSH keys enrolled on every VM: dagon + nyarlothotep.  Kept as a
;; named, exported list so other system configs can grant the same access to
;; an additional login user (see peteches/systems/claude-workstation.scm,
;; which authorizes these for the criticalgrind account too).
(define %vm-peteches-authorized-keys
  (list (plain-file "peteches-dagon.pub"
                    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIA7QX7Gu1WDytg5nrrtlutXMJ+f3hh9+UtXx+nzEtGbw peteches@dagon\n")
        (plain-file "peteches-nyarlothotep.pub"
                    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIM28x2V8tgwfzjyhapMayamDFwviOTHfU4W9BMnmc70w peteches@nyarlothotep.peteches.co.uk\n")))

(define (nonguix-substitute-service)
  (simple-service 'add-nonguix-substitutes
                  guix-service-type
                  (guix-extension
                   (substitute-urls
                    (append (list "https://substitutes.nonguix.org")
                            %default-substitute-urls))
                   (authorized-keys
                    (append (list (plain-file "non-guix.pub"
                                             "(public-key (ecc (curve Ed25519) (q #C1FD53E5D4CE971933EC50C9F307AE2171A2D3B52C804642A7A35F84F3A4EA98#)))"))
                            %default-authorized-guix-keys)))))

;; nscd-cache-database is not exported by (gnu services base) in current Guix.
;; @@ reaches into the module's private bindings; it is the only way to read
;; the field off the stock %nscd-default-caches records.  If a Guix update
;; renames this binding, every VM build breaks here with an unbound-variable
;; error — that is the expected failure mode, not something subtler.
(define nscd-cache-database*
  (@@ (gnu services base) nscd-cache-database))

;; Drop nscd's `hosts' cache.  nscd caches NXDOMAIN and DNS answers past
;; their TTL, which makes pihole's custom-hosts edits (and Tailscale's
;; *.ts.net names) take unpredictable effect.  The other caches are kept.
(define (nscd-without-hosts-cache cfg)
  (nscd-configuration
   (inherit cfg)
   (caches (filter (lambda (cache)
                     (let ((db (nscd-cache-database* cache)))
                       (not (or (eq? db 'hosts)
                                (equal? db "hosts")))))
                   %nscd-default-caches))))

;; /swapfile lives on the root filesystem -- every VM's root is /dev/vda2
;; ext4 (see AGENTS.md), so this path is safe to hard-code across the fleet.
(define %vm-swap-file "/swapfile")

(define (swap-file-activation size-mb)
  "Return a gexp that creates and formats %VM-SWAP-FILE the first time it's
missing.  SIZE-MB, if a number, fixes the file size; if #f, the size
matches the VM's total RAM as reported by /proc/meminfo at activation
time.  A no-op on subsequent boots."
  #~(begin
      (use-modules (guix build utils) (ice-9 rdelim) (srfi srfi-13))
      (define (mem-total-mb)
        (call-with-input-file "/proc/meminfo"
          (lambda (port)
            (let loop ()
              (let ((line (read-line port)))
                (if (eof-object? line)
                    (error "swap-file-activation: MemTotal not found in /proc/meminfo")
                    (if (string-prefix? "MemTotal:" line)
                        (quotient
                         (string->number
                          (car (filter (lambda (s) (not (string-null? s)))
                                       (string-split
                                        (substring line (string-length "MemTotal:"))
                                        #\space))))
                         1024)
                        (loop))))))))
      (unless (file-exists? #$%vm-swap-file)
        (let ((mb (or #$size-mb (mem-total-mb))))
          (invoke #$(file-append util-linux "/bin/fallocate")
                  "-l" (string-append (number->string mb) "M")
                  #$%vm-swap-file)
          (chmod #$%vm-swap-file #o600)
          (invoke #$(file-append util-linux "/sbin/mkswap") #$%vm-swap-file)))))

(define %vm-interface   "eth0")
;; The LAN is a /23 (192.168.50.0/23), so the .50.x gateway and the .51.x
;; VM addresses are on the same subnet.  Every VM passes a /23 prefix in
;; #:ipv4-address for this reason — a /24 would make the gateway unreachable.
(define %vm-ipv4-gw    "192.168.50.1")
(define %vm-ipv6-gw    "2a10:d582:ef59::1")
;; DNS is the pihole VM (192.168.51.189).  Note the circularity: pihole
;; resolves through itself.  Deploys therefore address VMs by IP, never name.
(define %vm-nameservers '("192.168.51.189"))
(define %vm-base-packages (cons btop %base-packages))

;; Baseline input policy for every VM.  firewall-service-type's default
;; input policy is drop, so anything not listed here (or added by a VM's own
;; `simple-service … firewall-service-type' extension) is silently blocked.
;; A service that "starts fine but is unreachable" is almost always a
;; missing rule here or in the VM's own extension.
(define %vm-base-firewall
  (nftables-rules
   (input (list
           "iifname \"lo\" accept comment \"loopback\""
           "ct state { established, related } accept comment \"established/related\""
           "tcp dport 22 accept comment \"ssh\""
           "tcp dport 9100 accept comment \"prometheus node-exporter\""
           "ip protocol icmp accept comment \"icmpv4\""
           "ip6 nexthdr ipv6-icmp accept comment \"icmpv6\""))))

;; Public half of the peteches automation SSH keypair, decrypted on every
;; VM (unless #:with-automation-key? #f) into this path and consulted only
;; for the "peteches" user's login attempts -- see the Match block below.
;; The matching PRIVATE key lives ONLY on `agents' since 2026-11-05 -- see
;; the #:sops-secrets entry in peteches/systems/agents.scm -- so that box is
;; the one machine that can ssh into every other VM's peteches account with
;; one key, which is what makes it a deploy origin (%deploy-identity in
;; peteches/machines.scm resolves to that path on whatever box it is
;; evaluated on). claude-workstation held this key first and lost it with
;; the deploy role, when it became a pure WireGuard/SOCKS jump box; the
;; #:automation-key-extra-users argument is what used to make its retired
;; criticalgrind/ygo accounts accept the key as well.
(define %automation-authorized-key-path
  "/run/secrets/peteches-automation-ssh-key.pub")

(define %automation-authorized-key-secret
  (sops-secret
   (key '("public-key"))
   (file (local-file "../../secrets/shared/peteches-automation-ssh-pub.yaml"))
   (path %automation-authorized-key-path)
   (permissions #o444)))

;; NVIDIA driver branch selection, per make-vm-os's #:nvidia-driver-version.
;; Mirrors (peteches systems base)'s nvidia-packages-for-version — see that
;; module for why this needs to be a per-host choice at all (driver 590+
;; drops pre-Turing GPUs entirely; jellyfin's RTX 2060 and comfyui's RTX
;; 4090 are both well clear of that cutoff, so both can take '595).
(define (nvidia-packages-for-version version)
  (case version
    ((580) (list nvda nvidia-driver nvidia-firmware nvidia-module nvidia-modprobe))
    ((595) (list nvda-595 nvidia-driver-595 nvidia-firmware-595 nvidia-module-595 nvidia-modprobe-595))
    (else (error "make-vm-os: unsupported #:nvidia-driver-version" version))))

(define* (make-vm-os
          #:key host-name bootloader file-systems channels
          (mapped-devices '())
          (kernel linux-libre)
          (firmware '())
          (users-extra '())
          (extra-services '())
          (extra-packages '())
          (with-nonguix? #f)
          (ipv4-address #f)
          (ipv6-address #f)
          (restic-config #f)
          (nameservers %vm-nameservers)
          (sops-secrets '())
          (with-nug-offload? #t)
          (with-nvidia? #f)
          ;; '580 or '595 — see nvidia-packages-for-version above.
          (nvidia-driver-version '580)
          (with-intel-gpu? #f)
          (with-automation-key? #t)
          (automation-key-extra-users '())
          (with-swap? #t)
          (swap-size-mb #f)
          (with-generation-gc? #t)
          (generation-gc-keep 4)
          (generation-gc-schedule "23 3 * * 0"))
  ;; Enforce the #:with-intel-gpu? kernel requirement documented above.  This
  ;; is the part of the flag that earns its keep: without it the flag silently
  ;; installs 13MiB of firmware that a libre kernel is structurally incapable
  ;; of asking for, and the only symptom is the same opaque -ENOENT.
  (when (and with-intel-gpu?
             (string-contains (package-name kernel) "libre"))
    (error
     "make-vm-os: #:with-intel-gpu? needs a non-deblobbed kernel, got"
     (package-name kernel)
     "— pass #:kernel (nongnu packages linux)'s `linux' and #:with-nonguix? #t"))
  (let* ((nonguix-services (if with-nonguix? (list (nonguix-substitute-service)) '()))
         (swap-services
          (if with-swap?
              (list (simple-service 'swap-file
                                    activation-service-type
                                    (swap-file-activation swap-size-mb)))
              '()))
         (generation-gc-services
          (if with-generation-gc?
              (list (simple-service 'generation-gc
                                    mcron-service-type
                                    (list #~(job #$generation-gc-schedule
                                                 (lambda ()
                                                   (system* #$(file-append generation-gc
                                                                           "/bin/generation-gc")
                                                            "--keep"
                                                            #$(number->string generation-gc-keep)))))))
              '()))
         (restic-services
          (if restic-config
              (list (service restic-vm-backup-service-type restic-config))
              '()))
         (all-sops-secrets
          (if with-automation-key?
              (cons %automation-authorized-key-secret sops-secrets)
              sops-secrets))
         (sops-services
          (if (not (null? all-sops-secrets))
              (list (service sops-secrets-service-type
                             (sops-service-configuration
                              (age-key-file "/etc/age/keys.txt")
                              (secrets all-sops-secrets))))
              '()))
         (nvidia-pkgs (if with-nvidia?
                          (nvidia-packages-for-version nvidia-driver-version)
                          (list #f #f #f #f #f)))
         (nvda*            (first  nvidia-pkgs))
         (nvidia-driver*   (second nvidia-pkgs))
         (nvidia-firmware* (third  nvidia-pkgs))
         (nvidia-module*   (fourth nvidia-pkgs))
         (nvidia-modprobe* (fifth  nvidia-pkgs))
         (nvidia-packages
          (if with-nvidia?
              (list nvidia-firmware* nvidia-driver* cuda-nvcc)
              '()))
         (nvidia-services
          (if with-nvidia?
              (list
               ;; firmware is deliberately #f: the nvidia firmware reaches the
               ;; kernel through the OS #:firmware field below, in the same
               ;; directory-union as the Intel GPU firmware.  The service's
               ;; own firmware activation would otherwise clobber
               ;; /sys/module/firmware_class/parameters/path with the
               ;; nvidia-only directory — that sysfs parameter takes a single
               ;; directory and last write wins, so a second GPU's blobs
               ;; (e.g. xe/bmg_guc_70.bin for a passed-through Arc card) would
               ;; be invisible to the kernel and its driver would fail to bind.
               (service nvidia-vm-service-type
                        (nvidia-configuration
                         (driver nvda*)
                         (firmware #f)
                         (module nvidia-module*)
                         (modprobe nvidia-modprobe*)))
               (simple-service 'nvidia-runtime-state
                               activation-service-type
                               #~(begin
                                   (use-modules (guix build utils))
                                   (mkdir-p "/run/nvidia")))
               (simple-service 'custom-udev-rules udev-service-type
                               (list nvidia-driver*))
               (service kernel-module-loader-service-type
                        '("nvidia" "nvidia_uvm")))
              '()))
         (final-services
          (append
           %base-services
           (list
            (service openssh-service-type
                     (openssh-configuration
                      (authorized-keys
                       `(("peteches" ,@%vm-peteches-authorized-keys)))
                      ;; AuthorizedKeysFile with a literal (non-%u) path
                      ;; applies to EVERY user's login attempt, which would
                      ;; turn the automation key into a skeleton key for
                      ;; every local account -- the Match block scopes the
                      ;; extra file to just the intended usernames.
                      (extra-content
                       (if with-automation-key?
                           (string-append
                            "Match User "
                            (string-join
                             (cons "peteches" automation-key-extra-users) ",")
                            "\n  AuthorizedKeysFile .ssh/authorized_keys .ssh/authorized_keys2 /etc/ssh/authorized_keys.d/%u "
                            %automation-authorized-key-path
                            "\n")
                           ""))))
            (if ipv4-address
                (service static-networking-service-type
                         (list (static-networking
                                (addresses
                                 (append
                                  (list (network-address (device %vm-interface)
                                                         (value ipv4-address)))
                                  (if ipv6-address
                                      (list (network-address (device %vm-interface)
                                                             (value ipv6-address)))
                                      '())))
                                ;; Only the IPv4 default route is static. The IPv6
                                ;; default comes from the network's Router
                                ;; Advertisements (`default proto ra`). Adding a
                                ;; static IPv6 default here races the kernel's
                                ;; RA-installed default route — both land at metric
                                ;; 1024, so whichever loses the race gets netlink
                                ;; EEXIST (17), which kills the one-shot networking
                                ;; service and everything that Requires: networking
                                ;; (ssh, tailscale, node-exporter…). The static IPv6
                                ;; address is still assigned above.
                                (routes
                                 (list (network-route (destination "default")
                                                      (gateway %vm-ipv4-gw))))
                                (name-servers nameservers))))
                (service dhcpcd-service-type))
            (service ntp-service-type)
            (service qemu-guest-agent-service-type)
            (service firewall-service-type %vm-base-firewall)
            (service cifs-client-service-type)
            (service prometheus-node-exporter-service-type)
            %authorize-coordinator-key)
           nonguix-services
           restic-services
           sops-services
           nvidia-services
           swap-services
           generation-gc-services
           extra-services)))
    (operating-system
      (kernel kernel)
      (kernel-arguments (append (if with-nvidia?
                                    (list "modprobe.blacklist=nouveau")
                                    '())
                                %default-kernel-arguments))
      (kernel-loadable-modules (if with-nvidia?
                                   (list nvidia-module*)
                                   '()))
      ;; ALL GPU firmware goes through this field: the firmware service makes
      ;; one directory-union of everything listed here and issues a single
      ;; activate-firmware call pointing the kernel at it.  firmware_class.path
      ;; accepts a single directory, so every additional activate-firmware
      ;; caller (the nvidia service's own activation is therefore disabled
      ;; above) would leave the other firmware invisible to the kernel.
      (firmware (append firmware
                        (if with-nvidia?
                            (list nvidia-firmware*)
                            '())
                        (if with-intel-gpu?
                            (list intel-gpu-firmware)
                            '())))
      (locale "en_GB.utf8")
      (timezone "Europe/London")
      (keyboard-layout (keyboard-layout "us"))
      (host-name host-name)
      (sudoers-file (plain-file "sudoers"
                                (string-append
                                 "root ALL=(ALL) ALL\n"
                                 "%wheel ALL=(ALL) NOPASSWD: ALL\n"
                                 "#includedir /run/sudoers.d\n")))
      (users (append (list %vm-peteches-user)
                     %base-user-accounts
                     users-extra))
      (name-service-switch
       (name-service-switch
        (inherit %mdns-host-lookup-nss)
        (hosts (list %files %dns))))
      (packages (append extra-packages nvidia-packages
                        (if with-intel-gpu?
                            (list igt-gpu-tools)
                            '())
                        %vm-base-packages))
      (services
       (modify-services final-services
         (nscd-service-type cfg => (nscd-without-hosts-cache cfg))
         (guix-service-type cfg =>
           (guix-configuration
            (inherit cfg)
            (build-accounts 20)
            (build-machines (if with-nug-offload? (list %nug-build-machine) '()))))))
      (mapped-devices mapped-devices)
      (file-systems (append file-systems %base-file-systems))
      (swap-devices (if with-swap?
                        (list (swap-space (target %vm-swap-file)))
                        '()))
      (bootloader bootloader))))
