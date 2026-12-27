;; comfyui.scm — ComfyUI on a Proxmox QEMU/KVM VM with RTX 4090 GPU passthrough.
;;
;; Deploying to this VM (measured 2026-12-10, generation 180):
;;   The box keeps a *plain copy* of this channel at ~/area_51/guix (no
;;   .git), so scheme changes arrive by tar-over-ssh from a machine that
;;   has the checkout; there is no git or node outside a guix container
;;   there at all.  ~/.config/guix/channels.scm on the box must be the
;;   *plain list* form (the repo's channels.scm is a define-module file,
;;   which `guix pull` cannot read: "define-module: unbound variable");
;;   its pins carry no introductions, so pull and reconfigure both want
;;   --disable-authentication / --allow-downgrades, and channel checkout
;;   needs a git binary spliced into PATH.  Reconfigure runs as
;;   `sudo env HOME=/home/peteches guix system reconfigure -L .'
;;   (activation writes /var/guix/profiles; root has no channels file of
;;   its own).  After a service-record change, `sudo herd restart
;;   comfyui` — shepherd otherwise sits on the old process.
;;
;; Successor to nug's desktop-hosted comfyui-service-type — nug itself is
;; being reinstalled as the Proxmox host (proxmox3) this VM runs on, so its
;; GPU-bound services had to move into VMs. This VM runs a single GPU
;; workload — ComfyUI -- with AllTalk TTS sharing the card. The koboldcpp
;; service was removed as it's no longer required; GPU memory is now all
;; available for ComfyUI.
;;
;; A third GPU workload joined on 2026-11-13: AllTalk TTS (XTTS v2, ~4GB
;; resident) auto-starts alongside ComfyUI on the 4090 -- small enough to
;; share. nug's
;; other GPU services (vllm-code-agent,
;; koboldcpp-rp, sillytavern, colibri) were retired -- the local-LLM
;; experiments didn't pan out -- and nginx/certbot were dropped entirely —
;; comfyui was already reachable with real TLS via the existing caddy VM's
;; `comfyui.ts.peteches.co.uk` reverse-proxy entry (see caddy.scm), which
;; only needs repointing at this VM's hostname.
;;
;; The comfyui-configuration below (custom nodes, CUDA/CMake environment
;; variables, the libstdc++ C99 shim) is copied verbatim from nug.scm's
;; hard-won working config — see git history there for the debugging behind
;; each comment. Only two things changed: the model store moved off
;; ColdStorage (nug's spinning-HDD array, kept intact as backup/personal
;; archive) onto /media/models, a dedicated ext4 volume carved from the new
;; `hot-storage` ZFS pool (nug's former HotStorage NVMe, reformatted after
;; its old colibri/vllm model data — dead weight once those services were
;; retired — was wiped).
;;
;; Bootstrap note: /dev/vdb (the hot-storage-backed volume) must be
;; provisioned and formatted (mkfs.ext4) on the Proxmox side, and the 624G
;; under nug's ColdStorage/models/comfyui copied onto it, BEFORE first boot
;; with this file-systems entry — the mount is (mount-may-fail? #f), so a
;; missing/unformatted disk blocks boot. ColdStorage's copy is left in place
;; afterward as a live backup, not deleted.
;;
;; Second data volume, /media/outputs (virtio2): generated images used to
;; accumulate under the state dir on the 150G root disk, which reached 100%
;; with ~31G of them. The root cause was that ComfyUI's output directory
;; defaults to <state-dir>/output, i.e. onto the same filesystem as the
;; store and the venv. This volume moves them off.
;;
;; The volume's layout is exactly two top-level directories, `outputs' and
;; `temp', and nothing else — see the output-directory/temp-directory comment
;; on the comfyui-configuration below for why temp moved with it. The
;; migration that created this layout (2026-12-27) put the ~31G of pre-existing
;; renders under outputs/ and left the mount root empty.
;;
;; Note that the mount ROOT is deliberately not chowned to the service user.
;; comfyui-instance-activation chowns the resolved output/input/temp/user
;; directories, and chown does not recurse, so nothing now claims /media/outputs
;; itself: a fresh boot leaves it root:root 0755. comfyui can still traverse it
;; (0755 is world r-x), which is all it needs, and a stray write at the root is
;; DENIED rather than silently accepted — the louder of the two signals, and the
;; reason to keep the root empty rather than merely tidy. Do not "fix" a
;; root:root mount root by chowning it; that trades a visible failure for a
;; mystery file. (An intermediate generation did chown it, so a box upgraded
;; through that generation carries comfyui:comfyui there — see the note in
;; docs/fleet-deployment.org about checking mounts after a deploy that adds
;; one.)
;;
;; Encryption for this volume is deliberately HOST-side, not guest-side:
;; proxmox3's nvme0n1 is LUKS2-encrypted and carries the `warm-storage'
;; ZFS pool, whose zvol vm-120-disk-1 is attached to this VM as virtio2.
;; The guest therefore only ever sees an ordinary virtio block device, so
;; there are no #:mapped-devices and no LUKS keyfile here — unlike the
;; desktops, whose roots are LUKS and do need both. Provisioning order on
;; the Proxmox side is: LUKS2 the disk, open it via crypttab, create the
;; ZFS pool on /dev/mapper/warmstorage, create the zvol, attach as virtio2,
;; then mkfs.ext4 -L comfyui-outputs inside the guest before first boot
;; with this entry.
;;
;; GPU passthrough is configured on the Proxmox side (qm/terraform), not here
;; — this file only supplies what the *guest* needs to use the cards once
;; Proxmox hands them over.  Two GPUs are passed through to VM 120:
;;
;;   hostpci0  01:00  NVIDIA RTX 4090  — driven by the nonguix NVIDIA stack
;;                                      (#:with-nvidia? below).  Shared by
;;                                      ComfyUI and AllTalk TTS.
;;   hostpci1  09:00  Intel Arc B70    — Battlemage [8086:e223], driven by the
;;                                      in-tree `xe' driver (#:with-intel-gpu?).
;;
;; Both declared in infra/terraform/main.tf's `comfyui' module; hostpci1 was
;; specced there but never actually applied to Proxmox until 2026-10-27.
;;
;; The B70 is the reason this VM runs the NONFREE kernel (see #:kernel below).
;; linux-libre deblobs firmware filenames out of in-tree drivers, so its xe.ko
;; declares zero MODULE_FIRMWARE entries and GuC loading fails with -ENOENT —
;; the card enumerates over PCI but never binds, leaving no /dev/dri node.
;; nonguix's `linux' retains them (41 firmware entries in xe.ko at 7.1.8).
;; This does not disturb the 4090: nvidia.ko is out-of-tree and Guix rebuilds
;; it against whichever kernel the OS selects (package-for-kernel in
;; gnu/services.scm), which is the same combination dagon already runs.

(define-module (peteches systems comfyui)
  #:use-module (guix gexp)
  #:use-module (gnu bootloader)
  #:use-module (gnu bootloader grub)
  #:use-module (gnu services)
  #:use-module (gnu system)
  #:use-module (gnu system file-systems)
  #:use-module (gnu system keyboard)
  ;; Canonical home of `uv' at the pinned guix commit (b13c7c0) is
  ;; (gnu packages build-tools); (gnu packages rust-apps) only carries a
  ;; deprecated alias for it, and importing from there makes every expansion
  ;; site emit `'uv' is deprecated, use '(@ (gnu packages build-tools) uv)'
  ;; instead' under a forced compile-file.  Verified at c947335: `(gnu
  ;; packages build-tools)' resolves and carries uv 0.10.12
  ;; (gnu/packages/build-tools.scm:1840), so this is the canonical import the
  ;; deprecation message itself names.
  ;; The load failure seen here historically was not the import but a drifted
  ;; local guix (64d4de2, where the package itself moved to
  ;; rust-apps) -- fixed by `guix pull --channels channels.scm`, which
  ;; also brought the sops/guix-science/nonguix channels this file needs.
  ;; Use the profile guix, not the system one: PATH here resolves to
  ;; /run/current-system/profile/bin/guix, still at the off-pin commit.
  #:use-module ((gnu packages build-tools) #:select (uv))
  #:use-module ((gnu packages commencement) #:select (gcc-toolchain-14))
  #:use-module ((gnu packages linux) #:select (linux-libre-headers))
  ;; Nonfree kernel — required by #:with-intel-gpu?, see the header note.
  ;; Uses the nonguix channel default `linux' (the latest nonfree kernel). Its
  ;; in-tree `xe' driver retains the firmware entries the B70 needs AND
  ;; enumerates the Arc Pro B70 (0x8086:0xe223, Battlemage): the xe driver
  ;; binds the card and presents a /dev/dri render node. Do NOT pin this to an
  ;; older kernel (e.g. linux-6.12) — the 6.12 xe driver's device table does
  ;; not include 0xe223, so the B70 is detected over PCI but never bound, and
  ;; no render node appears (verified on 6.12.103: xe loads, card unbound).
  #:use-module ((nongnu packages linux) #:select (linux))
  #:use-module ((gnu packages glib) #:select (glib))
  #:use-module (peteches systems vm-base)
  #:use-module (peteches services alloy)
  #:use-module (peteches services alltalk)
  #:use-module (peteches services comfyui)
  #:use-module (peteches services llama-server)
  #:use-module (peteches services ovms)
  #:use-module (peteches services restic)
  #:use-module (peteches services transcriber)
  #:use-module (peteches services tailscale)
  ;; KEEP, even though the strata service is retired: this module is where
  ;; the Intel Arc packages in #:extra-packages are actually defined
  ;; (intel-igc-core, intel-igc-opencl, libigdgmm, intel-level-zero-gpu,
  ;; intel-opencl-icd), and those are OVMS's deps, not strata's.  Dropping
  ;; this import fails the build with "intel-level-zero-gpu: unbound
  ;; variable".  If the module is ever renamed, move those five packages
  ;; somewhere neutral (e.g. (peteches packages intel-gpu)) rather than
  ;; leaving them under a retired engine's name.
  #:use-module (peteches packages strata)
  #:use-module (gnu packages base)         ; glibc (for the /lib64 symlink)
  #:use-module (gnu packages gcc)          ; gcc `lib' output (libstdc++/libgcc_s)
  #:use-module (gnu packages oneapi)       ; level-zero (libze_loader.so.1)
  #:use-module (gnu packages opencl)       ; opencl-icd-loader (libOpenCL.so.1)
  #:use-module (gnu packages compression)  ; zstd (libzstd.so.1, an IGC dep)
  #:use-module (sops secrets)
  #:use-module (guix-science-nonfree packages cuda)   ; cuda-13
  #:export (comfyui-os))

(define %comfyui-model-paths
  (plain-file "extra_model_paths.yaml"
              "comfyui:
    base_path: /media/models/comfyui

    checkpoints: checkpoints/
    clip: clip/
    clip_vision: clip_vision/
    configs: configs/
    controlnet: controlnet/
    diffusion_models: diffusion_models/
    embeddings: embeddings/
    hypernetworks: hypernetworks/
    loras: loras/
    text_encoders: text_encoders/
    upscale_models: upscale_models/
    vae: vae/
    unet: unet/
    ipadapter: ipadapter/
    style_models: style_models/
    photomaker: photomaker/
    gligen: gligen/
    vae_approx: vae_approx/
    insightface: insightface/
    facerestore_models: facerestore_models/
    facedetection: facedetection/
    reactor: reactor/
    sams: sams/
    ultralytics: ultralytics/
    audio_encoders: audio_encoders/
    diffusers: diffusers/
    LLavacheckpoints: LLavacheckpoints/
    TTS: TTS/
"))

(define-public comfyui-os
  (operating-system
   (inherit
    (make-vm-os
     #:host-name "comfyui.peteches.co.uk"
     #:ipv4-address "192.168.51.206/23"
     #:ipv6-address "2a10:d582:ef59::112/64"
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
      ;; hot-storage-backed model volume — see the bootstrap note above.
      (file-system
        (mount-point "/media/models")
        (device "/dev/vdb")
        (type "ext4")
        (create-mount-point? #t)
        (mount-may-fail? #f))
      ;; LUKS-backed output volume — host-side encrypted, see the bootstrap
      ;; note above. Referenced by label rather than /dev/vdc so the mount
      ;; survives a virtio slot reorder. mount-may-fail? #f (like the models
      ;; volume) because comfyui auto-starts and would otherwise write into
      ;; an unmounted directory on the root disk.
      (file-system
        (mount-point "/media/outputs")
        (device (file-system-label "comfyui-outputs"))
        (type "ext4")
        (create-mount-point? #t)
        (mount-may-fail? #f)))
     ;; restic-config and the guix-offload-key secret are both deliberately
     ;; omitted for now:
     ;;  - restic needs the fleet's real shared SSH key/password (the ones
     ;;    nas.peteches.co.uk already trusts), not freshly generated ones --
     ;;    reusing the real credential needs verifying against an existing
     ;;    host's secret first, not guessing.
     ;;  - guix-offload-key needs an offload keypair whose public half is
     ;;    registered on guix-build.scm, which can't happen until guix-build
     ;;    itself is deployed and reachable. #:with-nug-offload? is also off
     ;;    below for the same reason -- there's nothing to offload to yet.
     ;; Revisit both once guix-build exists.
     #:sops-secrets '()
     #:with-nug-offload? #f
     ;; Nonfree kernel, needed for the Arc B70's `xe' firmware (header note).
     ;; #:with-nonguix? registers the nonguix substitute server so the kernel
     ;; and the NVIDIA stack are fetched rather than built locally.
     ;; Channel default `linux' (latest) — its xe driver enumerates the B70.
     #:kernel linux
     #:with-nonguix? #t
     #:with-intel-gpu? #t
     #:with-nvidia? #t
     ;; RTX 4090 (Ada Lovelace) is well clear of the 590+ pre-Turing GPU
     ;; cutoff that bit dagon's Pascal-based GTX 1060 — see (peteches
     ;; systems vm-base)'s nvidia-packages-for-version.
     #:nvidia-driver-version '595
     ;; Intel Arc B70 (Battlemage) OpenCL / IGC / Level-Zero stack.  These
     ;; are the *system* library deps of OVMS's intel_gpu plugin, which is
     ;; what runs on the B70 now that strata is retired -- see the
     ;; "RUNTIME ENVIRONMENT" and "RUNPATH COVERS OVMS, NOT THE HOST'S ICD
     ;; CHAIN" sections of (peteches services ovms) for the measured dlopen
     ;; chain and the A/B/C/D device-enumeration table.  Also in the
     ;; profile so `clinfo`/`ze_*` are available for debugging the B70.
     ;;
     ;; DO NOT TRIM THIS LIST.  It was trimmed once already -- to
     ;; `(list level-zero)', in the same edit that removed the strata
     ;; service, on the reasoning that the rest was strata's -- and the
     ;; failure was silent and total: intel.icd vanished from the profile,
     ;; each instance's opencl-vendors symlink went dangling, OpenVINO
     ;; enumerated ['CPU'] only, and ovms-qwen36 crash-looped on
     ;; "[GPU] Context was not initialized for 0 device" until shepherd
     ;; disabled it.  NOTHING in that failure names a missing package, and
     ;; the box looks healthy from every other angle.  Per (peteches
     ;; services ovms) the four that demonstrably matter are
     ;; intel-opencl-icd, intel-igc-opencl, libigdgmm and zstd:lib; the
     ;; rest are kept because they are documented there as the installed
     ;; set, and re-deriving which are load-bearing costs an outage to get
     ;; wrong.  level-zero + intel-level-zero-gpu stay too: OVMS's plugin
     ;; is built with GPU_RT_TYPE=ZE, so the ZE loader is on the path even
     ;; though device *enumeration* goes through OpenCL.
     #:extra-packages
     (list intel-level-zero-gpu intel-igc-core intel-igc-opencl
           intel-opencl-icd libigdgmm level-zero
           ;; `libOpenCL.so.1' comes from opencl-icd-loader.  libstdc++.so.6/
           ;; libgcc_s.so.1 come from gcc's `lib' OUTPUT -- gcc's default
           ;; `out' is the compiler, not the runtime libs, so the (PACKAGE
           ;; OUTPUT) cons pair is required (the OS `packages' field
           ;; supports it).  `libzstd.so.1' comes from zstd's `lib' OUTPUT
           ;; (zstd's default `out' is the command, not the library): the
           ;; Intel IGC (libigc.so.2, loaded by the NEO runtime via dlopen)
           ;; NEEDs it, and without it the compiler interface fails to load.
           (list zstd "lib") opencl-icd-loader (list gcc "lib"))
     #:extra-services
     (list
      (service tailscale-service-type
               (list (tailscale-instance-configuration
                      (name "peteches"))))
  (service comfyui-service-type
           (list
	    (comfyui-configuration
	     ;; Auto-start. ComfyUI owns the card at boot and AllTalk TTS shares it.
	     ;; Koboldcpp was removed; the full 24GB is now available for ComfyUI
	     ;; without any VRAM contention from an LLM server.
	     (auto-start? #t)
	     (listen "0.0.0.0,::")
	     (extra-model-paths-config %comfyui-model-paths)
	     (runtime-packages (list uv))
	     ;; VideoHelperSuite's (and comfyui-art-venture's) requirements.txt
	     ;; pulls in opencv-python (non-headless), whose highgui module is
	     ;; linked against GTK/glib even though nothing here ever opens a
	     ;; GUI window — without glib reachable, loading either node pack
	     ;; fails at import with "ImportError: libgthread-2.0.so.0: cannot
	     ;; open shared object file". Confirmed live that adding glib to
	     ;; container-extra-packages does NOT fix this, despite making
	     ;; /lib/libgthread-2.0.so.0 genuinely resolvable via the
	     ;; container's own ldconfig cache (verified with `ldconfig -p`
	     ;; inside the running container's mount namespace) — because the
	     ;; venv's python is a Guix-packaged binary, cv2's dlopen() of its
	     ;; own dependencies resolves through Guix's own glibc loader
	     ;; (whatever loaded the python process itself), which never
	     ;; consults /etc/ld.so.cache or the FHS container's /lib the way
	     ;; a binary with glibc-for-fhs as its ELF interpreter would.
	     ;; LD_LIBRARY_PATH is the only mechanism that actually reaches
	     ;; that loader — same reason CUDA's libraries need it below via
	     ;; the default ld-library-paths value. Overriding the whole field
	     ;; here (rather than extra-environment-variables) avoids emitting
	     ;; two separate "LD_LIBRARY_PATH=" env entries, which is
	     ;; ambiguous — repeats ld-library-paths' own default profile
	     ;; paths since setting this field replaces rather than extends
	     ;; them.
	     (ld-library-paths
	      (list "/run/current-system/profile/lib"
		    "/run/current-system/profile/lib64"
		    #~(string-append #$glib "/lib")))
	     (open-firewall? #t)
	     ;; Outputs and temp both go to the LUKS-backed volume rather than the
	     ;; state dir on the 150G root disk. The mount is a file-systems entry
	     ;; with mount-may-fail? #f, so it is up before this service starts; it
	     ;; must ALSO be listed in container-extra-shares, because ComfyUI
	     ;; runs under `guix shell --container' and an unshared path is
	     ;; invisible inside the sandbox. Both subdirectories live under the
	     ;; shared /media/outputs, so one --share covers them both.
	     ;;
	     ;; temp moves with outputs deliberately: the video workflows below
	     ;; (VideoHelperSuite, Frame-Interpolation, the H3 motion nodes) stage
	     ;; intermediate frames under temp, and leaving it on the root disk
	     ;; means a long render can refill the very filesystem this change
	     ;; exists to protect. It was 8K when this moved, but that is the size
	     ;; of an idle box, not the size of a render.
	     ;;
	     ;; input and user stay on the root disk: 216M and 32M respectively,
	     ;; and user holds the sqlite history DB, which is small and benefits
	     ;; from living beside the state dir.
	     (output-directory "/media/outputs/outputs")
	     (temp-directory "/media/outputs/temp")
	     (container-extra-shares (list "/media/models" "/media/outputs"))
	     ;; Pinned below the plain gcc-toolchain default (16.1.0 as of this
	     ;; VM's channel pin): torch's cpp_extension build refuses to
	     ;; compile against CUDA 13.0 with a g++ >=16.0 ("The current
	     ;; installed version of g++ (16.1.0) is greater than the maximum
	     ;; required version by CUDA 13.0"), confirmed live -- SageAttention
	     ;; failed this VM's first-boot sync with exactly that error. This
	     ;; must have drifted since nug's original working config (this
	     ;; whole file's comments still say "gcc-toolchain (16.2.0)" was
	     ;; fine there); rather than assume why, pin explicitly the same
	     ;; way the vllm config elsewhere in nug.scm already did for an
	     ;; identical CUDA-compiler-cap problem.
	     (c-compiler-package gcc-toolchain-14)
	     ;; nvcc for SageAttention's build-from-source install, via
	     ;; CUDA_HOME only — NOT container-extra-packages, since guix shell
	     ;; can't resolve a guix-science-nonfree package by name inside the
	     ;; FHS container (see comfyui.scm's container-extra-packages field
	     ;; comment); torch's own nvcc discovery checks CUDA_HOME first, so
	     ;; this direct store-path reference is all it needs, made reachable
	     ;; by the container's existing --expose=/gnu/store.
	     ;;
	     ;; cuda-13 (13.0.2), not the channel's default `cuda' (12.9,
	     ;; colibri-engine-cuda's build-time dependency in
	     ;; peteches/packages/colibri.scm — a separate, unrelated build) —
	     ;; torch's cpp_extension build refuses to compile against a CUDA
	     ;; toolkit that doesn't match the version torch.version.cuda
	     ;; reports for whatever torch wheel `uv sync' resolved for
	     ;; ComfyUI, and that was 13.0 as of the last sync. If a future
	     ;; ComfyUI/torch bump resolves a different CUDA-tagged wheel, this
	     ;; needs to be bumped to match — check
	     ;; /var/log/comfyui/comfyui/update.log's
	     ;; "RuntimeError: ('The detected CUDA version...)" message, which
	     ;; names both versions directly.
	     ;;
	     ;; CPATH is also required, separately: nvcc's own host-preprocessing
	     ;; pass doesn't go through the gcc driver's normal default system
	     ;; include search (confirmed live — a plain `gcc' invocation finds
	     ;; <linux/limits.h> in the FHS-unioned /usr/include fine, but nvcc
	     ;; invoking the same gcc for the CUDA-runtime-header preinclude
	     ;; pass reports "fatal error: linux/limits.h: No such file or
	     ;; directory" for that exact file). CPATH is Guix's own
	     ;; native/non-FHS header-search convention and gets honored
	     ;; regardless of how a build tool invokes the compiler internally,
	     ;; so it fixes this generally for any custom node's C/CUDA build,
	     ;; not just SageAttention's.
	     (extra-environment-variables
	      (list #~(string-append "CUDA_HOME=" #$cuda-13)
		    ;; c-compiler-package above (gcc-toolchain-14) has NO effect
		    ;; on which g++ actually runs: the container resolves it via
		    ;; `guix shell gcc-toolchain' (a bare name -- see
		    ;; comfyui-container-runner-file's package-names, built from
		    ;; package-name, which strips the version), and `guix shell'
		    ;; then picks the highest-versioned "gcc-toolchain" in the
		    ;; distro (16.1.0) regardless of which package object this
		    ;; config referenced. Confirmed live: SageAttention's build
		    ;; still failed against g++ 16.1.0 with c-compiler-package
		    ;; set, identical error to before. CC/CXX pointed at direct
		    ;; store paths sidesteps that resolution entirely, same
		    ;; workaround as CUDA_HOME above and for the same reason
		    ;; (--expose=/gnu/store makes any store path reachable
		    ;; whether or not `guix shell' installed it by name).
		    ;; setuptools/distutils' build_ext honors CC/CXX directly.
		    #~(string-append "CC=" #$(file-append gcc-toolchain-14 "/bin/gcc"))
		    #~(string-append "CXX=" #$(file-append gcc-toolchain-14 "/bin/g++"))
		    ;; The SageAttention source build (install-sage-attention?
		    ;; below) runs inside this same container, which exposes the
		    ;; /dev/nvidia* nodes but no libcuda, so torch's
		    ;; cpp_extension cannot detect the GPU and dies with "No
		    ;; target compute capabilities". Name the arch directly:
		    ;; the RTX 4090 is Ada, SM 8.9. Build-time only; harmless
		    ;; at runtime.
		    #~"TORCH_CUDA_ARCH_LIST=8.9"
		    ;; CC/CXX alone still isn't enough: cc1plus then searches the
		    ;; container's general include path, which (thanks to the
		    ;; SAME package-names/bare-name issue as c-compiler-package
		    ;; above) contains headers from the plain gcc-toolchain the
		    ;; container installed by name (16.x), not gcc-toolchain-14's
		    ;; own. Confirmed live: "'_GLIBCXX26_CONSTEXPR' does not name
		    ;; a type" in .../profile/include/c++/bits/exception.h --
		    ;; that macro is gated on a libstdc++ release gcc-14 doesn't
		    ;; provide, i.e. gcc-14's binary was compiling gcc-16's
		    ;; headers. CPLUS_INCLUDE_PATH forces its own matching
		    ;; headers ahead of that mismatched set.
		    #~(string-append "CPLUS_INCLUDE_PATH="
				     #$(file-append gcc-toolchain-14 "/include/c++"))
		    #~(string-append "C_INCLUDE_PATH="
				     #$(file-append gcc-toolchain-14 "/include"))
		    #~(string-append "CPATH="
				     #$(file-append linux-libre-headers
						    "/include"))
		    ;; Makes ComfyUI_VLM_nodes' llama-cpp-python source build
		    ;; (see its custom-node entry below) target the CUDA
		    ;; backend instead of GGML's CPU-only default. CMake's
		    ;; FindCUDAToolkit doesn't consult CUDA_HOME (that's
		    ;; torch's own convention) — it needs CUDAToolkit_ROOT
		    ;; explicitly, or `nvcc' fails with "CUDA Toolkit not
		    ;; found" even though CUDA_HOME above is set correctly.
		    ;; CUDAToolkit_ROOT alone finds the toolkit's headers/libs
		    ;; but enable_language(CUDA) still needs the compiler
		    ;; binary itself named explicitly via CMAKE_CUDA_COMPILER
		    ;; (or CUDACXX) — without it CMake reports "No
		    ;; CMAKE_CUDA_COMPILER could be found" despite the
		    ;; toolkit having already been located successfully.
		    #~(string-append "CMAKE_ARGS=-DGGML_CUDA=on -DCUDAToolkit_ROOT="
				     #$cuda-13
				     " -DCMAKE_CUDA_COMPILER="
				     #$(file-append cuda-13 "/bin/nvcc"))
			    ;; llama-cpp-python 0.3.35's vendored llama.cpp source calls a lot
			    ;; of C99 additions via std:: (log2, isfinite/round, lround,
			    ;; strtof/strtold/strtoll/strtoull, ...) across different files
			    ;; (ggml-backend-meta.cpp, llama-vocab.cpp, llama-quant.cpp,
			    ;; imatrix-loader.cpp, mtmd-image.cpp, the vendored
			    ;; nlohmann/json.hpp, ...), all of which fail to compile under
			    ;; this Guix gcc-toolchain (16.2.0) with e.g. "'log2' is not a
			    ;; member of 'std'". This is NOT a missing #include: plain
			    ;; `-include cmath` (tried first) does not fix it, and neither
			    ;; does adding/removing _XOPEN_SOURCE at any value — confirmed
			    ;; directly with `g++ -include cmath -std=gnu++17`, which still
			    ;; fails on `std::log2(x)` even though bare `log2(x)` (the global,
			    ;; non-namespaced symbol from <math.h>) compiles fine. So
			    ;; libstdc++'s own <cmath>/<cstdlib> in this toolchain just don't
			    ;; pull these into namespace std, regardless of inclusion order
			    ;; or feature-test macros. The fix is to force-include a shim that
			    ;; manually re-exports them into std:: — patching the vendored
			    ;; (fetched-at-build-time, unpackaged) source directly isn't an
			    ;; option.
			    ;;
			    ;; For the round/trunc/lround/etc. family, a bare `using ::round;`
			    ;; only imports ONE overload (the double-taking global `::round`),
			    ;; not the float/double/long-double *overload set* C++'s <cmath>
			    ;; is supposed to provide under a single name — nor the additional
			    ;; integral-argument overload (promoting to double) C++11 requires
			    ;; on top of that. Missing the float/double/long-double set, code
			    ;; calling `std::round(some_float)` silently gets the double
			    ;; overload back (implicit float->double conversion), and
			    ;; `std::max(std::round(Cc), 0.0f)` (mtmd-image.cpp) fails with
			    ;; "no matching function for call to max(double, float)" since
			    ;; std::max needs matching argument types. Missing the integral
			    ;; overload, `std::log2(n_devs)` where n_devs is size_t
			    ;; (ggml-backend-meta.cpp) fails with "call ... is ambiguous" —
			    ;; size_t converts equally well to float, double, or long double,
			    ;; so overload resolution can't pick among the three real ones.
			    ;; Real overloaded wrapper functions for float/double/long double,
			    ;; plus a SFINAE-constrained template for any integral argument
			    ;; (casting to double), are needed — not plain `using` re-exports
			    ;; — to actually reproduce what <cmath> provides. Confirmed by
			    ;; compiling the generated header directly against both failure
			    ;; patterns before rolling out.
			    ;;
			    ;; isfinite/isnan/isinf/signbit are a separate case again — NOT
			    ;; plain functions in glibc at all, but type-generic C99 macros
			    ;; (dispatch on argument type), so `using ::isfinite;` is a hard
			    ;; error ("has not been declared in '::'") rather than silently
			    ;; missing: a macro isn't a nameable entity a `using'-declaration
			    ;; can refer to. These get real std:: function templates backed
			    ;; by the corresponding GCC builtins instead.
			    ;;
			    ;; strtof/strtold/strtoll/strtoull/atoll are fine as plain `using`
			    ;; re-exports — those are genuinely single distinct C names (not
			    ;; an overload family sharing one C++ name), called directly by
			    ;; callers with the exact matching argument types.
			    ;; CPLUS_INCLUDE_PATH/C_INCLUDE_PATH (set above) did NOT
			    ;; fix the gcc-14-vs-gcc-16-headers mismatch -- confirmed
			    ;; live, identical "_GLIBCXX26_CONSTEXPR" error, same
			    ;; .../profile/include/c++/bits/exception.h path, even
			    ;; with both set. --emulate-fhs must inject its own
			    ;; -isystem/-I for the container's merged profile ahead
			    ;; of env-var-added paths. CXXFLAGS's existing -include
			    ;; below is proven to actually reach cc1plus's real
			    ;; command line (the shim itself gets force-included
			    ;; successfully), so add -isystem here too rather than
			    ;; trust another environment variable.
			    #~(string-append "CXXFLAGS=-isystem "
					     #$(file-append gcc-toolchain-14 "/include/c++")
					     " -include "
				     #$(plain-file "comfyui-libstdcxx-c99-shim.h"
					   (string-append
					    "#include <cmath>\n"
					    "#include <math.h>\n"
					    "#include <cstdlib>\n"
					    "#include <stdlib.h>\n"
					    "#include <type_traits>\n"
					    ;; Guarded: this shim exists because gcc-toolchain's
					    ;; default (16.x as of this comment) doesn't pull
					    ;; these C99 names into std:: -- see the comment
					    ;; above extra-environment-variables. gcc-toolchain-14
					    ;; (pinned via CC/CXX above, for the separate g++
					    ;; version-cap problem) already provides all of these
					    ;; natively, so force-including this unconditionally
					    ;; collides with real definitions ("redefinition of
					    ;; 'float std::log2(float)'" etc, confirmed live)
					    ;; instead of filling a gap. __GNUC__ >= 15 keeps the
					    ;; shim working if this file's CXX is ever pointed
					    ;; back at a newer default gcc-toolchain.
					    "#if __GNUC__ >= 15\n"
					    "namespace std {\n"
					    "inline float       log2(float x) { return ::log2f(x); }\n"
					    "inline double      log2(double x) { return ::log2(x); }\n"
					    "inline long double log2(long double x) { return ::log2l(x); }\n"
					    "inline float       exp2(float x) { return ::exp2f(x); }\n"
					    "inline double      exp2(double x) { return ::exp2(x); }\n"
					    "inline long double exp2(long double x) { return ::exp2l(x); }\n"
					    "inline float       round(float x) { return ::roundf(x); }\n"
					    "inline double      round(double x) { return ::round(x); }\n"
					    "inline long double round(long double x) { return ::roundl(x); }\n"
					    "inline float       trunc(float x) { return ::truncf(x); }\n"
					    "inline double      trunc(double x) { return ::trunc(x); }\n"
					    "inline long double trunc(long double x) { return ::truncl(x); }\n"
					    "inline float       nearbyint(float x) { return ::nearbyintf(x); }\n"
					    "inline double      nearbyint(double x) { return ::nearbyint(x); }\n"
					    "inline long double nearbyint(long double x) { return ::nearbyintl(x); }\n"
					    "inline float       rint(float x) { return ::rintf(x); }\n"
					    "inline double      rint(double x) { return ::rint(x); }\n"
					    "inline long double rint(long double x) { return ::rintl(x); }\n"
					    "inline float       cbrt(float x) { return ::cbrtf(x); }\n"
					    "inline double      cbrt(double x) { return ::cbrt(x); }\n"
					    "inline long double cbrt(long double x) { return ::cbrtl(x); }\n"
					    "inline float       expm1(float x) { return ::expm1f(x); }\n"
					    "inline double      expm1(double x) { return ::expm1(x); }\n"
					    "inline long double expm1(long double x) { return ::expm1l(x); }\n"
					    "inline float       log1p(float x) { return ::log1pf(x); }\n"
					    "inline double      log1p(double x) { return ::log1p(x); }\n"
					    "inline long double log1p(long double x) { return ::log1pl(x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type log2(T x) { return ::log2((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type exp2(T x) { return ::exp2((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type round(T x) { return ::round((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type trunc(T x) { return ::trunc((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type nearbyint(T x) { return ::nearbyint((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type rint(T x) { return ::rint((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type cbrt(T x) { return ::cbrt((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type expm1(T x) { return ::expm1((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, double>::type log1p(T x) { return ::log1p((double)x); }\n"
					    "inline long lround(float x) { return ::lroundf(x); }\n"
					    "inline long lround(double x) { return ::lround(x); }\n"
					    "inline long lround(long double x) { return ::lroundl(x); }\n"
					    "inline long long llround(float x) { return ::llroundf(x); }\n"
					    "inline long long llround(double x) { return ::llround(x); }\n"
					    "inline long long llround(long double x) { return ::llroundl(x); }\n"
					    "inline long lrint(float x) { return ::lrintf(x); }\n"
					    "inline long lrint(double x) { return ::lrint(x); }\n"
					    "inline long lrint(long double x) { return ::lrintl(x); }\n"
					    "inline long long llrint(float x) { return ::llrintf(x); }\n"
					    "inline long long llrint(double x) { return ::llrint(x); }\n"
					    "inline long long llrint(long double x) { return ::llrintl(x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, long>::type lround(T x) { return ::lround((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, long long>::type llround(T x) { return ::llround((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, long>::type lrint(T x) { return ::lrint((double)x); }\n"
					    "template<typename T> inline typename std::enable_if<std::is_integral<T>::value, long long>::type llrint(T x) { return ::llrint((double)x); }\n"
					    "inline float       copysign(float x, float y) { return ::copysignf(x, y); }\n"
					    "inline double      copysign(double x, double y) { return ::copysign(x, y); }\n"
					    "inline long double copysign(long double x, long double y) { return ::copysignl(x, y); }\n"
					    "using ::strtof; using ::strtold;\n"
					    "using ::strtoll; using ::strtoull;\n"
					    "using ::atoll;\n"
					    "template<typename T> inline bool isfinite(T x) { return __builtin_isfinite(x); }\n"
					    "template<typename T> inline bool isnan(T x) { return __builtin_isnan(x); }\n"
					    "template<typename T> inline bool isinf(T x) { return __builtin_isinf(x); }\n"
					    "template<typename T> inline bool signbit(T x) { return __builtin_signbit(x); }\n"
					    "}\n"
					    "#endif\n"
					   )))))
	     ;; Package installed but the global --use-sage-attention flag is
	     ;; deliberately left off (enable-sage-attention? default #f) — a
	     ;; per-workflow node (e.g. KJNodes' "Patch Sage Attention") gives
	     ;; finer control and is what video-model wrappers actually expect;
	     ;; see peteches/services/comfyui.scm's install-sage-attention?
	     ;; field comment.
	     ;; SageAttention v2.2.0 builds here as of 2026-12-10 (measured on
	     ;; this box, torch 2.15.0+cu132). The two real blockers were
	     ;; upstream setup.py hardcoding -std=c++17 against torch's
	     ;; C++20-requiring headers, and container contents (binutils'
	     ;; `as', linux headers) — the service's sync gexp now patches
	     ;; setup.py to c++20 and the container list gained binutils.
	     ;; The old "GCC 14.3.0 cannot compile it" story was a
	     ;; header-mixing cascade (gcc-14 binaries against gcc-16
	     ;; libstdc++ headers, because `guix shell gcc-toolchain' by
	     ;; bare name installs 16.x); with CPLUS_INCLUDE_PATH pinned to
	     ;; gcc-toolchain-14 above, the same toolchain compiles it. The
	     ;; per-workflow KJNodes patch remains the active path for
	     ;; actual use; this only puts the module in the venv so a
	     ;; global --use-sage-attention, or a plain import, stops
	     ;; failing.
	     (install-sage-attention? #t)
	     (custom-nodes
	      (list
	       ;; KJNodes — includes the "Patch Sage Attention" node used to
	       ;; apply SageAttention per-workflow instead of via the global
	       ;; --use-sage-attention flag (deliberately left off above).
	       (comfyui-custom-node
		(name "ComfyUI-KJNodes")
		(git-repo-url "https://github.com/kijai/ComfyUI-KJNodes"))
	       ;; rgthree-comfy — workflow QoL: Power Lora Loader, Fast Groups
	       ;; Bypasser/Muter, context/reroute nodes.
	       (comfyui-custom-node
		(name "rgthree-comfy")
		(git-repo-url "https://github.com/rgthree/rgthree-comfy"))
	       ;; VideoHelperSuite — VHS_LoadVideo/VHS_VideoCombine load/encode
	       ;; nodes used by the video workflows alongside KJNodes.
	       (comfyui-custom-node
		(name "ComfyUI-VideoHelperSuite")
		(git-repo-url "https://github.com/Kosinkadink/ComfyUI-VideoHelperSuite"))
	       ;; Frame-Interpolation — RIFE/FILM/etc. interpolation nodes for
	       ;; upsampling VideoHelperSuite's frame sequences to a higher
	       ;; output frame rate.
	       (comfyui-custom-node
		(name "ComfyUI-Frame-Interpolation")
		(git-repo-url "https://github.com/Fannovel16/ComfyUI-Frame-Interpolation"))
	       ;; Spectrum: training-free diffusion acceleration via cached/
	       ;; forecasted denoiser features, one repo per model backend.
	       (comfyui-custom-node
		(name "ComfyUI-Spectrum-Proper")
		(git-repo-url "https://github.com/xmarre/ComfyUI-Spectrum-Proper"))
	       (comfyui-custom-node
		(name "ComfyUI-Spectrum-SDXL-Proper")
		(git-repo-url "https://github.com/xmarre/ComfyUI-Spectrum-SDXL-Proper"))
	       (comfyui-custom-node
		(name "ComfyUI-Spectrum-WAN-Proper")
		(git-repo-url "https://github.com/xmarre/ComfyUI-Spectrum-WAN-Proper"))
	       (comfyui-custom-node
		(name "ComfyUI-Spectrum-MiniMax-H3")
		(git-repo-url "https://github.com/xmarre/ComfyUI-Spectrum-MiniMax-H3"))
	       ;; LoadImageFromUrl / LoadVideoFromUrl.
	       (comfyui-custom-node
		(name "comfyui-art-venture")
		(git-repo-url "https://github.com/sipherxyz/comfyui-art-venture"))
	       ;; Local GGUF LLM loader for MiniMax H3 / Qwen-Image prompt
	       ;; writing: LLMLoader runs llama.cpp in-process (no external
	       ;; server), feeding LLMSampler/LLMPromptGenerator/
	       ;; CreativeArtPromptGenerator/Suggester. VLMJSONExtract (same
	       ;; pack) parses Suggester's raw JSON output. llama-cpp-python
	       ;; itself is split into requirements-llama-cpp.txt (not
	       ;; requirements.txt) so a plain install doesn't pull in a
	       ;; from-source compile by default — opt in via
	       ;; extra-requirements-files. CMAKE_ARGS below (in
	       ;; extra-environment-variables) makes that source build target
	       ;; CUDA instead of the GGML CPU backend.
	       (comfyui-custom-node
		(name "ComfyUI_VLM_nodes")
		(git-repo-url "https://github.com/gokayfem/ComfyUI_VLM_nodes")
		(extra-requirements-files (list "requirements-llama-cpp.txt")))
	       ;; MiniMax H3 "Plan v2" prompt-building nodes (Project Setup,
	       ;; Reference/Shot nodes, Prompt Merge, Apply Reference Plan,
	       ;; Qwen enhancement) used by the H3-enhanced-prompt workflow.
	       ;; No Python dependencies; requires ComfyUI's native H3 nodes
	       ;; (Image/Reference to Video, tokenizer), already present.
	       (comfyui-custom-node
		(name "ComfyUI-MiniMax-H3-Guide")
		(git-repo-url "https://github.com/ethanfel/ComfyUI-MiniMax-H3-Guide"))
	       ;; H3QwenVLGenerateText / H3QwenVLGenerationTailLoader — the
	       ;; other pack the H3-enhanced-prompt workflow actually needed
	       ;; (confirmed via ComfyUI's own "Missing Node Packs" dialog,
	       ;; not name-matching). Reconnects MiniMax H3's truncated
	       ;; Qwen3-VL-32B text encoder with its published generation
	       ;; tail for standalone local text/VLM generation. No Python
	       ;; dependencies (pyproject.toml declares none); generation
	       ;; tail model files go under models/text_encoders separately.
	       (comfyui-custom-node
		(name "ComfyUI-H3-Qwen3VL-TextGen")
		(git-repo-url "https://github.com/ethanfel/ComfyUI-H3-Qwen3VL-TextGen"))
	       ;; Motion-context for H3 prompts: generates temporal motion
	       ;; vectors / attention flows from H3 outputs to drive
	       ;; video-generation workflows.  No Python dependencies.
	       (comfyui-custom-node
		(name "ComfyUI-H3-Motion-Context")
		(git-repo-url
		 "https://github.com/NikoDemon80/ComfyUI-H3-Motion-Context"))
	       ;; Voice generation: Qwen3-TTS VoiceDesign (unique voice from a
	       ;; text description) feeding ChatterBox's zero-shot voice
	       ;; conversion (clone that sample onto our own performance
	       ;; recordings, no per-voice training). Model files go under
	       ;; the TTS category registered in %comfyui-model-paths above.
	       ;; extra-pip-packages: OmniVoice's `omnivoice' PyPI package is
	       ;; deliberately left out of TTS-Audio-Suite's own
	       ;; requirements.txt ("We install official OmniVoice separately
	       ;; to avoid letting pip reshape shared deps") — upstream's own
	       ;; install.py installs it standalone with --no-deps, which our
	       ;; sync service doesn't run. Without this, OmniVoice's engine
	       ;; node fails at runtime with "ModuleNotFoundError: No module
	       ;; named 'omnivoice'" — hit this trying OmniVoice's documented
	       ;; "british accent" instruct attribute (k2-fsa/OmniVoice model
	       ;; card), the one engine in this suite with real trained accent
	       ;; control rather than delivery/tone-only instructions.
	       (comfyui-custom-node
		(name "TTS-Audio-Suite")
		(git-repo-url "https://github.com/diodiogod/TTS-Audio-Suite")
		(extra-pip-packages (list "omnivoice")))
	       ;; Semitone pitch-shift for layered voice-design mixes (e.g. a
	       ;; tritone doubling of a TTS Text render before AudioMerge) —
	       ;; TTS-Audio-Suite's own pitch control lives inside its RVC
	       ;; engine and requires a pretrained per-voice .pth model, which
	       ;; doesn't exist for a freshly-designed voice. Lightweight,
	       ;; pure-CPU phase vocoder — no torchaudio/ML dependency.
	       (comfyui-custom-node
		(name "comfyui-audio-pitch")
		(git-repo-url "https://github.com/Takenoko3333/comfyui-audio-pitch"))
	       ;; Krea2EditGroundedEncode / Krea2EditModelPatch — two-reference
	       ;; grounded image editing (subject + outfit/element references,
	       ;; plain-English instruction) for the KREA 2 Identity Edit
	       ;; workflow/LoRA. No pip dependencies (manifest.yaml: pip: []).
	       (comfyui-custom-node
		(name "comfyui-krea2edit")
		(git-repo-url "https://github.com/lbouaraba/comfyui-krea2edit"))
	       ;; Impact Pack — SAMLoader/SAMDetector, BboxDetectorSEGS/
	       ;; SegmDetectorSEGS, SegsToCombinedMask: the box/segm→mask
	       ;; detection-to-mask plumbing used by detailer/inpaint workflows.
	       (comfyui-custom-node
		(name "ComfyUI-Impact-Pack")
		(git-repo-url "https://github.com/ltdrdata/ComfyUI-Impact-Pack"))
	       ;; Impact Subpack — UltralyticsDetectorProvider (and
	       ;; ONNXDetectorProvider): loads the actual YOLO/ONNX detector
	       ;; weight file Impact Pack's detector nodes need.
	       (comfyui-custom-node
		(name "ComfyUI-Impact-Subpack")
		(git-repo-url "https://github.com/ltdrdata/ComfyUI-Impact-Subpack"))
	       ;; H3 Prompt IDE — interactive prompt editor/IDE for MiniMax H3
	       ;; workflows, providing a richer editing experience over the basic
	       ;; H3 nodes. Part of the ethanfel/H3 ecosystem alongside
	       ;; ComfyUI-MiniMax-H3-Guide and ComfyUI-H3-Qwen3VL-TextGen.
	       (comfyui-custom-node
		(name "ComfyUI-H3-Prompt-IDE")
		(git-repo-url "https://github.com/ethanfel/ComfyUI-H3-Prompt-IDE"))
	       ;; Geiru Context Suite — context-aware workflow helper providing
	       ;; persistent context management, prompt history, and workflow
	       ;; memory for ComfyUI sessions.
	       (comfyui-custom-node
		(name "geiru_context_suite")
		(git-repo-url "https://github.com/roycho87/geiru_context_suite"))
	       ;; Animation assistance nodes + bundled workflows (pose/animation
	       ;; helpers).  requirements.txt pulls mediapipe; opencv-python's
	       ;; highgui libgthread issue is already covered by the glib
	       ;; LD_LIBRARY_PATH entry in ld-library-paths above.
	       (comfyui-custom-node
		(name "ComfyUI_Animation_Nodes_and_Workflows")
		(git-repo-url "https://github.com/Isi-dev/ComfyUI_Animation_Nodes_and_Workflows"))
	       ;; ComfyMath — symbolic tensor/math expression nodes.  Only
	       ;; depends on numpy (already present).
	       (comfyui-custom-node
		(name "ComfyMath")
		(git-repo-url "https://github.com/evanspearman/ComfyMath")))))))
      ;; AllTalk TTS v2 — the GPU TTS server SillyTavern (agents VM) talks to,
      ;; replacing the CPU Kokoro path (retired koboldcpp --ttsmodel): XTTS v2 on the
      ;; 4090 generates several times realtime with per-voice emotional
      ;; delivery cloned from ~6 s reference WAVs, where CPU Kokoro was slow
      ;; AND flat.  Runs INSIDE the FHS/uv sandbox as its own service (see
      ;; (peteches services alltalk) for the design): API on :7851 (what
      ;; SillyTavern's native AllTalk provider speaks, proxied by caddy as
      ;; alltalk.ts.peteches.co.uk) + Gradio management UI on :7852
      ;; (alltalk-ui.ts.peteches.co.uk — engine settings, voice library,
      ;; in-app model downloads).
      ;;
      ;; VRAM budget: auto-start. XTTS v2 is ~4GB (1.9GB weights fp32 +
      ;; runtime), ComfyUI ~13.5GB typical resident — the 24GB card holds
      ;; both with room for ComfyUI's dynamic loader to keep working.
      ;;
      ;; First boot: `sudo herd start alltalk-sync' once — clones the
      ;; alltalkbeta branch into /media/models/alltalk, builds the venv
      ;; (~8GB of cu128 wheels, project-dir lives on the hot-storage volume,
      ;; NOT the 74%-full root disk) and downloads the XTTS v2 weights
      ;; (~1.9GB from HuggingFace); then `sudo herd start alltalk'.  The
      ;; daemon auto-starts on every boot after that.
      (service alltalk-service-type
               (list
                (alltalk-configuration
                 (auto-start? #t)
                 (project-dir "/media/models/alltalk")
                 (container-extra-shares (list "/media/models"))
                 (open-firewall? #t)
                 ;; Serve the Gradio UI over https through caddy's
                 ;; alltalk-ui.ts.peteches.co.uk vhost.  This makes AllTalk
                 ;; build every API/audio URL from this absolute https base
                 ;; (via the ALLTALK_API_URL source patch) instead of
                 ;; http://<Host-header>:7851 -- without it the proxied UI
                 ;; POSTs to <proxy-host>:7851 (routes nowhere -> 3-minute
                 ;; retry hang) and would be http under an https page.
                 ;; SillyTavern is unaffected either way: it calls the API
                 ;; (alltalk.ts.peteches.co.uk -> :7851) directly and gets
                 ;; relative /audio/ URLs back from tts_server.py.
                 (api-public-url "https://alltalk.ts.peteches.co.uk")
                 (runtime-packages (list uv)))))
      ;; WhisperX transcription + speaker diarization — answers "who said
      ;; what", which AllTalk's Transcribe tab cannot (plain whisper,
      ;; single-stream; its diarization toggle is wired to nothing).  Lazy
      ;; model loading + 10-min idle unload: unlike AllTalk it does NOT
      ;; squat VRAM between requests, so it coexists with ComfyUI+AllTalk
      ;; (~4GB transient during a transcription).  API + upload UI on :8787,
      ;; proxied by caddy as transcribe.ts.peteches.co.uk — single-origin
      ;; FastAPI app, so none of AllTalk's two-port proxy problems apply.
      ;; Diarization is NVIDIA SortFormer v2.1 in ONNX on CPU (see
      ;; (peteches services transcriber)): ungated, so no HF account/token and
      ;; no browser terms-acceptance step — the checkpoint downloads itself into
      ;; /media/models/transcriber-cache/onnx (~470 MB) on the first diarized
      ;; request.  Threads are capped below the box's 16 because this CPU work
      ;; shares the machine with OVMS inference and ComfyUI.
      ;; `summarize=true' sends the labelled transcript to llama-server on
      ;; loopback (auto-start? #t, so it is up) for minutes + task
      ;; allocation.  It used to go to the retired strata engine on :8000,
      ;; and briefly to ovms-qwen36 (also :8093, removed 2026-12-09), which
      ;; is why summarizer-base-url and summarizer-model are set explicitly
      ;; below instead of being left at their defaults.  llama-server
      ;; answers /v1/chat/completions, so transcriber-server.py's hardcoded
      ;; "/v1/..." paths work against it unmodified.  The
      ;; service writes no output files at all — this VM is a processor, not a
      ;; store, and nothing on it is restic-backed — so transcripts and minutes
      ;; live wherever the client put them (`transcribe' uses -o,
      ;; $TRANSCRIBE_OUT_DIR or stdout).
      ;; First boot: `sudo herd start transcriber-sync' once (~10GB of cu128
      ;; wheels into /media/models/transcriber), then the daemon auto-starts on
      ;; boot.
      (service transcriber-service-type
               (list
                (transcriber-configuration
                 (auto-start? #t)
                 (project-dir "/media/models/transcriber")
                 (cache-dir "/media/models/transcriber-cache")
                 (diarizer-threads 8)
                 ;; Minutes backend: llama-server on this VM (the fleet's
                 ;; :8093 LLM endpoint since 2026-12-09).  Loopback reaches
                 ;; it because the container runner passes `--network',
                 ;; sharing the host's network namespace.  The model id is
                 ;; pinned rather than left empty (empty = ask /v1/models)
                 ;; so a model swap on the server side cannot silently
                 ;; change what summarises transcripts.  Must match
                 ;; llama-server's `--alias'.
                 (summarizer-base-url "http://127.0.0.1:8093")
                 (summarizer-model "qwen4-35B-A3B-uncensored")
                 (container-extra-shares (list "/media/models"))
                 (open-firewall? #t)
                 (runtime-packages (list uv)))))
      (service alloy-service-type
               (alloy-configuration
                (hostname "comfyui.peteches.co.uk")
                (log-files (list (cons "/var/log/messages" "syslog")
                                 (cons "/var/log/prometheus-node-exporter.log" "node-exporter")
                                 (cons "/var/log/ntpd.log" "ntpd")
                                 (cons "/var/log/alloy.log" "alloy")
                                 (cons "/var/log/tailscaled-*.log" "tailscale")
                                 ;; AllTalk TTS daemon log (XTTS server for
                                 ;; SillyTavern) — model-load failures and the
                                 ;; /api/ready startup window show up here.
                                 (cons "/var/log/alltalk/alltalk.log" "alltalk")
                                 ;; WhisperX transcriber daemon log.
                                 (cons "/var/log/transcriber/transcriber.log"
                                       "transcriber")
                                 (cons "/var/log/comfyui/comfyui/update.log" "comfyui")
                                 ;; The LLM server's shepherd log -- the
                                 ;; fleet's only view of the `llm' provider
                                 ;; pi, herdr and the bots all share.  OVMS's
                                 ;; own per-request lines are what tells a
                                 ;; truncation from a parse failure once a
                                 ;; turn goes wrong.
                                 ;;
                                 ;; HISTORY: during the 2026-11-26 migration
                                 ;; BOTH engines' logs shipped, the
                                 ;; openvino-server.py shim's alongside
                                 ;; OVMS's, so the two stayed comparable side
                                 ;; by side in Loki.  The shim's log is what
                                 ;; made docs/openvino-think-budget.md
                                 ;; diagnosable in the first place.  Its
                                 ;; entry (/var/log/openvino/
                                 ;; openvino-lfm2.log, label "openvino") was
                                 ;; dropped here when openvino-service-type
                                 ;; was retired and its module deleted; this
                                 ;; is now the only LLM log the fleet ships.
                                 ;; Same ownership and mode as alltalk.log
                                 ;; above (root:root 640), which alloy already
                                 ;; reads.  (This used to cite strata.log too;
                                 ;; that entry went with the strata service.)
                                 ;; GLOB, not a per-instance filename: there
                                 ;; are two ovms instances (ovms-embed,
                                 ;; ovms-rerank) and a glob picks up the
                                 ;; next one too.
                                 ;; This is the ONLY
                                 ;; fleet-visible signal for either instance
                                 ;; -- OVMS exposes no metrics endpoint
                                 ;; through this service type, and
                                 ;; prometheus.scm has no HTTP-probe/blackbox
                                 ;; job -- so an instance that is alive but
                                 ;; wedged is invisible to the fleet unless
                                 ;; its log ships.  local.file_match globs
                                 ;; already work here; cf. the
                                 ;; /var/log/tailscaled-*.log entry above.
                                 (cons "/var/log/ovms/*.log" "ovms")
                                 ;; llama-server on :8093, the fleet's LLM
                                 ;; endpoint.  The shepherd log is the
                                 ;; fleet's only view of the llama-server.
                                 (cons "/var/log/llama-server/*.log"
                                       "llama-server")))))
      ;; ── llama-server on the Arc B70 (GPU): the fleet's LLM endpoint ───
      ;; llama.cpp's OpenAI-compatible server running on the Intel Arc B70
      ;; via ggml's Vulkan backend.  Serves a standard GGUF (no GSQ-RCO
      ;; native pack) — llama.cpp loads the GGUF directly and exposes the
      ;; /v1/chat/completions API.  Unlike the strata engine, no native-pack
      ;; machinery applies.
      ;;
      ;; THE FLEET'S LLM ENDPOINT since 2026-12-09: this replaces the
      ;; ovms-qwen36 instance on :8093 (removed below), so caddy's
      ;; llm.ts.peteches.co.uk upstream, the transcriber's summarizer and
      ;; the bots' LLM_MODEL all point here with no endpoint change.  Port
      ;; 8093.  caddy's llm.ts.peteches.co.uk already proxies to :8093, so
      ;; no caddy change is needed.
      ;;
      ;; auto-start? #t: /media/models is a file-systems entry with
      ;; mount-may-fail? #f, so the mount is guaranteed up before shepherd
      ;; starts the service, and the model is a 35 GB out-of-band artifact
      ;; that has been stable on disk since 2026-12-06.  If the GGUF or the
      ;; mmproj is ever moved or deleted, this crash-loops at boot and
      ;; shepherd disables it — check the model dir first.
      ;;
      ;; The model is the huihui-ai/Huihui-Qwen4-35B-A3B-abliterated Q4_K_M
      ;; (~35 GB) on /media/models/gguf/SC117 (the 3.4T hot-storage volume).
      ;;
      ;; VISION: the base Qwen4-35B-A3B is natively image-text-to-text, but
      ;; llama.cpp needs the vision tower in a separate mmproj GGUF.  The
      ;; SC117 abliterated repo ships none; the mmproj here is
      ;; unsloth/Qwen4-35B-A3B-GGUF's mmproj-F16.gguf (general.architecture
      ;; = clip, projector_type = qwen3vl_merger, 27 vision blocks), which
      ;; the b13085 mtmd supports.  Abliteration does not touch the vision
      ;; tower, so pairing it with the abliterated main model is valid.
      ;; Without --mmproj the server reports capabilities ["completion"]
      ;; only and clients never receive images.
      (service llama-server-service-type
               (llama-server-configuration
                (auto-start? #t)
                (model-path "/media/models/gguf/SC117/Qwen4-35B-A3B-abliterated-UD-Q4_K_M/Qwen4-35B-A3B-abliterated-UD-Q4_K_M-00001-of-00002.gguf")
                (host "0.0.0.0")
                (port 8093)
                ;; ── context and parallel sizing (2026-12-09) ────────────────
                ;; Both were previously unset, so llama.cpp auto-fit the
                ;; context to whatever VRAM was free AT THAT START: the
                ;; unified KV pool (kv_unified, 4 slots) has been measured
                ;; anywhere between 131072 and 262144 tokens across starts,
                ;; and on 2026-12-09 three concurrent clients (an aiBots pi
                ;; session plus its rag/discord subagents) summed past the
                ;; day's 133888-token pool and failed together with
                ;; "Context size has been exceeded" while pi believed it had
                ;; 169216 to work with (configs/pi/defaults/models.json).
                ;;
                ;; Pinned at 262144 with q8_0 K/V caches.  This model is
                ;; hybrid-attention (41 layers, full_attention_interval 4 =>
                ;; ~10 full-attention layers, GQA 2 KV heads), so its KV is
                ;; cheap -- ~20 KiB/token at f16, ~10 KiB at q8_0.  262144
                ;; tokens of q8_0 KV is ~2.6 GiB: the same footprint as the
                ;; old f16/133888 pool auto-fit used to allocate, i.e. double
                ;; the shared pool for no extra VRAM.  q8_0 is near-lossless
                ;; against Q4_K_M weight noise (the model's own quantisation
                ;; floor is far coarser).  Stop at q8 -- do not go to q4 --
                ;; because head_count_kv is only 2, so each KV element
                ;; carries more information than in a many-head model.
                ;;
                ;; parallel stays 4 (llama-server's default, pinned here so
                ;; it cannot drift): the shared pool is sized for four
                ;; concurrent clients -- pi sessions on every repo plus
                ;; their subagents, SillyTavern and the bots all share it.
                ;;
                ;; --kv-unified MUST be passed explicitly alongside it.  The
                ;; server only enables kv_unified on the AUTO path
                ;; (--parallel left unset / -1); pinning --parallel 4 turns
                ;; it off, which silently re-partitions the pool into four
                ;; hard 65536-token slots (n_ctx_seq = n_ctx / n_seq_max)
                ;; instead of one shared 262144-token pool where every slot
                ;; may grow to the full size.  That is exactly what happened
                ;; on 2026-12-09 22:24: this very pin, added without
                ;; --kv-unified, made the server reject a 71953-token pi
                ;; request with "exceeds the available context size
                ;; (65536 tokens)" -- every prior start of the day had
                ;; logged "n_ctx_slot = 133888..262144, kv_unified = 'true'".
                ;;
                ;; RISK NOTE: an explicit --ctx-size removes the auto-fit
                ;; fallback -- if VRAM is contested at start the service
                ;; crash-loops instead of degrading to a smaller context.
                ;; The footprint here equals what auto-fit has previously
                ;; fitted at f16/133888 on this card, so the margin is
                ;; unchanged; the two OVMS instances (embed, rerank) sharing
                ;; the B70 are resident and unchanged.
                (ctx-size 262144)
                (parallel 4)
                ;; llama.cpp otherwise reports the full GGUF path as the model
                ;; id in /v1/models; this alias is what configs/pi/defaults/
                ;; models.json and settings.json's defaultModel pin.
                (extra-args (list "--alias" "qwen4-35B-A3B-uncensored"
                                  "--kv-unified"
                                  "--cache-type-k" "q8_0"
                                  "--cache-type-v" "q8_0"
                                  "--mmproj"
                                  "/media/models/gguf/SC117/Qwen4-35B-A3B-abliterated-UD-Q4_K_M/mmproj-F16.gguf"))
                (open-firewall? #t)
                ;; No API key, so scope the :8093 accept instead of leaving
                ;; it bare: the three tailnet prefixes the ovms instances use
                ;; (caddy's llm.ts route, the agents-VM bots) plus the LAN
                ;; prefix, because prometheus.scm's new llama-server job
                ;; scrapes 192.168.51.206:8093/metrics over the LAN like the
                ;; node job scrapes :9100.  Loopback needs no rule (the base
                ;; policy is drop-input, but loopback is accepted separately
                ;; -- the on-box transcriber reaches :8093 directly).
                (firewall-sources '("100.64.0.0/10"
                                    "fd7a:115c:a1e0::/48"
                                    "fd7a:115c:a6e0::/48"
                                    "192.168.50.0/23"))))
      ;; ── OVMS retrieval endpoints on the Arc Pro B70 (GPU) ─────────────
      ;; Two OVMS instances remain: ovms-embed :8094 and ovms-rerank :8095.
      ;; The generative ovms-qwen36 instance was removed on 2026-12-09 in
      ;; favour of the llama-server service above as the fleet's :8093 LLM
      ;; endpoint; its Qwen3.6-35B-A3B-int4-ov IR remains at
      ;; /media/models/openvino/Qwen3.6-35B-A3B-int4-ov (19.4 GB) as a
      ;; candidate for deletion once the swap is proven.
      ;;
      ;; Both instances live in ONE service value (a list) rather than two
      ;; separate `(service ovms-service-type ...)' forms, so that
      ;; ovms-accounts' dedup-by-user-name actually runs.  As separate
      ;; instances each contributes its own `ovms' user and group, and Guix
      ;; warns "the following accounts appear more than once: ovms" -- which
      ;; lands duplicate /etc/passwd lines rather than erroring, so it is
      ;; easy to miss.  The list form is exactly what ovms-configs in
      ;; (peteches services ovms) exists to accept.  Per-instance state and
      ;; log dirs still differ, because those are keyed on service-name, not
      ;; on the shared account; OVMS writes nothing to $HOME either way.
      (service ovms-service-type
               (list
      ;; ==================================================================
      ;; CLIENT CONTRACT for the retrieval endpoints (ovms-embed :8094 and
      ;; ovms-rerank :8095).  Everything below is work the CLIENT must do --
      ;; OVMS does none of it.  Read this before wiring a bot to either
      ;; endpoint; the two easiest ways to get silently-bad retrieval are
      ;; omitting the query instruction and indexing degenerate PDF chunks.
      ;;
      ;; --- QUERY SIDE: the instruction prefix is MANDATORY, not a tuning
      ;; --- nicety ----------------------------------------------------
      ;; Qwen3-Embedding is instruction-aware and ASYMMETRIC: queries and
      ;; documents are embedded differently.  OVMS applies no prompt of any
      ;; kind -- it embeds the bytes you send.  The model's own
      ;; config_sentence_transformers.json ships
      ;;   prompts.query    = "Instruct: Given a web search query, retrieve
      ;;                       relevant passages that answer the query\nQuery:"
      ;;   prompts.document = ""
      ;; so the client must prepend the instruction to QUERIES ONLY and never
      ;; to documents at index time.  For a rules-lawyer, tune it to the
      ;; domain, e.g.
      ;;   "Instruct: Given a rules question, retrieve the rule text that
      ;;    answers it\nQuery: "
      ;; Qwen's own docs put the gain at 1-5% and warn that omitting it
      ;; "can lead to a drop in retrieval performance by approximately 1%
      ;; to 5%".
      ;;
      ;; FOR DISCORD/CHAT BOTS IT IS LOAD-BEARING, NOT OPTIONAL.
      ;; arXiv:2604.06176 (2026-02-03), "Robustness Risk of Conversational
      ;; Retrieval: ... Noise Sensitivity in Qwen3-Embedding Model", found
      ;; that under conversational retrieval WITHOUT query prompting,
      ;; "structured dialogue-style noise can become disproportionately
      ;; retrievable and intrude into top-ranked results"; that the failure
      ;; "emerges consistently across model scales, remains largely invisible
      ;; under standard clean-query benchmarks, and is significantly more
      ;; pronounced in Qwen3" than in earlier Qwen variants and other dense
      ;; baselines; and that "lightweight query prompting qualitatively
      ;; alters retrieval behavior, effectively suppressing noise
      ;; intrusion."  A Discord transcript is exactly that noise.  MTEB will
      ;; never show you this failure.
      ;;
      ;; Pick ONE query instruction and ONE (empty) document convention and
      ;; use them FLEET-WIDE.  Instructions change the vector, so prefixing
      ;; some corpora and not others -- or two bots using different wording
      ;; over one shared collection -- silently degrades retrieval.  Bots may
      ;; have separate collections; they must not have separate conventions.
      ;;
      ;; --- CHUNKING: align to the document's own structure -------------
      ;; Rulebooks are legal-code-shaped: numbered, hierarchical, heavily
      ;; cross-referential.  arXiv:2605.19806v2 (2026-05-19), on the German
      ;; Civil Code, found strategies "aligned with the inherent legal
      ;; structure ... achieve the highest recall, while more complex
      ;; approaches that override this structure perform worse" -- and that
      ;; they are cheaper than contextual chunking / RAPTOR / Lumber.  So:
      ;;   * Split on rule numbering and section headings, NOT on a fixed
      ;;     token window.  A rule is the unit of meaning; 200 arbitrary
      ;;     tokens usually is not, and cutting mid-rule produces a chunk
      ;;     that retrieves well and answers badly.
      ;;   * Carry parent scope into the chunk ("7.3 Combat -- 7.3.2
      ;;     Charging -- <rule text>") so the embedding sees the hierarchy,
      ;;     and keep the same fields in metadata for filtering by game,
      ;;     edition, chapter, and base-rule-vs-errata.  Metadata filtering
      ;;     is worth as much as embedding quality on a multi-game corpus.
      ;;   * Preserve cross-references ("see 7.3.2") rather than stripping
      ;;     them -- they are signal, both lexically and structurally.
      ;;   * SMALL-TO-BIG: index the small unit (one rule) for precise
      ;;     retrieval, but return the larger parent section to the LLM.
      ;;     arXiv:2511.18177 measured a 65% win rate over baseline chunking
      ;;     for +0.2 s of latency.
      ;;   * Do NOT invest in semantic / embedding-driven chunking.  Two
      ;;     studies found it does not pay: arXiv:2410.13070 across document
      ;;     retrieval, evidence retrieval and retrieval-based answer
      ;;     generation ("the computational costs ... are not justified by
      ;;     consistent performance gains") and arXiv:2607.01852 ("cluster-
      ;;     based chunking did not outperform simpler strategies").
      ;;   * Chunk size must fit the servable's max_length -- see the batch
      ;;     trap under BULK INDEXING below.
      ;;
      ;; --- DEGENERATE CHUNKS MUST BE DROPPED BEFORE INDEXING -------------
      ;; PDF extraction of rulebooks routinely yields empty pages, image-only
      ;; pages, headers/footers, page numbers and failed table extraction.
      ;; Filter these at the indexer -- drop anything empty after .strip(),
      ;; or simply guarantee at least one non-empty element per batch.
      ;; The second alone is sufficient, and the precise reason is in the
      ;; KNOWN DEFECT note below: what PERMANENTLY WEDGES ovms-embed is a
      ;; batch in which EVERY element is content-free, not a batch that
      ;; merely contains an empty string.  A mixed batch is completely safe
      ;; (measured: 20 batches of 32 with 20% empty returned 640/640
      ;; vectors).  The realistic way to hit the fatal case is a ragged
      ;; FINAL batch drawn from a run of degenerate chunks, or a filter that
      ;; strips everything -- which would abort a multi-hour index run
      ;; partway through and need `herd restart ovms-embed' to resume.
      ;; You also do not want empty chunks in the store regardless: they
      ;; match nothing or everything.  Whitespace-only chunks are NOT a wedge
      ;; risk (they tokenize to something), but they are still noise.
      ;;
      ;; --- BULK INDEXING -------------------------------------------------
      ;; Index and query MUST use the same model: they have to live in one
      ;; vector space or cosine similarity is meaningless.  Changing model
      ;; later means re-embedding the whole corpus, which is why the embedder
      ;; is the locked-in decision here and the reranker is not.
      ;; At this project's scale -- tens of GB of PDFs, i.e. roughly 10^5 to
      ;; 10^6 chunks -- a full re-index costs hours, not weeks, so the
      ;; lock-in is genuinely cheap.  Prefer a working pipeline now over a
      ;; marginally better model later; revisit the tier only if your own
      ;; eval (below) says it matters.
      ;; BATCH TRAP: OVMS checks the WORST-CASE PADDED tensor size
      ;; (batch size x model context length) BEFORE tokenizing and rejects
      ;; over 1 GiB, so with a 32768-token context even short strings can be
      ;; refused in a large batch.  Tune --max_length and --max_batch_size
      ;; DOWN TOGETHER via extra-args.  The request body is separately capped
      ;; at 2,000,000 bytes.
      ;;
      ;; --- DIMENSIONS AND MATRYOSHKA (MRL) -------------------------------
      ;; Output is 1024-dim and L2-normalised, so use cosine (equivalently,
      ;; dot product on the normalised vectors).
      ;; Qwen3-Embedding supports user-defined output dims from 32 to 1024,
      ;; but OVMS does NOT accept the OpenAI `dimensions' parameter (it is in
      ;; the endpoint's documented unsupported list), so truncation is
      ;; CLIENT-SIDE: take the first N dims, then re-normalise to unit L2.
      ;; That is the model's own recipe (last-token pooling + F.normalize),
      ;; so truncate-then-renormalise is the intended mechanism.
      ;; The quality cost at 512/256 is UNPUBLISHED -- Qwen asserts support
      ;; with no degradation curve, and the MRL paper's evidence is ImageNet
      ;; classification (arXiv:2205.13147), which does not transfer to text
      ;; retrieval.  At 1024 dims a million passages is only ~4.2 GB fp32
      ;; (plus ~0.13 GB of HNSW graph at m=16), so INDEX AT FULL 1024 and
      ;; A/B truncation only if index RAM ever becomes the constraint.
      ;; Note a 4096-dim model would not even be indexable in pgvector
      ;; (`vector' <= 2000 dims, `halfvec' <= 4000) -- one more reason the
      ;; 1024-dim tier is the right default here.
      ;;
      ;; --- HYBRID RETRIEVAL: the sparse side comes from the DB -----------
      ;; Not from the model.  bge-m3 does emit learned sparse/lexical weights
      ;; and ColBERT multi-vectors, but OVMS's embeddings calculator exposes
      ;; exactly seven options (models_path, normalize_embeddings,
      ;; target_device, plugin_config, pooling, truncate, max_length,
      ;; max_batch_size -- verified in embeddings_calculator_ov.proto): no
      ;; sparse, no multi-output.  So on this stack hybrid means the VECTOR
      ;; DB supplies BM25/full-text and you fuse (RRF or weighted) yourself.
      ;; That is a perfectly good design; it just is not bge-m3's learned
      ;; sparsity, which is why bge-m3's main advantage is unreachable here.
      ;; Hybrid is insurance against dense-only failure modes rather than a
      ;; uniform uplift: arXiv:2611.26514 measured BM25 alone at MRR 0.864 vs
      ;; hybrid 0.872/0.879 but DENSE-ONLY at 0.663/0.655, and concluded
      ;; "improvements over a strong lexical baseline are modest and
      ;; metric-dependent".  Rules text is dense with exact identifiers --
      ;; card names, rule numbers, defined terms -- which is precisely the
      ;; dense-failure case, so hybrid is worth having here.
      ;; Fixed dense/sparse weighting is the weak point; per-query dynamic
      ;; weighting (arXiv:2503.23013, DAT) "consistently significantly
      ;; outperforms fixed-weighting hybrid retrieval".
      ;;
      ;; --- RERANKING: the biggest lever, and the reversible one ----------
      ;; Retrieve WIDE with ovms-embed (50-100 candidates), then rerank down
      ;; to ~5 with ovms-rerank.  Measured gains are an order of magnitude
      ;; larger than any embedder swap discussed here:
      ;;   * arXiv:2603.16877v2 (2026-02-18), 1500 queries over S&P 500
      ;;     10-Ks: answer correctness 33.5% -> 49.0% (+15.5 pp), completely-
      ;;     incorrect answers 35.3% -> 22.5% (-12.8 pp).
      ;;   * arXiv:2511.18177v1: "+59% absolute improvement ... for MRR@5".
      ;; A cross-encoder reads query and passage JOINTLY through every layer,
      ;; which is exactly what separates mechanically-different rules that
      ;; share wording -- something a bi-encoder cannot do at ANY parameter
      ;; count, because it must compress each side into one vector before the
      ;; two ever meet.  That is the structural reason reranking beats
      ;; scaling the embedder.
      ;; COST: one forward pass per (query, document) PAIR, so cost scales
      ;; with candidate count, not one pass per query.  Size the candidate
      ;; list deliberately.
      ;; A reranker needs NO re-embedding to add, tune or swap -- it is
      ;; stateless at query time.  That asymmetry is the argument for putting
      ;; the quality investment here rather than in the embedder.
      ;; KEEP IT HONEST: reranking is not automatically a win.  REBEL
      ;; (arXiv:2504.07104) shows "maximizing for context relevance alone can
      ;; degrade downstream response quality", and arXiv:2609.13856 found
      ;; plain dense beat RRF+cross-encoder on 2632 held-out queries (though
      ;; on intent-classification accuracy, not retrieval nDCG, so it is weak
      ;; evidence).  Measure on your own corpus; do not assume transfer.
      ;;
      ;; --- EVALUATE ON YOUR OWN CORPUS BEFORE OPTIMISING ANY OF THIS -----
      ;; Leaderboard deltas at this level are noise.  Recomputed from the raw
      ;; mteb/results dataset (8,984,367 rows) using MTEB's own eng-v2
      ;; retrieval task list: nvidia/NV-Embed-v2 ranks #14 at 62.84 and
      ;; Qwen3-Embedding-0.6B #17 at 61.83 -- a 1.01-point mean difference
      ;; against per-task swings of +/-19 (FiQA2018 -19.1, HotpotQA-HN -16.1,
      ;; Touche2020 +12.6, ClimateFEVER-HN +10.2), a per-model std dev of ~20
      ;; over n=10 tasks, and Qwen3 winning 6 of the 10.  The whole top-30
      ;; spans 10.06 points, and MTEB-BR (arXiv:2607.04581v2) found "the top
      ;; six are statistically too close to order".  NV-Embed-v2's famous
      ;; 72.31 was an OVERALL score across 56 tasks whose lead came from
      ;; classification/clustering/STS -- tasks a RAG system never runs.
      ;; Rank also transfers poorly across domains: MTEB-BR measured Spearman
      ;; rho = 0.75 between global and Portuguese ranks, with one model 3rd
      ;; globally and 49th locally.
      ;; So: build 50-100 real rules questions with judged correct-rule
      ;; labels FIRST.  Every choice above -- embedder tier, chunk size and
      ;; shape, hybrid weighting, rerank candidate count, MRL truncation --
      ;; then becomes a measurement instead of an argument.  arXiv:2607.23507
      ;; makes the same point from the other direction: "the model that tops
      ;; a leaderboard is rarely the best choice for a given deployment", and
      ;; model choice must be reasoned about "as one decision within a
      ;; complete retrieval pipeline rather than in isolation".
      ;;
      ;; Rough order of expected value for this workload, best first:
      ;;   1. query instruction prefix (free, +1-5%, fixes the Discord noise
      ;;      failure mode)         2. cross-encoder reranker (+15.5 pp)
      ;;   3. hybrid dense+BM25 (cheap insurance, large when dense-only is
      ;;      weak)                 4. structure-aligned chunking +
      ;;      small-to-big (65% win rate at +0.2 s)
      ;;   5. a bigger embedder -- LAST: ~1 point for 13x the parameters at
      ;;      the top of the board, and it forces a full corpus re-embed.
      ;; ==================================================================
      ;; ── OVMS embeddings on the Arc Pro B70 (first instance) ───────────
      ;; OpenVINO/Qwen3-Embedding-0.6B-int8-ov on port 8094, proxied by caddy
      ;; as embeddings.ts.peteches.co.uk.  English RAG retrieval, always-on
      ;; alongside llama-server above.
      ;;
      ;; WHY THIS MODEL, AND WHY NOT NV-EMBED-V2.  NV-Embed-v2 was the
      ;; original choice on MTEB merit (Eng-v2 Retrieval 62.84) and is
      ;; UNSERVABLE BY OVMS -- not merely unconverted but architecturally
      ;; incompatible.  OVMS's embeddings servable requires a rank-3
      ;; [batch,seq,hidden] output and appends its own pooling
      ;; (embeddings_servable.cpp throws "No output with 3 dimensions found";
      ;; create_post_model hardcodes PartialShape{-1,-1,dim}), while
      ;; NV-Embed's latent-attention head returns an ALREADY-POOLED rank-2
      ;; [batch,4096] and additionally needs a `pool_mask' input that OVMS
      ;; never supplies.  Independently of that: optimum-cli refuses the
      ;; custom `nvembed' architecture outright ("Trying to export a nvembed
      ;; model, that is a custom or unsupported architecture"), its
      ;; `custom_export_configs' escape hatch is Python-only with no CLI
      ;; flag, and the version windows do not intersect (optimum-intel 2.2.0
      ;; needs transformers>=4.51; NV-Embed's bundled code is frozen at
      ;; <=4.46, and under 5.x the v4.47 rotary refactor makes
      ;; MistralDecoderLayer.forward throw).  Do not re-attempt it without an
      ;; upstream change to one of those three walls.
      ;;
      ;; Qwen3-Embedding-0.6B is the strongest thing OVMS CAN serve.  A full
      ;; sweep of all 476 repos in the OpenVINO HF org found only three
      ;; embedding families published as official IRs: Qwen3-Embedding-0.6B,
      ;; bge-m3 and bge-base-en-v1.5.  There is NO Qwen3-Embedding-4B or -8B
      ;; IR -- community INT4/CTranslate2/AWQ/bnb/ONNX builds exist but none
      ;; is an official -ov export, and using one would reintroduce exactly
      ;; the conversion problem above.  At 613 MB it scores Eng-v2 Retrieval
      ;; 61.83 against NV-Embed-v2's 62.84 -- statistically adjacent at 1/26th
      ;; the weight size -- with 32768 max context.  That context is the
      ;; decider against the alternatives: bge-base-en-v1.5 is capped at 512
      ;; tokens, which cripples it for RAG passages, and bge-m3 (8192, CLS
      ;; pooling) only wins for multilingual or sparse-hybrid retrieval,
      ;; which this workload is not.  Apache-2.0, and it is the exact model
      ;; Intel's own OVMS embeddings documentation uses.
      ;;
      ;; MEASURED ON THIS CARD with qwen36 + this instance resident
      ;; (2026-11-27, OVMS 2026.4.1).  This is the TWO-servable figure, taken
      ;; before ovms-rerank existed; see that block below for the
      ;; three-resident total (19.22 GiB).  `intel_gpu_top' DOES NOT WORK on
      ;; this driver -- it exits
      ;; with "Detected Xe device which is not supported by intel_gpu_top.
      ;; Please use 'gputop'" -- so read the xe VRAM-manager node directly:
      ;;   /sys/kernel/debug/dri/0000:02:00.0/tile0/vram_mm
      ;;     card total                     31.9 GiB   (34242297856 B)
      ;;     ovms-qwen36 alone              17.88 GiB  (14.0 GiB free)
      ;;     + this instance                18.54 GiB  (13.35 GiB free)
      ;;     this instance's own footprint  +668 MiB
      ;; So the two genuinely coexist always-on with ~13 GiB to spare.  There
      ;; is no VRAM pressure and therefore no reason to hunt for a smaller
      ;; tier; killing the test process returned VRAM to the exact 17.88 GiB
      ;; baseline.
      ;;
      ;; `task' is "embeddings" -- verified against this exact OVMS build's
      ;; own --help ("Supported tasks: text_generation, embeddings, rerank,
      ;; image_generation, text2speech, speech2text"), NOT "text-embedding".
      ;; The endpoint is /v3/embeddings (OVMS answers the /v1/ spelling too,
      ;; which is what the transcriber's summarizer client uses).  The
      ;; embeddings-specific flags (--pooling CLS|LAST|MEAN, --normalize,
      ;; --truncate, --max_length, --num_streams) are omitted so OVMS
      ;; auto-detects them from the IR: measured, it logs "Detected pooling
      ;; 'LAST' from .../1_Pooling/config.json" for this model and returns
      ;; L2-normalised vectors (norms 0.9997-1.0001) at dim 1024, so its
      ;; normalize=true default is already what we want.  Add them via
      ;; extra-args only if auto-detection ever proves wrong.
      ;;
      ;; KNOWN DEFECT, MEASURED 2026-11-27 -- AN ALL-EMPTY BATCH WEDGES THIS
      ;; SERVICABLE PERMANENTLY.  The trigger is NARROWER than it first
      ;; looked, and getting it wrong sends you to the wrong mitigation.
      ;;
      ;;   FATAL (permanent wedge): an input array in which EVERY element is
      ;;     content-free -- [""], ["",""], [""] x 32.
      ;;   SAFE: any batch containing at least one non-empty element.  Mixed
      ;;     batches are completely fine and the empty members still come
      ;;     back with vectors: [GOOD,""] -> 200 with 2 vectors, ["",GOOD]
      ;;     -> 200, [GOOD,"",GOOD] -> 200 with 3, and 1 empty + 31 good at
      ;;     B32 -> 200 with all 32.  A realistic dirty-batch simulation
      ;;     (20 batches x 32, 20% empty + 10% whitespace) returned
      ;;     640/640 vectors with every post-check 200.
      ;;
      ;; Established by a 48-cell matrix (12 input shapes x 2 models x 2
      ;; devices) with a FRESHLY RESTARTED INSTANCE PER CELL.  That matters:
      ;; the first pass -- and the first live probe against this endpoint --
      ;; tested [""] alone BEFORE testing a mixed batch, so the mixed batch
      ;; then failed as a CONSEQUENCE of the existing wedge and read as its
      ;; own cause.  Ordering-confounded; do not repeat that mistake.
      ;;
      ;; On wedge: HTTP 400 `RET_CHECK failure
      ;; (src/embeddings/embeddings_calculator_ov.cc:382)', and every request
      ;; AFTER that also 400s until `herd restart ovms-embed'.  Permanence
      ;; verified, not assumed: 30 consecutive benign probes over 90 s (one
      ;; every 3 s, each on a brand-new HTTP connection, all ordinary English
      ;; text) returned 400 in ~0.002 s.  0/30 recovered.  The process stays
      ;; alive and shepherd reports it running, so nothing self-heals.
      ;; GREP BOTH ASSERTION SITES when diagnosing -- the log shows
      ;; `:382 ... false' AND `:388 ... embeddingsTensor.get_shape().size()
      ;; == 2'; searching only for :382 misses half the signature.
      ;;
      ;; CAUSE is LAST pooling with no token to land on.  TWO QUALIFICATIONS:
      ;;   * It is GPU-SPECIFIC.  On `--target_device CPU' the same model
      ;;     returns 200 for [""] and merely rejects an all-empty batch with
      ;;     400 while staying alive.  (That is not an argument for running
      ;;     CPU -- see the measured throughput and host-RAM findings below.)
      ;;   * Whitespace is NOT a trigger.  Measured 200 and harmless on both
      ;;     models and both devices: "   \n\t  ", " ", "\n", "\n\n\n",
      ;;     "\u200b", ".", "!", "a", "hi", CJK, emoji.  They all tokenize to
      ;;     something, so LAST pooling has a token.  Only the truly empty
      ;;     string is content-free.
      ;; A CLS-pooled model does not wedge, but is not fully "immune" either:
      ;; bge-m3 accepts [""] with 200 yet still rejects an all-empty
      ;; MULTI-element batch with 400 -- it just stays alive afterwards.
      ;; Do NOT "fix" this by forcing --pooling CLS on THIS model:
      ;; Qwen3-Embedding is trained for last-token pooling, so CLS would
      ;; silently produce meaningless vectors rather than an error.
      ;;
      ;; MITIGATION, AND WHY THERE ISN'T ONE YET.  Prevention belongs at the
      ;; source and is one line: in the indexer and every query path, drop
      ;; chunks that are empty after .strip(), OR guarantee at least one
      ;; non-empty element per batch.  Either is sufficient -- the second is
      ;; enough on its own given the trigger above.  Filtering empties is
      ;; good practice regardless, since an empty chunk in the store matches
      ;; nothing or everything, but it is the ALL-EMPTY BATCH that is
      ;; load-bearing to prevent (a ragged final batch from a corpus of
      ;; degenerate chunks, or a filter that strips everything, are the
      ;; realistic ways to produce one).  Detection is weaker than it looks.  The
      ;; /var/log/ovms/*.log alloy glob makes the RET_CHECK lines QUERYABLE
      ;; in Loki, but NOTHING IN THIS FLEET ALERTS: no alertmanager is
      ;; deployed anywhere, prometheus.scm's `rule-files' field is supported
      ;; but unset, and there is no Loki ruler.  A wedge is therefore
      ;; something a human has to go and look for, not something that pages
      ;; anyone -- which is the real reason this is only acceptable while the
      ;; endpoint has no consumers.
      ;; TODO(retrieval, UNOWNED): add a DETECT-ONLY canary -- an mcron job on
      ;; this box POSTing a fixed benign payload to all three instances every
      ;; 60 s and appending `ovms-canary <name> ok|HTTP <code>' to a file
      ;; under /var/log/ovms/, which the glob already ships.  That gives a
      ;; greppable fleet-visible signal and a Grafana panel with ZERO restart
      ;; authority.  Do NOT let it auto-restart: a canary that acts converts
      ;; one permanent outage into repeated bounded ones, each with a model
      ;; reload, on a GPU shared with the LLM and ComfyUI; and a fixed safe
      ;; payload cannot detect the wedge BEFORE a client trips it, so it only
      ;; shortens the window.  Give it restart authority only after the
      ;; detect-only version has shown the wedge to be rare and restarts to be
      ;; clean, and then hard rate-limit it (1 restart per N minutes, M per
      ;; hour, then stop and stay broken loudly).
      ;; If the defect ever does bite, the two real alternatives are a
      ;; validating proxy in front of :8094 -- which is an argument for
      ;; routing embedding clients through caddy rather than tailnet-direct,
      ;; since direct callers would bypass any such filter -- or switching to
      ;; a CLS-pooled model.  bge-m3 keeps CLS with 8192 context, is already
      ;; on disk at /media/models/openvino/bge-m3-int8-ov, and does not wedge
      ;; on any input tried (it does still 400 on an all-empty MULTI-element
      ;; batch, but stays alive); it costs roughly 10 points of English
      ;; retrieval and 4x less context, and is 1.53x FASTER to index with
      ;; (517 vs 333 pass/s) and lower-latency at query time (p50 10.1 vs
      ;; 15.9 ms).  Note the reranker has NO analogous defect: nothing
      ;; wedges it.
      ;; Relatedly, oversized input is rejected rather than truncated
      ;; (--truncate defaults false): `Input length 60002 longer than allowed
      ;; 32768'.  That one returns a clean INVALID_ARGUMENT per request and
      ;; does NOT wedge the servable, but a RAG pipeline chunking past 32768
      ;; tokens will see 400s.
      ;;
      ;; MEASURED PERFORMANCE AND BULK-INDEXING SETTINGS (2026-11-27, this
      ;; box, hand-run instances on :8099 -- production was never load-
      ;; tested).  Deterministic corpus, 2048 unique Markov-generated
      ;; passages per length bucket, token counts taken from the server's own
      ;; usage.prompt_tokens.  Reproducible: the harness is kept at
      ;; /media/models/bench-embedding/ (bench.py, gen_corpus.py --seed
      ;; 20261127, report.py, run_all.sh) with results in results/REPORT.txt
      ;; plus per-phase .jsonl and 1 Hz .res.csv samples.  Re-measure after
      ;; any model or flag change rather than trusting these.
      ;;
      ;; THROUGHPUT, L200 (~178 tok/passage), GPU, best config:
      ;;   Qwen3-Embedding-0.6B  333 pass/s (B32, 2 clients)  = 59.2k tok/s
      ;;   bge-m3                517 pass/s                  = 113k  tok/s
      ;;   bge-base-en-v1.5     1768 pass/s                  = 323k  tok/s
      ;; Use PASSAGES/s for corpus wall-clock, NOT tok/s: bge-m3's tokenizer
      ;; emits ~24% more tokens on identical text, so tok/s overstates its
      ;; lead (1.88x in tok/s is only 1.53x in pass/s).
      ;; GPU batching is worth 6.2x over B1 (Qwen3 51.3 -> 322.4 pass/s).
      ;;
      ;; EXTRAPOLATED time to index N passages of ~200 tokens on GPU, Qwen3:
      ;; 100k = 5 min, 1M = 50 min, 10M = 8.3 h.  These EXCLUDE HNSW graph
      ;; construction, chunking, document I/O and DB writes, all of which are
      ;; real -- treat them as lower bounds.
      ;;
      ;; QUERY LATENCY, batch=1, ~20-token query, 400 iterations:
      ;;   Qwen3 GPU  p50 15.9 ms / p95 23.3 / p99 26.1
      ;;   Qwen3 CPU  p50 25.0 ms / p95 33.0 / p99 38.4
      ;;   bge-m3 GPU p50 10.1 ms / p99 19.2
      ;; Either is immaterial next to the LLM call that follows it.
      ;;
      ;; CONTENTION -- THE IMPORTANT OPERATIONAL FACT.  Sustained GPU
      ;; embedding load (L200, B128, 4 clients, ~329 pass/s, +1.96 GiB VRAM)
      ;; degrades ovms-qwen36 on :8093 by ~11x, measured with single small
      ;; chat probes before/during/after:
      ;;   before  non-stream 0.163 s, stream TTFT 0.066 s
      ;;   during  non-stream 1.79-1.96 s (4/4 probes), TTFT 0.31-0.42 s
      ;;   after   non-stream 0.151 s, TTFT 0.056 s  (recovered within 5 s)
      ;; Completion token counts were identical throughout, so correctness is
      ;; unaffected -- this is latency only, and it is fully reversible.  So a
      ;; bulk index job CAN run while the fleet LLM is live, but interactive
      ;; latency will be ~10x worse for the duration.  That makes indexing a
      ;; SCHEDULING question: 5 min for 100k is imperceptible, 50 min for 1M
      ;; is a coffee break, 8.3 h for 10M wants an overnight window.
      ;;
      ;; CPU IS NOT A VIABLE INDEXING DEVICE above ~100k passages, despite
      ;; the wedge being GPU-only.  Three independent reasons, all measured:
      ;;   * 42-50x slower.  Qwen3 CPU 7.3 pass/s vs 322 GPU -> 1M passages
      ;;     is 36 h instead of 50 min.  "Overnight" does not cover it.
      ;;   * It CANNOT BE PARALLELISED.  OVMS embeddings on CPU serialises:
      ;;     throughput at 1 client and 8 clients is identical to within 1%
      ;;     while p95 request latency goes 4.8 s -> 38.6 s.  Running 8
      ;;     indexing workers buys exactly nothing.
      ;;   * HOST-RAM RISK.  A single L1024xB128 request (131k tokens) drove
      ;;     ovms RSS to 19.5 GiB and host MemAvailable down to 928 MB on a
      ;;     box co-hosting a live 35B LLM, then died without completing.  No
      ;;     kernel OOM-kill fired -- that was luck, not design.  Cap CPU
      ;;     requests well below 70k nominal tokens if you ever do this.
      ;;
      ;; DO NOT SET --num_streams.  Measured harmful: ns2 is 19-30% WORSE
      ;; (Qwen3 CPU B32 1214 -> 869 tok/s; bge-m3 2008 -> 1396) and ns4 is
      ;; within noise at 1 client (+3-5%) for a 1.4-1.7x peak-RSS increase.
      ;; OVMS's own help text ("use at least 2 on 2 socket CPU systems") does
      ;; not transfer to this single-socket i9-14900KS.
      ;;
      ;; CONCURRENCY: use 2 clients for bulk work.  C1->C2 is the only gain
      ;; that exists (+7% Qwen3, +8% bge-m3, +29% bge-base); beyond that
      ;; throughput is dead flat to C8 while request latency inflates 5-11x,
      ;; i.e. pure queueing.
      ;;
      ;; VRAM: weights at rest are small (+0.66 GiB Qwen3, +0.62 bge-m3).
      ;; The large peaks are ACTIVATION memory from long-context x big-batch
      ;; combinations -- L1024xB128 peaked at +8.47 GiB.  At realistic
      ;; indexing settings (L200, B128, C4) Qwen3 costs only +1.96 GiB,
      ;; which fits the ~13 GiB free.  So: batch 128-256, 2 clients, and
      ;; LENGTH-BUCKET the corpus so 200-token chunks are never padded to
      ;; 1024.  Avoid L1024xB128 specifically.
      ;;
      ;; RELIABILITY: a bge-m3 GPU instance segfaulted once in ~8 exposures
      ;; (libstdc++, after 343 successful passages) and was NOT reproduced in
      ;; 7 further fresh-instance attempts over ~25k requests.  Intermittent,
      ;; not a reason to reject the model, but a reason to put a liveness
      ;; probe + auto-restart on the INDEXING JOB (a batch script can safely
      ;; retry; the auto-restart caution in the TODO above is about the
      ;; shared production servable, which is a different risk).  Note this
      ;; box has pre-existing OVMS-on-Arc crash history in dmesg unrelated to
      ;; any of this testing; neither production servable was affected.
      ;;
      ;; `model-name' is the CLIENT-VISIBLE id and is deliberately a STABLE
      ;; ALIAS rather than the IR directory name.  That is a considered
      ;; departure: swapping the embedding model then needs no client
      ;; change, whereas pinning the IR name is precisely what forced the
      ;; Qwen3.6 migration to temporarily spoof its own model-name to keep
      ;; pi working (see the COUPLING TRAP note in (peteches services ovms),
      ;; and comfyui.scm's git history for the removed ovms-qwen36
      ;; instance).  Clients POSTing here must send "model": "embeddings".
      ;;
      ;; The generation-only flags are NOT rendered for this instance, and
      ;; that is load-bearing.  OVMS rejects --pipeline_type and all three
      ;; Continuous-Batching booleans at the PARSE phase under
      ;; --task embeddings ("error parsing options - unmatched arguments :
      ;; --pipeline_type, AUTO, --enable_tool_guided_generation, false,
      ;; --enable_prefix_caching, true, --dynamic_split_fuse, true"), so
      ;; ovms-serve-args now gates all four on the task -- see
      ;; %ovms-generative-tasks in (peteches services ovms).  Without that
      ;; guard this instance could never start, and the failure is a bare
      ;; option-parse error that does not obviously point at the service
      ;; type.  qwen36's rendered command line is unchanged by that guard.
      ;;
      ;; auto-start? #t, so both ovms instances come up on every boot.
      ;; The IR
      ;; is already on disk at model-path below (613 MB), downloaded and
      ;; proven end-to-end on port 8099 -- AVAILABLE, real /v3/embeddings
      ;; vectors, GPU-resident on /dev/dri/renderD128 (xe), not a silent CPU
      ;; fallback -- before auto-start was enabled here.  It is an
      ;; out-of-band artifact like every other ovms model, so there is
      ;; deliberately no sync service: if it is ever deleted from the box,
      ;; `herd stop ovms-embed' before rebooting, or it will crash-loop and
      ;; shepherd will disable it.
                (ovms-server-configuration
                 (service-name "ovms-embed")
                 (model-name "embeddings")
                 (model-path "/media/models/openvino/Qwen3-Embedding-0.6B-int8-ov")
                 (port 8094)
                 (host "0.0.0.0")
                 (target-device "GPU")
                 (task "embeddings")
                 (auto-start? #t)
                 (open-firewall? #t)
                 (firewall-sources '("100.64.0.0/10"
                                     "fd7a:115c:a1e0::/48"
                                     "fd7a:115c:a6e0::/48")))
                ;; ── OVMS reranker on the Arc Pro B70 (third instance) ────
                ;; OpenVINO/bge-reranker-v2-m3-int8-ov on port 8095.  The
                ;; second stage of retrieve-then-rerank: ovms-embed recalls
                ;; wide (50-100 candidates), this reorders them down to ~5.
                ;; See the CLIENT CONTRACT block above for why this is the
                ;; highest-value layer in the pipeline and the only one that
                ;; can be added, tuned or swapped later WITHOUT re-embedding
                ;; the corpus.
                ;;
                ;; WHY THIS WORKS WHEN NV-EMBED-V2 COULD NOT.  A reranker is
                ;; a *ForSequenceClassification model with a trained scalar
                ;; score head, so the model's own output IS the relevance
                ;; logit.  There is no hidden-state -> pooled-vector post-
                ;; processing chain to violate and no extra mask input to
                ;; supply -- which is precisely the contract
                ;; (rank-3 [batch,seq,hidden] plus OVMS's own CLS/LAST/MEAN
                ;; pooling) that made nvidia/NV-Embed-v2 unservable under
                ;; --task embeddings.  `task' is "rerank", verified against
                ;; this OVMS build's own --help task list.
                ;;
                ;; WHY bge-reranker-v2-m3 AND NOT Qwen3-Reranker-0.6B.  Both
                ;; are Apache-2.0 and both appear in OVMS's rerank demo
                ;; tested-models list, but: (a) the only Qwen3 seq-cls IR
                ;; published is FP16 at 1217.5 MB, roughly 2x this one's
                ;; 603.3 MB int8 -- the int8 Qwen3 IR that does exist is the
                ;; yes/no-logit build that OVMS rerank does NOT accept;
                ;; and (b) OVMS's own demo states the Qwen3 seq-cls export
                ;; exists because "original model is not supported in OVMS"
                ;; and that THE CLIENT MUST APPLY THE CHAT TEMPLATE ITSELF,
                ;; shipping a literal <|im_start|>system prefix/suffix.  That
                ;; would put template plumbing in every bot for no measured
                ;; gain.  bge-reranker-v2-m3 needs none of it.
                ;;
                ;; API IS COHERE-SHAPED, NOT OPENAI-SHAPED -- the single
                ;; biggest integration trap here.  POST /v3/rerank with
                ;; {model, query, documents[], top_n?, return_documents?}
                ;; returning {results:[{index, relevance_score, document?}]}.
                ;; With the `cohere' Python client set base_url to
                ;; http://<host>:8095/v3.  An OpenAI client will NOT work,
                ;; and neither will reusing the embeddings client code.
                ;; Unsupported from Cohere: rank_fields, and dict-form
                ;; documents (see below).
                ;;
                ;; MEASURED ON THIS BUILD 2026-11-27 on port 8098.  These
                ;; observations OVERRIDE the upstream docs, two of which are
                ;; simply wrong for OVMS 2026.4.1:
                ;;   * DOCUMENTS MUST BE PLAIN STRINGS.  The object form
                ;;     {"text":...,"title":...} always fails: `title' becomes
                ;;     mandatory the moment you send an object, and even a
                ;;     complete {text,title} (with or without `chunks') dies
                ;;     in the tokenizer with an unhandled INTERNAL
                ;;     `SpecialTokensSplit' exception.  bge-reranker-v2-m3 is
                ;;     XLMRobertaForSequenceClassification with a single
                ;;     LABEL_0 score head and has no title/chunks template.
                ;;     Consequence: the documented "10 chunks per document"
                ;;     feature is UNREACHABLE with this model -- do not
                ;;     design around it.
                ;;   * THE 100-DOCUMENT LIMIT IS NOT ENFORCED.  101, 500 and
                ;;     2000 documents all returned 200 (2000 docs in 138 ms).
                ;;     The real ceiling is the server-side
                ;;     `--max_allowed_chunks' (default 10000); 10001 docs
                ;;     gives 400 "Number of documents exceeds
                ;;     max_allowed_chunks".  Do NOT build client-side paging
                ;;     around a 100-doc assumption.
                ;;   * SCORES ARE SIGMOID 0-1, not raw logits (observed
                ;;     1.7e-5 to 0.9998); no normalisation flag exists or is
                ;;     needed.  `top_n' is honoured and results always come
                ;;     back score-sorted; top_n=0 returns {"results":[]}
                ;;     with 200 and a negative top_n behaves like omission,
                ;;     so validate client-side.  return_documents=true nests
                ;;     the text as document.text, NOT a bare string.
                ;;   * CALIBRATION WARNING: small positive scores are NOT
                ;;     weak relevance.  On a rules query the two relevant
                ;;     documents scored 0.993 and 0.983 while plausible-but-
                ;;     wrong rules scored <=0.002 -- but an EMPTY-STRING
                ;;     document scored 0.054, i.e. HIGHER than a real
                ;;     irrelevant rule.  The relevant/noise cut is therefore
                ;;     corpus-dependent and must be tuned on your own judged
                ;;     pairs; treat the whole 0.01-0.1 band as noise.
                ;;   * ROBUSTNESS -- nothing wedges this servable.  Unlike
                ;;     ovms-embed (see its KNOWN DEFECT note), back-to-back
                ;;     empty-string documents, whitespace-only documents,
                ;;     empty queries and over-context documents all return
                ;;     200 and it keeps serving normally.  Two inputs return
                ;;     400 WITHOUT wedging: a missing `query' field (clean
                ;;     INVALID_ARGUMENT) and `documents: []` (an ugly
                ;;     unhandled INTERNAL quoting intel_cpu/src/graph.cpp
                ;;     SpecialTokensSplit / basic_string::_M_create).  So
                ;;     guard against an empty candidate list, but a slip will
                ;;     not take the endpoint down.
                ;;   * CONTEXT is 8194 tokens (max_position_embeddings) and
                ;;     longer documents are SILENTLY TRUNCATED, not rejected:
                ;;     one ~12000-word document returned 200 in 955 ms.
                ;;     Latency scales with TOTAL tokens across all pairs (the
                ;;     query is repeated per document), so pre-chunking is
                ;;     what keeps p99 sane.
                ;;   * MEASURED LATENCY, warm, short rule-sized docs, on the
                ;;     Arc: 20 docs median 12 ms; 100 docs median 18 ms;
                ;;     500 docs 43 ms; 2000 docs 138 ms.  Cold first hit
                ;;     77-139 ms.  Sublinear at these sizes because all pairs
                ;;     batch into a few GPU passes.  A retrieve-100-then-
                ;;     rerank-to-5 loop therefore costs ~18 ms, which is
                ;;     noise next to the LLM call that follows it.
                ;;   * Optional knobs if ever needed: `--num_streams'
                ;;     (default 1) and `--max_allowed_chunks' (default
                ;;     10000).  There is NO --top_n, no score-normalisation
                ;;     flag and no max-documents flag.
                ;;
                ;; `model-name' is the stable alias "reranker", same
                ;; reasoning as ovms-embed's "embeddings": clients pin the
                ;; role, not the checkpoint, so a reranker swap is a
                ;; model-path change with no bot-side edit.  Send
                ;; "model": "reranker".
                ;;
                ;; The generation-only flags are omitted for this instance by
                ;; the same task gate that covers ovms-embed -- see
                ;; %ovms-generative-tasks in (peteches services ovms).  That
                ;; gate keys on "text_generation", so `embeddings' and
                ;; `rerank' both fall through to the reduced flag set without
                ;; either needing a special case here.
                ;;
                ;; VRAM, MEASURED via the xe node
                ;; /sys/kernel/debug/dri/0000:02:00.0/tile0/vram_mm: this
                ;; instance costs +633 MiB (663,617,536 B), and usage returned
                ;; to the exact prior figure once the test process was
                ;; killed.  With all three servables resident the card sits
                ;; at 20,639,469,568 B = 19.22 GiB of 31.9 GiB, leaving
                ;; ~12.7 GiB -- so the retrieval pair (embedder +668 MiB,
                ;; reranker +633 MiB, ~1.3 GiB together) is not a meaningful
                ;; tenant next to ovms-qwen36's 17.88 GiB.  Confirmed on the
                ;; Arc, not a CPU fallback: the test process held
                ;; /dev/dri/renderD128, whose driver symlink is
                ;; /sys/bus/pci/drivers/xe and whose card is PCI
                ;; 0000:02:00.0.  (renderD129 is the 4090 and was untouched.)
                ;; Caddy now proxies this as rerank.ts.peteches.co.uk (added
                ;; 2025-11-28), so external clients can reach it over TLS.
                ;; Fleet-internal bots that were already dialing
                ;; comfyui.spaniel-cordylus.ts.net:8095 over the tailnet
                ;; (already encrypted) continue to do so — the firewall below
                ;; still narrows it to the same three CIDRs, and the CNAME
                ;; for rerank.ts.peteches.co.uk points at caddy.spaniel-
                ;; cordylus.ts.net instead of here, so the direct path is
                ;; unchanged for existing consumers.
                ;;
                ;; auto-start? #t, and the IR is an out-of-band artifact like
                ;; every other ovms model: it must be present at model-path
                ;; before this is deployed or the instance crash-loops and
                ;; shepherd disables it.
                (ovms-server-configuration
                 (service-name "ovms-rerank")
                 (model-name "reranker")
                 (model-path "/media/models/openvino/bge-reranker-v2-m3-int8-ov")
                 (port 8095)
                 (host "0.0.0.0")
                 (target-device "GPU")
                 (task "rerank")
                 (auto-start? #t)
                 (open-firewall? #t)
                 (firewall-sources '("100.64.0.0/10"
                                     "fd7a:115c:a1e0::/48"
                                     "fd7a:115c:a6e0::/48")))))

      ;; NOTE: the `strata' service (SC117 abliterated Qwen3.8-Flash-Next on
      ;; the B70 via SYCL/Level Zero) was RETIRED here, replaced by the OVMS
      ;; instances above.  It is deliberately not kept as a manual-start
      ;; fallback: two GPU inference engines on one 31.9 GiB card is what
      ;; this box is trying to get away from, and OVMS's prefix caching
      ;; (8.2x on repeated prompts) plus its native streaming tool/reasoning
      ;; parsers make it the better backend for the fleet's agentic traffic.
      ;; Removed with it: its ~325-line configuration block, the (peteches
      ;; services strata) and (peteches packages pocl) imports, the strata
      ;; entry in the alloy log-files list, and the `strata' +
      ;; `pocl-tests-off' entries in #:extra-packages.  (peteches packages
      ;; strata) STAYS imported -- it defines the Intel Arc packages OVMS
      ;; needs; see the note on that import.  Recover any of the rest from
      ;; git history rather than reconstructing it.  The Intel
      ;; OpenCL/IGC/Level-Zero packages in #:extra-packages STAY too --
      ;; those are OVMS's deps, not strata's; see the DO-NOT-TRIM note
      ;; there.
      ;; /lib64 -> glibc/lib: non-store binaries carrying
      ;; PT_INTERP = /lib64/ld-linux-x86-64.so.2, an FHS path that does not
      ;; exist on a pure-Guix system.  The symlink makes the dynamic loader
      ;; path resolvable so the kernel can load them.  The Strata bundle's
      ;; private CPython and downloaded Intel engine were the original
      ;; reason and are gone with that service; the CUDA toolchain pulled
      ;; in above (and anything else the ComfyUI sandbox fetches
      ;; out-of-band) still assumes the FHS path, so this stays.
      ;; (Runtime *library* resolution for a non-store binary is handled
      ;; separately via LD_LIBRARY_PATH -- such a binary cannot use Guix's
      ;; per-package ld.so.cache, which is looked up relative to the
      ;; executable.)
      (simple-service 'lib64-symlink
                      activation-service-type
                      #~(begin
                          (use-modules (guix build utils))
                          (if (file-exists? "/lib64")
                              (delete-file "/lib64")
                              #f)
                          (symlink (string-append #$glibc "/lib") "/lib64"))))))))

comfyui-os
