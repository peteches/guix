#!/usr/bin/env bash
#
# proxmox3-encrypt.sh — encrypt proxmox3's remaining unencrypted drives.
#
# Scope of THIS script:
#   * /dev/nvme1n1p3  (OS disk, currently plain LVM)  ->  LUKS2, unlocked by
#     a generated keyfile that lives on the UNENCRYPTED EFI partition p2.
#     LVM lives *inside* the LUKS container, so /dev/mapper/pve-root and the
#     existing fstab/grub paths keep working.  p1 (BIOS boot) is not touched
#     and p2 keeps its partition UUID and GRUB loader -- the only change to
#     p2 is one appended `cryptomount -k` line in its grub.cfg stub, so GRUB
#     can unlock the root without a passphrase prompt.  Keyfile-first is a
#     deliberate first pass: all four keyfiles get backed up to the SOPS file
#     secrets/hosts/agents/proxmox3-luks-keyfiles.yaml, the unattended boot
#     is tested, and a later rotation replaces them (root moves to a manual
#     passphrase).  See docs/proxmox3-encryption.org, "Key management".
#
#   * /dev/nvme2n1 (hot-storage ZFS, 3.6T NVMe) is handled by the `hotstorage`
#     mode below (Stage 1b): LUKS2 with a keyfile + ZFS recreated on top,
#     data restored from the Stage-1a zfs send on coldstorage.
#
# Already encrypted, left alone: /dev/sda (coldstorage), /dev/nvme0n1
# (warmstorage).
#
# Modes:
#   stage     Run on the LIVE proxmox3.  Recommended after shutting all VMs
#             down (qm shutdown <id> for 111 112 113 118 119 120 121) so the
#             guest filesystems are quiescent.  Writes restore artifacts to
#             coldstorage:
#               - gzipped dd of /dev/pve/root (the entire OS incl. the
#                 pmxcfs config.db, /etc/crypttab, keyfiles, fstab)
#               - a dd of every thin LV on the pve/data pool + an inventory
#               - a tar of /etc/pve (human-readable backup; config.db in the
#                 root image is the real source of truth)
#   rebuild   Run in the Proxmox installer ISO *debug shell* (Alt-F2 etc.).
#             Stages if artifacts are missing, then: LUKS-formats nvme1n1p3
#             in place, rebuilds LVM-on-LUKS (root/swap/data), restores the
#             OS image, recreates + restores every VM disk, wires the
#             boot-time passphrase prompt (crypttab + GRUB cryptodisk +
#             cryptsetup-initramfs), and prints "reboot now".
#             You will be asked for the new LUKS passphrase once here.
#   hotstorage Stage 1b, run on the LIVE host (ideally right after `stage`
#             is NOT needed — 1b is independent).  Stops VM 120 (comfyui),
#             takes an incremental zfs snapshot+send, destroys the old
#             hot-storage pool, LUKS-formats nvme2n1 with a generated
#             keyfile, recreates the ZFS pool on /dev/mapper/hotstorage and
#             receives the data back, then restarts VM 120.  Long (~3 h);
#             run it under nohup — this session's model is served by VM 120.
#   verify    Run on the freshly booted system to sanity-check the result.
#
# The script re-execs itself from /tmp (tmpfs) so it survives the p3 wipe.
#
set -euo pipefail

DISK=/dev/nvme1n1
PART=${DISK}p3
EFI_PART=${DISK}p2
COLD_LUKS_DEV=/dev/sda1
COLD_MAPPER=coldstorage
COLD_KEY=/etc/cryptsetup-keys.d/coldstorage.key   # relative to the root FS
COLD_LIVE_MNT=/mnt/pve/coldstorage                # where live proxmox3 mounts it
COLD_DEBUG_MNT=/mnt/cold                          # where the debug shell mounts it
OLD_ROOT=/mnt/oldroot
NEW_ROOT=/mnt/newroot
VG=pve
ROOT_LV=root
SWAP_LV=swap
POOL=data
ROOT_SIZE=96G
SWAP_SIZE=8G
POOL_META_SIZE=8G

# Root LUKS keyfile: lives on the unencrypted ESP (p2) so GRUB can read it;
# the initramfs gets a baked copy via the cryptroot hook at build time.
ROOT_KEY_ESP=/root.key
ROOT_KEY_LIVE=/boot/efi$ROOT_KEY_ESP

BK_REL=backups/proxmox3-encrypt
BK=""   # absolute, set per-mode

log()  { printf '\n=== [%(%H:%M:%S)T] %s\n' -1 "$*"; }
die()  { printf '\n!!! FATAL: %s\n' "$*" >&2; exit 1; }
need() { command -v "$1" >/dev/null 2>&1 || die "required tool missing: $1"; }

# --- re-exec from tmpfs so we survive wiping p3 ---------------------------
SELF="$(readlink -f "$0")"
if [ "${_P3ENC_REEXEC:-0}" != "1" ]; then
    cp "$SELF" /tmp/p3enc.sh
    export _P3ENC_REEXEC=1
    exec bash /tmp/p3enc.sh "$@"
fi

# --- shared: locate + mount coldstorage, derive BK -------------------------
# $1 = mountpoint to use if coldstorage is not already mounted somewhere
ensure_coldstorage() {
    local mnt="$1"
    if [ ! -e /dev/mapper/$COLD_MAPPER ]; then
        log "unlocking coldstorage ($COLD_LUKS_DEV) with keyfile"
        # The keyfile lives on the OLD root, which must be mounted first.
        [ -f "$OLD_ROOT$COLD_KEY" ] || die "coldstorage keyfile not found at $OLD_ROOT$COLD_KEY"
        cryptsetup open --key-file "$OLD_ROOT$COLD_KEY" "$COLD_LUKS_DEV" "$COLD_MAPPER"
    fi
    if ! mountpoint -q "$mnt" 2>/dev/null; then
        mkdir -p "$mnt"
        mount /dev/mapper/$COLD_MAPPER "$mnt"
    fi
    BK="$mnt/$BK_REL"
}

# --- stage: write restore artifacts to coldstorage -------------------------
# $1 = coldstorage mountpoint, $2 = root-FS mountpoint to read /etc/pve from
do_stage() {
    local cold="$1" rootfs="$2"
    need dd; need gzip; need tar; need lvs; need blockdev
    mkdir -p "$cold/$BK_REL/lvm"
    BK="$cold/$BK_REL"

    local avail
    avail=$(df -B1 --output=avail "$cold" | tail -1 | tr -d ' ')
    log "coldstorage free space: $((avail/1024/1024/1024)) GiB (need ~700 GiB)"
    [ "$avail" -gt $((700*1024*1024*1024)) ] || die "not enough space on coldstorage"

    # Fold the pmxcfs SQLite WAL into config.db so the dd is consistent.
    if [ -f "$rootfs/var/lib/pve-cluster/config.db" ]; then
        log "checkpointing pmxcfs config.db WAL (best effort)"
        sqlite3 "$rootfs/var/lib/pve-cluster/config.db" \
            "PRAGMA wal_checkpoint(TRUNCATE);" 2>/dev/null || true
    fi

    log "dd + gzip OS root image (/dev/$VG/$ROOT_LV -> pve-root.img.gz)  [~10 min]"
    dd if=/dev/$VG/$ROOT_LV bs=64M status=none | gzip -1 > "$BK/pve-root.img.gz"

    log "inventory + dd thin LVs on pool '$POOL'  [~45 min]"
    : > "$BK/lvm-inventory.tsv"
    local name sz
    while IFS= read -r name; do
        [ -n "$name" ] || continue
        sz=$(blockdev --getsize64 "/dev/$VG/$name")
        printf '%s\t%s\n' "$name" "$sz" >> "$BK/lvm-inventory.tsv"
        log "  dd $name ($((sz/1024/1024)) MiB)"
        dd if=/dev/$VG/$name of="$BK/lvm/$name.img" bs=1M conv=sparse status=none
    done < <(lvs --noheadings -o name,pool_lv --separator ';' "$VG" \
                | tr -d ' ' | awk -F';' '$2=="'"$POOL"'" && $1 !~ /^data_/ {print $1}')

    log "tar /etc/pve (readable backup) -> etc-pve.tar.gz"
    tar czf "$BK/etc-pve.tar.gz" -C "$rootfs" etc/pve 2>/dev/null \
        || log "  (warning: /etc/pve tar failed; config.db in the root image is the real backup)"

    log "stage complete:"
    ls -la "$BK" "$BK/lvm" | sed 's/^/  /'
    du -sh "$BK" | sed 's/^/  total: /'
}

# --- rebuild: run in the ISO debug shell -----------------------------------
do_rebuild() {
    log "preflight"
    for t in cryptsetup pvcreate vgcreate lvcreate lvremove mkfs.ext4 mkswap \
             dd gzip tar blkid wipefs lvs vgs; do need "$t"; done
    [ -b "$DISK" ] || die "$DISK not found"
    [ -b "$PART" ] || die "$PART not found"
    [ -b "$COLD_LUKS_DEV" ] || die "$COLD_LUKS_DEV not found"

    log "activate old root VG + mount old root at $OLD_ROOT"
    vgchange -ay "$VG" >/dev/null 2>&1 || true
    mkdir -p "$OLD_ROOT"
    mountpoint -q "$OLD_ROOT" 2>/dev/null || mount /dev/$VG/$ROOT_LV "$OLD_ROOT"

    log "mount coldstorage at $COLD_DEBUG_MNT"
    ensure_coldstorage "$COLD_DEBUG_MNT"

    if [ ! -f "$BK/pve-root.img.gz" ] || [ ! -s "$BK/lvm-inventory.tsv" ]; then
        log "restore artifacts missing — self-staging from the old root"
        do_stage "$COLD_DEBUG_MNT" "$OLD_ROOT"
    else
        log "using pre-staged artifacts in $BK"
    fi

    log "verify artifacts"
    [ -s "$BK/pve-root.img.gz" ]            || die "missing $BK/pve-root.img.gz"
    [ -s "$BK/lvm-inventory.tsv" ]          || die "missing $BK/lvm-inventory.tsv"
    [ -s "$BK/etc-pve.tar.gz" ]             || die "missing $BK/etc-pve.tar.gz"
    while IFS=$'\t' read -r name sz; do
        [ -s "$BK/lvm/$name.img" ] || die "missing VM disk image $BK/lvm/$name.img"
    done < "$BK/lvm-inventory.tsv"
    log "artifacts OK"

    # ------------------------------------------------------------------
    log "POINT OF NO RETURN: unmounting old root, deactivating VG"
    sync
    umount "$OLD_ROOT" 2>/dev/null || true
    vgchange -an "$VG" >/dev/null 2>&1 || true
    # coldstorage stays mounted (we still need the artifacts).

    log "generate the root keyfile + put it on the ESP ($EFI_PART -> $ROOT_KEY_ESP)"
    ROOT_KEY_SRC=/tmp/root.key
    head -c 48 /dev/urandom | base64 > "$ROOT_KEY_SRC"
    chmod 400 "$ROOT_KEY_SRC"
    # ESP may not be mounted yet at this point -- mount it read-only first.
    mkdir -p "$OLD_ROOT/boot/efi"
    mountpoint -q "$OLD_ROOT/boot/efi" 2>/dev/null \
        || mount -o ro "$EFI_PART" "$OLD_ROOT/boot/efi"
    install -m 400 "$ROOT_KEY_SRC" "$OLD_ROOT/boot/efi$ROOT_KEY_ESP"
    umount "$OLD_ROOT/boot/efi"
    ESP_PARTUUID=$(blkid -s PARTUUID -o value "$EFI_PART")
    [ -n "$ESP_PARTUUID" ] || die "could not read PARTUUID of $EFI_PART"
    log "root keyfile installed on the ESP (partuuid $ESP_PARTUUID)"

    log "LUKS-format $PART in place (keyfile unlock -- no prompt)"
    wipefs -a "$PART" >/dev/null
    cryptsetup luksFormat --type luks2 --batch-mode "$PART" \
        --key-file "$ROOT_KEY_SRC" < /dev/null
    LUKS_UUID=$(blkid -s UUID -o value "$PART")
    [ -n "$LUKS_UUID" ] || die "could not read LUKS UUID of $PART"
    log "LUKS UUID: $LUKS_UUID"

    log "open LUKS as 'cryptroot' + recreate LVM-on-LUKS"
    cryptsetup open --key-file "$ROOT_KEY_SRC" "$PART" cryptroot
    pvcreate -ff /dev/mapper/cryptroot >/dev/null
    vgcreate "$VG" /dev/mapper/cryptroot >/dev/null
    lvcreate -L "$ROOT_SIZE" -n "$ROOT_LV" "$VG" >/dev/null
    lvcreate -L "$SWAP_SIZE" -n "$SWAP_LV" "$VG" >/dev/null
    lvcreate --thinpool "$POOL" --poolmetadatasize "$POOL_META_SIZE" \
             -l 100%FREE "$VG" >/dev/null
    mkfs.ext4 -F -q /dev/$VG/$ROOT_LV
    mkswap -L swap /dev/$VG/$SWAP_LV >/dev/null

    log "restore OS root image -> /dev/$VG/$ROOT_LV  [~10 min]"
    mkdir -p "$NEW_ROOT"
    mount /dev/$VG/$ROOT_LV "$NEW_ROOT"
    gzip -dc "$BK/pve-root.img.gz" | dd of=/dev/$VG/$ROOT_LV bs=64M conv=fsync status=none
    sync

    log "mount EFI + bind-mounts for chroot"
    mkdir -p "$NEW_ROOT/boot/efi"
    mount "$EFI_PART" "$NEW_ROOT/boot/efi"
    for m in dev dev/pts proc sys run; do
        mount --rbind "/$m" "$NEW_ROOT/$m"
        mount --make-rslave "$NEW_ROOT/$m" 2>/dev/null || true
    done

    log "wire keyfile unlock (chroot)"
    # 1) crypttab: cryptroot unlocks by the keyfile on the ESP.  The by-partuuid
    #    path resolves at initramfs build time, and the cryptroot hook bakes a
    #    copy into the initrd -- so the keyfile only ever has to exist once.
    if ! grep -q '^cryptroot ' "$NEW_ROOT/etc/crypttab" 2>/dev/null; then
        printf 'cryptroot\tUUID=%s\t/dev/disk/by-partuuid/%s%s\tluks\n' \
            "$LUKS_UUID" "$ESP_PARTUUID" "$ROOT_KEY_ESP" \
            >> "$NEW_ROOT/etc/crypttab"
        log "  added cryptroot entry to /etc/crypttab"
    fi
    # 2) GRUB: enable cryptodisk + tell it (and the initramfs) which device
    #    is the encrypted root.  root=/dev/mapper/pve-root is unchanged.
    if ! grep -q '^GRUB_ENABLE_CRYPTODISK=y' "$NEW_ROOT/etc/default/grub"; then
        printf '\nGRUB_ENABLE_CRYPTODISK=y\n' >> "$NEW_ROOT/etc/default/grub"
    fi
    sed -i 's|^GRUB_CMDLINE_LINUX=.*|GRUB_CMDLINE_LINUX="cryptdevice=UUID='"$LUKS_UUID"':cryptroot"|' \
        "$NEW_ROOT/etc/default/grub"
    # 3) regenerate initramfs (cryptroot hook bakes the ESP keyfile in) + grub.cfg.
    chroot "$NEW_ROOT" /bin/bash -c 'set -e; update-initramfs -u -k all; update-grub'
    log "  cryptsetup-initramfs + GRUB cryptodisk configured"

    # 4) ESP grub.cfg stub: GRUB's cryptodisk can only *prompt* -- it cannot
    #    find a keyfile on its own.  Prepend an explicit cryptomount so the
    #    root is already unlocked by the time the stub searches for it.  The
    #    stub is a single search+configfile line; we add one line above it.
    log "edit the ESP grub.cfg stub (add cryptomount -k)"
    local stub="$NEW_ROOT/boot/efi/EFI/proxmox/grub.cfg"
    [ -f "$stub" ] || die "ESP grub.cfg stub not found at $stub"
    if grep -q 'cryptomount.*root\.key' "$stub"; then
        log "  stub already carries the cryptomount line"
    else
        printf 'cryptomount -k (%s)/root.key -u %s\n' "$ESP_PARTUUID" "$LUKS_UUID" \
            | cat - "$stub" > "$stub.new" && mv "$stub.new" "$stub"
        log "  stub now unlocks the root by keyfile before searching"
    fi

    log "restore /etc/pve readable backup (belt-and-braces; config.db already restored)"
    tar xzf "$BK/etc-pve.tar.gz" -C "$NEW_ROOT" 2>/dev/null || true

    log "recreate thin LVs + restore VM disk images  [~45 min]"
    local name sz
    while IFS=$'\t' read -r name sz; do
        [ -n "$name" ] || continue
        log "  restore $name ($((sz/1024/1024)) MiB)"
        lvcreate --virtualsize "${sz}b" --thinpool "$POOL" --name "$name" "$VG" >/dev/null
        dd if="$BK/lvm/$name.img" of=/dev/$VG/$name bs=1M conv=fsync status=none
    done < "$BK/lvm-inventory.tsv"
    sync

    log "unmount + detach"
    for m in run sys proc dev/pts dev; do umount "$NEW_ROOT/$m" 2>/dev/null || true; done
    umount "$NEW_ROOT/boot/efi" 2>/dev/null || true
    umount "$NEW_ROOT" 2>/dev/null || true

    cat <<EOF

==========================================================================
 REBUILD COMPLETE.
   - OS disk $PART is now LUKS2 (UUID $LUKS_UUID), LVM rebuilt inside it.
   - The root keyfile is on the ESP ($ROOT_KEY_ESP) and crypttab points at
     it; the initramfs carries a baked copy.  The next boot should be
     UNATTENDED -- no passphrase prompt.  If the ESP stub edit is wrong you
     will land at a grub> prompt; see the "GRUB rescue" section of
     docs/proxmox3-encryption.org.
   - Back up the new root keyfile to the SOPS file before trusting the box:
       scp root@proxmox3:/boot/efi/root.key /dev/shm/root.key
     then add it to secrets/hosts/agents/proxmox3-luks-keyfiles.yaml.
   - Now type:  reboot
 Then remove the ISO and let it boot.  Once up, run:
   proxmox3-encrypt.sh verify
==========================================================================
EOF
}

# --- hotstorage: Stage 1b, rebuild hot-storage on LUKS (live host) ---------
do_hotstorage() {
    log "Stage 1b: rebuild hot-storage (nvme2n1) on LUKS"
    for t in cryptsetup zfs zpool qm wipefs blkid; do need "$t"; done
    local cold=$COLD_LIVE_MNT
    local stream=$cold/backups/hot-storage-pre-encrypt.zfs.send
    local incr=$cold/backups/hot-storage-1b-incremental.zfs.send
    local keyf=/etc/cryptsetup-keys.d/hotstorage.key

    # pre-flight before the point of no return
    [ -b /dev/nvme2n1 ]                 || die "/dev/nvme2n1 not found"
    [ -s "$stream" ]                   || die "Stage-1a stream missing/empty: $stream"
    mountpoint -q "$cold" 2>/dev/null  || die "coldstorage not mounted at $cold"
    zfs list -H -o name hot-storage@pre-encrypt >/dev/null 2>&1 \
        || die "snapshot hot-storage@pre-encrypt not found (was Stage 1a run?)"

    log "stop VM 120 (comfyui) — this session's model goes offline"
    qm shutdown 120 --timeout 300 2>/dev/null || true
    local i
    for i in $(seq 1 60); do
        qm status 120 2>/dev/null | grep -qw stopped && break
        sleep 5
    done
    qm status 120 2>/dev/null | grep -qw stopped || { qm stop 120; sleep 5; }

    log "incremental snapshot + send (should be tiny — models are read-only)"
    zfs snapshot -r hot-storage@pre-encrypt-1b
    zfs send -Ri hot-storage@pre-encrypt hot-storage@pre-encrypt-1b > "$incr"

    log "destroy old hot-storage pool + wipe nvme2n1"
    zfs destroy -r hot-storage 2>/dev/null || true
    zpool destroy -f hot-storage 2>/dev/null || true
    wipefs -a /dev/nvme2n1 >/dev/null

    log "LUKS-format nvme2n1 with a generated keyfile (no passphrase)"
    head -c 48 /dev/urandom | base64 > "$keyf"
    chmod 400 "$keyf"
    cryptsetup luksFormat --type luks2 --batch-mode /dev/nvme2n1 --key-file "$keyf" < /dev/null
    cryptsetup open --key-file "$keyf" /dev/nvme2n1 hotstorage

    log "crypttab entry (mirrors warmstorage: keyfile, nofail, discard)"
    grep -q '^hotstorage[[:space:]]' /etc/crypttab 2>/dev/null || \
        printf 'hotstorage\tUUID=%s\t%s\tluks,nofail,discard\n' \
            "$(blkid -s UUID -o value /dev/nvme2n1)" "$keyf" >> /etc/crypttab

    log "recreate ZFS pool on /dev/mapper/hotstorage"
    zpool create -o cachefile=/etc/zfs/zpool.cache -o ashift=12 \
        -O compression=on -O atime=off -O xattr=sa -O acltype=posixacl \
        hot-storage /dev/mapper/hotstorage

    log "receive full stream (~2.3 TiB off coldstorage, ~2.5-3 h)"
    zfs receive -F hot-storage < "$stream"
    log "receive incremental"
    zfs receive -F hot-storage < "$incr"

    log "restore mount state + verify"
    zfs mount -a 2>/dev/null || true
    zfs list -r -o name,used,avail,compression hot-storage

    log "start VM 120 (comfyui) — session resumes when its llamacpp is back"
    qm start 120
    log "Stage 1b COMPLETE"
}

# --- verify: post-reboot sanity checks -------------------------------------
do_verify() {
    local ok=0
    check() { if eval "$2" >/dev/null 2>&1; then printf '  OK   %s\n' "$1"; else printf '  FAIL %s\n' "$1"; ok=1; fi; }
    log "verifying encrypted proxmox3"
    printf 'LUKS root:\n'
    check "cryptroot mapper exists"        "[ -e /dev/mapper/cryptroot ]"
    check "pve-root exists"                "[ -e /dev/$VG/$ROOT_LV ]"
    check "pve-swap exists"                "[ -e /dev/$VG/$SWAP_LV ]"
    check "thin pool data exists"          "lvs $VG/$POOL >/dev/null"
    printf 'encrypted data pools:\n'
    check "coldstorage mounted"            "mountpoint -q $COLD_LIVE_MNT"
    check "warmstorage mapper"             "[ -e /dev/mapper/warmstorage ]"
    check "hotstorage mapper"              "[ -e /dev/mapper/hotstorage ]"
    printf 'PVE config + VMs:\n'
    check "pmxcfs /etc/pve mounted"        "mountpoint -q /etc/pve"
    check "VM configs present"             "ls /etc/pve/qemu-server/1*.conf >/dev/null"
    check "all 7 thin LVs restored"        "[ \$(lvs --noheadings -o name $VG | grep -c '^vm-') -ge 15 ]"
    printf '\n'
    if [ "$ok" = "1" ]; then log "VERIFY: some checks FAILED (see above)"; else log "VERIFY: all checks passed"; fi
}

# --- dispatch ---------------------------------------------------------------
case "${1:-}" in
    stage)      do_stage   "$COLD_LIVE_MNT" "/" ;;
    hotstorage) do_hotstorage ;;
    rebuild)    do_rebuild ;;
    verify)     do_verify ;;
    *) sed -n '2,40p' "$SELF"; exit 1 ;;
esac