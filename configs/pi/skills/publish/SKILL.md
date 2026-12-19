---
name: publish
description: Publish any local file (or directory) to the fleet's artifacts share — copy it to the agents VM's /srv/artifacts over SSH and it becomes reachable at https://artifacts.ts.peteches.co.uk/<name>. Use whenever asked to "publish" a file, share a build/output/screenshot/render for someone to fetch by URL, or hand off an artifact to another machine or person on the tailnet.
---

# Publish files to the artifacts share

Any file can be published by copying it into the artifacts web root on the
**agents** VM. nginx serves `/srv/artifacts` with a directory listing on
`:8080`, and caddy forwards `artifacts.ts.peteches.co.uk` to it, so anything
dropped there is immediately reachable over HTTPS — no rebuild, no deploy.

- Web root on the VM: `/srv/artifacts` (owned by `peteches`, mode 755; nginx's
  worker only ever reads).
- Public URL: `https://artifacts.ts.peteches.co.uk/<name>` — resolves from any
  machine on the tailnet or the LAN (pihole forwards the MagicDNS CNAME
  target); **not** from the open internet, since
  `caddy.spaniel-cordylus.ts.net` is a MagicDNS name.
- Directory listing: `https://artifacts.ts.peteches.co.uk/`
- Tailnet-only fallback (no TLS): `http://agents.spaniel-cordylus.ts.net:8080/`

## Usage

```bash
# single file — pick a unique name (see "Naming" below)
scp <local-file> agents.spaniel-cordylus.ts.net:/srv/artifacts/<name>

# whole directory (recursive)
scp -r <local-dir> agents.spaniel-cordylus.ts.net:/srv/artifacts/<dirname>

# verify it is being served
curl -sI https://artifacts.ts.peteches.co.uk/<name>
```

Report the resulting URL (`https://artifacts.ts.peteches.co.uk/<name>`) back
to the user when done.

## Naming

The listing is public-ish: anything in the web root is visible to every
tailnet client. Avoid collisions and keep URLs clean:

- Prefer a descriptive, unique name: `<project>-<short-date>-<file>`, e.g.
  `deck-redesign-2026-12-19-mockup.png`, or publish into a subdirectory
  (`/srv/artifacts/<project>/<file>`) when producing several files for one
  thing.
- Keep names URL-safe (no spaces/quotes); nginx serves them fine but URLs get
  uglier.
- Re-publishing the same name overwrites the old file — that is fine for
  iterating on one artifact, but do not silently clobber someone else's file:
  check the listing first if in doubt.

## Permissions

scp/cp land files with the invoking user's umask (typically 022 → 644), which
is world-readable — exactly what the nginx worker needs. If you ever create
files some other way (e.g. as root), make sure they end up world-readable and
their parent directories world-executable, or nginx will 403.

## Lifecycle notes

- **No backup.** `/srv/artifacts` is deliberately outside restic on this VM
  (consistent with the fleet's other `/srv` data dirs): published artifacts
  are ephemeral and are lost when the VM is rebuilt. Publish anything worth
  keeping somewhere durable as well.
- **Deletion / cleanup**: `ssh agents.spaniel-cordylus.ts.net rm /srv/artifacts/<name>`
  (or `rmdir` for an empty subdirectory). Nothing else needs reloading —
  nginx reads from disk per request.
- **Large files**: there is no quota; the root filesystem is the only limit.
  For very large transfers prefer `rsync` over `scp`
  (`rsync <file> agents.spaniel-cordylus.ts.net:/srv/artifacts/`) — resumable
  and shows progress.

## Troubleshooting

- `curl` returns a TLS/DNS error from an off-fleet machine → expected: the
  name only resolves via tailnet/LAN DNS. Test from a fleet VM instead.
- 403 on a published file → file or a parent directory is not world-readable
  (see Permissions).
- 502 from caddy → the agents VM is down or nginx is not running; check
  `ssh agents.spaniel-cordylus.ts.net 'herd status nginx'`.
- The whole `*.ts.peteches.co.uk` namespace is unreachable → that is a caddy
  problem, not an artifacts one; see the `caddy-new-vhost` skill (repo
  `.pi/skills/`) for the caddy side.

## Infrastructure reference (for fixing, not for using)

- Service definition: `peteches/systems/agents.scm` — nginx server block
  (`listen '("8080")`, root `/srv/artifacts`, autoindex on), the
  `artifacts-directory` activation snippet that creates/chowns the web root,
  and the `artifacts-firewall` rule (tcp dport 8080).
- Caddy vhost: `peteches/systems/caddy.scm` —
  `(caddy-reverse-proxy (domain "artifacts.ts.peteches.co.uk")
  (upstream "agents.spaniel-cordylus.ts.net:8080"))`.
- This skill itself is distributed by the pi home service from
  `configs/pi/skills/` (same mechanism as comfyui-image / h3-long-video):
  edit it here, not in `~/.pi/agent/skills`, which is a read-only store
  symlink.
- The deSEC CNAME (`artifacts` → `caddy.spaniel-cordylus.ts.net.`) exists in
  the `ts.peteches.co.uk` zone; if it ever disappears, recreate it with the
  deSEC API PATCH per the `caddy-new-vhost` skill (Step 5).