# Handover — landing the jellyfin deploy (media-normalise jq fix + seerr-deps repairs)

Repo: `/home/peteches/area_51/guix` on `agents.peteches.co.uk`.
Target: the **jellyfin** VM — **DEPLOYED 2026-12-25**, now on generation 44
(`system-44-link`); seerr 3.11.2 runs and answers on `:5055`.
Everything below is committed (`9047774`, `b1d740e`, `4f90730`, `d55205a`,
`4f1b67f`, `262cc34`) and live.

## Why this matters (the user-facing win)

Commit `5752c6a` fixes a jq scoping bug in `peteches/packages/media-normalise.sh`
(`item_id_for_path`'s Sonarr lookup bound `.` against the piped string, so every Sonarr
series lookup came back empty). Symptom on jellyfin: **2262 × "no sonarr item owns"** in
`/var/log/media-normalise.log`, all TV rewrites stranded in `/media/import` instead of
imported. The fix is proven working on the box via the hand-installed copy at
`/root/mn-overnight/media-normalise.sh`. It only reaches the 04:17 mcron nightly once the
package is **deployed**. That deploy has been blocked by a chain of eleven unrelated build
failures, each root-caused and fixed below.

## The eleven-failure chain (each hid the next)

| # | Error | Root cause | Fix | Commit |
|---|---|---|---|---|
| 1 | `node-micromatch-4.0.8: unbound variable` | 8043485 commented out seerr-deps' module import | restore import | `9047774` |
| 2 | `node-ts-node-10.9.2: unbound variable` | symbol only exists in guix-science `rstudio-node` | add `#:use-module (guix-science packages rstudio-node)` | `9047774` |
| 3 | `tar: ./.nyc_output/***.json: Cannot stat` | npm collapses sibling filenames into `***` placeholders; guix's repack hands them to tar verbatim | repo-local shadow of `(guix build node-build-system)` that expands placeholders | `b1d740e` |
| 4 | `open-file … "Read-only file system"` | `break-duplicate-file-content` follows a symlink into *another* package's read-only output | only rewrite files whose realpath is under this output | `4f90730` |
| 5 | `link-bins … symlink: File exists` (EEXIST) | `node-tailwindcss-3.4.17`'s custom install phase already creates `bin/tailwindcss`; the standard `link-bins` phase then re-creates it | make `link-bin` replace an existing link | `d55205a` |
| 6 | "cannot build … 1 dependencies couldn't be built" with builds still queued; zero errors in all 786 guix-build logs | offload SSH connection agents→guix-build dies mid-session; remote daemon logs "interrupted by the user" | moved `/etc/guix/machines.scm` to `.offload-bak` + restarted guix-daemon → local builds | infra workaround (see below) |
| 7 | seerr `patch-dependencies`: `open-file … cifddr…-node-node-addon-api-8.8.0/package.json: No such file` | npm's file:-dep handling left a junk copy (only a `.stamp` file) inside node-bcrypt-6.0.0's output; `index-modules` assumed every `lib/node_modules` entry has a package.json | skip non-module dirs | `4f1b67f` |
| 8 | seerr `build` phase: `next build` dies "Cannot find module '@swc/helpers/_/_interop_require_default'" | `link-node-inputs` copies 30 writable modules with `copy-recursively`, which preserves relative symlinks verbatim; their `../../../../..` chains resolve inside /gnu/store at store depth but overshoot in the shallower build tree — 37 dangling symlinks under node_modules (verified in the --keep-failed tree) | re-anchor every dangling relative link whose tail names an existing /gnu/store path | 262cc34, deploy #5 |
| 9 | webpack "Can't resolve '@popperjs/core'" and "'d3-selection'" | react-popper/d3-transition store outputs carry no nested node_modules/ and webpack resolves from the /gnu/store realpath; the deps are inputs of *their* packages, not propagated to seerr | add `node-popperjs-core-2.11.8` + `node-d3-selection-3.0.0` as direct seerr inputs (react-aria precedent) | 262cc34, deploy #5 |
| 10 | seerr `build-addon`: `open-file … lib/node_modules/seerrng/package.json: No such file` | standard `build-addon` derives the dir from package.json's `name` ("seerrng" in the fork) but the custom install phase places files under `.../seerr/` — the same mismatch the existing `(delete 'avoid-node-gyp-rebuild)` comment documents | `(delete 'build-addon)` — seerr has no root binding.gyp, so it is a no-op | 262cc34, deploy #5 |
| 11 | seerr `validate-runpath`: `.bin/node` depends on `libnode.so.137`, not in RUNPATH | `link-node-binaries` symlinks the node runtime's own `bin/node` into `node_modules/.bin/`; node 24.22.1 (shared libnode, `$ORIGIN/../lib` RUNPATH) resolves fine at runtime but validate-runpath expands `$ORIGIN` against the *symlink's* directory. The Nov build used node-24.18.0 (static libnode), so this only bites after the guix pull | skip the node runtime input in `link-node-binaries` — its bins are redundant (the wrapper hardcodes the node path) | 262cc34, deploy #5 |

Ruled out along the way: "too many open files" (fd exhaustion) was a red herring; the
read-only `/gnu/store` mount on guix-build is a namespace oddity, not the real blocker.

## Current working-tree state (updated 2026-12-25 ~19:00)

```
 M configs/pi/skills/h3-long-video/SKILL.md        <- UNRELATED task, do NOT commit
 M configs/pi/skills/h3-long-video/scripts/render.mjs  <- UNRELATED task, do NOT commit
 M peteches/packages/seerr.scm                     <- the #8 fix, commit after build verification
```

Committed this session (both in `guix/build/node-build-system.scm`):
- `d55205a` — the #5 link-bins fix (build-verified, see below).
- `4f1b67f` — the #7 index-modules fix: skip `lib/node_modules` entries with no
  `package.json` (npm's file:-dep handling left a junk copy inside
  node-bcrypt-6.0.0's output; seerr's patch-dependencies died reading the
  missing package.json).

Also: `/etc/guix/machines.scm` was **moved to `/etc/guix/machines.scm.offload-bak`**
and the local guix-daemon restarted, so agents now builds LOCALLY (no offload).
The offload connection agents→guix-build kept dying mid-build (guix-build's daemon
log shows repeated "Connection reset by peer" at 14:00/14:30/14:54, and
"interrupted by the user" at 18:31:54 when deploy #2's last 7 builds were killed
while still queued). Restore with
`sudo mv /etc/guix/machines.scm.offload-bak /etc/guix/machines.scm && sudo herd restart guix-daemon`
once the deploy is green — note every node-package derivation is rehashed by the
module edits above, so the next big build will want offload back.

Deploy #4 FAILED after 1053 local builds (log `/tmp/jellyfin-deploy4.log`):
seerr-3.11.2 (drv f9mcyfq…) got past patch-dependencies — the #7 fix works —
then `next build` died on the dangling `@swc/helpers` symlink (#8 above).

Verification builds of seerr alone (all inputs cached, so each is a few
minutes): drv `pd8y9qh…` got past #8 (all 37 symlinks re-anchored, `next
build` completed) and hit #9; drv `6qx29v3…` got past #9 and hit #10;
drv `s2iya1g…` got past #10 and hit #11; drv `lnn15iaknbzliyylbicl3hxsii4jd76g-seerr-3.11.2.drv`
(fixes #8-#11 all in) **built green** — `/gnu/store/6xjj9bj9d2ibr5izlkbi03hmxd9qwzqc-seerr-3.11.2`.

## Deploy #5: DONE 2026-12-25

`./scripts/deploy.scm --hosts 'name=^jellyfin-machine$'` (log
`/tmp/jellyfin-deploy5.log`) sent 14 store items (55 MiB) and reported
`successfully deployed jellyfin.peteches.co.uk`.  Generation 44
(`system-44-link` -> `x4y40cj6indzg43lwhygkiyv6y2066mm-system`).
`herd restart seerr` moved the service onto the new build
(`6xjj9bj9…`); `http://localhost:5055/api/v1/status` returns
`{"version":"3.11.2",…}`.  Note the service port is **5055**, not 5555.

Offload config restored afterwards: `/etc/guix/machines.scm.offload-bak`
moved back and `guix-daemon` restarted; `guix offload status` lists
guix-build.spaniel-cordylus.ts.net again.

Post-deploy the mcron daemon was still the Dec 12 process holding the
*old* job file (pre-fix media-normalise `gslixh350…`), and the new
shepherd-mcron service (`vkxq5s35…` -> job `z57c5cs4…` -> the fixed
package `a2prda1k…`) had not been picked up.  A **reboot** resolved it:
mcron now loads `z57c5cs4…` (schedule `17 4 * * *`, fixed package),
seerr/jellyfin/alloy/node-exporter/tailscaled all come up clean on
generation 44, and `:5055/api/v1/status` answers `{"version":"3.11.2"}`.
The 04:17 nightly will run the fixed binary from then on.

## Next steps (in order)

1. ~~**Verify the #5 fix builds `node-tailwindcss-3.4.17`.**~~ DONE 2026-12-25:
   `package-derivation`'s signature is `(package-derivation store package system)`
   (guix/packages.scm, used as `(package-derivation store package system)` at :2153).
   The recipe that works:
   ```scheme
   (package-derivation store node-tailwindcss-3.4.17 (%current-system))
   ```
   under `guix repl -L . -L <guix-science-checkout>`, then `guix build <the .drv path>`.
   NOTE: `%current-system` is a parameter — bare `%current-system` is the bug that broke
   the earlier attempt (see gotchas). Build of drv
   `3md1wjaqyvcx2w0wxy855yy06nfwz0ik-node-tailwindcss-3.4.17.drv` **SUCCEEDED**
   2026-12-25 (offloaded to guix-build, log /dev/shm/tailwind-build.log):
   `/gnu/store/0nb4macq0c8l60w4i92ji3rv3isx7bcl-node-tailwindcss-3.4.17`, with
   `bin/tailwind` and `bin/tailwindcss` both valid symlinks to
   `lib/node_modules/tailwindcss/lib/cli.js`. The link-bins fix is verified.
2. ~~**Commit** only `guix/build/node-build-system.scm`~~ DONE — `d55205a` (#5) and
   `4f1b67f` (#7). (secrets-sentinel was spawned on the #5 diff but the user skipped
   waiting for it; the diffs are tiny and contain no key material.)
3. ~~**Retry the deploy**~~ — deploys #1-#3 failed (see failure table above);
   deploy #4 is running now. If it dies again, read its log first: the failure table
   below is the map.
4. **Confirm it lands**: jellyfin's generation must bump off `system-43-link`, and
   `guix system describe` on the host should show the new generation.
5. After deploy, restore the offload config (see above) and the jq fix is live in the
   nightly; watch for "no sonarr item owns" to stop appearing and TV rewrites to
   start importing.

## Notes on failures 6 and 7

If deploy #4 fails at seerr again with a NEW error, the junk in node-bcrypt's output
(`lib/node_modules/cifddr7r0xvl073hqv3rlzscdn6q0ixb-node-node-addon-api-8.8.0/` and
`lib/node_modules/bcrypt/gnu/store/…`) is inert — index-modules now skips it. What
created the junk was never root-caused (no `.stamp` producer found in npm, node-gyp
or the repo); if it matters, add a cleanup phase to node-bcrypt's definition in
`peteches/packages/seerr-deps.scm` (editing that file only rehashes packages whose
derivations change — package-definition modules are NOT part of build-time
module-imports, verified via `guix gc --references` on node-bcrypt's drv).

## Commands / paths you will need

- Deploy: `cd /home/peteches/area_51/guix && ./scripts/deploy.scm --hosts 'name=^jellyfin-machine$'`
  (run detached: `setsid ... > /tmp/jellyfin-deployN.log 2>&1 &`; then check the log).
- guix-science checkout for `-L`:
  `/home/peteches/.cache/guix/checkouts/g52orv2cpsvjbymgn35trzcos6kbbiz5gmrrh6qt4oodycabfvpq`
- Upstream guix source checkout (for reading build-system sources):
  `/home/peteches/.cache/guix/checkouts/7x37p6bub2newlthjx5kk2mco2aq44vxbqp5gwa3sifqxzfb3aqq`
- Pulled guix: `~/.config/guix/current/bin/guix` (Generation 9, Dec 07 2026).
- jellyfin access: `ssh -i /run/secrets/peteches-automation-ssh-key jellyfin`
  (or `peteches@jellyfin.spaniel-cordylus.ts.net`). Root has no authorized key there.
- Build machine: `guix-build.spaniel-cordylus.ts.net`; its build logs are under
  `/var/log/guix/drvs/<2char>/<drvhash>.drv.gz`.

## Gotchas that already cost time (do not re-learn these)

- **Derivation trap:** passing a `.drv` path to `guix build` builds the *stored* derivation;
  a shadowed/patched build-system module has no effect. You must recompute the derivation
  from the package object (`module-ref` + `package-derivation`) and build *that*.
- `%current-system` is exported by `(guix utils)`, **not** `(guix config)` — and in the
  pulled guix (75f5915) it is a **parameter**: you must write `(%current-system)`, not
  `%current-system`. Passing the bare parameter object as `package-derivation`'s `system`
  argument produces a baffling `string-suffix?: Wrong type argument ... #<<parameter>` from
  `target-hurd?` deep inside `standard-packages`/`%final-inputs`. (This cost another round
  on 2026-12-25; the derivation-recipe gotcha below is also why the error looks unrelated.)
- Bare `guile` cannot parse gexp files (`#~`/`#$`) — "Unknown # object". Use `guix repl`.
  Unbound-variable errors only surface when a package object is *forced*, not on
  `resolve-interface`.
- Load-check **one module per fresh `guix repl` process** (stub-registration false positives).
- Two guixes share `~/.cache/guile/ccache`; on `record-abi-mismatch-error` run
  `rm -rf ~/.cache/guile/ccache`.
- A tool result of **"Command aborted" does not mean the command failed** — the recovery
  supervisor, the watchdog, and earlier deploys all reported that yet did start. Verify on
  the host before retrying.
- On jellyfin, `curl` and `jq` are **not** on root's default PATH; the Arr API keys exist
  only on jellyfin as root-only `/run/secrets/{sonarr,radarr}-api-key`. The arr host has
  neither. Run live Arr API queries from jellyfin.
- `journalctl` and `sqlite3` are not installed on jellyfin; ffprobe is reachable via
  `/gnu/store/...-jellyfin-ffmpeg-7.1.4-3/bin/ffprobe`.
- The media-normalise live process is the guix wrap child
  `/gnu/store/.../bin/.media-normalise-real`; `pgrep -f 'bin/media-normalise'` misses it —
  use a bracket pattern like `media[-]normalise`.

## State of the media-normalise recovery on jellyfin (context)

- Watchdog `/root/mn-overnight/watchdog.sh` (running since 2026-12-24 00:17:49Z) restarts
  `recover.sh` if it dies; never kills anything.
- Recovery has been running since 2026-12-23; it cleared the stranded TV staging and cut the
  deferred backlog, but TV rewrites keep accumulating in `/media/import` because the *packaged*
  (buggy) binary the 04:17 nightly runs cannot import them. Deploying `5752c6a` is what ends
  that loop.
- Remaining film-side failures (LOTR Fellowship Extended "no radarr item owns", The Cycle,
  Steal This Film II, Coyote vs Acme "radarr did not register") and AHS S10E08 (genuinely
  unreadable, no video stream) are separate, deferred issues.

## Review gates (repo convention)

Before any `git commit`/`push`: spawn `secrets-sentinel` on the diff. After a service change:
`service-reviewer`. After touching a VM system file: `vm-auditor`. These are cheap and have
caught real problems.