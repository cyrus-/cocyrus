# Moving purkinje's cocyrus from `/` to `/cocyrus/`

Files:

- `nginx-purkinje.conf`: replaces `/etc/nginx/sites-available/cocyrus.conf`
  (already symlinked from `sites-enabled`). It serves cocyrus under `/cocyrus/`
  (prefix stripped, `X-Forwarded-Prefix: /cocyrus`), the WebSocket at
  `/cocyrus/sync`, redirects `/` to `/cocyrus/`, serves the kill switch at
  `/sw.js`, keeps transitional `/api/*` (307 redirect) and `/sync` (proxy) for
  tabs still open on the old client, and has placeholder `/mergemageddon/`
  blocks for a daemon on 127.0.0.1:4343. The ACME, http-to-https and TLS
  parts are unchanged.
- `sw-root-killswitch.js`: served at `/sw.js`. The pre-move client registered
  `/sw.js` at scope `/`, which intercepts every navigation on the host. When a
  browser update-checks that registration it gets this file instead, which
  deletes the old caches (and root-path entries in cocyrus caches),
  unregisters itself and reloads the pages it controlled. New clients also
  call `update()` on any ancestor-scope registration, so browsers that only
  visit `/cocyrus/` pick up the kill switch too.

The new build also works at the root under the *current* nginx config (no
`X-Forwarded-Prefix` means cookie `Path=/` and `wsPath` `/sync`, exactly as
before), so code and nginx can be switched separately, code first.

What carries over: IndexedDB (`cocyrus-automerge`), localStorage and Cache
Storage are per-origin, not per-path, so the local Automerge copy, unsynced
edits, prefs and the offline sync config survive the move. The existing
`cocyrus_auth` cookie (`Path=/`) is still sent to `/cocyrus/*` and still
valid, so nobody has to log in again. New logins get `Path=/cocyrus`.

## Steps

Run from the Mac in the cocyrus checkout. `purkinje` is the ssh host alias
(add `-o ClearAllForwardings=yes` as usual). Use today's date for the
backup suffix.

1. **Build and test**

   ```sh
   git checkout cycommon && git submodule update --init
   make release test
   ```

2. **Back up the current deployment and nginx site** (on purkinje)

   ```sh
   ssh purkinje 'cp -a ~/.cocyrus/app ~/.cocyrus/app.bak-20261203 &&
                 cp -a ~/.cocyrus/daemon ~/.cocyrus/daemon.bak-20261203 &&
                 sudo cp -a /etc/nginx/sites-available/cocyrus.conf /root/cocyrus.conf.bak-20261203'
   ```

   (Keep the nginx backup out of `sites-available`. Nothing includes that
   directory, but `cocyrus.conf.bak-*` files there could be confused with
   live configs.)

3. **Deploy the new app and daemon** (still served at `/`)

   ```sh
   make deploy-remote REMOTE=purkinje      # rsyncs app + daemon, restarts cocyrus.service
   ```

   Check: <https://purkinje.eecs.umich.edu/> still works (sync dot "Live").
   Open tabs reload by themselves within ~4 s (buildVersion changed).

4. **Install the kill switch** (nothing serves it yet)

   ```sh
   scp deploy/sw-root-killswitch.js purkinje:/tmp/sw.js
   ssh purkinje 'sudo install -d -m 755 /var/www/purkinje-root &&
                 sudo install -m 644 /tmp/sw.js /var/www/purkinje-root/sw.js && rm /tmp/sw.js'
   ```

5. **Swap the nginx site, test, reload**

   ```sh
   scp deploy/nginx-purkinje.conf purkinje:/tmp/cocyrus.conf
   ssh purkinje 'sudo install -m 644 /tmp/cocyrus.conf /etc/nginx/sites-available/cocyrus.conf &&
                 sudo nginx -t && sudo systemctl reload nginx'
   ```

   If `nginx -t` fails, nginx is not reloaded: restore the backup
   (`sudo cp /root/cocyrus.conf.bak-20261203 /etc/nginx/sites-available/cocyrus.conf`)
   and investigate.

6. **Verify**

   ```sh
   curl -sI https://purkinje.eecs.umich.edu/ | grep -i -E '^HTTP|^location'         # 302 -> /cocyrus/
   curl -s  -o /dev/null -w '%{http_code}\n' https://purkinje.eecs.umich.edu/cocyrus/  # 200
   curl -s  https://purkinje.eecs.umich.edu/cocyrus/api/status                         # {"ok":false,"authRequired":true}
   curl -sI https://purkinje.eecs.umich.edu/sw.js | grep -i -E '^HTTP|cache-control'  # 200, no-cache
   curl -s  -o /dev/null -w '%{http_code}\n' https://purkinje.eecs.umich.edu/mergemageddon/  # 502 until that daemon exists
   ```

   In a browser: <https://purkinje.eecs.umich.edu/> lands on `/cocyrus/`,
   is logged in, the sync dot is "Live", and an edit shows up in
   `~/cocyrus-data/pages/` on purkinje. DevTools > Application > Service
   workers should list only `/cocyrus/`. On Android, the installed PWA
   (start URL `/`) keeps working through the redirect. Reinstall it from
   `/cocyrus/` to pick up the new start URL and scope.

7. **Later**: after a few weeks, delete the "Transitional" `/api/` and `/sync`
   blocks from the nginx site. Keep `/sw.js` (the kill switch) for good, or
   at least for months: browsers that haven't visited since the move still
   have the old worker.

The service restart is part of step 3 (`make deploy-remote` runs
`systemctl --user restart cocyrus.service`). The systemd unit and
`~/.cocyrus/daemon.env` need no changes.

## Rollback

- **nginx only** (code stays: the new build works at `/`):

  ```sh
  ssh purkinje 'sudo cp /root/cocyrus.conf.bak-20261203 /etc/nginx/sites-available/cocyrus.conf &&
                sudo nginx -t && sudo systemctl reload nginx'
  ```

  Sessions created after the move have a `Path=/cocyrus` cookie that `/`
  doesn't receive, so those browsers log in once more. Browsers that already
  ran the kill switch re-register the root worker on their next visit.

- **code too**:

  ```sh
  ssh purkinje 'cd ~/.cocyrus && rm -rf app daemon &&
                mv app.bak-20261203 app && mv daemon.bak-20261203 daemon &&
                systemctl --user restart cocyrus.service'
  ```

  The data directory (`~/cocyrus-data`) is untouched by either version's
  deployment, and both versions read the same Automerge store.
