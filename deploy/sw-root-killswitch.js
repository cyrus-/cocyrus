// Root-scope service-worker kill switch for purkinje.eecs.umich.edu.
//
// Before cocyrus moved under /cocyrus/, browsers registered /sw.js with scope "/".
// That worker intercepts every navigation on the origin (falling back to a cached
// /index.html), so it would hijack /cocyrus/, /mergemageddon/, ... nginx now
// serves THIS file at /sw.js. When a browser update-checks the old registration
// (on any navigation it controls, or when the new cocyrus client calls
// registration.update() on ancestor-scope registrations), this version installs,
// deletes the old worker's caches, unregisters itself and reloads the pages it
// controlled so they come back up uncontrolled (or under their own /cocyrus/ SW).
//
// It deliberately has no fetch handler (requests go straight to the network).
// Cache Storage is per-origin and shared with the new /cocyrus/ worker (and any
// other app), so it only drops the old worker's v1 caches and prunes entries for
// root-mounted URLs from cocyrus caches (a v2 worker registered at "/" between
// deploying the new build and switching nginx caches "/", "/cocyrus.js", ...);
// /cocyrus/ entries are left alone.

const LEGACY_CACHES = ["cocyrus-shell-v1", "cocyrus-vendor-v1"];
const KEEP_PREFIX = "/cocyrus/";

async function cleanCaches() {
  await Promise.all(LEGACY_CACHES.map((k) => caches.delete(k)));
  for (const name of await caches.keys()) {
    if (!name.startsWith("cocyrus-")) continue;
    const cache = await caches.open(name);
    for (const req of await cache.keys()) {
      if (!new URL(req.url).pathname.startsWith(KEEP_PREFIX)) await cache.delete(req);
    }
  }
}

self.addEventListener("install", () => self.skipWaiting());

self.addEventListener("activate", (event) => {
  event.waitUntil(
    (async () => {
      try {
        await cleanCaches();
      } catch (_) {
        /* best effort */
      }
      const clients = await self.clients.matchAll({ type: "window" });
      await self.registration.unregister();
      for (const client of clients) {
        try {
          await client.navigate(client.url);
        } catch (_) {
          /* client gone or not navigable: it will pick up the change on next load */
        }
      }
    })()
  );
});
