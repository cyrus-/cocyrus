// Minimal offline-first PWA Service Worker for cocyrus.
// Every URL is relative to this worker's registration scope, so the same file
// works at http://localhost:4242/ (scope "/") and behind a reverse proxy at
// https://host/cocyrus/ (scope "/cocyrus/").
// - Never caches <scope>api/* or <scope>sync.
// - Network-first (no-store) for app shell (index.html, styles.css, cocyrus.js) so
//   live reloads always load newly deployed builds immediately while keeping an
//   up-to-date offline copy for when your sync host is asleep or unreachable.
// - Cache-first for large Automerge vendor assets (automerge.wasm, automerge_vendor.js).

// v2: v1 caches belonged to the root-scoped worker that predates prefix support
// (they are dropped on activate, and by deploy/sw-root-killswitch.js).
const CACHE_PREFIX = "cocyrus-";
const SHELL_CACHE = "cocyrus-shell-v3";
const VENDOR_CACHE = "cocyrus-vendor-v2";

const SCOPE = self.registration.scope; // e.g. "https://host/cocyrus/"
const abs = (rel) => new URL(rel, SCOPE).href;
const SCOPE_PATH = new URL(SCOPE).pathname;

const SHELL_URLS = [
  "./",
  "index.html",
  "styles.css",
  "cocyrus.js",
  "manifest.webmanifest",
  "icon.svg",
  "icon-192.png",
  "icon-512.png",
].map(abs);

const VENDOR_URLS = ["automerge_vendor.js", "automerge.wasm"].map(abs);
const VENDOR_PATHS = new Set(VENDOR_URLS.map((u) => new URL(u).pathname));

self.addEventListener("install", (event) => {
  event.waitUntil(
    Promise.all([
      caches.open(SHELL_CACHE).then((c) => c.addAll(SHELL_URLS).catch(() => {})),
      caches.open(VENDOR_CACHE).then((c) => c.addAll(VENDOR_URLS).catch(() => {})),
    ]).then(() => self.skipWaiting())
  );
});

self.addEventListener("activate", (event) => {
  event.waitUntil(
    caches
      .keys()
      .then((keys) =>
        Promise.all(
          keys
            // Only our own stale caches: other apps on this origin have their own.
            .filter((k) => k.startsWith(CACHE_PREFIX) && k !== SHELL_CACHE && k !== VENDOR_CACHE)
            .map((k) => caches.delete(k))
        )
      )
      .then(() => self.clients.claim())
  );
});

self.addEventListener("fetch", (event) => {
  const req = event.request;
  if (req.method !== "GET") return;
  const url = new URL(req.url);
  if (url.origin !== self.location.origin) return;
  if (!url.pathname.startsWith(SCOPE_PATH)) return;
  const rel = url.pathname.slice(SCOPE_PATH.length);
  if (rel.startsWith("api/") || rel.startsWith("sync")) return;

  // Large Automerge WASM / vendor bundle: cache-first for instant mobile startup
  if (VENDOR_PATHS.has(url.pathname)) {
    event.respondWith(
      caches.open(VENDOR_CACHE).then((cache) =>
        cache.match(req).then((hit) => {
          if (hit) return hit;
          return fetch(req).then((resp) => {
            if (resp && resp.ok) cache.put(req, resp.clone());
            return resp;
          });
        })
      )
    );
    return;
  }

  // App shell (HTML/CSS/JS/icons): stale-while-revalidate for instant 0ms mobile
  // cold launch, refreshing cache in the background (buildVersion polling in the
  // app purges SHELL_CACHE before auto-reloading when a new release deploys).
  event.respondWith(
    caches.open(SHELL_CACHE).then((cache) =>
      cache.match(req).then((hit) => {
        const net = fetch(req, { cache: "no-store" })
          .then((resp) => {
            if (resp && resp.ok) cache.put(req, resp.clone());
            return resp;
          })
          .catch(() => hit || cache.match(abs("index.html")));
        if (hit) {
          event.waitUntil(net);
          return hit;
        }
        return net;
      })
    )
  );
});
