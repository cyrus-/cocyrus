// Minimal offline-first PWA Service Worker for cocyrus.
// - Never caches /api/* or /sync.
// - Network-first (no-store) for app shell (index.html, styles.css, cocyrus.js) so
//   live reloads always load newly deployed builds immediately while keeping an
//   up-to-date offline copy for when your sync host is asleep or unreachable.
// - Cache-first for large Automerge vendor assets (automerge.wasm, automerge_vendor.js).

const SHELL_CACHE = "cocyrus-shell-v1";
const VENDOR_CACHE = "cocyrus-vendor-v1";

const SHELL_URLS = [
  "/",
  "/index.html",
  "/styles.css",
  "/cocyrus.js",
  "/manifest.webmanifest",
  "/icon.svg",
  "/icon-192.png",
  "/icon-512.png",
];

const VENDOR_URLS = [
  "/automerge_vendor.js",
  "/automerge.wasm",
];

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
    caches.keys().then((keys) =>
      Promise.all(
        keys
          .filter((k) => k !== SHELL_CACHE && k !== VENDOR_CACHE)
          .map((k) => caches.delete(k))
      )
    ).then(() => self.clients.claim())
  );
});

self.addEventListener("fetch", (event) => {
  const req = event.request;
  if (req.method !== "GET") return;
  const url = new URL(req.url);
  if (url.origin !== self.location.origin) return;
  if (url.pathname.startsWith("/api/") || url.pathname.startsWith("/sync")) return;

  // Large Automerge WASM / vendor bundle: cache-first for instant mobile startup
  if (url.pathname === "/automerge.wasm" || url.pathname === "/automerge_vendor.js") {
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

  // App shell (HTML/CSS/JS/icons): network-first so deployments reload immediately,
  // falling back cleanly to cache when offline or host is asleep.
  event.respondWith(
    fetch(req, { cache: "no-store" })
      .then((resp) => {
        if (resp && resp.ok) {
          const copy = resp.clone();
          caches.open(SHELL_CACHE).then((cache) => cache.put(req, copy));
        }
        return resp;
      })
      .catch(() =>
        caches.open(SHELL_CACHE).then((cache) =>
          cache.match(req).then((hit) => hit || cache.match("/index.html"))
        )
      )
  );
});
