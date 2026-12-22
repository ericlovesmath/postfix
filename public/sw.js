const CACHE = "postfix";

self.addEventListener("install", (event) => {
  self.skipWaiting();
  event.waitUntil(
    caches
      .open(CACHE)
      .then((cache) => cache.addAll(["./", "style.css", "elm.js", "manifest.json", "icon.png", "icon-192.png"])),
  );
});

self.addEventListener("fetch", (event) => {
  const cached = caches.match(event.request);
  const fresh = refresh(event.request, cached);
  event.waitUntil(fresh);
  event.respondWith(cached.then((response) => response || fresh));
});

const version = (response) => response.headers.get("etag") ?? response.headers.get("last-modified");

async function refresh(request, cached) {
  try {
    const response = await fetch(request, { cache: "no-cache" });
    if (response.ok) {
      const old = await cached;
      const cache = await caches.open(CACHE);
      await cache.put(request, response.clone());
      if (old && version(old) !== version(response)) {
        for (const client of await self.clients.matchAll()) client.postMessage("updated");
      }
    }
    return response;
  } catch {
    return Response.error();
  }
}
