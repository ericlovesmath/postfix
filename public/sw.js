const CACHE = "postfix";

self.addEventListener("install", (event) => {
  event.waitUntil(
    caches
      .open(CACHE)
      .then((cache) => cache.addAll(["./", "style.css", "elm.js", "manifest.json", "icon.png", "icon-192.png"])),
  );
});

// Answer from the cache straight away, so a slow network never holds up opening the app,
// and fetch a fresh copy in the background for next time.
self.addEventListener("fetch", (event) => {
  const fresh = refresh(event.request);
  event.waitUntil(fresh);
  event.respondWith(caches.match(event.request).then((cached) => cached || fresh));
});

async function refresh(request) {
  try {
    const response = await fetch(request, { cache: "no-cache" });
    if (response.ok) {
      const cache = await caches.open(CACHE);
      await cache.put(request, response.clone());
    }
    return response;
  } catch {
    return Response.error();
  }
}
