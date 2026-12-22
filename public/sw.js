const CACHE = "postfix";

self.addEventListener("install", (event) => {
  event.waitUntil(
    caches.open(CACHE).then((cache) => cache.addAll(["./", "style.css", "elm.js", "manifest.json", "icon.png"])),
  );
});

self.addEventListener("fetch", (event) => event.respondWith(respond(event.request)));

async function respond(request) {
  try {
    const response = await fetch(request, { cache: "no-cache" });
    if (response.ok) {
      const cache = await caches.open(CACHE);
      await cache.put(request, response.clone());
    }
    return response;
  } catch {
    return caches.match(request);
  }
}
