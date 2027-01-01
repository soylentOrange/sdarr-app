// Offline start and updates of the web app.
//
// make_installable.py places this file in front of the service worker of shinylive, and adds
// the files of the app with their checksums. All files of a version are kept in one cache. A new
// version is only installed after the user has agreed to it, see install.js.
(() => {
  const BUILD = "{{BUILD}}";
  const FILES = {{FILES}};

  const base = new URL("./", self.location).href;
  // other apps may be published for the same origin
  const prefix = `sdarr-app:${new URL(base).pathname}:`;
  const own = prefix + BUILD;
  const state = `${prefix}state`;
  const complete = `${base}__complete`;
  const accepted = `${base}__accepted`;

  const isComplete = async (name) => Boolean(await caches.match(complete, { cacheName: name }));

  // complete caches of other versions
  async function otherVersions() {
    const names = (await caches.keys()).filter(
      (name) => name.startsWith(prefix) && name !== own && name !== state
    );
    const found = await Promise.all(names.map(isComplete));
    return names.filter((_, i) => found[i]);
  }

  async function tell(message) {
    const pages = await self.clients.matchAll({ type: "window", includeUncontrolled: true });
    for (const page of pages) {
      if (page.url.startsWith(base)) page.postMessage({ type: "sdarr-app", build: BUILD, ...message });
    }
  }

  async function checksum(data) {
    const digest = await crypto.subtle.digest("SHA-256", data);
    return [...new Uint8Array(digest)].map((byte) => byte.toString(16).padStart(2, "0")).join("");
  }

  async function load(file, others) {
    // most of the files do not change between versions
    for (const name of others) {
      const response = await caches.match(base + file, { cacheName: name });
      if (response && (await checksum(await response.clone().arrayBuffer())) === FILES[file].sha256) {
        return response;
      }
    }
    for (const cache of ["no-cache", "reload"]) {
      const response = await fetch(base + file, { cache });
      if (!response.ok) continue;
      const data = await response.arrayBuffer();
      if ((await checksum(data)) === FILES[file].sha256) {
        const type = response.headers.get("Content-Type") || "application/octet-stream";
        return new Response(data, {
          headers: { "Content-Type": type, "Content-Length": String(data.byteLength) }
        });
      }
    }
    throw new Error(`${file} is not available for this version`);
  }

  // load all files, or none
  async function download() {
    if (await isComplete(own)) return;
    const others = await otherVersions();
    const waiting = Object.keys(FILES);
    const total = waiting.reduce((sum, file) => sum + FILES[file].size, 0);
    let loaded = 0;
    try {
      const cache = await caches.open(own);
      const next = async () => {
        while (waiting.length > 0) {
          const file = waiting.shift();
          await cache.put(base + file, await load(file, others));
          loaded += FILES[file].size;
          await tell({ state: "download", share: loaded / total });
        }
      };
      await Promise.all(Array.from({ length: 6 }, next));
      await cache.put(complete, new Response(BUILD));
    } catch (error) {
      await caches.delete(own);
      throw error;
    }
  }

  async function install() {
    if ((await otherVersions()).length > 0) {
      const answer = await caches.match(accepted, { cacheName: state });
      // the version in use is kept when the installation fails
      if (!answer || (await answer.text()) !== BUILD) {
        await tell({ state: "refused" });
        throw new Error("The update was not accepted yet.");
      }
      await download();
    } else {
      // the app also works without a cache, e.g. when there is no storage left
      await download().catch((error) => console.warn("The app can not be used offline.", error));
    }
    await self.skipWaiting();
  }

  async function activate() {
    await self.clients.claim();
    if (await isComplete(own)) {
      const names = await caches.keys();
      await Promise.all(
        names.filter((name) => name.startsWith(prefix) && name !== own).map((name) => caches.delete(name))
      );
    }
    await tell({ state: "active" });
  }

  function fileOf(request) {
    if (request.method !== "GET" && request.method !== "HEAD") return null;
    const url = new URL(request.url);
    const path = url.origin + url.pathname;
    if (!path.startsWith(base)) return null;
    const file = path.slice(base.length) || "index.html";
    return Object.hasOwn(FILES, file) ? file : null;
  }

  async function answer(request, file) {
    const response = await caches.match(base + file, { cacheName: own });
    if (!response) return fetch(request);
    return request.method === "HEAD" ? new Response(null, { headers: response.headers }) : response;
  }

  // the listeners of shinylive are not used for these events, they would delete the caches
  self.addEventListener("install", (event) => {
    event.stopImmediatePropagation();
    event.waitUntil(install());
  });
  self.addEventListener("activate", (event) => {
    event.stopImmediatePropagation();
    event.waitUntil(activate());
  });
  self.addEventListener("fetch", (event) => {
    const file = fileOf(event.request);
    if (file === null) return;
    event.stopImmediatePropagation();
    event.respondWith(answer(event.request, file));
  });
  // the web browser may have deleted the cache
  self.addEventListener("message", (event) => {
    if (event.data && event.data.type === "sdarr-app-check") {
      event.waitUntil(download().catch(() => {}));
    }
  });
})();

