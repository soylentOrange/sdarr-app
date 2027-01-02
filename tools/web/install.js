// Progress of the first download, and updates of the web app after the user has agreed
(() => {
  if (!("serviceWorker" in navigator)) return;
  const own = document.querySelector('meta[name="sdarr-app"]').dataset;
  const base = new URL("./", document.baseURI).href;
  const state = `sdarr-app:${new URL(base).pathname}:state`;
  const accepted = `${base}__accepted`;
  const worker = navigator.serviceWorker;
  const hadWorker = Boolean(worker.controller);
  let updating = false;
  let refused = false;
  let latest = null;

  const notice = document.createElement("div");
  notice.id = "notice";
  notice.setAttribute("role", "status");
  notice.hidden = true;

  function show(text, ...buttons) {
    const message = document.createElement("span");
    message.textContent = text;
    notice.replaceChildren(message, ...buttons.map(([label, action]) => {
      const button = document.createElement("button");
      button.type = "button";
      button.textContent = label;
      button.addEventListener("click", action);
      return button;
    }));
    notice.hidden = false;
  }
  const hide = () => { notice.hidden = true; };

  function offer() {
    const text = latest.version === own.version
      ? `An update of version ${own.version} is available.`
      : `Version ${latest.version} is available, you are using version ${own.version}.`;
    show(`${text} Save your results first, the app starts again after the update.`,
      ["Update", update], ["Later", hide]);
  }

  async function check() {
    if (updating || !worker.controller) return;
    try {
      const response = await fetch(`${base}version.json`, { cache: "no-store" });
      const found = await response.json();
      if (found.build === own.build || (latest && latest.build === found.build)) return;
      latest = found;
      offer();
    } catch (error) { /* offline */ }
  }

  // true for a service worker that was installed and is in use
  function finished(installing) {
    if (!installing) return Promise.resolve(false);
    return new Promise((resolve) => {
      const changed = () => {
        if (installing.state === "activated") resolve(true);
        if (installing.state === "redundant") resolve(false);
      };
      installing.addEventListener("statechange", changed);
      changed();
    });
  }

  async function update() {
    updating = true;
    show("Downloading the new version\u2026");
    try {
      await (await caches.open(state)).put(accepted, new Response(latest.build));
      const registration = await worker.getRegistration(base);
      // an installation that started before the user agreed is refused, see worker.js
      let installed = false;
      for (let attempt = 0; attempt === 0 || (refused && attempt < 3); attempt++) {
        refused = false;
        await registration.update();
        installed = await finished(registration.installing || registration.waiting);
      }
      if (!installed) throw new Error("The installation failed.");
      location.reload();
    } catch (error) {
      console.warn(error);
      updating = false;
      await caches.delete(state);
      show("The new version could not be downloaded. You can go on with this version.",
        ["Try again", update], ["Later", hide]);
    }
  }

  worker.addEventListener("message", (event) => {
    const message = event.data;
    if (!message || message.type !== "sdarr-app") return;
    if (message.state === "download" && (updating || message.build === own.build)) {
      const share = Math.floor(100 * message.share);
      show(`${updating ? "Downloading the new version" : "Downloading components"}: ${share} %`);
      if (!updating && message.share >= 1) hide();
    }
    if (message.state === "refused") refused = true;
    if (message.state === "active" && !updating && hadWorker) {
      if (message.build === own.build) {
        // the page was still loaded by the service worker of an earlier version
        location.reload();
      } else {
        show("The app was updated in another window.", ["Reload", () => location.reload()]);
      }
    }
  });
  worker.startMessages();

  document.addEventListener("DOMContentLoaded", () => {
    document.body.append(notice);
    if (worker.controller) worker.controller.postMessage({ type: "sdarr-app-check" });
    // ask the web browser to keep the files of an installed app
    if (matchMedia("(display-mode: standalone)").matches && navigator.storage && navigator.storage.persist) {
      navigator.storage.persist();
    }
    check();
  });
  window.addEventListener("online", check);
  setInterval(check, 60 * 60 * 1000);
})();
