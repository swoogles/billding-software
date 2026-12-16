(() => {
  const byId = id => document.getElementById(id);
  const status = byId("status");
  const time = ms => new Date(ms).toLocaleTimeString();
  let version = status.dataset.version;
  let expires = Date.parse(status.dataset.expires);
  let until = Number(status.dataset.until) * 1000;
  let ongoing = status.dataset.here === "true";
  let elsewhere = !ongoing && status.dataset.enabled === "true";
  let running = ongoing;
  let pending = false;
  let generation = 0;
  let notice = "";
  let next = 0;
  let lastAccuracy;

  function render() {
    const now = Date.now();
    const active = expires > now;
    if (!ongoing && now >= until) {
      running = false;
      notice = "Session expired. Reload to start a new session.";
      byId("reload").hidden = false;
    }
    byId("once").disabled = byId("start").disabled = pending || running || now >= until;
    byId("always").disabled = pending || ongoing || now >= until;
    const state = active ? "Latest fix expires at " + time(expires) + "." : "No recent location shared.";
    const accuracy = active && lastAccuracy != null ? " Accuracy ±" + Math.ceil(lastAccuracy) + " m." : "";
    const schedule = ongoing ? " Ongoing sharing is on for this browser." :
      elsewhere ? " Ongoing sharing is enabled on another browser." : running ? " Updating while visible until " + time(until) + "." : "";
    const message = notice || state + accuracy + schedule;
    if (status.textContent !== message) status.textContent = message;
  }

  function locate() {
    return new Promise((resolve, reject) => {
      if (!navigator.geolocation) return reject(new Error("Location is unavailable in this browser."));
      navigator.geolocation.getCurrentPosition(resolve,
        err => reject(new Error(err.code === 1 ? "Location permission denied. Check your browser settings." :
          "Could not get a fresh location. Try again.")),
        {enableHighAccuracy: true, maximumAge: 0, timeout: 15000});
    });
  }

  async function send(action) {
    if (action === "always" && !window.confirm(
      "Share precise location until you turn it off?\n\nThis browser will upload a fresh fix every two minutes while CB Buses or this page is visible and signed in. This replaces any other sharing device. Authorized agents can read the latest fix. Each fix expires within 10 minutes. Use Stop and clear location to turn this off.")) return;
    if (elsewhere && (action === "once" || action === "start") &&
        !window.confirm("Replace ongoing sharing on the other browser with this temporary share?")) return;
    const id = ++generation;
    const clearing = action === "clear";
    if (clearing) running = false;
    pending = true;
    byId("clear").disabled = clearing;
    notice = clearing ? "Clearing…" : "Finding your location…";
    render();
    try {
      let body = {};
      if (action === "refresh") {
        const check = await fetch("/api/location/device", {cache: "no-store", redirect: "error"});
        if (!check.ok) throw new Error("Device sharing is unavailable. Reload to check your settings.");
        const device = await check.json();
        if (id !== generation || document.hidden) return;
        version = device.version;
        status.dataset.clear = device.clearKey;
        body.version = version;
      }
      if (!clearing) {
        const position = await locate();
        if (id !== generation) return;
        if (document.hidden) throw new Error("Keep this page visible to share.");
        const {latitude, longitude, accuracy} = position.coords;
        body = {...body, latitude, longitude, accuracy, captured: Math.floor(position.timestamp / 1000)};
      }
      const response = await fetch("/api/location/" + action, {
        method: "POST", redirect: "error", cache: "no-store",
        headers: {"Content-Type": "application/json",
          ...(action === "always" ? {"X-Confirm-Continuous": "yes"} : {}), "X-Location-Version": clearing ? status.dataset.clear : version},
        body: JSON.stringify(body)
      });
      if (id !== generation) return;
      if (!response.ok) throw new Error("Sharing may have changed. Reload to check or clear it.");
      const result = await response.json();
      if (id !== generation) return;
      version = result.version;
      until = result.until * 1000;
      expires = Date.parse(result.expiresAt);
      lastAccuracy = body.accuracy;
      ongoing = action === "always" || action === "refresh";
      elsewhere = false;
      running = ongoing || result.periodic;
      next = Date.now() + 120000;
      notice = "";
      byId("reload").hidden = true;
    } catch (err) {
      if (id !== generation) return;
      running = false;
      byId("reload").hidden = false;
      notice = (err instanceof TypeError ? "Check your connection and reload to verify sharing." : err.message) +
        " Updates paused here. Reload to check sharing.";
    } finally {
      if (id === generation) {
        pending = false;
        byId("clear").disabled = false;
        render();
      }
    }
  }

  function tick() {
    render();
    if (running && !pending && !document.hidden && Date.now() >= next) send(ongoing ? "refresh" : "update");
  }
  for (const action of ["once", "start", "always", "clear"]) byId(action).onclick = () => send(action);
  document.addEventListener("visibilitychange", tick);
  window.addEventListener("pagehide", () => { generation++; pending = running = false; });
  window.addEventListener("pageshow", e => { if (e.persisted) location.reload(); });
  setInterval(tick, 5000);
  tick();
})();
