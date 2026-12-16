(() => {
  const byId = id => document.getElementById(id);
  const status = byId("status");
  const time = ms => new Date(ms).toLocaleTimeString();
  let version = status.dataset.version;
  let expires = Date.parse(status.dataset.expires);
  let until = Number(status.dataset.until) * 1000;
  let running = false;
  let pending = false;
  let generation = 0;
  let notice = "";
  let next = 0;
  let lastAccuracy;

  function render() {
    const now = Date.now();
    const active = expires > now;
    if (now >= until) {
      running = false;
      notice = "Session expired. Reload to start a new session.";
      byId("reload").hidden = false;
    }
    byId("once").disabled = byId("start").disabled = pending || running || now >= until;
    const state = active ? "Shared until " + time(expires) + "." : "No recent location shared.";
    const accuracy = active && lastAccuracy != null ? " Accuracy ±" + Math.ceil(lastAccuracy) + " m." : "";
    const schedule = running ? " Updating while visible until " + time(until) + "." : "";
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
    const id = ++generation;
    const clearing = action === "clear";
    if (clearing) running = false;
    pending = true;
    byId("clear").disabled = clearing;
    notice = clearing ? "Clearing…" : "Finding your location…";
    render();
    try {
      let body = {};
      if (!clearing) {
        const position = await locate();
        if (id !== generation) return;
        if (document.hidden) throw new Error("Keep this page visible to share.");
        const {latitude, longitude, accuracy} = position.coords;
        body = {latitude, longitude, accuracy, captured: Math.floor(position.timestamp / 1000)};
      }
      const response = await fetch("/api/location/" + action, {
        method: "POST", redirect: "error", cache: "no-store",
        headers: {"Content-Type": "application/json", "X-Location-Version": clearing ? status.dataset.clear : version},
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
      running = result.periodic;
      next = Date.now() + 120000;
      notice = "";
      byId("reload").hidden = true;
    } catch (err) {
      if (id !== generation) return;
      running = false;
      byId("reload").hidden = false;
      notice = (err instanceof TypeError ? "Check your connection and reload to verify sharing." : err.message) +
        " Updates stopped. Any previous fix expires within 10 minutes.";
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
    if (running && !pending && !document.hidden && Date.now() >= next) send("update");
  }
  for (const action of ["once", "start", "clear"]) byId(action).onclick = () => send(action);
  document.addEventListener("visibilitychange", tick);
  window.addEventListener("pagehide", () => { generation++; pending = running = false; });
  window.addEventListener("pageshow", e => { if (e.persisted) location.reload(); });
  setInterval(tick, 5000);
  render();
})();
