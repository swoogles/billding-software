// Family Feasts' service worker: the app opens with no signal.
//
// Pages and the app's own files come from the network when it answers within
// a few seconds, so everyone gets each new version on their next launch, and
// from the saved copy otherwise. Recipes themselves are kept by the app (in
// localStorage), so the API is never cached here.

const CACHE = 'feasts-shell-v1'
const SHELL = ['/', '/client.js', '/app.css', '/icon.svg', '/manifest.webmanifest']
const PATIENCE_MS = 3500

self.addEventListener('install', (event) => {
  event.waitUntil(
    caches.open(CACHE).then((cache) => cache.addAll(SHELL)).then(() => self.skipWaiting()),
  )
})

self.addEventListener('activate', (event) => {
  event.waitUntil(
    caches.keys()
      .then((keys) => Promise.all(keys.filter((key) => key !== CACHE).map((key) => caches.delete(key))))
      .then(() => self.clients.claim()),
  )
})

function shellKey(request) {
  // Every page is the same app; the router picks the view.
  return request.mode === 'navigate' ? '/' : new URL(request.url).pathname
}

async function fromNetwork(request) {
  const response = await fetch(request)
  // Only a real copy of our own file is kept: not a sign-in redirect, not an error page.
  if (response.ok && response.type === 'basic') {
    const copy = response.clone()
    caches.open(CACHE).then((cache) => cache.put(shellKey(request), copy))
  }
  return response
}

self.addEventListener('fetch', (event) => {
  const request = event.request
  const url = new URL(request.url)
  if (request.method !== 'GET' || url.origin !== self.location.origin) return
  if (url.pathname.startsWith('/api/') || url.pathname.startsWith('/auth/') || url.pathname === '/sw.js') return
  const isShell = request.mode === 'navigate' || SHELL.includes(url.pathname) || url.pathname.startsWith('/icons/')
  if (!isShell) return

  event.respondWith((async () => {
    const network = fromNetwork(request)
    const saved = await caches.match(shellKey(request))
    if (!saved) return network
    // A slow signal waits only so long before the saved copy is used.
    const timeout = new Promise((resolve) => setTimeout(() => resolve(saved), PATIENCE_MS))
    return Promise.race([network.catch(() => saved), timeout])
  })())
})
