// Keeps a copy of the app so it opens without a signal.
// With a connection it always asks the website first, so new articles and changes
// arrive on their own; there is no version number to update here.
const STORE = 'hills', FONTS = 'hills-fonts', HOME = new URL('./', self.registration.scope).href;
const FILES = ['./', 'hills-data.js', 'hills.js', 'install.js', 'manifest.webmanifest', 'icons/icon-192.png'];

self.addEventListener('install', e => {
  self.skipWaiting();
  e.waitUntil(caches.open(STORE).then(c => c.addAll(FILES.map(f => new Request(f, { cache: 'reload' })))));
});
self.addEventListener('activate', e => e.waitUntil(self.clients.claim()));

self.addEventListener('fetch', e => {
  const r = e.request, url = new URL(r.url);
  if (r.method !== 'GET') return;
  if (/^fonts\.(googleapis|gstatic)\.com$/.test(url.hostname)) return e.respondWith(font(r));
  if (!r.url.startsWith(HOME)) return;
  const key = r.mode === 'navigate' ? HOME : r.url;
  const net = fetch(r).then(async res => {
    if (res.ok) await (await caches.open(STORE)).put(key, res.clone());
    return res;
  });
  e.waitUntil(net.catch(() => {}));
  e.respondWith(newest(key, net));
});

// The website's copy, or the saved one if there is no answer within three seconds
async function newest(key, net) {
  const saved = await (await caches.open(STORE)).match(key);
  if (!saved) return net;
  return Promise.race([
    net.then(res => res.ok ? res : saved, () => saved),
    new Promise(done => setTimeout(done, 3000, saved)),
  ]);
}

async function font(r) {
  const c = await caches.open(FONTS), saved = await c.match(r);
  if (saved) return saved;
  const res = await fetch(r);
  if (res.ok) c.put(r, res.clone());
  return res;
}
