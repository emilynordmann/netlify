// The install button, and the service worker that lets the app open without a signal.
{
  const box = document.getElementById('install'), go = document.getElementById('install-go'), how = document.getElementById('install-how');
  const ua = navigator.userAgent;
  const apple = /iPhone|iPad|iPod/.test(ua) || (/Macintosh/.test(ua) && navigator.maxTouchPoints > 1);
  const installed = matchMedia('(display-mode: standalone)').matches || navigator.standalone === true;
  let ask = null;

  box.hidden = installed;

  // iPhone and iPad have no install button for web pages, so give the steps straight away
  if (apple) {
    go.hidden = true;
    how.textContent = 'To install this on your iPhone or iPad, open the Share menu, choose Add to Home Screen, then tap Add. If you cannot see that option, open this page in Safari first. The hills still open without a signal; the links need one.';
  }

  // Chrome, Edge and most Android browsers hand over their own install prompt
  addEventListener('beforeinstallprompt', e => { e.preventDefault(); ask = e; });

  go.onclick = async () => {
    if (ask) {
      const p = ask;
      ask = null;                       // each prompt can be used once
      p.prompt();
      const { outcome } = await p.userChoice;
      if (outcome === 'accepted') how.textContent = 'Installing. Look for "Hill of the day" with your other apps.';
      return;
    }
    how.textContent = /Android/.test(ua)
      ? 'Open your browser\'s menu and choose Install app or Add to Home screen. If it is already installed, open it from your home screen.'
      : /Macintosh/.test(ua) && /Safari/.test(ua) && !/Chrom|Firefox/.test(ua)
        ? 'In Safari, open the File menu and choose Add to Dock.'
        : 'Your browser has not offered to install this page. Open it in Chrome or Edge and use the install icon in the address bar. If it is already installed, open it from your apps.';
  };

  addEventListener('appinstalled', () => { go.hidden = true; how.textContent = 'Installed. Look for "Hill of the day" with your other apps.'; });

  if ('serviceWorker' in navigator) navigator.serviceWorker.register('sw.js').catch(() => {});
}
