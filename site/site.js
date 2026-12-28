// Optional: show the latest version and point Download at the right file for this computer.
// Without JavaScript every Download button opens the releases page.
(function () {
  var os = /Win/i.test(navigator.platform) ? 'win' : /Mac/i.test(navigator.platform) ? 'mac' : /Linux|X11/i.test(navigator.platform) ? 'linux' : '';
  var names = { win: 'Windows', mac: 'macOS', linux: 'Linux' };
  fetch('https://api.github.com/repos/mbsai/plotwise/releases/latest', { headers: { Accept: 'application/vnd.github+json' } })
    .then(function (r) { return r.ok ? r.json() : null; })
    .then(function (rel) {
      if (!rel || !rel.assets) return;
      var pick = function (re) { return rel.assets.filter(function (a) { return re.test(a.name) && !/\.sig$|\.json$|\.tar\.gz$/.test(a.name); })[0]; };
      var asset = os === 'win' ? pick(/setup\.exe$/) : os === 'mac' ? pick(/\.dmg$/) : os === 'linux' ? pick(/\.AppImage$/) : null;
      var v = (rel.tag_name || '').replace(/^v/, '');
      document.querySelectorAll('[data-version]').forEach(function (el) {
        el.textContent = 'Version ' + v + (os ? ' for ' + names[os] + ' (also available for the other systems)' : ': Windows, macOS and Linux');
      });
      if (asset) document.querySelectorAll('.btn[data-dl]').forEach(function (el) { el.href = asset.browser_download_url; });
    })
    .catch(function () {});
})();
