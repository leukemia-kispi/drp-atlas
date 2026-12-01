
// Appended to shinylive-sw.js by tools/build-shinylive.R: report each R
// package download to the pages, for the progress bar of loader.js. It only
// observes requests; shinylive's own fetch handler answers them.
self.addEventListener("fetch", function (event) {
  var match = /\/webr\/packages\/([^/]+)\/[^/]+\.tgz$/.exec(event.request.url);
  if (!match) return;
  var name = decodeURIComponent(match[1]);
  self.clients
    .matchAll({ includeUncontrolled: true })
    .then(function (clients) {
      clients.forEach(function (client) {
        client.postMessage({ type: "drp-package", name: name });
      });
    });
});
