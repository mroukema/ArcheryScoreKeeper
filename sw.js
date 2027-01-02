// Keeps a copy of the app in the browser so it opens without a connection.
//
// The deploy workflow replaces __VERSION__ on every release. The browser then
// sees a changed file, downloads the whole new version in the background, and
// uses it the next time the app is opened. If any file fails to download, the
// old version stays in use.

var PREFIX = "archery-score-keeper-";
var CACHE = PREFIX + "__VERSION__";
var FILES = ["./", "elm.js", "style.css", "bear-target-face.svg", "squirrel-target-face.svg"];

self.addEventListener("install", function (event) {
    event.waitUntil(
        caches
            .open(CACHE)
            .then(function (cache) {
                // "reload" skips the browser's own cache, which may be out of date.
                return cache.addAll(
                    FILES.map(function (file) {
                        return new Request(file, { cache: "reload" });
                    })
                );
            })
            .then(function () {
                return self.skipWaiting();
            })
    );
});

self.addEventListener("activate", function (event) {
    // Other sites on the same github.io address share this storage, so only
    // remove this app's old versions.
    event.waitUntil(
        caches.keys().then(function (names) {
            return Promise.all(
                names
                    .filter(function (name) {
                        return name.startsWith(PREFIX) && name !== CACHE;
                    })
                    .map(function (name) {
                        return caches.delete(name);
                    })
            );
        })
    );
});

self.addEventListener("fetch", function (event) {
    if (event.request.method !== "GET") {
        return;
    }

    var wanted = event.request.mode === "navigate" ? "./" : event.request;

    event.respondWith(
        caches
            .open(CACHE)
            .then(function (cache) {
                return cache.match(wanted);
            })
            .then(function (saved) {
                return saved || fetch(event.request);
            })
    );
});
