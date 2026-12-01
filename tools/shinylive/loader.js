// Loading screen of the shinylive build: shows how far R, its packages and
// the app have loaded, and hides once the app has drawn its first view.
//
// Progress comes from what the page can observe:
// 1. R (WebAssembly) has started: shinylive relays the R startup banner to
//    the console.
// 2. R packages: the service worker reports each package download (see
//    sw-progress.js); loader-packages.json holds their sizes. Without these
//    reports (e.g. while an older service worker is still active) the bar
//    advances on an estimate instead.
// 3. The app has started: Shiny has connected in shinylive's app frame.
// 4. The first view is drawn: a plot or an output message has rendered.
(function () {
  "use strict";

  // phase -> [start, end] of the bar in percent
  var PHASES = {
    r: [0, 15, "Starting R in your browser"],
    packages: [15, 80, "Loading R packages"],
    app: [80, 92, "Starting the app"],
    view: [92, 100, "Drawing the first view"],
  };
  var STALL_MS = 90000;

  var started = Date.now();
  var phase = "r";
  var shown = 0; // percent on the bar, never decreases
  var lastProgress = Date.now();
  var lastError = null;
  // Errors that usually stop R. Browsers can log them and still recover
  // (Safari does with stack overflows), so they are reported only once
  // loading has not moved for FATAL_MS since, and withdrawn on progress.
  var FATAL =
    /Maximum call stack|RangeError|out of memory|RuntimeError|Aborted\(/i;
  var FATAL_MS = 30000;
  var fatal = false;
  var fatalAt = 0;
  var IOS =
    /iPad|iPhone|iPod/.test(navigator.userAgent) ||
    (navigator.platform === "MacIntel" && navigator.maxTouchPoints > 1);
  var sizes = null; // package name -> bytes
  var totalBytes = 0;
  var loadedBytes = 0;
  var seen = {};
  var appFrame = null;
  var connectedAt = null;
  var downloadedAt = null; // all packages downloaded; R installs them next
  var idleSince = null;
  var done = false;

  function el(id) {
    return document.getElementById(id);
  }

  // asymptotic estimate for phases without a measurable fraction
  function estimate(ms, halfLife) {
    return 1 - Math.pow(0.5, ms / halfLife);
  }

  var phaseStarted = Date.now();
  function setPhase(next) {
    if (done || next === phase) return;
    var order = ["r", "packages", "app", "view"];
    if (order.indexOf(next) < order.indexOf(phase)) return;
    phase = next;
    phaseStarted = Date.now();
    progressed();
  }

  // loading moved on: an earlier error was not fatal after all
  function progressed() {
    lastProgress = Date.now();
    fatal = false;
  }

  function fraction() {
    var since = Date.now() - phaseStarted;
    if (phase === "packages" && totalBytes > 0 && loadedBytes > 0) {
      // downloads fill 80% of the phase, installing them the rest
      if (loadedBytes < totalBytes) return 0.8 * (loadedBytes / totalBytes);
      if (!downloadedAt) downloadedAt = Date.now();
      return 0.8 + 0.2 * 0.9 * estimate(Date.now() - downloadedAt, 6000);
    }
    if (phase === "packages") return 0.9 * estimate(since, 15000);
    if (phase === "r") return 0.9 * estimate(since, 4000);
    return 0.9 * estimate(since, 3000);
  }

  function mb(bytes) {
    return (bytes / 1048576).toFixed(0) + " MB";
  }

  function render() {
    if (done) return;
    var p = PHASES[phase];
    var target = p[0] + (p[1] - p[0]) * fraction();
    if (target > shown) {
      shown = target;
    }
    el("drp-loader-fill").style.width = shown.toFixed(1) + "%";
    el("drp-loader-bar").setAttribute("aria-valuenow", Math.round(shown));
    var label = p[2];
    if (phase === "packages" && downloadedAt) {
      label = "Installing R packages";
    } else if (phase === "packages" && totalBytes > 0 && loadedBytes > 0) {
      label += " · " + mb(loadedBytes) + " of " + mb(totalBytes);
    }
    el("drp-loader-phase").textContent = label;
    el("drp-loader-percent").textContent = Math.floor(shown) + "%";
    var secs = Math.round((Date.now() - started) / 1000);
    el("drp-loader-time").textContent = secs + " s";

    var now = Date.now();
    var failed = fatal && now - Math.max(fatalAt, lastProgress) > FATAL_MS;
    var stalled = failed || now - lastProgress > STALL_MS;
    el("drp-loader-stalled").hidden = !stalled;
    el("drp-loader-stalled-text").textContent = !failed
      ? "This is taking longer than expected."
      : IOS && /call stack|RangeError/i.test(lastError || "")
        ? "R ran out of memory for nested calls, which iPhones and iPads " +
          "allow only little of. Please open the app on a computer."
        : "The app could not start.";
    if (stalled && lastError) {
      el("drp-loader-error").textContent = lastError;
    }
  }

  function close() {
    var overlay = el("drp-loader");
    if (!overlay) return;
    stopTour();
    overlay.classList.add("is-done");
    setTimeout(function () {
      overlay.remove();
    }, 400);
  }

  function finish() {
    if (done) return;
    shown = 100;
    render();
    done = true;
    // someone reading the walk-through opens the app when they are ready
    if (tourUsed) {
      el("drp-loader-phase").textContent = "Ready";
      var open = el("drp-loader-open");
      open.hidden = false;
      open.focus();
    } else {
      close();
    }
  }

  // walk-through: one slide at a time, advancing on its own until the
  // reader steps through it
  var TOUR_MS = 7000;
  var slides = [];
  var current = 0;
  var tourUsed = false;
  var tourTimer = null;
  var dots = null;

  function show(i) {
    current = (i + slides.length) % slides.length;
    slides.forEach(function (slide, j) {
      slide.hidden = j !== current;
      slide.classList.toggle("is-active", j === current);
      dots.children[j].setAttribute("aria-current", j === current);
    });
    restartTour();
  }
  function restartTour() {
    stopTour();
    if (!tourUsed && !done) {
      tourTimer = setTimeout(function () {
        show(current + 1);
      }, TOUR_MS);
    }
  }
  function stopTour() {
    clearTimeout(tourTimer);
  }
  function step(delta) {
    tourUsed = true;
    show(current + delta);
  }

  // this script runs in the page head: set up once the slides exist
  function initTour() {
    slides = Array.prototype.slice.call(
      document.querySelectorAll(".drp-tour-slide"),
    );
    dots = el("drp-tour-dots");
    if (!slides.length || !dots) return;
    slides.forEach(function (slide, i) {
      var dot = document.createElement("button");
      dot.type = "button";
      dot.setAttribute(
        "aria-label",
        "Show " + slide.querySelector("h2").textContent,
      );
      dot.addEventListener("click", function () {
        tourUsed = true;
        show(i);
      });
      dots.appendChild(dot);
    });

    el("drp-tour-prev").addEventListener("click", function () {
      step(-1);
    });
    el("drp-tour-next").addEventListener("click", function () {
      step(1);
    });
    document.addEventListener("keydown", function (e) {
      if (!el("drp-loader")) return;
      if (e.key === "ArrowRight") step(1);
      if (e.key === "ArrowLeft") step(-1);
    });
    // pause while the pointer or focus is on the walk-through
    var tour = el("drp-tour");
    tour.addEventListener("mouseenter", stopTour);
    tour.addEventListener("mouseleave", restartTour);
    tour.addEventListener("focusin", stopTour);
    tour.addEventListener("focusout", restartTour);
    show(0);
  }
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", initTour);
  } else {
    initTour();
  }

  // 1. the R startup banner
  var log = console.log;
  console.log = function () {
    var text = String(arguments[0] || "");
    if (phase === "r" && /^preload echo:R version/.test(text)) {
      setPhase("packages");
    }
    return log.apply(console, arguments);
  };
  var error = console.error;
  console.error = function () {
    var text = String(arguments[0] || "");
    // R warnings are relayed as "preload error:" too; keep only errors
    if (/error/i.test(text) && !/^preload error:\s*(Warning|\s)/.test(text)) {
      setError(text.replace(/^preload error:\s*/, ""));
    }
    return error.apply(console, arguments);
  };
  function setError(text) {
    lastError = text;
    if (FATAL.test(text)) {
      fatal = true;
      fatalAt = Date.now();
    }
  }
  window.addEventListener("error", function (e) {
    setError(e.message);
  });
  window.addEventListener("unhandledrejection", function (e) {
    setError(String((e.reason && e.reason.message) || e.reason));
  });

  // 2. package downloads reported by the service worker
  function onPackage(name) {
    if (seen[name]) return;
    seen[name] = true;
    setPhase("packages");
    progressed();
    if (sizes && sizes[name]) loadedBytes += sizes[name];
  }
  if ("serviceWorker" in navigator) {
    navigator.serviceWorker.addEventListener("message", function (e) {
      if (e.data && e.data.type === "drp-package") onPackage(e.data.name);
    });
    navigator.serviceWorker.startMessages();
  }
  fetch("loader-packages.json")
    .then(function (r) {
      return r.ok ? r.json() : null;
    })
    .then(function (json) {
      if (!json) return;
      sizes = json;
      totalBytes = 0;
      loadedBytes = 0;
      Object.keys(json).forEach(function (name) {
        totalBytes += json[name];
        if (seen[name]) loadedBytes += json[name];
      });
    })
    .catch(function () {});

  // 3./4. the app in shinylive's frame
  function watchApp() {
    if (!appFrame || !appFrame.isConnected) {
      appFrame = document.querySelector("#root iframe");
    }
    var win = appFrame && appFrame.contentWindow;
    var doc;
    try {
      doc = win && win.document;
    } catch (e) {
      return;
    }
    if (!doc || !win.Shiny) return;
    setPhase("app");
    var app = win.Shiny.shinyapp;
    if (app && app.isConnected && app.isConnected()) {
      if (!connectedAt) connectedAt = Date.now();
      setPhase("view");
      // Done once a plot is drawn and the app has been idle briefly (output
      // messages do not count: at startup some show until the inputs are
      // filled in), or after a while without a plot, e.g. on an error.
      var drawn = doc.querySelector(".html-widget-output svg");
      var busy = doc.documentElement.classList.contains("shiny-busy");
      idleSince = busy ? null : idleSince || Date.now();
      var idle = idleSince && Date.now() - idleSince > 300;
      if (idle && (drawn || Date.now() - connectedAt > 20000)) {
        finish();
      }
    }
  }

  var timer = setInterval(function () {
    if (done) {
      clearInterval(timer);
      return;
    }
    watchApp();
    render();
  }, 200);

  document.addEventListener("click", function (e) {
    if (e.target && e.target.id === "drp-loader-reload") {
      location.reload();
    }
    if (e.target && e.target.id === "drp-loader-open") {
      close();
    }
  });
})();
