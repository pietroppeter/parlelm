// Starts the game and gives it what Elm cannot reach: storage, sharing and links.
(function () {
  var HISTORY = "parlelm-history";
  var THEME = "parlelm-theme";

  // The storage may be disabled: in that case the game works, but forgets
  function read(key) {
    try {
      return localStorage.getItem(key);
    } catch (e) {
      return null;
    }
  }

  function write(key, value) {
    try {
      localStorage.setItem(key, value);
    } catch (e) {}
  }

  function parse(json) {
    try {
      return JSON.parse(json);
    } catch (e) {
      return null;
    }
  }

  function applyTheme(theme) {
    document.documentElement.dataset.theme = theme;
    document.querySelector('meta[name="theme-color"]').content =
      theme === "dark" ? "#1d121e" : "#fffbe8";
  }

  var theme =
    read(THEME) ||
    (matchMedia("(prefers-color-scheme: dark)").matches ? "dark" : "light");
  applyTheme(theme);

  var app = Elm.Main.init({
    node: document.getElementById("main"),
    flags: {
      now: Date.now(),
      width: window.innerWidth,
      height: window.innerHeight,
      baseUrl: location.origin + location.pathname,
      hash: location.hash,
      isDark: theme === "dark",
      history: parse(read(HISTORY)),
    },
  });

  app.ports.saveHistory.subscribe(function (history) {
    write(HISTORY, JSON.stringify(history));
  });

  app.ports.saveTheme.subscribe(function (theme) {
    write(THEME, theme);
    applyTheme(theme);
  });

  window.addEventListener("storage", function (event) {
    if (event.key === HISTORY) app.ports.historyChanged.send(parse(event.newValue));
  });

  app.ports.setHash.subscribe(function (hash) {
    history.replaceState(null, "", location.pathname + location.search + hash);
  });

  window.addEventListener("hashchange", function () {
    app.ports.hashChanged.send(location.hash);
  });

  // Phones have a share sheet, elsewhere the text is copied
  app.ports.share.subscribe(function (text) {
    if (navigator.share && matchMedia("(pointer: coarse)").matches) {
      navigator.share({ text: text }).then(
        function () {
          app.ports.shared.send("shared");
        },
        function (error) {
          if (error.name === "AbortError") app.ports.shared.send("cancelled");
          else copy(text);
        }
      );
    } else {
      copy(text);
    }
  });

  function copy(text) {
    // The clipboard is only available over https
    var copied = navigator.clipboard
      ? navigator.clipboard.writeText(text)
      : Promise.reject();
    copied
      .catch(function () {
        if (!copyFromPage(text)) throw new Error("copy failed");
      })
      .then(
        function () {
          app.ports.shared.send("copied");
        },
        function () {
          app.ports.shared.send("failed");
        }
      );
  }

  function copyFromPage(text) {
    var area = document.createElement("textarea");
    area.value = text;
    area.style.position = "fixed";
    area.style.opacity = "0";
    document.body.appendChild(area);
    area.select();
    var done = document.execCommand("copy");
    area.remove();
    return done;
  }
})();
