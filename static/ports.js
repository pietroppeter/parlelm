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

  // The style in the address, such as ?stile=hokusai, or null for the default one
  var style = Stili.fromQuery(location.search);

  // The address of the game in what is shared, which may keep the style
  var baseUrl = location.origin + location.pathname;
  if (style && style.look.link === "stile") baseUrl += "?" + Stili.toQuery(style);

  function applyTheme(theme) {
    var root = document.documentElement;
    var colors = (style || Stili.byId("oggi"))[theme];
    var look = style && style.look;
    root.dataset.theme = theme;
    document.querySelector('meta[name="theme-color"]').content = colors.background;
    if (!look) return;
    root.style.setProperty("--background", colors.background);
    root.style.setProperty("--ink", colors.ink);
    root.style.setProperty("--typed", colors.typed);
    root.style.setProperty("--typed-line", colors.typedLine);
    root.style.setProperty("--beat", 36000 / look.speed + "ms");
  }

  var theme =
    Stili.themeOf(location.search) ||
    read(THEME) ||
    (matchMedia("(prefers-color-scheme: dark)").matches ? "dark" : "light");
  applyTheme(theme);

  var app = Elm.Main.init({
    node: document.getElementById("main"),
    flags: {
      now: Date.now(),
      width: window.innerWidth,
      height: window.innerHeight,
      baseUrl: baseUrl,
      hash: location.hash,
      isDark: theme === "dark",
      style: style && Stili.forElm(style),
      styleQuery: style ? Stili.toQuery(style) : "",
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

  // Players of Parle reported that Firefox for Android shares an empty message when
  // there is only text: https://github.com/pietroppeter/wordle-it/issues/22
  var isFirefoxOnAndroid =
    /Android/.test(navigator.userAgent) && /Firefox/.test(navigator.userAgent);

  // Phones have a share sheet, elsewhere the text is copied
  app.ports.share.subscribe(function (text) {
    if (navigator.share && !isFirefoxOnAndroid && matchMedia("(pointer: coarse)").matches) {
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
