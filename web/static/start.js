// Run by any browser, old ones too: it starts the page where the browser can run
// it, and says so where it cannot. Written the old way on purpose.
(function () {
  // the smallest program that uses the newest thing the rules are built with
  var newest = [0, 97, 115, 109, 1, 0, 0, 0, 1, 5, 1, 96, 0, 1, 123, 3, 2, 1, 0, 10, 10, 1, 8, 0, 65, 0, 253, 15, 253, 98, 11];
  var able = false;
  try {
    able = !!(window.BigInt && WebAssembly.compileStreaming && WebAssembly.validate(new Uint8Array(newest)));
  } catch (e) {}

  if (able) {
    var page = document.createElement("script");
    page.type = "module";
    // the files of one release go together: see sw.js
    page.src = "index.js?release=" + document.querySelector("meta[name=release]").content;
    document.body.appendChild(page);
    // the files of the page are kept, for when its server does not answer
    if (navigator.serviceWorker)
      addEventListener("load", function () {
        navigator.serviceWorker.register("sw.js").catch(function () {});
      });
    return;
  }

  // the language chosen on this browser before, or the browser's own
  var language = "";
  try {
    language = localStorage.getItem("language") || "";
  } catch (e) {}
  var italian = (language || navigator.language || "").indexOf("it") === 0;
  var said = italian
    ? [
        "Questo browser non può far funzionare Reactivegas",
        "Serve Safari 16.4 o successivo (su iPhone, iOS 16.4), Chrome 91 o successivo, oppure Firefox 89 o successivo, con WebAssembly attivo.",
        "Aggiorna il telefono o il browser, oppure apri questo indirizzo con un altro. Qui non è stato scritto né cancellato niente.",
      ]
    : [
        "This browser cannot run Reactivegas",
        "It needs Safari 16.4 or later (on an iPhone, iOS 16.4), Chrome 91 or later, or Firefox 89 or later, with WebAssembly switched on.",
        "Update the phone or the browser, or open this address with another. Nothing was written or deleted here.",
      ];
  document.documentElement.lang = italian ? "it" : "en";
  var main = document.createElement("main");
  var section = document.createElement("section");
  for (var i = 0; i < said.length; i++) {
    var line = document.createElement(i === 0 ? "h2" : "p");
    line.appendChild(document.createTextNode(said[i]));
    section.appendChild(line);
  }
  main.appendChild(section);
  document.body.appendChild(main);
})();
