// Run by any browser, old ones too: it starts the page where the browser can run
// it, and says so where it cannot. Written the old way on purpose.
//
// A later release closes the identity that is kept here with a lock: under
// "identity", which this one cannot open. Beside it this page would welcome
// somebody new, or write an identity in the clear. So it does not start where
// that is there, and it makes room while the lock is being put:
//
// - each page that runs holds the browser's lock "reactivegas", shared with the
//   others: who asks for it alone gets it once no page runs any more;
// - "locking" or "identity" written by another window stops this one, which
//   loads again and finds what there is to say. Nothing kept is touched.
(function () {
  // the smallest program that uses the newest thing the rules are built with
  var newest = [0, 97, 115, 109, 1, 0, 0, 0, 1, 5, 1, 96, 0, 1, 123, 3, 2, 1, 0, 10, 10, 1, 8, 0, 65, 0, 253, 15, 253, 98, 11];
  var able = false;
  try {
    able = !!(window.BigInt && WebAssembly.compileStreaming && WebAssembly.validate(new Uint8Array(newest)));
  } catch (e) {}

  var kept = function (name) {
    try {
      return localStorage.getItem(name);
    } catch (e) {
      return null;
    }
  };

  // the language chosen on this browser before, or the browser's own
  var italian = (kept("language") || navigator.language || "").indexOf("it") === 0;
  // A title and what follows it, in place of the page, and what can be done
  var say = function (said, name, act) {
    document.documentElement.lang = italian ? "it" : "en";
    var main = document.createElement("main");
    var section = document.createElement("section");
    for (var i = 0; i < said.length; i++) {
      var line = document.createElement(i === 0 ? "h2" : "p");
      line.appendChild(document.createTextNode(said[i]));
      section.appendChild(line);
    }
    if (name) {
      var button = document.createElement("button");
      button.type = "button";
      button.appendChild(document.createTextNode(name));
      button.onclick = function () {
        button.disabled = true;
        act();
      };
      section.appendChild(button);
    }
    main.appendChild(section);
    document.body.appendChild(main);
  };

  if (!able)
    return say(
      italian
        ? [
            "Questo browser non può far funzionare Reactivegas",
            "Serve Safari 16.4 o successivo (su iPhone, iOS 16.4), Chrome 91 o successivo, oppure Firefox 89 o successivo, con WebAssembly attivo.",
            "Aggiorna il telefono o il browser, oppure apri questo indirizzo con un altro. Qui non è stato scritto né cancellato niente.",
          ]
        : [
            "This browser cannot run Reactivegas",
            "It needs Safari 16.4 or later (on an iPhone, iOS 16.4), Chrome 91 or later, or Firefox 89 or later, with WebAssembly switched on.",
            "Update the phone or the browser, or open this address with another. Nothing was written or deleted here.",
          ]
    );

  // the files of the page are kept, for when its server does not answer
  var keepFiles = function () {
    navigator.serviceWorker.register("sw.js").catch(function () {});
  };
  var run = function () {
    var page = document.createElement("script");
    page.type = "module";
    // the files of one release go together: see sw.js
    page.src = "index.js?release=" + document.querySelector("meta[name=release]").content;
    document.body.appendChild(page);
    if (navigator.serviceWorker) {
      // waited for another window, it may be loaded already
      if (document.readyState === "complete") keepFiles();
      else addEventListener("load", keepFiles);
    }
  };

  var again = function () {
    location.reload();
  };
  // The server's page with all its files, as the page itself asks for it
  // (openNewestImpl in Browser.js). If they do not come, this is said again
  var openNewest = function () {
    var keeper = navigator.serviceWorker && navigator.serviceWorker.controller;
    if (!keeper) return again();
    var channel = new MessageChannel();
    var stopped = setTimeout(again, 5000);
    channel.port1.onmessage = function (e) {
      clearTimeout(stopped);
      if (e.data === "coming") stopped = setTimeout(again, 150000);
      else again();
    };
    keeper.postMessage("newest", [channel.port2]);
  };

  addEventListener("storage", function (e) {
    if ((e.key === "identity" || e.key === "locking") && e.newValue !== null) again();
  });
  if (kept("identity") !== null)
    return say(
      italian
        ? [
            "Questa pagina è troppo vecchia",
            "La tua identità è qui, chiusa con un blocco che solo la pagina più nuova sa aprire. Non hai perso niente.",
            "Se vedi ancora questo messaggio, il server non risponde o non ha ancora la pagina nuova: riprova più tardi.",
          ]
        : [
            "This page is too old",
            "Your identity is here, closed with a lock that only the newest page can open. Nothing is lost.",
            "If you still read this afterwards, the server does not answer or has not the newest page yet: try again later.",
          ],
      italian ? "Apri la più nuova" : "Open the newest",
      openNewest
    );

  var elsewhere = function () {
    say(
      italian
        ? [
            "Un'altra finestra sta chiudendo la tua identità",
            "Finisci là: questa finestra la puoi chiudere. Non hai perso niente.",
          ]
        : [
            "Another window is closing your identity with a lock",
            "Finish there: you can close this window. Nothing is lost.",
          ],
      italian ? "Apri di nuovo" : "Open again",
      again
    );
  };
  // Where nothing says that the lock is being put the page starts at once, as
  // the browser loads it; "locking" left by a window that gave up does not stop it
  var said = kept("locking"), running = said === null;
  if (!navigator.locks) return Date.now() - Number(said) < 120000 ? elsewhere() : run();
  if (running) run();
  // A browser that does not answer about its locks does not stop the page
  var start = function () {
    clearTimeout(unanswered);
    if (running) return;
    running = true;
    run();
  };
  var unanswered = setTimeout(start, 3000);
  navigator.locks
    .request("reactivegas", { mode: "shared", ifAvailable: true }, function (mine) {
      if (mine) {
        start();
        // held until the window is closed or loads another page
        return new Promise(function () {});
      }
      clearTimeout(unanswered);
      if (running) return again();
      running = true;
      elsewhere();
    })
    .catch(start);
})();
