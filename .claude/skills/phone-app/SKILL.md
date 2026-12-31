---
name: phone-app
description: What the Reactivegas web page needs before it can run inside an Android or iOS app. Use when wrapping the page in a phone shell such as Capacitor, or when working on issue #193, a page that does not come from the group's server.
---

# The Reactivegas page in a phone app

The page in `web/` already runs the Haskell rules as WebAssembly. An app would
install the page's files on the phone, so the group's server no longer sends them:
see issue #193. How to build, test and distribute such an app is general and not
repeated here; a working example is `mobile/` in
https://github.com/paolino/air-gap-signer/pull/80.

What follows was read in the source on 31 December 2026. No app has been built.

An app serves the page from its own address, `https://localhost` on Android and
`capacitor://localhost` on iOS. The page takes its own address for the server's:

1. **Requests are relative** (`/challenges`, `/sessions`, `/groups/…`). They need
   the address of the group's server in front.
2. **The sign-in proof names the host.** `Server.purs` signs `Browser.host`,
   which is `location.host`. It must be the host of the server spoken to. Do not
   make the server accept `localhost`: the name is there so that a proof given
   to one server is of no use at another.
3. **Other uses of `Browser.origin`**: `Carry`, `Groups`, `Joining`, `State` and
   `Server`. An invitation made in the app must carry the server's address.
4. **The server must answer another origin.** No CORS headers were found in
   `coordinator/`. Allow exactly the two addresses above, and the headers
   `Authorization`, `Content-Type` and `Reactivegas-Reads`. Native HTTP avoids
   CORS, but `Browser.js` reads answers piece by piece and times their silence.
5. **The service worker** (`sw.js`) should not be registered: the files are
   installed.
6. **Alerts** use Web Push, which web views do not have. Leave them out of a first
   version; `Alerts.js` should then answer `unable`.
7. **Releases go together.** The server refuses a page that is too old (`READS` in
   `Browser.js`), and an app is updated later than the server. "Open the newest
   page" has to become "update the app".
8. **Identities** are in `localStorage`, copies of the groups in IndexedDB, both by
   address. The browser's do not appear in the app: people carry them over with the
   file or the copy on the server. Turn off Android's backup.
9. **Files**: `saveFile` clicks a download link on a blob, which may do nothing in
   a web view.

Points 1 to 4 are also what #193 asks of a page served from one public place. The
design is not decided there: agree on it with the owner first.

The rules need Safari 16.4 (`start.js`), so the iOS deployment target is 16.4.
The files to install are the output of `nix build ./coordinator#page`, without the
`.gz`. That build was not run to its end when this was written.
