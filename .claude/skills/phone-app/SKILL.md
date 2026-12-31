---
name: phone-app
description: Make, build, test or distribute Reactivegas as an Android or iOS app. Use for work on a phone shell (Capacitor) around the web page, for its CI on an emulator or simulator, and for questions about APKs, signing, Google Play, TestFlight or Apple's fees.
---

# Reactivegas as a phone app

The page in `web/` already runs the Haskell rules as WebAssembly, and a browser
can already add it to the home screen. An app adds the files of the page
installed with the app, not fetched from the group's server: see issue #193.

The pattern comes from a working app, `mobile/` in paolino/air-gap-signer
(https://github.com/paolino/air-gap-signer/pull/80): a Capacitor 9 shell around
Haskell compiled to WebAssembly. **Proven** below means its CI passed on an
Android emulator and an iOS simulator. **Read** means read in the source of this
repository or of Capacitor and not tried. No Reactivegas app has been built yet.

## What the page needs before it works in a shell

Read. The shell serves the page from its own address, `https://localhost` on
Android and `capacitor://localhost` on iOS. The page takes its own address for
the server's:

1. **Requests are relative** (`/challenges`, `/sessions`, `/groups/…`), and would
   go to the shell. They need the address of the group's server in front.
2. **The sign-in proof names the host.** `Server.purs` signs `Browser.host`,
   which is `location.host`. It must be the host of the server spoken to. Do not
   make the server accept `localhost`: the name is there so that a proof given
   to one server is of no use at another.
3. **Other uses of `Browser.origin`**: `Carry`, `Groups`, `Joining`, `State` and
   `Server` compare it with the server a group is on, or write it in links. An
   invitation made in the app must carry the server's address.
4. **The server must answer another origin.** No CORS headers were found in
   `coordinator/`. Allow exactly the two origins above, and the headers
   `Authorization`, `Content-Type` and `Reactivegas-Reads`. Capacitor's native
   HTTP avoids CORS, but `Browser.js` reads answers piece by piece and times
   their silence: check that before choosing it.
5. **The service worker** (`sw.js`) keeps releases of the page and shows alerts.
   In an app the files are installed, so it should not be registered. As far as
   known, iOS does not run one at `capacitor://`.
6. **Alerts** use Web Push, which web views do not have. An app needs native
   push (Firebase and Apple), so another path in the server too. Leave them out
   of a first version; `Alerts.js` should then answer `unable`.
7. **Releases go together.** The page and the rules of one release must match,
   and the server refuses a page that is too old (`READS` in `Browser.js`). An
   installed app is updated later than the server: it must say so clearly, and
   "open the newest page" has to become "update the app".
8. **Identities** are in `localStorage` and IndexedDB, by address. Those of the
   browser do not appear in the app: people carry them over with the file or the
   copy on the server. Test that uninstalling and updating do what is expected.
   Turn off Android's backup (`android:allowBackup="false"`), or keys may leave
   the phone.
9. **Files**: `saveFile` clicks a download link on a blob. Expect it to need the
   Filesystem and Share plugins.

Points 1 to 4 are also what #193 asks of a page served from one public place.
The design is not decided there: agree on it with the owner first.

The rules need Safari 16.4 (see `start.js`), so set the iOS deployment target
to 16.4: Capacitor's own is 16.0. Capacitor serves `.wasm` as
`application/wasm`, which `compileStreaming` requires.

## The shell

Proven.

- **Node 24.** Capacitor's command line 9 requires it. With Node 22 npm installs
  version 8 without a warning, and the project it generates does not build with
  the libraries of version 9. Set `engines.node` and check `npx cap --version`.
- Pin exact versions of `@capacitor/core`, `cli`, `android` and `ios`, all equal.
- `npx cap add android` and `npx cap add ios` both work on Linux. Commit the two
  projects. `npx cap sync` copies `webDir` into them.
- For `webDir`, use the page's Nix output:
  `nix build ./coordinator#page --accept-flake-config`, leaving out the `.gz`
  files. Not proven: this build was stopped after 9 minutes, still running on a
  machine without the cache.
- Android: JDK 21, `./gradlew assembleDebug`, Android 8 or later. iOS: only on
  macOS with Xcode, using Swift packages, no CocoaPods.
- A plugin's permissions are merged into the app. Read what the APK really asks
  for: `aapt2 dump badging app-debug.apk`.
- iOS stops an app that uses Bluetooth, the camera and the like without a
  sentence in `Info.plist` that says why.

More Haskell for WebAssembly: `memory` and `basement` do not compile as
published. The forks that do are pinned in lambdasistemi/cardano-ledger-wasm.

## Tests

Proven, except where said. From fast to slow:

1. **Rules and page without a phone**: what the repository has, `page-units` and
   the browser journeys in `coordinator/nix`.
2. **Smoke test on both platforms.** At start the app does one real thing with
   the rules and writes one line to the console, such as
   `reactivegas-smoke ok android`. One script per platform installs the app,
   starts it and waits for the line:
   - Android: `adb logcat -d`. `reactivecircus/android-emulator-runner` in CI,
     with KVM allowed first.
   - iOS: `xcrun simctl launch --console-pty`. Capacitor writes the console there
     in debug builds only.
3. **A phone in the hand**: pairing, files, alerts, updating over an old version.

In CI, build the page once and give it to an Android and an iOS job. Known:

- An emulator without KVM is too slow to say anything: its web view crashes.
- A new iOS simulator took up to 6 minutes to boot and 3 more to give the first
  line. Wait 5 minutes for it, and on failure keep a screenshot and the device log.
- macOS runners may be missing: GitHub cancels the job after 15 minutes with "not
  acquired by Runner". That is not a failure of the app. Run it again.
- Files uploaded by CI are deleted after 90 days by default. Something people
  should keep goes in a release.

Scripts and workflow to start from: `mobile/scripts/` and
`.github/workflows/mobile.yml` in the pull request above.

## Giving the app to people

General knowledge, December 2026. Check prices and rules before relying on them.

| | Android | iOS |
| --- | --- | --- |
| Try it yourself | open the debug APK on the phone and allow the install; no cable or debugging mode | from Xcode with a free Apple account; stops opening after 7 days |
| A few people | an APK signed with a permanent key | TestFlight, paid account |
| Everybody | Google Play, $25 once | App Store, $99 a year |

- Android takes an update only if it is signed with the key of the installed app.
  Debug builds from different CI runs may differ: uninstall first, which **deletes
  the identities kept in the app**. Have people save theirs before.
- Decide the permanent key, where it is kept and who has a copy before the first
  person installs the app. Lost, nobody can be given an update. It never goes in
  the repository.
- Google is introducing a check of the developer's identity for apps installed
  outside Play too.
- Apple's fee is for distributing. Building and the simulator are free.
