// A later release closes the identity kept here with a lock. Pages of this one
// that are still open would write beside it, and one opened afterwards would find
// no identity and welcome somebody new. So they make room: an open page stops when
// it hears that the lock is being put, and none starts where there is one it
// cannot open. The later page is played here by a window that runs no page.
// Run with a page of a browser that has opened the server.
async (page) => {
  const url = page.url(), context = page.context(), failed = [];
  const italian = (await page.evaluate(() => navigator.language)).startsWith("it");
  const waiting = italian ? "Un'altra finestra sta chiudendo la tua identità" : "Another window is closing your identity with a lock";
  const tooOld = italian ? "Questa pagina è troppo vecchia" : "This page is too old";
  const again = italian ? "Apri di nuovo" : "Open again", newest = italian ? "Apri la più nuova" : "Open the newest";
  const check = (holds, what) => { if (!holds) failed.push(what); };
  const runs = (p) => p.waitForFunction(() => document.querySelector("script[src^='index.js']"), null, { timeout: 15000 }).then(() => true, () => false);
  const started = (p) => p.evaluate(() => !!document.querySelector("script[src^='index.js']"));
  const shows = (p, title) => p.getByRole("heading", { name: title }).waitFor({ timeout: 15000 }).then(() => true, () => false);

  const other = await context.newPage(), later = await context.newPage();
  await other.goto(url);
  await later.goto(new URL("style.css", url).href);
  check(await runs(page) && await runs(other), "two windows do not run beside each other");
  // at once, as the browser loads it: nobody waits for what is asked of the browser
  await page.addInitScript(() => addEventListener("DOMContentLoaded", () => { window.atOnce = !!document.querySelector("script[src^='index.js']"); }));
  await page.reload();
  check(await page.evaluate(() => atOnce), "the page does not start while it is loaded");
  await later.evaluate(() => localStorage.setItem("secret:" + "ab".repeat(32), "1"));

  // the later page waits for the others to be gone, and tells them
  await later.evaluate(() => {
    window.alone = false;
    navigator.locks.request("reactivegas", () => { window.alone = true; return new Promise((done) => { window.leave = done; }); });
  });
  check(!(await later.evaluate(() => alone)), "the later page is told that it is alone while two windows are open");
  await later.evaluate(() => localStorage.setItem("locking", "1"));
  check(await shows(page, waiting) && await shows(other, waiting), "an open window does not make room");
  check(!(await started(page)) && !(await started(other)), "a window that made room still runs the page");
  check(await later.waitForFunction(() => alone, null, { timeout: 15000 }).then(() => true, () => false), "the later page never comes to be alone");
  // nor does one start that is opened meanwhile
  const third = await context.newPage();
  await third.goto(url);
  check(await shows(third, waiting) && !(await started(third)), "a window opened meanwhile runs");

  // the lock is there: these pages cannot open it, and say so, also once alone
  await later.evaluate(() => { localStorage.setItem("identity", JSON.stringify({ sealed: 1 })); localStorage.removeItem("locking"); leave(); });
  for (const p of [page, other, third])
    check(await shows(p, tooOld) && !(await started(p)), "a window of this release starts beside an identity it cannot open");
  await third.reload();
  check(await shows(third, tooOld) && !(await started(third)), "it welcomes somebody new where an identity is closed");
  await third.getByRole("button", { name: newest }).click({ timeout: 5000 });
  check(await shows(third, tooOld), "asking for the newest page breaks it");
  check(await third.evaluate(() => localStorage.getItem("secret:" + "ab".repeat(32)) === "1" && localStorage.getItem("identity") === '{"sealed":1}'),
    "what was kept is not as it was");

  // a later page that gave up half way: nothing is stuck
  await later.evaluate(() => { localStorage.removeItem("identity"); localStorage.setItem("locking", "2"); });
  await third.getByRole("button", { name: newest }).click({ timeout: 5000 }).catch(() => {});
  check(await runs(third), "a window does not run again once there is nothing to make room for");
  await later.evaluate(() => new Promise((ok) => { navigator.locks.request("reactivegas", { ifAvailable: true }, () => ok()); }));
  // and where a browser does not say who is open, the page runs as before
  const without = await context.browser().newContext({ locale: italian ? "it" : "en" });
  await without.addInitScript(() => Object.defineProperty(navigator, "locks", { value: undefined }));
  const plain = await without.newPage();
  await plain.goto(url);
  check(await runs(plain), "without the marks of open windows the page does not run");
  await plain.evaluate(() => localStorage.setItem("locking", String(Date.now())));
  await plain.reload();
  check(await shows(plain, waiting) && !(await started(plain)), "without the marks it starts while the lock is being put");
  await plain.evaluate(() => localStorage.setItem("locking", String(Date.now() - 200000)));
  await plain.reload();
  check(await runs(plain), "without the marks a window that gave up stops the page for good");
  await without.close();
  // where the browser keeps the page's files, what keeps them is asked for the newest
  const lasting = await context.browser().newContext({ locale: italian ? "it" : "en", lasting: true });
  const keeping = await lasting.newPage();
  await keeping.goto(url);
  if (await keeping.evaluate(() => !!navigator.serviceWorker)) {
    await keeping.waitForFunction(() => navigator.serviceWorker.controller, null, { timeout: 60000 });
    await keeping.evaluate(() => localStorage.setItem("identity", "x"));
    await keeping.reload();
    check(await shows(keeping, tooOld), "the page that is kept starts beside an identity it cannot open");
    await keeping.evaluate(() => {
      const real = ServiceWorker.prototype.postMessage;
      ServiceWorker.prototype.postMessage = function (said, ...more) { localStorage.setItem("asked", said); return real.call(this, said, ...more); };
    });
    // at once, and not because nothing answered for a while
    const loaded = keeping.waitForEvent("load", { timeout: 4500 }).then(() => true, () => false);
    await keeping.getByRole("button", { name: newest }).click({ timeout: 5000 });
    check(await loaded && await keeping.evaluate(() => localStorage.getItem("asked")) === "newest", "the newest page is not asked of what keeps the files");
    check(await shows(keeping, tooOld), "the newest page that is still of this release starts");
  }
  await lasting.close();
  await later.evaluate((s) => localStorage.removeItem(s), "secret:" + "ab".repeat(32));
  if (failed.length) throw new Error(failed.join("\n"));
  return "windows of this release make room for a lock: " + [waiting, tooOld].join(" / ");
}
