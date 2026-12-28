// The page and the server name one number: up to where they read what a group
// signed. A page behind its own server would be turned away from it; both left
// behind would let an older page sign what then counts for nothing.
//   node reads.mjs <the server's Reads.hs>
import { readFileSync } from "node:fs";
const one = (text, found) => { const m = [...text.matchAll(found)]; if (m.length !== 1) throw new Error("the number is not named once: " + found); return m[0][1]; };
const page = one(readFileSync(new URL("../src/Reactivegas/Browser.js", import.meta.url), "utf8"), /^const READS = "(\d+)";$/gm);
const server = one(readFileSync(process.argv[2], "utf8"), /^readsUpTo = (\d+)$/gm);
if (page !== server) throw new Error(`the page reads up to ${page}, its server up to ${server}`);
console.log("reads: the page and the server both up to " + page);
