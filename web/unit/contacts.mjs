// What a press on a contact opens: a phone, a mail program, WhatsApp or
// Telegram, and only when what somebody wrote is just that. Whatever else is
// written is shown and opens nothing. Run with the folder the compiled modules
// are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

globalThis.addEventListener ??= () => {};
const output = path.resolve(process.argv[2]);
const { linkOf } = await import(pathToFileURL(path.join(output, "Reactivegas.Contacts", "index.js")));

for (const [kind, value, link] of [
  ["phone", "+39 333 123.45-67", "tel:+393331234567"],
  ["phone", "0541 123456", "tel:0541123456"],
  ["email", "anna.gas+oil@example.org", "mailto:anna.gas+oil@example.org"],
  ["WhatsApp", "+39 333 1234567", "https://wa.me/393331234567"],
  ["Telegram", "@anna_gas", "https://t.me/anna_gas"],
  ["Telegram", "anna_gas", "https://t.me/anna_gas"],
  // the name of the kind is what counts, however it is written
  [" telegram ", "@anna_gas", "https://t.me/anna_gas"],
]) assert.equal(linkOf(kind)(value), link, kind + ": " + value);

for (const [kind, value] of [
  ["phone", "javascript:alert(1)"], ["phone", "call me at 3331234567"], ["phone", "333"], ["phone", "3331234567,1234"],
  // without its country it would reach somebody else
  ["WhatsApp", "333 1234567"],
  ["email", "anna@example"], ["email", "anna@example.org?bcc=bruno@example.org"], ["email", "anna@example.org\nbruno@example.org"], ["email", "javascript:alert(1)"],
  ["Telegram", "https://example.org"], ["Telegram", "anna/../joinchat"], ["Telegram", "@anna?start=1"], ["Telegram", "abc"],
  ["Signal", "anna.01"], ["website", "https://example.org"], ["javascript:", "alert(1)"], ["", "+393331234567"],
]) assert.equal(linkOf(kind)(value), "", kind + ": " + value);
