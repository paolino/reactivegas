// The pages of one language in one file, in the order of the documentation, and
// a refusal when a link leads to a page or a section that is not there.
import { readFileSync, writeFileSync } from "node:fs";
const [folder, out, ...names] = process.argv.slice(2);
const pages = names.map((name) => {
  const html = readFileSync(`${folder}/${name}.html`, "utf8").trim();
  const title = /<h1[^>]*>([\s\S]*?)<\/h1>/.exec(html)[1].replace(/<[^>]*>/g, "").replace(/\s+/g, " ")
    .replace(/&amp;/g, "&").replace(/&lt;/g, "<").replace(/&gt;/g, ">");
  return { name, title, html };
});
const lost = pages.flatMap(({ name, html }) =>
  [...html.matchAll(/data-help="([^"#]*)#([^"]*)"/g)].flatMap(([, page, section]) => {
    const to = pages.find((p) => p.name === page);
    return to && (section === "" || to.html.includes(`id="${section}"`)) ? [] : [`${name}: ${page}#${section}`];
  }));
if (lost.length) throw new Error("links that lead nowhere:\n" + lost.join("\n"));
writeFileSync(out, JSON.stringify(pages));
