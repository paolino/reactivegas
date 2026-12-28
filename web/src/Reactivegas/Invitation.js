// A name in a link is shown to a person: one line, short, with nothing that
// hides letters or turns them round.
const longest = 40;
const tidy = (name) =>
  Array.from(
    name
      .replace(/[\p{Cc}\p{Cs}\u061C\u200E\u200F\u2028-\u202E\u2066-\u2069]/gu, " ")
      .replace(/\s+/g, " ")
      .trim(),
  )
    .slice(0, longest)
    .join("")
    .trim();

// What says more than the group closes with a mark: a link without it was cut
const written = ([group, ...more]) => {
  const said = more.filter(([, value]) => value !== "");
  return [group, ...said, ...(said.length ? [["end", "1"]] : [])]
    .map(([key, value]) => key + "=" + encodeURIComponent(value))
    .join("&");
};

export const invitationImpl = (page) => (group) => (name) => (by) => (from) =>
  page + "#" + written([["group", group], ["name", tidy(name)], ["by", tidy(by)], ["from", from]]);

export const askingImpl = (page) => (group) => (request) => (who) =>
  page + "#" + written([["group", group], ["request", request], ["who", tidy(who)]]);

// The group comes first: a link cut short loses what follows it
const known = ["group", "name", "by", "from", "request", "who", "end"];

// What is open in the group is no more than that: cut, also in the middle of
// its key, less of it is opened
const ofView = (key) => key !== "" && "view".startsWith(key);

// A group, and a member of one, is named by a digest, 44 letters
const identifier = /^[A-Za-z0-9_-]{44}$/;

const marker = "reactivegas-request:";

// Whether this is all of a request to this group: the rules decide what it is
// worth, this only that nothing of it is missing.
const whole = (request, group) => {
  const coded = request.startsWith(marker) ? request.slice(marker.length) : "";
  if (!/^[A-Za-z0-9_-]+$/.test(coded)) return false;
  try {
    const bytes = Uint8Array.from(atob(coded.replace(/-/g, "+").replace(/_/g, "/")), (c) => c.charCodeAt(0));
    const value = JSON.parse(new TextDecoder("utf-8", { fatal: true }).decode(bytes));
    return value.group === group && typeof value.event === "object" && value.event !== null;
  } catch {
    return false;
  }
};

export const readImpl = (nothing) => (invited) => (asks) => (fragment) => {
  const parts = new URLSearchParams(fragment.replace(/^#/, ""));
  const group = parts.get("group") ?? "";
  const others = [...parts.keys()].filter((key) => key !== "group" && !ofView(key));
  if (!identifier.test(group) || others.some((key) => !known.includes(key))) return nothing;
  if (others.length > 0 && parts.get("end") !== "1") return nothing;
  const name = (key) => {
    const value = parts.get(key) ?? "";
    return value.includes("\uFFFD") ? "" : tidy(value);
  };
  const from = parts.get("from") ?? "";
  if (!parts.has("request")) return invited(group)(name("name"))(name("by"))(identifier.test(from) ? from : "");
  const request = parts.get("request");
  return whole(request, group) ? asks(group)(request)(name("who")) : nothing;
};

export const takeImpl = (read) => () => {
  const link = read(location.hash);
  const parts = new URLSearchParams(location.hash.slice(1));
  if ([...parts.keys()].some((key) => key !== "group" && key !== "view")) {
    const group = parts.get("group") ?? "";
    history.replaceState(null, "", group === "" ? location.pathname : "#group=" + encodeURIComponent(group));
  }
  return link;
};

export const shareImpl = (text) => (url) => (menu) => (closed) => (copied) => (select) => (done) => () => {
  const onClipboard = () => {
    if (!navigator.clipboard) return done(select)();
    navigator.clipboard.writeText(url).then(() => done(copied)(), () => done(select)());
  };
  const data = { text, url };
  if (!navigator.share || (navigator.canShare && !navigator.canShare(data))) return onClipboard();
  navigator.share(data).then(
    () => done(menu)(),
    // closed by the person: nothing went wrong, and nothing else is to be done
    (error) => (error.name === "AbortError" ? done(closed)() : onClipboard()),
  );
};
