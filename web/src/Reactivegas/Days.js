// The days of a purchase. The last day to order is written as the instant it is
// over, where whoever chose it is; the day of arrival as "2027-01-31".
const two = (n) => String(n).padStart(2, "0");
const written = (d) => `${d.getFullYear()}-${two(d.getMonth() + 1)}-${two(d.getDate())}`;

// The day this many days from today.
// This moment as a part of a file's name: the day, the hour and the minute
export const stamp = () => {
  const now = new Date();
  return written(now) + "-" + two(now.getHours()) + two(now.getMinutes());
};

export const dayAfter = (n) => {
  const now = new Date();
  return written(new Date(now.getFullYear(), now.getMonth(), now.getDate() + n, 12));
};

// The day that ends at an instant.
export const dayOf = (seconds) => written(new Date(seconds * 1000 - 1000));

// When a day is over, in seconds; nothing for what is no day.
export const overAtImpl = (nothing) => (just) => (day) => {
  const said = /^(\d{4})-(\d\d)-(\d\d)$/.exec(day);
  if (said === null) return nothing;
  const [year, month, date] = said.slice(1).map(Number);
  if (written(new Date(year, month - 1, date, 12)) !== day) return nothing;
  return just(new Date(year, month - 1, date + 1).getTime() / 1000);
};

// Whether an instant is still to come. Asked each time it is shown.
export const toCome = (seconds) => Date.now() < seconds * 1000;

const named = (code, date, more) => date.toLocaleDateString(code === "en" ? "en-GB" : code, {
  ...more, day: "numeric", month: "long",
  ...(date.getFullYear() === new Date().getFullYear() ? {} : { year: "numeric" }),
});
export const dayNamed = (code) => (day) => {
  const date = new Date(day + "T12:00:00");
  return Number.isNaN(date.getTime()) ? day : named(code, date, { weekday: "long" });
};

// An instant still to come: the day, and the hour it has where the reader is.
export const instant = (code) => (seconds) => {
  const at = new Date(seconds * 1000);
  return named(code, at, { weekday: "long" }) + ", " + at.toLocaleTimeString(code, { hour: "2-digit", minute: "2-digit" });
};

// Whether a day is over at this instant, here. Where the clocks change at
// midnight a day can start at one.
export const wholeDay = (seconds) => {
  const over = new Date(seconds * 1000);
  return new Date(over.getFullYear(), over.getMonth(), over.getDate()).getTime() === over.getTime();
};

// The last day before an instant. Chosen where the clocks are others, it is over
// in the middle of a day here: then the hour is said.
export const lastDay = (code) => (seconds) => {
  const over = new Date(seconds * 1000);
  if (wholeDay(seconds)) return named(code, new Date(over.getTime() - 1000), { weekday: "long" });
  return named(code, over, { weekday: "long" }) + ", " + over.toLocaleTimeString(code, { hour: "2-digit", minute: "2-digit" });
};
export const lastDayShort = (code) => (seconds) =>
  new Date(seconds * 1000 - 1000).toLocaleDateString(code === "en" ? "en-GB" : code, { day: "numeric", month: "short" });
export const dayShort = (code) => (day) => {
  const date = new Date(day + "T12:00:00");
  return Number.isNaN(date.getTime()) ? day : date.toLocaleDateString(code === "en" ? "en-GB" : code, { day: "numeric", month: "short" });
};
