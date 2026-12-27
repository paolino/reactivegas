// The day of an instant, as it is written in this language.
// "2027-01-31" as the page's language writes a day
export const dayWritten = (code) => (day) => {
  const date = new Date(day + "T12:00:00Z");
  if (Number.isNaN(date.getTime())) return day;
  return date.toLocaleDateString(code === "en" ? "en-GB" : code, { day: "numeric", month: "long", year: "numeric", timeZone: "UTC" });
};

export const dayImpl = (code) => (seconds) =>
  new Date(seconds * 1000).toLocaleDateString(code, { day: "numeric", month: "short", year: "numeric" });

export const timeImpl = (code) => (seconds) =>
  new Date(seconds * 1000).toLocaleTimeString(code, { hour: "2-digit", minute: "2-digit" });

// Whether this day, written 2027-01-31, is before today where the reader is.
export const dayOver = (day) => {
  const now = new Date(), two = (n) => String(n).padStart(2, "0");
  return day < `${now.getFullYear()}-${two(now.getMonth() + 1)}-${two(now.getDate())}`;
};
