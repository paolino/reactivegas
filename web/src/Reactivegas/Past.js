// The day of an instant, as it is written in this language.
export const dayImpl = (code) => (seconds) =>
  new Date(seconds * 1000).toLocaleDateString(code, { day: "numeric", month: "short", year: "numeric" });

// Whether this day, written 2027-01-31, is before today where the reader is.
export const dayOver = (day) => {
  const now = new Date(), two = (n) => String(n).padStart(2, "0");
  return day < `${now.getFullYear()}-${two(now.getMonth() + 1)}-${two(now.getDate())}`;
};
