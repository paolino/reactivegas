// The day of an instant, as it is written in this language.
export const dayImpl = (code) => (seconds) =>
  new Date(seconds * 1000).toLocaleDateString(code, { day: "numeric", month: "short", year: "numeric" });
