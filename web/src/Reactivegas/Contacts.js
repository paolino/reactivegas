// Where a press on a contact leads: only to what a phone, a mail program or
// these two sites open, and only when what is written is just that. Anything
// else is shown as it is written.
export const linkOf = (kind) => (value) => {
  const is = kind.trim().toLowerCase(), said = value.trim();
  const digits = said.replace(/[\s().\/-]/g, "");
  const number = /^\+?\d{4,15}$/.test(digits);
  if (is === "phone" && number) return "tel:" + digits;
  // only a number written with its country is a WhatsApp address
  if (is === "whatsapp" && number && digits.startsWith("+")) return "https://wa.me/" + digits.slice(1);
  if (is === "email" && /^[\w.+-]+@[\w-]+(\.[\w-]+)+$/.test(said)) return "mailto:" + said;
  if (is === "telegram" && /^@?[A-Za-z]\w{3,31}$/.test(said)) return "https://t.me/" + said.replace("@", "");
  return "";
};
