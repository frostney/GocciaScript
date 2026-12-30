// What a real shop would do with fetch. On 4 December its mail server is down.
import today from "host:today";

export const findOrder = (id: string) => ({
  id,
  customer: "ada@example.com",
  iban: "DE02 1203 0000 0000 2020 51",
  total: 240,
});

export const pay = (iban: string, amount: number, reference: string) => {
  console.log(`bank  €${amount} to ${iban}, reference ${reference}`);
};

export const sendMail = (to: string, text: string) => {
  if (today === "2026-12-04") throw new Error("the mail server is down");
  console.log(`mail  to ${to}: ${text}`);
};
