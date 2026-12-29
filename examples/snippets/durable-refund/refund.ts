import { sleep, step } from "./durable.ts";
import { findOrder, pay, sendMail } from "./shop.ts";

const refund = async (orderId: string) => {
  const order = await step("find the order", () => findOrder(orderId));
  const reference = Math.random().toString(36).slice(2, 8);

  await step("announce", () =>
    sendMail(order.customer, `€${order.total} comes back to you in three days. Reference ${reference}.`));

  await sleep({ days: 3 });

  await step("pay", () => pay(order.iban, order.total, reference));
  await step("confirm", () => sendMail(order.customer, `€${order.total} is on its way. Reference ${reference}.`));
};

refund("A-1042");
