// Production code: it calls fetch, setTimeout and Math.random, and knows of no test.
const pause = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms));

const payOnce = (order: string) =>
  Promise.race([
    fetch("https://pay.example/charges", { method: "POST", body: order }),
    pause(3000).then(() => { throw new Error("no answer in three seconds"); }),
  ]);

export const pay = async (order: string) => {
  for (const attempt of [1, 2, 3, 4]) {
    try {
      return await payOnce(order);
    } catch {
      await pause(200 * attempt * Math.random());
    }
  }
  throw new Error("the payment failed");
};
