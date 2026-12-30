// The shop's own code. It calls fetch and setTimeout, and knows of no simulation.
const noAnswer = async () => {
  await new Promise((resolve) => setTimeout(resolve, 3000));
  throw new Error("no answer in 3 seconds");
};

export const pay = async (order: string, amount: number) => {
  for (const request of [1, 2, 3, 4]) {
    console.log(`shop      request ${request}: please charge €${amount}`);
    const answer = fetch("https://pay.example/charges", {
      method: "POST",
      headers: { "idempotency-key": order, "x-request": request },
      body: String(amount),
    });
    try {
      return await Promise.race([answer, noAnswer()]);
    } catch (error) {
      console.log(`shop      ${error.message}`);
    }
  }
  throw new Error("The payment failed");
};
