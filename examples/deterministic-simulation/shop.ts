// The shop's own code. It calls fetch and setTimeout, and knows of no simulation.
const noAnswer = async () => {
  await new Promise((resolve) => setTimeout(resolve, 3000));
  throw new Error("no answer in 3 seconds");
};

export const pay = async (order: string, amount: number) => {
  const answers = []; // An answer that comes late is still an answer.
  for (const request of [1, 2, 3, 4]) {
    console.log(`shop      request ${request}: please charge €${amount}`);
    answers.push(fetch("https://pay.example/charges", {
      method: "POST",
      headers: { "idempotency-key": order, "x-request": request },
      body: String(amount),
    }).catch((error) => {
      console.log(`shop      request ${request} failed: ${error.message}`);
      return new Promise(() => {}); // No answer, so the next request goes out after the same 3 seconds.
    }));
    try {
      const response = await Promise.race([...answers, noAnswer()]);
      if (response.ok) return response.text();
      break; // The card was declined.
    } catch (error) {
      console.log(`shop      ${error.message}`);
    }
  }
  throw new Error("The payment failed");
};
