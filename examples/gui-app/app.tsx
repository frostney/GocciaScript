// A window with the system's own controls, written as components.
import { Button, createElement, Field, Label, Row, run, Window } from "./ui.ts";

const euros = new Intl.NumberFormat("en-IE", { style: "currency", currency: "EUR" });

let bill = "84.50";
let people = 2;
let tip = 10;

run(() => {
  const share = (Number(bill) * (1 + tip / 100)) / people;
  return (
    <Window title="Split the bill">
      <Row>
        <Label>Bill in euros</Label>
        <Field value={bill} onInput={(text) => { bill = text; }} />
      </Row>
      <Row>
        <Button onClick={() => { people = Math.max(1, people - 1); }}>−</Button>
        <Label>{people} to pay</Label>
        <Button onClick={() => { people += 1; }}>+</Button>
      </Row>
      <Row>
        {[0, 10, 15, 20].map((percent) => (
          <Button onClick={() => { tip = percent; }}>{percent}% tip</Button>
        ))}
      </Row>
      <Label isLarge>{Number.isNaN(share) ? "The bill is not a number" : `${euros.format(share)} each, with ${tip}% tip`}</Label>
    </Window>
  );
});
