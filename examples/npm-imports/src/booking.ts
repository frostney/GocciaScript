import { addDays } from "npm:date-fns@4/addDays";
import { format } from "npm:date-fns@4/format";
import { Booking } from "./schema.ts";

const { guest, arrival, nights } = Booking.parse({ guest: "Ada", arrival: "2026-12-29T15:00", nights: 3 });
console.log(`${guest} leaves on ${format(addDays(arrival, nights), "EEEE, d MMMM")}`);

const { error } = Booking.safeParse({ guest: "", arrival: "tomorrow", nights: 1.5 });
console.log(`Please correct: ${error.issues.map(({ path }) => path).join(", ")}`);
