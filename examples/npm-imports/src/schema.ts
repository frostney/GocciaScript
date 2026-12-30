import { z } from "npm:zod@4";

export const Booking = z.object({
  guest: z.string().min(1),
  arrival: z.coerce.date(),
  nights: z.int().positive(),
});
