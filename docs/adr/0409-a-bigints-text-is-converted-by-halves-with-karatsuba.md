# A BigInt's text is converted by halves in the target base, with Karatsuba's method

**Date:** 2026-12-28
**Area:** `engine`, `shared`
**Related:** [#3649](https://github.com/frostney/GocciaScript/issues/3649),
[ADR 0301](0301-decimal-conversion-bounds-exact-arithmetic-to-768-significant-digits.md)

## Context

`TBigInteger` wrote a value's digits by dividing the whole value once for each of them, and read a text by multiplying
the value so far once for each digit. Both take time with the square of the length: 80,000 decimal digits
took between one and two seconds in each direction.

## Decision

One routine, `ConvertBase` in `Goccia.BigInteger`, changes a number's limbs from one base to another, for both
directions:

- It splits the number in two, converts each half, and joins them as `Upper * Base^Half + Lower` **in the target
  base**. The powers are squares of each other, made once per conversion. A row of 16 limbs or fewer is converted
  directly.
- Products of 32 limbs or more use Karatsuba's method, for any base up to 2^32. `BigInt` multiplication shares it.
- A power-of-two radix reads or writes the bits, without `ConvertBase`.

Three designs, measured for a decimal text in milliseconds of processor time. The first divides the whole value once
for each group of nine digits instead of each digit:

| Digits | A division of the whole for each group | Halves by long division | Halves in the target base |
|---|---|---|---|
| 154 | 0.0012 | 0.0028 | 0.0011 |
| 1,233 | 0.045 | 0.033 | 0.022 |
| 19,729 | 10.8 | 4.2 | 4.1 |
| 250,457 | 1,744 | 539 | 290 |

Halves by long division still divide in quadratic time, and a division fast enough to change that needs more code than
the whole conversion. A number-theoretic transform would multiply faster beyond the lengths measured, for a second
multiplication to keep.

## Consequences

- A conversion takes time that grows as about n^1.58 for long texts, not as n².
- `DivModMagnitudes` is no part of a conversion, so its speed does not bound one.
- A product of long factors needs scratch memory of about four times the shorter one's length. It is outside the heap
  and not counted against the memory limit, as the other rows of a `TBigInteger` operation are not.
- Conversions and products look at the run's limits after `LOOK_WORK` limb steps, however the number is split.
