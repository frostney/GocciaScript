# Decimal conversion bounds exact arithmetic to 768 significant digits and a sticky digit

**Date:** 2026-12-22
**Area:** `engine`, `shared`
**Related:** [#2996](https://github.com/frostney/GocciaScript/issues/2996),
[ADR 0098](0098-portable-exact-numeric-text-conversion.md),
[ADR 0277](0277-a-runs-deadline-covers-its-compile.md)

## Context

[ADR 0098](0098-portable-exact-numeric-text-conversion.md) placed exact decimal-to-binary64 parsing in
`source/shared/NumericText.pas`, building the exact rational value with `TBigInteger` and rounding once to IEEE 754
binary64 (round-to-nearest, ties-to-even). Because `TryDecimalComponents` copied every significant digit of the input
into `ADigits`, any decimal fraction or negative-exponent integer whose decimal order landed in `[-324, 308]` handed
all `n` digits and exponent `-n` to `ExactDecimalToNumber`. Both `TBigInteger.FromDecimalString` and `PowerOfFive` run
in `O(n^2)` time, so converting a 200,000-digit fraction through `Number`, `parseFloat`, or `JSON.parse` took over a
second inside one uninterruptible native call ([#2996](https://github.com/frostney/GocciaScript/issues/2996)).

[ADR 0277](0277-a-runs-deadline-covers-its-compile.md) worked around that quadratic compile cost by forwarding
`CheckCompileLimitsNow` into `TBigInteger.FromDecimalString`, while leaving the final division unpolled and recording
[#2996](https://github.com/frostney/GocciaScript/issues/2996) as the open gap.

## Decision

Refines [ADR 0098](0098-portable-exact-numeric-text-conversion.md) and supersedes the quadratic decimal-conversion
characterization in [ADR 0277](0277-a-runs-deadline-covers-its-compile.md):

- **Bounded significant digits with sticky rounding.** `TryDecimalComponents` scans the decimal numeral once into a
  stack-allocated `TDecimalComponents` buffer with no per-digit heap allocations. Leading zeros are skipped, at most
  `768` significant digits (`MAX_SIGNIFICANT_DECIMAL_DIGITS`) are stored, and any later digit increments
  `DroppedDigits` (and sets `HasTruncatedNonZero` when non-zero). If `HasTruncatedNonZero` is set, a single sticky
  `'1'` digit is appended at position `769` and `DecimalExponent` is decremented by `1`; otherwise trailing zeros are
  stripped from the stored digits and added to `DecimalExponent`.
- **Why 768 digits plus one sticky digit preserves bit-exact rounding.** Every IEEE 754 binary64 midpoint
  `(2m + 1) * 2^k` (`0 <= m < 2^53`, `-1075 <= k <= 970`) has at most 768 significant decimal digits: the longest
  exact midpoints are `(2^54 - 3) * 5^1075 * 10^-1075` and `(2^54 - 1) * 5^1075 * 10^-1075` (768 digits), the smallest
  subnormal midpoint `2^-1075` has 752 digits, and integer midpoints up to `2^1024` have at most 309 digits. Any
  decimal value with non-zero digits past the 768th significant digit therefore lies strictly between two adjacent
  768-digit values with no binary64 midpoint between them, so replacing the tail with a sticky `'1'` stays on the same
  side of every midpoint and rounds to the identical binary64 bit pattern.
- **Scan-time limit polling.** When a caller supplies `AStep` (compile-time numeric literals), `TryDecimalComponents`
  invokes it every `2^20` characters across the integer, fraction, and exponent loops. Because `ExactDecimalToNumber`
  now receives at most 769 digits and a decimal exponent in `[-1092, 308]`, exact rational conversion performs constant
  work and no longer needs step polling.

## Consequences

- Decimal-to-number conversion across `StringToNumber`, `DecimalTextToNumber`, and `ExactDecimalTextToNumber`
  (`Number`, `parseFloat`, `parseInt`, `JSON.parse`, string-to-number coercion, source literals, `JSON5`, `TOML`, and
  `YAML`) runs in `O(n)` time in the input length while preserving ADR 0098's exact IEEE 754 binary64 rounding
  contract bit for bit.
- Clinger's fast path (`TryFastDecimalToNumber`) remains unchanged for short decimals and avoids heap allocation
  during component scanning.
- The unpolled division gap recorded in [ADR 0277](0277-a-runs-deadline-covers-its-compile.md) for
  [#2996](https://github.com/frostney/GocciaScript/issues/2996) is closed, and the obsolete 150,000-digit decimal
  fraction compile-timeout checks in `scripts/test-cli-apps.ts` and `scripts/engine/limits-test.sh` are removed.
- [ADR 0098](0098-portable-exact-numeric-text-conversion.md) and
  [ADR 0277](0277-a-runs-deadline-covers-its-compile.md) remain immutable per the append-only ADR policy.
