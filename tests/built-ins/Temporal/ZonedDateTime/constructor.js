/*---
description: Temporal.ZonedDateTime constructor
features: [Temporal, Proxy, Reflect]
---*/

const isTemporal = typeof Temporal !== "undefined";

describe.runIf(isTemporal)("Temporal.ZonedDateTime constructor", () => {
  test("constructor from epoch nanoseconds", () => {
    // 2024-03-15T13:45:30Z = epoch ms 1710510330000
    const epochNs = 1710510330000n * 1000000n;
    const zdt = new Temporal.ZonedDateTime(epochNs, "UTC");
    expect(zdt.timeZoneId).toBe("UTC");
    expect(zdt.year).toBe(2024);
    expect(zdt.month).toBe(3);
    expect(zdt.day).toBe(15);
    expect(zdt.hour).toBe(13);
    expect(zdt.minute).toBe(45);
    expect(zdt.second).toBe(30);
  });

  test("calendarId is iso8601", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "UTC");
    expect(zdt.calendarId).toBe("iso8601");
  });

  test("canonical named time zones are accepted and preserved", () => {
    const zones = [
      "Africa/Cairo",
      "America/Los_Angeles",
      "Asia/Tokyo",
      "Europe/London",
      "Pacific/Auckland",
      "UTC",
    ];
    for (const id of zones) {
      expect(new Temporal.ZonedDateTime(0n, id).timeZoneId).toBe(id);
    }
    expect(() => new Temporal.ZonedDateTime(0n, "Not/AZone")).toThrow(RangeError);
  });

  test("a zone keeps the identifier's own spelling however it is written", () => {
    for (const id of ["Europe/London", "Asia/Calcutta", "Etc/GMT+5", "UTC", "Zulu"]) {
      for (const spelled of [id, id.toLowerCase(), id.toUpperCase(), id]) {
        expect(new Temporal.ZonedDateTime(0n, spelled).timeZoneId).toBe(id);
      }
    }
  });

  test("a string that is no time zone identifier throws", () => {
    for (const name of ["", "Europe/Nowhere", "__proto__", "constructor", "\u212Akst", "UTC ",
      "2020-01-01T00:00[Europe/London]"]) {
      expect(() => new Temporal.ZonedDateTime(0n, name)).toThrow(RangeError);
    }
  });

  test("constructor stores non-ISO calendarId", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "Europe/Madrid", "gregory");
    expect(zdt.calendarId).toBe("gregory");
  });

  test("constructor canonicalizes calendar aliases", () => {
    expect(new Temporal.ZonedDateTime(0n, "UTC", "islamicc").calendarId).toBe("islamic-civil");
    expect(new Temporal.ZonedDateTime(0n, "UTC", "ethiopic-amete-alem").calendarId).toBe("ethioaa");
  });

  test("epochMilliseconds", () => {
    const zdt = new Temporal.ZonedDateTime(1710510330000000000n, "UTC");
    expect(zdt.epochMilliseconds).toBe(1710510330000);
  });

  test("epochNanoseconds returns BigInt", () => {
    const zdt = new Temporal.ZonedDateTime(1710510330000000000n, "UTC");
    expect(zdt.epochNanoseconds).toBe(1710510330000000000n);
    expect(typeof zdt.epochNanoseconds).toBe("bigint");
  });

  test("offset for UTC", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "UTC");
    expect(zdt.offset).toBe("+00:00");
  });

  test("offsetNanoseconds for UTC", () => {
    const zdt = new Temporal.ZonedDateTime(0n, "UTC");
    expect(zdt.offsetNanoseconds).toBe(0);
  });

  test("requires BigInt for epochNanoseconds", () => {
    expect(() => new Temporal.ZonedDateTime(0, "UTC")).toThrow(TypeError);
  });
});

// a new.target that records each property read of it
const recordingNewTarget = (log) =>
  new Proxy(class {}, {
    get(target, key, receiver) {
      log.push(String(key));
      return Reflect.get(target, key, receiver);
    },
  });

describe.runIf(isTemporal)("Temporal.ZonedDateTime constructor and new.target", () => {
  test("rejects a time zone that is not a string before it reads new.target.prototype", () => {
    const log = [];
    expect(() => Reflect.construct(Temporal.ZonedDateTime, [0n, 1], recordingNewTarget(log))).toThrow(TypeError);
    expect(log).toEqual([]);
  });

  test("reads new.target.prototype once for valid arguments", () => {
    const log = [];
    const newTarget = recordingNewTarget(log);
    const value = Reflect.construct(Temporal.ZonedDateTime, [0n, "UTC"], newTarget);
    expect(log).toEqual(["prototype"]);
    expect(Object.getPrototypeOf(value)).toBe(newTarget.prototype);
    expect(Temporal.ZonedDateTime.prototype.toString.call(value)).toBe(new Temporal.ZonedDateTime(...[0n, "UTC"]).toString());
  });

  test("takes Temporal.ZonedDateTime.prototype when new.target.prototype is not an object", () => {
    const value = Reflect.construct(Temporal.ZonedDateTime, [0n, "UTC"], (class {}).bind());
    expect(Object.getPrototypeOf(value)).toBe(Temporal.ZonedDateTime.prototype);
  });

  test("keeps its prototype chain and requires new", () => {
    expect(Object.getPrototypeOf(Temporal.ZonedDateTime)).toBe(Function.prototype);
    expect(Object.getPrototypeOf(Temporal.ZonedDateTime.prototype)).toBe(Object.prototype);
    expect(() => Temporal.ZonedDateTime(...[0n, "UTC"])).toThrow(TypeError);
  });

  test("a subclass constructs through super()", () => {
    class Sub extends Temporal.ZonedDateTime {
      constructor(...args) {
        super(...args);
        this.extra = 1;
      }
    }
    const sub = new Sub(...[0n, "UTC"]);
    expect(Object.getPrototypeOf(sub)).toBe(Sub.prototype);
    expect(sub.extra).toBe(1);
    expect(sub.toString()).toBe(new Temporal.ZonedDateTime(...[0n, "UTC"]).toString());
  });

  test("a value carries the Temporal.ZonedDateTime brand only", () => {
    const value = new Temporal.ZonedDateTime(...[0n, "UTC"]);
    expect(() => Temporal.Duration.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.Instant.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDate.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainDateTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainMonthDay.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainTime.prototype.toString.call(value)).toThrow(TypeError);
    expect(() => Temporal.PlainYearMonth.prototype.toString.call(value)).toThrow(TypeError);
  });
});
