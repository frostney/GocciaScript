import { describe, expect, test } from "bun:test";
import {
  createIcuDataLoader,
  ICU_DATA_TIMEOUT_MS,
  icuDataOption,
} from "../../../packages/gocciascript/src/icu-data";
import { stubXhr } from "./fetch-device-xhr";

const DATA_URL = "/engines/nightly/0123456789abcdef/icu/icudt79l.dat";

describe("ICU's data loader", () => {
  test("reads the file synchronously, once per URL", () => {
    const { XMLHttpRequest, calls } = stubXhr({
      [DATA_URL]: { status: 200, body: new Uint8Array([1, 2, 3]) },
    });
    const load = createIcuDataLoader(XMLHttpRequest);
    expect(load(DATA_URL)).toEqual(new Uint8Array([1, 2, 3]));
    expect(load(DATA_URL)).toEqual(new Uint8Array([1, 2, 3]));
    expect(calls).toHaveLength(1);
    expect(calls[0]).toMatchObject({
      method: "GET",
      async: false,
      responseType: "arraybuffer",
      timeout: ICU_DATA_TIMEOUT_MS,
    });
  });

  test("gives nothing for a file that did not arrive, and asks again the next time", () => {
    const answers: Parameters<typeof stubXhr>[0] = {
      [DATA_URL]: { status: 404, body: "not found" },
      "/gone.dat": { throws: "NetworkError" },
    };
    const { XMLHttpRequest } = stubXhr(answers);
    const load = createIcuDataLoader(XMLHttpRequest);
    expect(load(DATA_URL)).toBeNull();
    expect(load("/gone.dat")).toBeNull();
    answers[DATA_URL] = { status: 200, body: new Uint8Array([1]) };
    expect(load(DATA_URL)).toEqual(new Uint8Array([1]));
  });

  test("gives nothing where there is no XMLHttpRequest", () => {
    expect(createIcuDataLoader()(DATA_URL)).toBeNull();
  });

  test("a run's option keeps the file's name, which ICU looks for", () => {
    const { XMLHttpRequest } = stubXhr({
      [DATA_URL]: { status: 200, body: new Uint8Array([7]) },
    });
    const option = icuDataOption(DATA_URL, createIcuDataLoader(XMLHttpRequest));
    expect(option.name).toBe("icudt79l.dat");
    expect(option.load()).toEqual(new Uint8Array([7]));
  });
});
