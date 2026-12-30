// The engine has Response, and no Request: this is one, for what Hono reads of it.
globalThis.Request ??= class Request extends Response {
  constructor(url, { method = "GET", headers, body } = {}) {
    super(body);
    Object.defineProperties(this, {
      url: { value: String(url) },
      method: { value: method },
      headers: { value: new Headers(headers) },
    });
  }
};
