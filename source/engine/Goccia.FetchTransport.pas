unit Goccia.FetchTransport;
{ The embedder's fetch transport (ADR 0146): types only, so a host can name a transport without pulling the fetch
  machinery or the socket client into its unit closure. Goccia.Fetch hands each request to the engine's transport,
  when it has one, in place of a worker thread, and has FetchOverNetwork, the built-in client a transport forwards
  to. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  SysUtils, HTTPClient.Types, Goccia.Capabilities;

type
  { One request a script made with fetch(), as the transport receives it. The engine has already applied everything
    fetch() decides before any network work: the URL parsed, the destination host allowed by the net capability (and
    audited), the method checked, an aborted signal rejected, and the thread's cap of 16 requests in flight (a request
    past it waits its turn and reaches the transport when a slot frees). A request the built-in client would refuse to
    send (an unsupported scheme, a control character in the request target or a header) fails with that client's
    TypeError and never reaches the transport. }
  TGocciaFetchTransportRequest = record
    { "GET", "HEAD", "POST", "PUT", "PATCH" or "DELETE", upper case }
    Method: string;
    { the URL the built-in client would send: the URL fetch() received, serialized without its fragment by the parser
      new URL() uses (NormalizeHTTPRequestURL). It parses, has no username or password, and its host is the one the
      net capability judged }
    URL: string;
    { the request's header list in the order fetch() collected it; the built-in client adds its own connection
      headers (Host, Connection, ...) on the wire }
    Headers: THTTPHeaders;
    { the request body (empty for GET and HEAD, and for another method's request with no body) }
    Body: TBytes;
    { fetch()'s redirect option (WHATWG Fetch, RequestRedirect): hrmFollow follows at most 20 redirects, a 21st being
      a network error; hrmError answers any redirect status with a network error; hrmManual answers with the
      redirect response itself. A transport that performs redirects must honour it, as FetchOverNetwork does; the
      engine takes the answer as given }
    Redirect: THTTPRedirectMode;
    { milliseconds left until the run's deadline or the request's AbortSignal.timeout(), whichever is sooner (0:
      neither applies). The engine enforces both itself; this is what a transport that does real I/O bounds it by }
    TimeoutMilliseconds: Integer;
    { the response-body ceiling in bytes, resolved (never 0): a response whose body is larger rejects with TypeError }
    MaxResponseBytes: Integer;
    { the engine's capability set. The engine checked the URL's host by name; a transport that performs real I/O
      checks every redirect hop and the address each name resolves to against it, as FetchOverNetwork does. A
      transport that hands the request to a host that cannot (the fetch device of a WebAssembly build in a browser,
      ADR 0237) checks what it can see, the final URL, and refuses a name only the private scope would allow, whose
      address nothing checks }
    Capabilities: TGocciaCapabilities;
  end;

  { The answer side of one request. Every method may be called from any thread; the first answer wins and later ones
    are refused. The engine settles the fetch() promise on its own thread at its next completion pump, never inside
    the fetch() call. }
  IGocciaFetchResponder = interface
    ['{4C1B8E2A-6D3F-4A5B-9E7C-2F8A1D0B3C64}']
    { Answers with a response: the final one, after any redirects the transport followed. Response.url is
      AResponse.FinalURL normalized as the built-in client's final URL is (empty: the request's URL). Header values
      lose their leading and trailing tabs and spaces, and the body of a HEAD response or of a 204, 205 or 304
      response is dropped. Header values and status text are bytes, one per character up to U+00FF. A status
      outside 200..599, status text that is not a reason phrase (tab, space, visible ASCII, U+0080..U+00FF), a
      header name that is not a token, a header value with NUL, CR, LF or a character past U+00FF, a final URL that
      is not an absolute http(s) URL the built-in client accepts, or a body over the ceiling rejects the fetch with
      TypeError instead. The engine copies what it keeps. False when the request was already answered or cancelled }
    function Respond(const AResponse: THTTPResponse): Boolean;
    { Answers with a network error: the fetch rejects with a TypeError whose message is AMessage. A non-empty
      ADeniedScope means the net capability refused a destination (host, plus a non-default port); the fetch then
      rejects with PermissionDenied for that scope, as a refused redirect hop does, and the refusal is audited as a
      net.fetch deny of the scope's host at the fetch() call, AMessage its reason (host-side text the script never
      sees). False when the request was already answered or cancelled }
    function Fail(const AMessage: string; const ADeniedScope: string = ''): Boolean;
    { True once the script will not see an answer: its signal aborted the request, its engine discarded it (the run
      failed or ended), or Fetch raised. That holds even for an answer already taken but not yet settled. A
      transport may stop its work then; an answer it still gives is refused. A request that settled is not
      cancelled }
    function IsCancelled: Boolean;
  end;

  { An embedder's transport for fetch(), installed per engine (TGocciaEngine.FetchTransport); with none, fetch()
    performs its requests over the network. }
  IGocciaFetchTransport = interface
    ['{9A2D5F17-3B8C-4E61-A0D4-7C5E9B1F2A38}']
    { Called on the engine's thread, once per request: inside the script's fetch() call, or for a request that waited
      for a slot when an earlier one leaves. Answer through AResponder now or later, from any thread; the run waits
      while the request is unanswered, until the run's deadline or the request's signal ends the wait. The wait runs
      no script and so consumes no instruction budget. Must not run script or call into the engine. An exception
      raised here cancels the request, even when the transport answered first, and the fetch rejects with TypeError
      (`fetch failed: <message>`); an engine fault stops the process, as from any native code (ADR 0201) }
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

implementation

end.
