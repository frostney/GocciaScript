unit Goccia.FetchHandler;
{ A function of the engine's that answers fetch() in place of the network (TGocciaEngine.SetFetchFunction, ADR 0411).
  Goccia.Fetch gives it a request where it would start a worker, after every check that comes before one, as it gives
  one to a transport (Goccia.FetchTransport); the difference is that the function is script, or a host's function behind
  a script value, so it runs on the engine's thread, when the engine's pending work does and never inside fetch().

  Its answer goes through the request's responder, so it meets the rules a transport's does. The net capability judges
  what the engine can see of it: the request's host before the function is called, and the final URL after. A name that
  only the `private` scope allows is refused, because nothing here checks the address it stands for, as with the fetch
  device (Goccia.FetchDevice.Protocol). }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}

interface

uses
  Goccia.Core, Goccia.FetchTransport;

const
  { the failure of a request that nobody answers any more, such as without the memory for its answer }
  REQUEST_WITHOUT_ANSWER = 'fetch failed: the request ended without an answer';

{ the function that answers this engine's requests from here on, undefined for none. On the engine's thread, with its
  fetch natives defined }
procedure SetHostFetchFunction(AFunction: TValue);
function HostFetchSet: Boolean;
{ the request AId is the function's to answer through AResponder }
procedure AskHostFetch(AId: Integer; const ARequest: TGocciaFetchTransportRequest;
  const AResponder: IGocciaFetchResponder);
{ the script stopped waiting for AId. AAborts: the function's signal for it is aborted when the engine's pending work
  runs next; without it the caller has done that }
procedure DropFetchQuestion(AId: Integer; AAborts: Boolean);
{ whether the function is to be called for a request, or a signal of one to be aborted }
function HostFetchDue: Boolean;
{ does what HostFetchDue says, through ASettle, the prelude's settle function (Goccia.Fetch, fetchRegister), as
  settle(id, 4, function, [method, url, headers, body, redirect, timeoutMs, maxResponseBytes]) and, for a signal,
  settle(id, 5). False with an exception pending }
function RunHostFetch(const ASettle: TValue): Boolean;
{ fetchAnswer(id, status, statusText, headers, body, url), fetchFail(id, reason) and fetchFollow(answer, fulfilled,
  rejected) on the host's natives object at the
  root ANatives, and the unit's roots }
procedure DefineHostFetchNatives(ANatives: Integer; AFirstInEngine: Boolean);
{ the engine is torn down }
procedure HostFetchDone;

implementation

uses
  SysUtils, HTTPClient.Types, Goccia.FetchDevice.Protocol, Goccia.HTTP, Goccia.NativeLimits, Goccia.Promise, Goccia.TextEncoding,
  Goccia.ThreadCleanupRegistry, Goccia.ThreadState, Goccia.Thrown, Goccia.Typed, Goccia.TypedArrays, Goccia.VM;

const
  REDIRECT_NAMES: array[THTTPRedirectMode] of UnicodeString = ('follow', 'error', 'manual');
  FETCH_FAILED = 'fetch failed: ';

type
  { a request that the function has not answered }
  TFetchQuestion = record
    Id: Integer;
    { its body and headers go once the function has them }
    Request: TGocciaFetchTransportRequest;
    Responder: IGocciaFetchResponder;
    Asked: Boolean;
    { the prelude has the function's answer and is reading it, which ends with fetchAnswer or fetchFail }
    Answering: Boolean;
  end;

threadvar
  Handler: TValue;
  { the first QuestionCount and the first UnwantedCount are in use }
  Questions: array of TFetchQuestion;
  { the dropped requests whose signals are to be aborted }
  Unwanted: array of Integer;
  QuestionCount, UnwantedCount: Integer;

function HostFetchSet: Boolean;
begin
  Result := IsCallable(Handler);
end;

procedure SetHostFetchFunction(AFunction: TValue);
begin
  Handler := AFunction;
end;

function HostFetchDue: Boolean;
var I: Integer;
begin
  Result := UnwantedCount > 0;
  for I := 0 to QuestionCount - 1 do
    if not Questions[I].Asked or Questions[I].Answering then Exit(True);
end;

procedure AskHostFetch(AId: Integer; const ARequest: TGocciaFetchTransportRequest;
  const AResponder: IGocciaFetchResponder);
var N: Integer; Scope, Reason: string;
begin
  if FetchDeviceDestinationRefused(ARequest.Capabilities, ARequest.URL, Scope, Reason, ARequest.Method) then
  begin
    AResponder.Fail(Reason, Scope);
    Exit;
  end;
  N := QuestionCount;
  if N = Length(Questions) then SetLength(Questions, N * 2 + 4);
  { a place for each question's abort too, which then asks for no memory (DropFetchQuestion) }
  if UnwantedCount + N >= Length(Unwanted) then SetLength(Unwanted, (UnwantedCount + N) * 2 + 4);
  QuestionCount := N + 1;
  Questions[N].Id := AId;
  Questions[N].Request := ARequest;
  Questions[N].Responder := AResponder;
  Questions[N].Asked := False;
end;

function QuestionIndex(AId: Integer): Integer;
var I: Integer;
begin
  for I := 0 to QuestionCount - 1 do
    if Questions[I].Id = AId then Exit(I);
  Result := -1;
end;

{ taking one out asks for no memory, as SetLength to a smaller length would: this happens while an ended run is
  cleared up, possibly one that the system had none for }
procedure RemoveQuestion(AIndex: Integer);
var I: Integer;
begin
  for I := AIndex to QuestionCount - 2 do Questions[I] := Questions[I + 1];
  Dec(QuestionCount);
  Questions[QuestionCount] := Default(TFetchQuestion);
end;

procedure DropFetchQuestion(AId: Integer; AAborts: Boolean);
var I: Integer;
begin
  I := QuestionIndex(AId);
  if I < 0 then Exit;
  if Questions[I].Asked and AAborts then
  begin
    Unwanted[UnwantedCount] := AId;
    Inc(UnwantedCount);
  end;
  RemoveQuestion(I);
end;

{ the request AId, unless it is answered, fails: what was to answer it was refused memory, which ends the run, or the step
  of one. The work of an engine used in steps stays, and would wait for the answer. Its signal aborts, for what the
  function still does. Asks for no memory (AskHostFetch left the place) }
procedure FailUnanswered(AId: Integer);
var I: Integer; Responder: IGocciaFetchResponder;
begin
  I := QuestionIndex(AId);
  if I < 0 then Exit;
  Responder := Questions[I].Responder;
  RemoveQuestion(I);
  Unwanted[UnwantedCount] := AId;
  Inc(UnwantedCount);
  Responder.Fail(REQUEST_WITHOUT_ANSWER);
end;

{ what is pending, as the request's failure; False when it ends the run }
function FailWithPending(const AResponder: IGocciaFetchResponder): Boolean;
var Text: UnicodeString;
begin
  if AbortKind <> 0 then Exit(False);
  PushRoot(Pending);
  Pending := VUndefined;
  Text := ThrownText(RootAt(TempTop - 1));
  PopRoots(1);
  AResponder.Fail(FETCH_FAILED + string(Text));
  Result := True;
end;

{ the question AId fails with what is pending. Writing that runs script, so the question is looked for again }
function FailQuestion(AId: Integer): Boolean;
var I: Integer;
begin
  Result := FailWithPending(Questions[QuestionIndex(AId)].Responder);
  I := QuestionIndex(AId);
  if I >= 0 then RemoveQuestion(I);
end;

{ AText at the end of the array on top of the root stack; False when the memory limit refused it }
function PushItemText(const AText: UnicodeString): Boolean;
var V: TValue;
begin
  Result := StrFromUnicodeChecked(AText, V);
  if Result then ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
end;

{ the array below the top of the root stack gets the one on top }
procedure FinishItem;
begin
  ArrayPush(ObjOf(RootAt(TempTop - 2)), RootAt(TempTop - 1));
  PopRoots(1);
end;

{ the request as the prelude's settle function gets it, on top of the root stack }
function PushRequest(const ARequest: TGocciaFetchTransportRequest): Boolean;
var I: Integer; Body: TValue;
begin
  PushRoot(MkPtr(NewArray(0, 7)));
  if not PushItemText(ARequest.Method) or not PushItemText(ARequest.URL) then Exit(False);
  PushRoot(MkPtr(NewArray(0, Length(ARequest.Headers))));
  for I := 0 to High(ARequest.Headers) do
  begin
    PushRoot(MkPtr(NewArray(0, 2)));
    if not PushItemText(ARequest.Headers[I].Name) or not PushItemText(ARequest.Headers[I].Value) then Exit(False);
    FinishItem;
  end;
  FinishItem;
  Body := VNull;
  if (Length(ARequest.Body) > 0) and not NewUint8Array(ARequest.Body, Body) then Exit(False);
  ArrayPush(ObjOf(RootAt(TempTop - 1)), Body);
  if not PushItemText(REDIRECT_NAMES[ARequest.Redirect]) then Exit(False);
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkInt(ARequest.TimeoutMilliseconds));
  ArrayPush(ObjOf(RootAt(TempTop - 1)), MkInt(ARequest.MaxResponseBytes));
  Result := True;
end;

function CallSettle(const ASettle: TValue; const A: array of TValue): Boolean;
var I, Base: Integer; R: TValue;
begin
  Base := TempTop;
  for I := 0 to High(A) do PushRoot(A[I]);
  Result := CallValue(ASettle, VUndefined, @TempRoots[Base], Length(A), R);
  PopRoots(TempTop - Base);
end;

{ the function called for the question AIndex }
function AskQuestion(ASettle, AIndex: Integer): Boolean;
var Base, Id: Integer; Request: TGocciaFetchTransportRequest;
begin
  Id := Questions[AIndex].Id;
  Request := Questions[AIndex].Request;
  Questions[AIndex].Asked := True;
  Questions[AIndex].Request.Headers := nil;
  Questions[AIndex].Request.Body := nil;
  Base := TempTop;
  try
    if not PushRequest(Request) then
    begin
      PopRoots(TempTop - Base);
      Exit(FailQuestion(Id));
    end;
    Request.Headers := nil;
    Request.Body := nil;
    Result := CallSettle(RootAt(ASettle), [MkInt(Id), MkInt(4), Handler, RootAt(TempTop - 1)]);
    PopRoots(TempTop - Base);
  except
    PopRoots(TempTop - Base);
    FailUnanswered(Id);
    raise;
  end;
end;

{ RunHostFetch, with the settle function in the root ASettle, because each call may move it }
function RunQuestions(ASettle: Integer): Boolean;
var I, Limit, Id: Integer;
begin
  Result := True;
  { a run that read an answer and was refused memory on the way left it at that }
  I := 0;
  while I < QuestionCount do
    if Questions[I].Answering then FailUnanswered(Questions[I].Id) else Inc(I);
  { one at a time: a script that is stopped in a listener of one signal leaves the others for the next time }
  while UnwantedCount > 0 do
  begin
    Id := Unwanted[0];
    for I := 1 to UnwantedCount - 1 do Unwanted[I - 1] := Unwanted[I];
    Dec(UnwantedCount);
    try
      if not CallSettle(RootAt(ASettle), [MkInt(Id), MkInt(5)]) then Exit(False);
    except
      { refused memory: the signal is told again. AskHostFetch left the place }
      for I := UnwantedCount downto 1 do Unwanted[I] := Unwanted[I - 1];
      Unwanted[0] := Id;
      Inc(UnwantedCount);
      raise;
    end;
  end;
  { those that a call of the function brings wait for the next time }
  if QuestionCount = 0 then Exit;
  Limit := Questions[QuestionCount - 1].Id;
  I := 0;
  while I < QuestionCount do
    if Questions[I].Asked then Inc(I)
    else if Questions[I].Id > Limit then Exit
    else
    begin
      if not AskQuestion(ASettle, I) then Exit(False);
      { the call may have taken some off the list }
      I := 0;
    end;
end;

function RunHostFetch(const ASettle: TValue): Boolean;
begin
  if not IsCallable(ASettle) then Exit(True);
  PushRoot(ASettle);
  try
    Result := RunQuestions(TempTop - 1);
  finally
    PopRoots(1);
  end;
end;

{ ---- the answer ---- }

function ArgOf(AArgs: PValue; AArgc, AIndex: Integer): TValue; inline;
begin
  if AIndex <= AArgc then Result := AArgs[AIndex] else Result := VUndefined;
end;

function TextOf(AValue: TValue): string;
begin
  if IsString(AValue) then Result := string(StrToUnicode(StrOf(AValue))) else Result := '';
end;

{ the answer's headers: an array of [name, value] of the prelude's, all strings }
function HeadersOf(AList: TValue): THTTPHeaders;
var I: Integer; Pair: PObj;
begin
  Result := nil;
  if not IsObject(AList) or (ObjOf(AList)^.OKind <> okArray) then Exit;
  SetLength(Result, ArrayLen(ObjOf(AList)));
  for I := 0 to High(Result) do
  begin
    Pair := ObjOf(ObjOf(AList)^.Elements^.Data[I]);
    Result[I].Name := TextOf(Pair^.Elements^.Data[0]);
    Result[I].Value := TextOf(Pair^.Elements^.Data[1]);
  end;
end;

{ a string is its UTF-8, as a Response made of one has it }
function BodyOf(AValue: TValue): TBytes;
var P: PByte; N: Int64; S: PStr;
begin
  Result := nil;
  if IsString(AValue) then
  begin
    S := StrOf(AValue);
    SetLength(Result, UTF8CharsLength(StrChars(S), S^.Len));
    if Length(Result) > 0 then WriteUTF8Chars(StrChars(S), S^.Len, @Result[0]);
  end
  else if IsObject(AValue) and (ReadBytesOf(AValue, P, N) = brRead) and (N > 0) then
  begin
    SetLength(Result, N);
    Move(P^, Result[0], N);
  end;
end;

{ the answer to the question AIndex, from fetchAnswer's arguments }
function AnswerQuestion(AIndex: Integer; AArgs: PValue; AArgc: Integer): Boolean;
var Asked: TFetchQuestion; Response: THTTPResponse; Scope, Reason: string; Moved: Boolean;
begin
  Result := True;
  Asked := Questions[AIndex];
  Response := Default(THTTPResponse);
  Response.StatusCode := Trunc(NumOf(ArgOf(AArgs, AArgc, 2)));
  Response.StatusText := TextOf(ArgOf(AArgs, AArgc, 3));
  Response.Headers := HeadersOf(ArgOf(AArgs, AArgc, 4));
  Response.Body := BodyOf(ArgOf(AArgs, AArgc, 5));
  Response.FinalURL := TextOf(ArgOf(AArgs, AArgc, 6));
  if Response.FinalURL <> '' then
    try
      Response.FinalURL := NormalizeHTTPRequestURL(Response.FinalURL);
    except
      { a host's IDNA polls the run's limits, whose error is pending. When the script can catch it, the prelude fails
        the request with it, which is therefore still there }
      on ENativeWorkStopped do Exit(False);
      { the responder refuses it }
      on EHTTPError do ;
    end;
  Moved := (Response.FinalURL <> '') and (Response.FinalURL <> Asked.Request.URL);
  Response.Redirected := Moved;
  { an answer from where it was asked: the check before the call was for it. Elsewhere the function does not say with
    which method it got there }
  if Moved and FetchDeviceFinalURLRefused(Asked.Request.Capabilities, Asked.Request.URL, Response.FinalURL, Scope,
    Reason, Asked.Request.Method, True) then
    Asked.Responder.Fail(Reason, Scope)
  else
    Asked.Responder.Respond(Response);
  RemoveQuestion(AIndex);
end;

function FetchAnswerNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var I, Id: Integer;
begin
  ARes := VUndefined;
  Id := Trunc(NumOf(ArgOf(AArgs, AArgc, 1)));
  I := QuestionIndex(Id);
  if I < 0 then Exit(True);
  try
    Result := AnswerQuestion(I, AArgs, AArgc);
  except
    FailUnanswered(Id);
    raise;
  end;
end;

function FetchFailNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var Id: Integer;
begin
  ARes := VUndefined;
  Id := Trunc(NumOf(ArgOf(AArgs, AArgc, 1)));
  if QuestionIndex(Id) < 0 then Exit(True);
  Pending := ArgOf(AArgs, AArgc, 2);
  try
    Result := FailQuestion(Id);
  except
    FailUnanswered(Id);
    raise;
  end;
end;

{ fetchAnswering(id): the answer to request id is about to be read }
function FetchAnsweringNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var I: Integer;
begin
  ARes := VUndefined;
  I := QuestionIndex(Trunc(NumOf(ArgOf(AArgs, AArgc, 1))));
  if I >= 0 then Questions[I].Answering := True;
  Result := True;
end;

{ fetchFollow(answer, fulfilled, rejected): whether the function's answer is a promise. If so, one of the two gets what
  becomes of it, and no `then` or `constructor` that a script changed is read on the way }
function FetchFollowNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
begin
  ARes := MkBool(IsPromiseValue(ArgOf(AArgs, AArgc, 1)));
  if ARes = VTrue then
    PromiseThenNative(AArgs[1], ArgOf(AArgs, AArgc, 2), ArgOf(AArgs, AArgc, 3), VUndefined);
  Result := True;
end;

procedure DefineHostFetchNatives(ANatives: Integer; AFirstInEngine: Boolean);
begin
  if AFirstInEngine then
  begin
    AddRoot(@Handler);
    Handler := VUndefined;
  end;
  DefineNative(RootAt(ANatives), 'fetchAnswer', FetchAnswerNative, 6);
  DefineNative(RootAt(ANatives), 'fetchFail', FetchFailNative, 2);
  DefineNative(RootAt(ANatives), 'fetchFollow', FetchFollowNative, 3);
  DefineNative(RootAt(ANatives), 'fetchAnswering', FetchAnsweringNative, 1);
end;

procedure HostFetchDone;
begin
  Handler := VUndefined;
  Questions := nil;
  QuestionCount := 0;
  Unwanted := nil;
  UnwantedCount := 0;
end;

initialization
  {$I Goccia.FetchHandler.ThreadState.inc}
  RegisterThreadvarCleanup(@HostFetchDone);
end.
