unit ns_url_request;

{
  TNSHTTPSendAndReceive class for use by itself as an HTTP client or with
   Web Service Toolkit (http://wiki.freepascal.org/Web_Service_Toolkit).

  Author:    Phil Hess.
  Copyright: Copyright 2011 Phil Hess.
  License:   Modified LGPL (see Free Pascal's rtl/COPYING.FPC).
             This means you can link your code to this compiled unit (statically
             in a standalone executable or dynamically in a library) without
             releasing your code. Only changes to this unit need to be made
             publicly available.
}

{$modeswitch ObjectiveC1}

interface

uses
  SysUtils,
  Classes,
  CocoaUtils,
{$IF DEFINED(IPHONESIM) OR DEFINED(CPUARM) OR (DEFINED(CPUAARCH64) AND DEFINED(IOS))}  //iOS (aarch64 alone is also macOS Apple Silicon)
 {$IFDEF NoiPhoneAll}
  Foundation
 {$ELSE}
  iPhoneAll
 {$ENDIF}
{$ELSE}  //macOS
 {$IFDEF NoCocoaAll}
  Foundation
 {$ELSE}
  CocoaAll
 {$ENDIF}
{$ENDIF};

type

  { TNSHTTPSendAndReceive }

  TNSHTTPSendAndReceive = class(TObject)
  private
    FAddress : string;
    FMethod : string;
    FTimeOut : Integer;
    FLastErrMsg : string;
  public
    property Address : string read FAddress write FAddress;
    property Method : string read FMethod write FMethod;
    property TimeOut : Integer read FTimeOut write FTimeOut;
    property LastErrMsg : string read FLastErrMsg;
    constructor Create;
    class procedure SimpleGet(AUrl: string; AStream: TStream);
    class procedure SimpleGetLimited(AUrl: string; AStream: TStream; AMaxSize: Int64);
    function SendAndReceive(ARequest  : TStream;
                            AResponse : TStream;
                            Headers   : TStringList) : Boolean; overload;
    function SendAndReceive(out AResponse : string) : Boolean; overload;
    function PostForm(const FormFields : string;
                        out AResponse  : string) : Boolean; overload;
  end;


implementation

type
  TLimitedRequestState = class
    Stream: TStream;
    MaxSize: Int64;
    Done: Boolean;
    Redirects: Integer;
    ErrorText: string;
  end;
  TLimitedRequestDelegate = objcclass(NSObject)
    State: TLimitedRequestState;
    procedure ReceivedResponse(Connection: NSURLConnection; Response: NSURLResponse); message 'connection:didReceiveResponse:';
    procedure ReceivedData(Connection: NSURLConnection; Data: NSData); message 'connection:didReceiveData:';
    procedure Failed(Connection: NSURLConnection; Error: NSError); message 'connection:didFailWithError:';
    procedure Finished(Connection: NSURLConnection); message 'connectionDidFinishLoading:';
    function Redirect(Connection: NSURLConnection; Request: NSURLRequest; Response: NSURLResponse): NSURLRequest; message 'connection:willSendRequest:redirectResponse:';
  end;

procedure TLimitedRequestDelegate.ReceivedResponse(Connection: NSURLConnection; Response: NSURLResponse);
begin
  if State = nil then Exit;
  if not Response.isKindOfClass(NSHTTPURLResponse) then
    State.ErrorText := 'Expected an HTTP image response'
  else if (NSHTTPURLResponse(Response).statusCode < 200) or
    (NSHTTPURLResponse(Response).statusCode >= 300) then
    State.ErrorText := 'HTTP '+IntToStr(NSHTTPURLResponse(Response).statusCode)
  else if Response.expectedContentLength > State.MaxSize then
    State.ErrorText := 'The downloaded image is too large';
  if State.ErrorText <> '' then begin State.Done := True; Connection.cancel; end;
end;
procedure TLimitedRequestDelegate.ReceivedData(Connection: NSURLConnection; Data: NSData);
begin
  if (State = nil) or State.Done then Exit;
  try
    if Int64(Data.length) > State.MaxSize-State.Stream.Position then
      raise EStreamError.Create('The downloaded image is too large');
    State.Stream.WriteBuffer(Data.bytes^, Data.length);
  except on E: Exception do
    begin State.ErrorText := E.Message; State.Done := True; Connection.cancel; end;
  end;
end;
procedure TLimitedRequestDelegate.Failed(Connection: NSURLConnection; Error: NSError);
begin
  if State = nil then Exit;
  if State.ErrorText = '' then State.ErrorText := NSStringToString(Error.localizedDescription);
  State.Done := True;
end;
procedure TLimitedRequestDelegate.Finished(Connection: NSURLConnection);
begin if State <> nil then State.Done := True; end;
function TLimitedRequestDelegate.Redirect(Connection: NSURLConnection; Request: NSURLRequest; Response: NSURLResponse): NSURLRequest;
var Scheme, OldScheme: string; SafeRequest: NSMutableURLRequest;
begin
  Result := nil;
  if State = nil then Exit;
  Scheme := LowerCase(NSStringToString(Request.URL.scheme));
  if Assigned(Response) then
  begin
    Inc(State.Redirects);
    OldScheme := LowerCase(NSStringToString(Response.URL.scheme));
  end else OldScheme := Scheme;
  if (State.Redirects > 5) or not ((Scheme='http') or (Scheme='https')) or
    ((OldScheme='https') and (Scheme<>'https')) or
    (Request.URL.user <> nil) or (Request.URL.password <> nil) then
  begin State.ErrorText := 'Invalid image redirect'; State.Done := True; Connection.cancel; Exit; end;
  SafeRequest := NSMutableURLRequest(Request.mutableCopy);
  SafeRequest.setHTTPShouldHandleCookies(False);
  Result := NSURLRequest(SafeRequest.autorelease);
end;
class procedure TNSHTTPSendAndReceive.SimpleGetLimited(AUrl: string; AStream: TStream; AMaxSize: Int64);
var Request: NSMutableURLRequest; Delegate: TLimitedRequestDelegate;
  Connection: NSURLConnection; State: TLimitedRequestState; Deadline: QWord;
begin
  State := TLimitedRequestState.Create;
  Delegate := TLimitedRequestDelegate.alloc.init;
  Connection := nil;
  try
    State.Stream := AStream; State.MaxSize := AMaxSize; Delegate.State := State;
    Request := NSMutableURLRequest.requestWithURL_cachePolicy_timeoutInterval(
      NSURL.URLWithString(NSStringUtf8(AUrl)), NSURLRequestReloadIgnoringLocalCacheData, 30);
    Request.setHTTPShouldHandleCookies(False);
    Connection := NSURLConnection.alloc.initWithRequest_delegate_startImmediately(Request, Delegate, False);
    if Connection = nil then raise Exception.Create('Cannot start image download');
    Connection.start;
    Deadline := GetTickCount64+30000;
    while not State.Done do
    begin
      if GetTickCount64 >= Deadline then
      begin State.ErrorText := 'Image download timed out'; Break; end;
      NSRunLoop.currentRunLoop.runMode_beforeDate(NSDefaultRunLoopMode, NSDate.dateWithTimeIntervalSinceNow(0.05));
    end;
    if State.ErrorText <> '' then raise Exception.Create(State.ErrorText);
    AStream.Position := 0;
  finally
    if Connection <> nil then begin Connection.cancel; Connection.release; end;
    Delegate.State := nil;
    Delegate.release;
    State.Free;
  end;
end;

constructor TNSHTTPSendAndReceive.Create;
begin
  inherited Create;
  FMethod := 'GET';
  FTimeOut := 30;
end;

class procedure TNSHTTPSendAndReceive.SimpleGet(AUrl: string; AStream: TStream);
begin
  With Self.Create do
    try
      Address:= AUrl;
      if not SendAndReceive(nil,AStream,nil) then
        raise exception.Create('SimpleGet failed');
    finally
      Free;
    end;
end;

function TNSHTTPSendAndReceive.SendAndReceive(ARequest  : TStream;
                                              AResponse : TStream;
                                              Headers   : TStringList) : Boolean;
 {Send HTTP request to current Address URL, returning downloaded data
   in AResponse stream and True as function result. If error occurs,
   return False and set LastErrMsg.
  Optional ARequest stream can be used to set the HTTP request body.
  Optional Headers list of name-value pairs can be used to set
   HTTP headers.}
var
  urlRequest  : NSMutableURLRequest;
  requestData : NSMutableData;
  HdrNum      : Integer;
  urlResponse : NSURLResponse;
  error       : NSError;
  urlData     : NSData;
begin
  Result := False;
  try
    urlRequest := NSMutableURLRequest.requestWithURL_cachePolicy_timeoutInterval(
                   NSURL.URLWithString(NSStringUtf8(Address)),
                   NSURLRequestUseProtocolCachePolicy, Timeout);

    if Method <> '' then
      urlRequest.setHTTPMethod(NSStringUtf8(Method));

    if Assigned(ARequest) and (ARequest.Size > 0) then
      begin
      try
        requestData := NSMutableData.alloc.initWithLength(ARequest.Size);
        ARequest.Position := 0;
        ARequest.ReadBuffer(requestData.mutableBytes^, ARequest.Size);
        urlRequest.setHTTPBody(requestData);
      finally
        requestData.release;
        end;
      end;

    if Assigned(Headers) then
      begin
      for HdrNum := 0 to Headers.Count-1 do
        begin
        urlRequest.addValue_forHTTPHeaderField(NSStringUtf8(Headers.ValueFromIndex[HdrNum]),
                                               NSStringUtf8(Headers.Names[HdrNum]));
        end;
      end;

    urlData := NSURLConnection.sendSynchronousRequest_returningResponse_error(
                urlRequest, @urlResponse, @error);
    if not Assigned(urlData) then
      begin
      FLastErrMsg := NSStringToString(error.localizedDescription);
      Exit;
      end;

    AResponse.Position := 0;
    AResponse.WriteBuffer(urlData.bytes^, urlData.length);
    AResponse.Position := 0;
    Result := True;

  except
    on E : Exception do
      begin
      FLastErrMsg := E.Message;
      end;
  end;
end;


function TNSHTTPSendAndReceive.SendAndReceive(out AResponse : string) : Boolean;
 {Send HTTP request to current Address URL, returning downloaded data
   in AResponse string and True as function result. If error occurs,
   return False and set LastErrMsg.}
var
  Data : TMemoryStream;
begin
  Data := TMemoryStream.Create;
  try
    Result := SendAndReceive(nil, Data, nil);
    if Result then
      begin
      SetLength(AResponse, Data.Size);
      if Data.Size > 0 then
        Data.Read(AResponse[1], Data.Size);
      end;
  finally
    Data.Free;
  end;
end;


function TNSHTTPSendAndReceive.PostForm(const FormFields : string;
                                          out AResponse  : string) : Boolean;
 {Post FormFields to current Address URL, returning downloaded data
   in AResponse string and True as function result. If error occurs,
   return False and set LastErrMsg.
  Note FormFields must be in URL query string form (for example,
   'name1=value1&name2=value2') and URL encoded.}
var
  Request : TMemoryStream;
  Headers : TStringList;
  Data    : TMemoryStream;
begin
  Request := TMemoryStream.Create;
  Headers := TStringList.Create;
  Data := TMemoryStream.Create;
  try
    FMethod := 'POST';
    if FormFields <> '' then
      Request.Write(FormFields[1], Length(FormFields));
    Headers.Add('Content-Type=application/x-www-form-urlencoded');
    Headers.Add('Content-Length=' + IntToStr(Request.Size));
    Result := SendAndReceive(Request, Data, Headers);
    if Result then
      begin
      SetLength(AResponse, Data.Size);
      if Data.Size > 0 then
        Data.Read(AResponse[1], Data.Size);
      end;
  finally
    Request.Free;
    Headers.Free;
    Data.Free;
  end;
end;


end.

