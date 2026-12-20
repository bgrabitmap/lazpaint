program test_link;
{$mode objfpc}{$H+}
uses Interfaces, Forms, Classes, SysUtils, BGRABitmap, UImageLink, UOnline;
var Base, DataURL: string; Log:TStringList; Checks,Failures:Integer; B:TBGRABitmap; S:TMemoryStream;
procedure Check(OK:Boolean;const Msg:string);
begin Inc(Checks);if OK then Log.Add('PASS '+Msg) else begin Inc(Failures);Log.Add('FAIL '+Msg);end;end;
procedure ExpectImage(const Input,Msg:string);
begin
 B:=GetBitmapFromLinkOrHtml(Input,8192,8192);
 try Check((B.Width=2) and (B.Height=2),Msg);finally B.Free;end;
end;
procedure ExpectFailure(const Input,Msg:string);
var Failed:Boolean;
begin
 Failed:=False;B:=nil;
 try B:=GetBitmapFromLinkOrHtml(Input,8192,8192);except on E:Exception do begin Failed:=True;Log.Add('Expected: '+E.Message);end;end;
 B.Free;Check(Failed,Msg);
end;
begin
 Application.Initialize;Base:=ParamStr(1);Log:=TStringList.Create;
 try
  Check(ImageLinkFromHtml('<img src="https://example.test/a?x=1&amp;y=2">')='https://example.test/a?x=1&y=2','HTML entities and HTTPS preserved');
  Check(ImageLinkFromHtml('<img src="https://example.test/a?x=1&#x26;y=2">')='https://example.test/a?x=1&y=2','hexadecimal HTML entity');
  Check(ImageLinkFromHtml('<IMG SRC='+Base+'/image.png>')=Base+'/image.png','unquoted HTML source');
  Check(ImageLinkFromHtml('<!-- <img src="bad"> --><img src="good">')='good','comments ignored');
  Check(ImageLinkFromHtml('<script>var a=''<img src="bad">'';</script><img src="good">')='good','script text ignored');
  Check(ImageLinkFromHtml('<style>x{content:''<img src="bad">''}</style><img src="good">')='good','style text ignored');
  Check(ImageLinkFromHtml('<base href="'+Base+'/folder/"><img src="../image.png">')=Base+'/image.png','HTML base resolves relative source');
  Check(ImageLinkFromHtml('Version:1.0'+#13#10+'SourceURL:'+Base+'/folder/page'+#13#10+'<img src="../image.png">')=Base+'/image.png','CF_HTML SourceURL resolves relative source');
  Check(ImageLinkFromHtml('<img src="first"><img src="second">')='first','first image selected');
  Check(ImageLinkFromHtml('<p>No image</p>')='','HTML without image');
  Check(ImageLinkFromHtml('<img src="unfinished')='','incomplete tag');
  ExpectImage(Base+'/image.png','HTTP PNG import');
  ExpectImage('<img src="'+Base+'/image.png">','HTML image import');
  ExpectImage(Base+'/redirect','HTTP image redirect');
  ExpectFailure(Base+'/missing','HTTP error rejected');
  ExpectFailure(Base+'/notimage','non-image rejected');
  ExpectFailure(Base+'/oversize','oversized Content-Length rejected');
  ExpectFailure(Base+'/huge.bmp','dimensions rejected before decoding');
  ExpectFailure(Base+'/tofile','redirect to file rejected');
  ExpectFailure('file:///etc/hosts','local file source rejected');
  ExpectFailure('http://user:password@localhost/image.png','credentials rejected');
  ExpectFailure('<img src="relative.png">','relative source without origin rejected');
  DataURL:='data:image/png;base64,'+Trim(StringReplace(ParamStr(2),#10,'',[rfReplaceAll]));
  ExpectImage(DataURL,'base64 data URL');
  ExpectImage('<img src="'+DataURL+'">','HTML base64 image');
  ExpectFailure('data:image/png;bad,123','invalid data URL');
  S:=TMemoryStream.Create;
  try
   try MyHttpGet(Base+'/chunked',S,32);Check(False,'stream byte limit enforced');
   except on E:Exception do Check((S.Size<=32) and (Pos('too large',LowerCase(E.Message))>0),'stream byte limit enforced');end;
   S.Clear;
   try MyHttpGet(Base+'/fixed-large',S,32);Check(False,'declared byte limit enforced');
   except on E:Exception do Check((S.Size=0) and (Pos('too large',LowerCase(E.Message))>0),'declared byte limit enforced');end;
  finally S.Free;end;
 except on E:Exception do begin Inc(Failures);Log.Add('UNEXPECTED '+E.ClassName+': '+E.Message);end;end;
 Log.Add(Format('Checks: %d; Failures: %d',[Checks,Failures]));
 Write(Log.Text);Log.SaveToFile(ExtractFilePath(Application.ExeName)+'link-result.txt');Log.Free;
 if Failures<>0 then Halt(1);
end.
