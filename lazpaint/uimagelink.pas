// SPDX-License-Identifier: GPL-3.0-only
unit UImageLink;
{$mode objfpc}{$H+}
interface
uses Classes, SysUtils, BGRABitmap;
function ImageLinkFromHtml(data: string): string;
function GetBitmapFromLinkOrHtml(const AText: string; AMaxWidth, AMaxHeight: Integer): TBGRABitmap;
implementation
uses BGRABitmapTypes, UOnline, UResourceStrings, URIParser, Types, Forms, Controls, LazUTF8;

function WideStringToStr(data: string): string;
var
  i: integer;
  isWidestring: boolean;
  w: WideString;
begin
  isWidestring := (length(data)>0) and ((length(data) and 1) = 0);
  i := 2;
  while (i <= length(data)) do
  begin
    if data[i] <> #0 then
    begin
      isWidestring := false;
      break;
    end;
    inc(i,2);
  end;
  if isWidestring then
  begin
    w := '';
    setlength(w, length(data) div 2);
    move(data[1],w[1],length(data));
    result := UTF8Encode(w);
  end
    else result := data;
end;

function HtmlEntitiesToText(data: string): string;
var p,start: integer;
  entity: string;
  charcode,errpos: integer;
  original: string;
begin
  p := 1;
  while p <= length(data)-1 do
  begin
    if (data[p]='&') and (data[p+1] in ['#','a'..'z','A'..'Z']) then
    begin
      start := p;
      inc(p);
      while (p < length(data)) and (data[p+1] in['0'..'9','a'..'z','A'..'Z']) do inc(p);
      entity := copy(data,start,p-start +1);
      if (p < length(data)) and (data[p+1] = ';') then inc(p);
      original := Copy(data,start,p-start+1);
      delete(data, start, p-start+1);
      p := start;
      case entity of
      '&nbsp': entity := UnicodeToUTF8(160);
      '&lt': entity := '<';
      '&gt': entity := '>';
      '&amp': entity := '&';
      '&quot': entity := '"';
      '&apos': entity := #39;
      else
        begin
          if copy(entity,1,2)='&#' then
          begin
            if (Length(entity)>3) and (entity[3] in ['x','X']) then
              val('$'+Copy(entity,4,MaxInt),charcode,errpos)
            else val(copy(entity,3,length(entity)-2),charcode,errpos);
            if (errpos = 0) and (charcode > 0) and (charcode <= $10ffff)
              and not ((charcode >= $d800) and (charcode <= $dfff)) then
              entity := UnicodeToUTF8(charcode)
            else entity := original;
          end else entity := original;
        end;
      end;
      insert(entity,data,p);
      inc(p,length(entity));
      continue;
    end;
    inc(p);
  end;
  result := data;
end;

function LinkFromTag(tokens: TStringList; var ABaseURL: string): string;
var I: Integer; Attr, Value: string;
begin
  Result := '';
  if tokens.Count = 0 then Exit;
  if SameText(tokens[0], 'IMG') then Attr := 'SRC'
  else if SameText(tokens[0], 'BASE') then Attr := 'HREF'
  else Exit;
  for I := 1 to tokens.Count-3 do
    if SameText(tokens[I], Attr) and (tokens[I+1] = '=') and
      (Length(tokens[I+2]) >= 2) and (tokens[I+2][1] in ['"', #39]) then
    begin
      Value := HtmlEntitiesToText(Copy(tokens[I+2], 2, Length(tokens[I+2])-2));
      if Attr = 'HREF' then ABaseURL := Value else Result := Value;
      Exit;
    end;
end;

function ImageLinkFromHtml(data: string): string;
var
  p: integer;
  inTag, inComment: boolean;
  tagTokens: TStringList;
  inStr1, inStr2, inId, inNum: integer;
  baseURL, header, resolved, tagName: string;
  headerEnd, sourcePos, endPos, valueStart: Integer;
begin
  result := '';
  data := WideStringToStr(data);
  baseURL := '';
  // Windows CF_HTML can supply the origin for relative image links.
  headerEnd := Pos('<', data);
  if headerEnd > 0 then
  begin
    header := Copy(data, 1, headerEnd-1);
    sourcePos := Pos('SourceURL:', header);
    if sourcePos > 0 then
    begin
      baseURL := Copy(header, sourcePos+10, MaxInt);
      endPos := Pos(#10, baseURL);
      if endPos > 0 then SetLength(baseURL, endPos-1);
      baseURL := Trim(baseURL);
    end;
  end;
  inTag := false;
  inComment := false;
  inStr1 := 0;
  inStr2 := 0;
  inId := 0;
  inNum := 0;
  tagTokens := TStringList.Create;
  p := 1;
  try
  while p <= length(data) do
  begin
    if inComment then
    begin
      if data[p] = '-' then
      begin
        if copy(data,p,3) = '-->' then
        begin
          p += 3;
          inComment:= false;
          continue;
        end;
      end;
    end else
    if inStr1<>0 then
    begin
      if data[p] = '''' then
      begin
        tagTokens.add(copy(data,inStr1,p-inStr1+1));
        inStr1 := 0;
      end;
    end else
    if inStr2<>0 then
    begin
      if data[p] = '"' then
      begin
        tagTokens.add(copy(data,inStr2,p-inStr2+1));
        inStr2 := 0;
      end;
    end else
    begin
      if inId<>0 then
      begin
        if not (data[p] in['A'..'Z','a'..'z','0'..'9','_',':','-','.']) then
        begin
          tagTokens.add(copy(data,inId,p-inId));
          inId := 0;
        end else
        begin
          inc(p);
          continue;
        end;
      end;
      if inNum<>0 then
      begin
        if not (data[p] in['0'..'9','.']) then
        begin
          tagTokens.add(copy(data,inNum,p-inNum));
          inNum := 0;
        end else
        begin
          inc(p);
          continue;
        end;
      end;
      if inTag and (tagTokens.Count > 0) and
        (tagTokens[tagTokens.Count-1] = '=') and not (data[p] in [#0..#32, #39, '"', '>']) then
      begin
        valueStart := p;
        while (p <= Length(data)) and not (data[p] in [#0..#32, '>']) do Inc(p);
        tagTokens.Add('"'+Copy(data, valueStart, p-valueStart)+'"');
        Continue;
      end;
      if data[p]='<' then
      begin
        if copy(data,p,4) = '<!--' then
        begin
          p += 4;
          inComment := true;
          continue;
        end else
          inTag := true;
      end else
      if inTag then
      begin
        if data[p] = '''' then
          inStr1 := p
        else if data[p] = '"' then
          inStr2 := p
        else if data[p] in ['A'..'Z','a'..'z'] then
          inId := p
        else if data[p] in ['0'..'9','+','-'] then
          inNum := p
        else if data[p] = '>' then
        begin
          inTag := false;
          tagName := '';
          if tagTokens.Count > 0 then tagName := LowerCase(tagTokens[0]);
          result := LinkFromTag(tagTokens, baseURL);
          tagTokens.clear;
          if result <> '' then
          begin
            if (Pos(':', result) = 0) and (baseURL <> '') then
            begin
              CheckImageHttpURL(baseURL);
              if not ResolveRelativeURI(baseURL, result, resolved) then
                raise Exception.Create(rsInvalidImageLink);
              result := resolved;
            end;
            exit;
          end;
          // Ignore markup inside script/style text; never interpret that content.
          if (tagName = 'script') or (tagName = 'style') then
          begin
            endPos := Pos('</'+tagName, LowerCase(Copy(data, p+1, MaxInt)));
            if endPos = 0 then Break;
            p := p+endPos;
          end;
        end else
          if data[p]>#32 then
            tagTokens.Add(data[p]);
      end;
    end;
    inc(p);
  end;
  finally tagTokens.Free; end;
end;

function GetBitmapFromLinkOrHtml(const AText: string; AMaxWidth, AMaxHeight: Integer): TBGRABitmap;
var Link: string; Stream: TMemoryStream; Size: TPoint; Limit: Int64;
  DisabledForms: TList; OldCursor: TCursor;
begin
  Result := nil;
  Link := Trim(WideStringToStr(AText));
  if not (SameText(Copy(Link,1,7), 'http://') or
    SameText(Copy(Link,1,8), 'https://') or SameText(Copy(Link,1,5), 'data:')) then
    Link := ImageLinkFromHtml(Link);
  if Link = '' then raise Exception.Create(rsNoImageLink);
  Limit := Int64(AMaxWidth)*AMaxHeight*4 + 1024*1024;
  if not SameText(Copy(Link,1,5), 'data:') then CheckImageHttpURL(Link)
  else if Length(Link) > (Limit div 3 + 1)*4 + 1024 then
    raise Exception.Create(rsLinkedImageTooLarge);
  Stream := TMemoryStream.Create;
  DisabledForms := Screen.DisableForms(nil);
  OldCursor := Screen.Cursor;
  try
    Screen.Cursor := crHourGlass;
    MyHttpGet(Link, Stream, Limit);
    Stream.Position := 0;
    Size := GetImageSizeInStream(Stream);
    if (Size.X <= 0) or (Size.Y <= 0) then
      raise Exception.Create(rsFileFormatNotRecognized);
    if (Size.X > AMaxWidth) or (Size.Y > AMaxHeight) then
      raise Exception.CreateFmt(rsLinkedImageDimensions, [AMaxWidth, AMaxHeight]);
    Stream.Position := 0;
    Result := TBGRABitmap.Create(Stream);
    if (Result.Width > AMaxWidth) or (Result.Height > AMaxHeight) then
    begin
      FreeAndNil(Result);
      raise Exception.CreateFmt(rsLinkedImageDimensions, [AMaxWidth, AMaxHeight]);
    end;
  finally
    Screen.Cursor := OldCursor;
    Screen.EnableForms(DisabledForms);
    Stream.Free;
  end;
end;
end.
