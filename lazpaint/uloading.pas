// SPDX-License-Identifier: GPL-3.0-only
unit ULoading;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, FileUtil, LResources, Forms, Controls, Graphics, Dialogs,
  ExtCtrls, BCPanel, types, BGRABitmap;

type

  { TFLoading }

  TFLoading = class(TForm)
    BGRAPanel1: TBCPanel;
    Timer1: TTimer;
    procedure BGRAPanel1AfterRenderBCPanel(Sender: TObject;
      const ABGRA: TBGRABitmap; {%H-}ARect: TRect);
    procedure FormCreate(Sender: TObject);
    procedure Timer1Timer(Sender: TObject);
    { private declarations }
  public
    LoadingStatus: string;
    WantedTimeOut: integer;
    { public declarations }
    procedure SetTimeOut(AMillisecond: integer);
    procedure ShowMessage(AMessage: string; AMillisecond: integer = 0);
    procedure HideMessage;
  end;

procedure MessagePopup(AMessage: string; AMillisecond: integer);
procedure MessagePopupForever(AMessage: string);
procedure MessagePopupHide;

{ Position of a popup of size AWidth x AHeight centered on AOwnerRect and kept
  within AWorkArea (screen coordinates) }
function ComputeMessagePopupPosition(const AOwnerRect, AWorkArea: TRect;
  AWidth, AHeight: integer): TPoint;

implementation

uses BGRALayers, BGRAReadLzp, LCScaleDPI, LazPaintType, BGRABitmapTypes;

const MarginTopBottom = 3;
      MarginLeftRight = 3;

var PopupWindow: TFLoading;
    PopupFontFullHeight: integer;

procedure MessagePopup(AMessage: string; AMillisecond: integer);
begin
  if AMillisecond <= 0 then AMillisecond:= 1000;
  if PopupWindow= nil then
    PopupWindow := TFLoading.Create(nil);
  PopupWindow.ShowMessage(AMessage, AMillisecond);
end;

procedure MessagePopupForever(AMessage: string);
begin
  if PopupWindow= nil then
    PopupWindow := TFLoading.Create(nil);
  PopupWindow.ShowMessage(AMessage, 0);
  PopupWindow.SetTimeOut(0);
end;

procedure MessagePopupHide;
begin
  if PopupWindow <> nil then FreeAndNil(PopupWindow);
end;

function ComputeMessagePopupPosition(const AOwnerRect, AWorkArea: TRect;
  AWidth, AHeight: integer): TPoint;
begin
  result.X := (AOwnerRect.Left + AOwnerRect.Right - AWidth) div 2;
  result.Y := (AOwnerRect.Top + AOwnerRect.Bottom - AHeight) div 2;
  if result.X + AWidth > AWorkArea.Right then result.X := AWorkArea.Right - AWidth;
  if result.X < AWorkArea.Left then result.X := AWorkArea.Left;
  if result.Y + AHeight > AWorkArea.Bottom then result.Y := AWorkArea.Bottom - AHeight;
  if result.Y < AWorkArea.Top then result.Y := AWorkArea.Top;
end;

function IsPopupOwnerCandidate(AForm, APopup: TCustomForm): boolean;
begin
  result := (AForm <> nil) and (AForm <> APopup) and AForm.Visible and
    (AForm.WindowState <> wsMinimized);
end;

// form on which to center the popup: modal dialog if any, otherwise main window
function GetMessagePopupOwner(APopup: TCustomForm): TCustomForm;
begin
  result := Screen.ActiveCustomForm;
  if IsPopupOwnerCandidate(result, APopup) and (fsModal in result.FormState) then exit;
  result := Application.MainForm;
  if IsPopupOwnerCandidate(result, APopup) then exit;
  result := Screen.ActiveCustomForm;
  if IsPopupOwnerCandidate(result, APopup) then exit;
  // main window temporarily hidden (for example while opening a file from the
  // image browser): its bounds still tell on which monitor it was
  result := Application.MainForm;
  if (result <> nil) and (result <> APopup) and result.HandleAllocated and
    (result.WindowState <> wsMinimized) then exit;
  result := nil;
end;

{ TFLoading }

procedure TFLoading.FormCreate(Sender: TObject);
begin
  if PopupFontFullHeight = 0 then
  begin
    PopupFontFullHeight := DoScaleY(20,OriginalDPI);
  end;
end;

procedure TFLoading.BGRAPanel1AfterRenderBCPanel(Sender: TObject;
  const ABGRA: TBGRABitmap; ARect: TRect);
begin
  {$IFDEF LINUX}
  ABGRA.FontQuality := fqSystemClearType;
  {$ELSE}
  ABGRA.FontQuality := fqFineAntialiasing;
  {$ENDIF}
  ABGRA.FontFullHeight:= PopupFontFullHeight;
  ABGRA.TextOut(MarginLeftRight,MarginTopBottom,LoadingStatus,BGRABlack);
  if WantedTimeOut <> 0 then SetTimeOut(WantedTimeOut);
end;

procedure TFLoading.Timer1Timer(Sender: TObject);
begin
  Timer1.Enabled:= false;
  HideMessage;
end;

procedure TFLoading.ShowMessage(AMessage: string; AMillisecond: integer);
var bmp: TBGRABitmap;
  ownerForm: TCustomForm;
  ownerRect, workArea: TRect;
  popupMonitor: TMonitor;
  popupPos: TPoint;
begin
  bmp := TBGRABitmap.Create(0,0);
  {$IFDEF LINUX}
  bmp.FontQuality := fqSystemClearType;
  {$ELSE}
  bmp.FontQuality := fqFineAntialiasing;
  {$ENDIF}
  bmp.FontFullHeight:= PopupFontFullHeight;
  self.LoadingStatus := AMessage;
  with bmp.TextSize(AMessage) do
  begin
    self.ClientWidth := cx+2*MarginLeftRight;
    self.ClientHeight := cy+2*MarginTopBottom;
  end;
  bmp.Free;
  ownerForm := GetMessagePopupOwner(self);
  if ownerForm <> nil then
  begin
    ownerRect := ownerForm.BoundsRect;
    popupMonitor := Screen.MonitorFromRect(ownerRect, mdNearest);
  end else
    // no window to refer to: use the monitor where the user is
    popupMonitor := Screen.MonitorFromPoint(Mouse.CursorPos, mdNearest);
  if popupMonitor <> nil then workArea := popupMonitor.WorkareaRect
  else workArea := Screen.WorkAreaRect;
  if ownerForm = nil then ownerRect := workArea;
  popupPos := ComputeMessagePopupPosition(ownerRect, workArea, self.Width, self.Height);
  self.Left := popupPos.X;
  self.Top := popupPos.Y;
  if not self.Visible then self.Show else BGRAPanel1.UpdateControl;
  if AMillisecond <> 0 then
    SetTimeOut(AMillisecond);
  WantedTimeOut := AMillisecond;
end;

procedure TFLoading.HideMessage;
begin
  if self.Visible then self.Hide;
  Update;
end;

procedure TFLoading.SetTimeOut(AMillisecond: integer);
begin
  if AMillisecond = 0 then
    Timer1.Enabled:= false
  else
    begin
      Timer1.Enabled := false;
      Timer1.Interval := AMillisecond;
      Timer1.Enabled := true;
    end;
end;

{$R *.lfm}

initialization

finalization

  PopupWindow.Free;

end.

