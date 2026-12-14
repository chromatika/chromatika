unit PhotoGestures;

{$mode objfpc}{$H+}

interface

type
  TContact = record
    Id: Cardinal;
    X, Y: Single;
  end;

  TPhotoGestures = class
  private
    Fingers: array[0..1] of TContact;
    Count: Integer;
    ViewW, ViewH, FitW, FitH, Slop, SourceW, SourceH: Single;
    Turns: Integer;
    DownX, DownY, LastTapX, LastTapY: Single;
    DownTime, LastTapTime: QWord;
    MayTap, HasTap: Boolean;
    StartDistance, StartZoom, FocusX, FocusY: Single;
    procedure Bound;
    procedure Fit(U, V: Single);
    procedure StartPinch;
    function Distance: Single;
  public
    X, Y, Zoom: Single;
    Comparing: Boolean;
    procedure Layout(W, H, ImageW, ImageH, Density: Single);
    procedure Rotate;
    property QuarterTurns: Integer read Turns;
    procedure Reset;
    procedure Cancel;
    procedure Down(Id: Cardinal; PX, PY: Single; NowMs: QWord);
    procedure Move(Id: Cardinal; PX, PY: Single);
    procedure Up(Id: Cardinal; PX, PY: Single; NowMs: QWord);
    procedure Tick(NowMs: QWord);
    procedure Wheel(PX, PY, Factor: Single);
    function Width: Single;
    function Height: Single;
  end;

implementation

uses Math;

const
  HoldMs = 500;
  DoubleTapMs = 300;

function TPhotoGestures.Width: Single;
begin
  Result := FitW * Zoom;
end;

function TPhotoGestures.Height: Single;
begin
  Result := FitH * Zoom;
end;

procedure TPhotoGestures.Bound;
begin
  if Width <= ViewW then X := (ViewW - Width) / 2
  else X := EnsureRange(X, ViewW - Width, 0.0);
  if Height <= ViewH then Y := (ViewH - Height) / 2
  else Y := EnsureRange(Y, ViewH - Height, 0.0);
end;

procedure TPhotoGestures.Cancel;
begin
  Count := 0;
  MayTap := False;
  HasTap := False;
  Comparing := False;
end;

procedure TPhotoGestures.Reset;
begin
  Cancel;
  Zoom := 1;
  Bound;
end;

procedure TPhotoGestures.Fit(U, V: Single);
var
  Scale: Single;
begin
  Cancel;
  if Odd(Turns) then
  begin
    FitW := SourceH;
    FitH := SourceW;
  end else
  begin
    FitW := SourceW;
    FitH := SourceH;
  end;
  Scale := Min(ViewW / FitW, ViewH / FitH);
  FitW := FitW * Scale;
  FitH := FitH * Scale;
  X := ViewW / 2 - U * Width;
  Y := ViewH / 2 - V * Height;
  Bound;
end;

procedure TPhotoGestures.Layout(W, H, ImageW, ImageH, Density: Single);
var
  U, V: Single;
begin
  if (W <= 0) or (H <= 0) then Exit;
  if (Width > 0) and (Height > 0) then
  begin
    U := (ViewW / 2 - X) / Width;
    V := (ViewH / 2 - Y) / Height;
  end else
  begin
    U := 0.5;
    V := 0.5;
    Zoom := 1;
  end;
  ViewW := W;
  ViewH := H;
  SourceW := ImageW;
  SourceH := ImageH;
  Slop := Max(4.0, Density * 9);
  Fit(U, V);
end;

procedure TPhotoGestures.Rotate;
var
  U, V: Single;
begin
  if (Width <= 0) or (Height <= 0) then Exit;
  U := (ViewW / 2 - X) / Width;
  V := (ViewH / 2 - Y) / Height;
  Turns := (Turns + 1) mod 4;
  { Clockwise quarter turn in bottom-left coordinates. }
  Fit(V, 1 - U);
end;

function TPhotoGestures.Distance: Single;
begin
  Result := Hypot(Fingers[0].X - Fingers[1].X, Fingers[0].Y - Fingers[1].Y);
end;

procedure TPhotoGestures.StartPinch;
begin
  MayTap := False;
  HasTap := False;
  Comparing := False;
  StartDistance := Max(1.0, Distance);
  StartZoom := Zoom;
  { Keep the same point in the photo underneath the moving midpoint. }
  FocusX := ((Fingers[0].X + Fingers[1].X) / 2 - X) / Zoom;
  FocusY := ((Fingers[0].Y + Fingers[1].Y) / 2 - Y) / Zoom;
end;

procedure TPhotoGestures.Down(Id: Cardinal; PX, PY: Single; NowMs: QWord);
begin
  { A reused pointer ID can follow an Android cancel without a release. }
  if ((Count > 0) and (Fingers[0].Id = Id)) or
     ((Count > 1) and (Fingers[1].Id = Id)) then Cancel;
  if Count >= 2 then Exit;
  Fingers[Count].Id := Id;
  Fingers[Count].X := PX;
  Fingers[Count].Y := PY;
  Inc(Count);
  if Count = 2 then StartPinch
  else
  begin
    DownTime := NowMs;
    DownX := PX;
    DownY := PY;
    MayTap := True;
  end;
end;

procedure TPhotoGestures.Move(Id: Cardinal; PX, PY: Single);
var
  I: Integer;
begin
  if (Count = 0) or Comparing then Exit;
  if Fingers[0].Id = Id then I := 0
  else if (Count = 2) and (Fingers[1].Id = Id) then I := 1
  else Exit;
  if Count = 1 then
  begin
    if MayTap and (Hypot(PX - DownX, PY - DownY) <= Slop) then Exit;
    MayTap := False;
    HasTap := False;
    X := X + PX - Fingers[0].X;
    Y := Y + PY - Fingers[0].Y;
  end;
  Fingers[I].X := PX;
  Fingers[I].Y := PY;
  if Count = 2 then
  begin
    Zoom := EnsureRange(StartZoom * Distance / StartDistance, 1.0, 5.0);
    X := (Fingers[0].X + Fingers[1].X) / 2 - FocusX * Zoom;
    Y := (Fingers[0].Y + Fingers[1].Y) / 2 - FocusY * Zoom;
  end;
  Bound;
end;

procedure TPhotoGestures.Up(Id: Cardinal; PX, PY: Single; NowMs: QWord);
begin
  if Count = 0 then Exit;
  if Count = 2 then
  begin
    if Fingers[0].Id = Id then Fingers[0] := Fingers[1]
    else if Fingers[1].Id <> Id then Exit;
    Count := 1;
    Exit;
  end;
  if Fingers[0].Id <> Id then Exit;
  Count := 0;
  Comparing := False;
  if MayTap and (NowMs - DownTime < HoldMs) and
    (Hypot(PX - DownX, PY - DownY) <= Slop) then
  begin
    if HasTap and (NowMs - LastTapTime <= DoubleTapMs) and
      (Hypot(PX - LastTapX, PY - LastTapY) <= Slop * 4) then Reset
    else
    begin
      HasTap := True;
      LastTapTime := NowMs;
      LastTapX := PX;
      LastTapY := PY;
    end;
  end;
  MayTap := False;
end;

procedure TPhotoGestures.Tick(NowMs: QWord);
begin
  if (Count = 1) and MayTap and (NowMs - DownTime >= HoldMs) then
  begin
    MayTap := False;
    HasTap := False;
    Comparing := True;
  end;
end;

procedure TPhotoGestures.Wheel(PX, PY, Factor: Single);
var
  OldZoom: Single;
begin
  OldZoom := Zoom;
  Zoom := EnsureRange(Zoom * Factor, 1.0, 5.0);
  X := PX - (PX - X) * Zoom / OldZoom;
  Y := PY - (PY - Y) * Zoom / OldZoom;
  Bound;
end;

end.
