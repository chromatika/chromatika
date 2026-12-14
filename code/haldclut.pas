unit HaldClut;

{$mode objfpc}{$H+}
{$pointermath on}
{$optimization level2}

interface

uses CastleImages;

function LoadProfile(const Url: string): TRGBAlphaImage;
function ApplyProfile(Source, Lut: TRGBAlphaImage): TRGBAlphaImage;

implementation

uses SysUtils;

type
  TPixel = packed record
    R, G, B, A: Byte;
  end;
  PPixel = ^TPixel;

function Mix(A, B, T: Integer): Byte; inline;
begin
  Result := (A * (255 - T) + B * T + 127) div 255;
end;

function Lerp(const A, B: TPixel; T: Integer): TPixel; inline;
begin
  Result.R := Mix(A.R, B.R, T);
  Result.G := Mix(A.G, B.G, T);
  Result.B := Mix(A.B, B.B, T);
  Result.A := 255;
end;

procedure ApplyCube(P, Cube: PPixel; Count: Integer);
const
  Side = 64;
  Plane = Side * Side;
var
  I, R, G, B, X, Y, Z, DX, DY, DZ: Integer;
  C: PPixel;
  LowLayer, HighLayer, Mapped: TPixel;
begin
  for I := 1 to Count do
  begin
    R := P^.R * (Side - 1);
    G := P^.G * (Side - 1);
    B := P^.B * (Side - 1);
    X := R div 255;
    Y := G div 255;
    Z := B div 255;
    DX := Ord(X < Side - 1);
    DY := Ord(Y < Side - 1) * Side;
    DZ := Ord(Z < Side - 1) * Plane;
    C := Cube + X + Y * Side + Z * Plane;
    R := R mod 255;
    G := G mod 255;
    LowLayer := Lerp(Lerp(C[0], C[DX], R), Lerp(C[DY], C[DY + DX], R), G);
    Inc(C, DZ);
    HighLayer := Lerp(Lerp(C[0], C[DX], R), Lerp(C[DY], C[DY + DX], R), G);
    Mapped := Lerp(LowLayer, HighLayer, B mod 255);
    Mapped.A := P^.A;
    P^ := Mapped;
    Inc(P);
  end;
end;

function LoadProfile(const Url: string): TRGBAlphaImage;
begin
  Result := LoadImage(Url, [TRGBAlphaImage]) as TRGBAlphaImage;
  try
    if (Result.Width <> 512) or (Result.Height <> 512) then
      raise Exception.Create('Expected a 512 × 512 Hald profile');
    { Castle stores the bottom scanline first. Hald indexes start at the top. }
    Result.FlipVertical;
  except
    Result.Free;
    raise;
  end;
end;

function ApplyProfile(Source, Lut: TRGBAlphaImage): TRGBAlphaImage;
begin
  Result := Source.MakeCopy as TRGBAlphaImage;
  ApplyCube(Result.RawPixels, Lut.RawPixels, Result.Width * Result.Height);
end;

end.
