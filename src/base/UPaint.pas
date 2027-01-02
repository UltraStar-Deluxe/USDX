{* UltraStar Deluxe - Karaoke Game
 *
 * UltraStar Deluxe is the legal property of its developers, whose names
 * are too numerous to list here. Please refer to the COPYRIGHT
 * file distributed with this source distribution.
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public License
 * as published by the Free Software Foundation; either version 2
 * of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; see the file COPYING. If not, write to
 * the Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
 * Boston, MA 02110-1301, USA.
 *}

{ Short drawing commands for the modern views: glass, faces, symbols, text.
  Everything is drawn on top of each other in the order of the calls.
  Coordinates on the 800 x 600 raster as everywhere. }

unit UPaint;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  URenderer,
  UMaterial;

type
  TInk = record
    R, G, B: single;
  end;

const
  INK_WHITE:  TInk = (R: 1.00; G: 1.00; B: 1.00);
  INK_SOFT:   TInk = (R: 0.70; G: 0.77; B: 0.82);
  INK_SAND:   TInk = (R: 1.00; G: 0.80; B: 0.55);
  INK_GLASS:  TInk = (R: 0.09; G: 0.15; B: 0.19);
  INK_GOLD:   TInk = (R: 1.00; G: 0.74; B: 0.22);
  INK_SILVER: TInk = (R: 0.78; G: 0.85; B: 0.92);
  INK_BRONZE: TInk = (R: 0.88; G: 0.52; B: 0.28);

var
  // chosen elements, set by the color of the options
  INK_ACCENT: TInk = (R: 1.00; G: 0.40; B: 0.10);

function Ink(R, G, B: single): TInk;
function Blend(const A, B: TInk; T: single): TInk;

// aspect of the raster: width of a square with height 1
function Square(H: single): single;

procedure PaintBegin;
procedure PaintEnd;

procedure Glass(X, Y, W, H: single; const C: TInk; Lit: single = 0; Radius: single = 16; Alpha: single = 1);
procedure Shine(X, Y, W, H: single; const C: TInk; Alpha, Width: single; Radius: single = -1);
procedure Picture(Tex: TTexture; X, Y, W, H: single; const C: TInk; Radius: single = -1; Alpha: single = 1; Tilt: single = 0; Mirror: boolean = false);
// face in a colored glass ring, D is the diameter in vertical units
procedure Face(Tex: TTexture; CX, CY, D: single; const C: TInk; Lit: single = 0; Alpha: single = 1);
procedure Symbol(const Name: string; CX, CY, H: single; const C: TInk; Alpha: single = 1);
// golden crown on a face of diameter D around CX, CY. Drop 0..1: falls down from above
procedure Crown(CX, CY, D, Drop, Alpha: single);

{ Face from the player list, otherwise the initial. Place from 0 on gives gold, silver
  and bronze including a badge with the place, -1 leaves both out. }
procedure SingerFace(const Name: UTF8String; Place: integer; CX, CY, D, A: single);

// Align: 0 left, 1 center, 2 right. Text that is too long is shrunk to MaxW.
procedure Write(X, Y, Size: single; Align: integer; const S: UTF8String; const C: TInk; Alpha: single = 1; Bold: boolean = false; MaxW: single = 0);
function WriteWidth(Size: single; const S: UTF8String; Bold: boolean = false): single;

// smooth start and end, 0..1
function Ease(T: single): single;
function Overshoot(T: single): single;

implementation

uses
  Math,
  SysUtils,
  UGraphic,
  UPath,
  USkins,
  UStage,
  UUnicodeUtils,
  UText;

type
  TNamed = record
    Name: string;
    Tex:  TTexture;
  end;

var
  Plate:   TTexture = nil;
  Symbols: array of TNamed;

function Ink(R, G, B: single): TInk;
begin
  Result.R := R;
  Result.G := G;
  Result.B := B;
end;

function Blend(const A, B: TInk; T: single): TInk;
begin
  Result.R := A.R + (B.R - A.R) * T;
  Result.G := A.G + (B.G - A.G) * T;
  Result.B := A.B + (B.B - A.B) * T;
end;

function Square(H: single): single;
begin
  Result := H * VertexH / VertexW;
end;

function Ease(T: single): single;
begin
  T := EnsureRange(T, 0, 1);
  Result := 1 - Power(1 - T, 3);
end;

function Overshoot(T: single): single;
begin
  T := EnsureRange(T, 0, 1) - 1;
  Result := 1 + 2.70158 * T * T * T + 1.70158 * T * T;
end;

procedure PaintBegin;
begin
  Renderer.DepthTest := false;
end;

procedure PaintEnd;
begin
  Renderer.DepthTest := true;
end;

function ThePlate: TTexture;
begin
  if Plate = nil then
    Plate := Renderer.GetTexture(MaterialPath('Button'), TEXTURE_TYPE_TRANSPARENT);
  Result := Plate;
end;

procedure Glass(X, Y, W, H: single; const C: TInk; Lit, Radius, Alpha: single);
var
  T: TTexture;
begin
  T := ThePlate;
  T.Mat.Kind := mkGlass;
  T.Mat.Radius := Radius;
  T.Mat.Bevel := EnsureRange(H * 0.16, 4, 15);
  T.Mat.Blur := 4.2;
  T.Mat.Gloss := 0.8;
  T.Mat.Shadow := EnsureRange(H * 0.22, 5, 24);
  T.X := X;
  T.Y := Y;
  T.W := W;
  T.H := H;
  T.ColR := C.R;
  T.ColG := C.G;
  T.ColB := C.B;
  T.Lit := Lit;
  T.Alpha := Alpha;
  Renderer.DrawTexture(T);
end;

procedure Shine(X, Y, W, H: single; const C: TInk; Alpha, Width: single; Radius: single);
var
  T: TTexture;
begin
  T := ThePlate;
  T.Mat.Kind := mkGlow;
  T.Mat.Radius := Radius;
  T.Mat.Shadow := Width;
  T.X := X;
  T.Y := Y;
  T.W := W;
  T.H := H;
  T.ColR := C.R;
  T.ColG := C.G;
  T.ColB := C.B;
  T.Lit := 0;
  T.Alpha := Alpha;
  Renderer.DrawTexture(T);
end;

procedure Picture(Tex: TTexture; X, Y, W, H: single; const C: TInk; Radius, Alpha, Tilt: single; Mirror: boolean);
var
  T: TTexture;
begin
  if (Tex = nil) or Tex.IsEmpty then
    Exit;
  T := Tex.Clone;
  T.Mat := MAT_COVER;
  T.Mat.Radius := Radius;
  T.Mat.Bevel := EnsureRange(H * 0.05, 3, 10);
  T.Mat.Shadow := EnsureRange(H * 0.1, 0, 20);
  T.X := X;
  T.Y := Y;
  T.W := W;
  T.H := H;
  T.ColR := C.R;
  T.ColG := C.G;
  T.ColB := C.B;
  T.Int := 1;
  T.AlphaGradient := gdNone;
  T.Alpha := Alpha;
  T.TiltX := Tilt;
  T.Reflection := Mirror;
  T.ReflectionSpacing := 6;
  Renderer.DrawTexture(T);
  T.Free;
end;

procedure Face(Tex: TTexture; CX, CY, D: single; const C: TInk; Lit, Alpha: single);
var
  W, B: single;
begin
  B := D * 1.13;
  W := Square(B);
  Glass(CX - W / 2, CY - B / 2, W, B, C, Max(Lit, 0.35), -1, Alpha);
  W := Square(D);
  Picture(Tex, CX - W / 2, CY - D / 2, W, D, INK_WHITE, -1, Alpha);
end;

procedure Symbol(const Name: string; CX, CY, H: single; const C: TInk; Alpha: single);
var
  I: integer;
  T: TTexture;
begin
  T := nil;
  for I := 0 to High(Symbols) do
    if Symbols[I].Name = Name then
      T := Symbols[I].Tex;
  if T = nil then
  begin
    T := Renderer.GetTexture(Skin.GetTextureFileName(Name), TEXTURE_TYPE_TRANSPARENT);
    SetLength(Symbols, Length(Symbols) + 1);
    Symbols[High(Symbols)].Name := Name;
    Symbols[High(Symbols)].Tex := T;
  end;
  if T.IsEmpty then
    Exit;
  T.H := H;
  T.W := Square(H);
  T.X := CX - T.W / 2;
  T.Y := CY - H / 2;
  T.ColR := C.R;
  T.ColG := C.G;
  T.ColB := C.B;
  T.Alpha := Alpha;
  Renderer.DrawTexture(T);
end;

procedure Crown(CX, CY, D, Drop, Alpha: single);
const
  SIZE  = 0.56;  // of the face
  LOWER = 0.40;  // lower edge of the crown in the picture, from its middle
begin
  // the circlet lies on the upper rim of the face
  Symbol('SymbolKrone', CX, CY - D * (0.5 - 0.10) - D * SIZE * LOWER - D * 0.8 * (1 - Drop), D * SIZE, INK_WHITE, Alpha);
end;

procedure Prepare(Size: single; Bold: boolean);
begin
  SetFontFamily(0);
  if Bold then
    SetFontStyle(ftBold)
  else
    SetFontStyle(ftRegular);
  ResetFont;
  SetFontSize(Size);
end;

function WriteWidth(Size: single; const S: UTF8String; Bold: boolean): single;
begin
  Prepare(Size, Bold);
  Result := TextWidth(S);
end;

procedure Write(X, Y, Size: single; Align: integer; const S: UTF8String; const C: TInk; Alpha: single; Bold: boolean; MaxW: single);
var
  W: single;
  Depth: boolean;
begin
  if (S = '') or (Alpha <= 0.004) then
    Exit;
  Depth := Renderer.DepthTest; // the text output always switches it on afterwards
  W := WriteWidth(Size, S, Bold);
  if (MaxW > 0) and (W > MaxW) then
  begin
    Y := Y + Size * (1 - MaxW / W) * 0.5;
    Size := Size * MaxW / W;
    W := WriteWidth(Size, S, Bold);
  end;
  case Align of
    1: X := X - W / 2;
    2: X := X - W;
  end;
  // light shadow to make text readable on a bright background
  SetFontColor(0, 0, 0, 0.45 * Alpha);
  SetFontPos(X + Square(1.2), Y + 1.6);
  PrintText(S);
  SetFontColor(C.R, C.G, C.B, Alpha);
  SetFontPos(X, Y);
  PrintText(S);
  SetFontColor(1, 1, 1, 1);
  Renderer.DepthTest := Depth;
end;

procedure SingerFace(const Name: UTF8String; Place: integer; CX, CY, D, A: single);
var
  Tex: TTexture;
  C: TInk;
  B: single;
begin
  case Place of
    0: C := INK_GOLD;
    1: C := INK_SILVER;
    2: C := INK_BRONZE;
  else
    C := Blend(INK_GLASS, INK_SOFT, 0.45);
  end;
  Tex := ScreenName.FaceOf(Name);
  if Place = 0 then
    Shine(CX - Square(D) / 2, CY - D / 2, Square(D), D, C, (0.45 + 0.2 * Stage.Beat) * A, D * 0.28);
  if (Tex <> nil) and not Tex.IsEmpty then
    Face(Tex, CX, CY, D, C, 0.6, A)
  else
  begin
    Glass(CX - Square(D * 1.13) / 2, CY - D * 1.13 / 2, Square(D * 1.13), D * 1.13, C, 0.35, -1, A);
    Glass(CX - Square(D) / 2, CY - D / 2, Square(D), D, INK_GLASS, 0.1, -1, A);
    Write(CX, CY - D * 0.31, D * 0.56, 1, UTF8Copy(Name, 1, 1), INK_WHITE, A, true);
  end;
  if Place < 0 then
    Exit;
  B := D * 0.36;
  Glass(CX + Square(D) * 0.37, CY + D * 0.22, Square(B), B, C, 0.8, -1, A);
  Write(CX + Square(D) * 0.37 + Square(B) / 2, CY + D * 0.22 + B * 0.09, B * 0.78, 1, IntToStr(Place + 1), Ink(0.05, 0.07, 0.09), A, true);
end;

end.
