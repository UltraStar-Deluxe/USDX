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

{ Player photos: crops a picture file or webcam picture and stores it in the folder
  "avatars", where the game finds all faces. }

unit UPhoto;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UPath;

{ Crops the picture to a square and saves it. Returns PATH_NONE on errors. }
function StorePhoto(const Source: IPath; const PlayerName: UTF8String): IPath;

{ Pixels in RGB format, Stride in bytes }
function StorePixels(Data: PByte; W, H, Stride: integer; const PlayerName: UTF8String): IPath;

{ File dialog of the operating system, PATH_NONE if canceled }
function ChoosePhoto: IPath;
function CanChoosePhoto: boolean;

implementation

uses
  sdl2,
  Classes,
  Math,
  SysUtils,
  {$IFDEF MSWINDOWS}
  Windows,
  commdlg,
  {$ENDIF}
  UImage,
  ULog,
  UPathUtils;

const
  EDGE = 512;

{ Phone photos are often stored rotated, the EXIF data holds the orientation.
  Returns 1 (upright), 3 (180 degrees), 6 (needs 90 degrees clockwise) or 8. }
function Orientation(const Source: IPath): integer;
var
  S: TBytes;
  F: TFileStream;
  N, P, T, I, Count, Len: integer;
  Big: boolean;

  function U16(O: integer): integer;
  begin
    if (O < 0) or (O + 1 >= N) then
      Exit(0);
    if Big then
      Result := S[O] shl 8 or S[O + 1]
    else
      Result := S[O + 1] shl 8 or S[O];
  end;

  function U32(O: integer): integer;
  begin
    if Big then
      Result := (U16(O) shl 16) or U16(O + 2)
    else
      Result := (U16(O + 2) shl 16) or U16(O);
  end;

begin
  Result := 1;
  try
    F := TFileStream.Create(Source.ToNative, fmOpenRead or fmShareDenyNone);
    try
      N := Min(F.Size, 131072);
      SetLength(S, N);
      F.ReadBuffer(S[0], N);
    finally
      F.Free;
    end;
  except
    Exit;
  end;
  if (N < 12) or (S[0] <> $FF) or (S[1] <> $D8) then
    Exit;
  P := 2;
  while (P + 10 < N) and (S[P] = $FF) do
  begin
    Len := S[P + 2] shl 8 or S[P + 3];
    if (S[P + 1] = $E1) and (S[P + 4] = Ord('E')) and (S[P + 5] = Ord('x')) then
    begin
      T := P + 10;
      if T + 8 >= N then
        Exit;
      Big := S[T] = Ord('M');
      I := T + U32(T + 4);
      if (I < T) or (I + 2 >= N) then
        Exit;
      Count := U16(I);
      for Len := 0 to Min(Count, 200) - 1 do
        if U16(I + 2 + Len * 12) = $0112 then
          Exit(U16(I + 2 + Len * 12 + 8));
      Exit;
    end;
    if Len < 2 then
      Exit;
    P := P + 2 + Len;
  end;
end;

function FileName(const PlayerName: UTF8String): IPath;
var
  S: UTF8String;
  I: integer;
  Dir: IPath;
begin
  S := '';
  for I := 1 to Length(PlayerName) do
    if (PlayerName[I] in ['A'..'Z', 'a'..'z', '0'..'9', '-', '_']) then
      S := S + PlayerName[I];
  if S = '' then
    S := 'photo';
  Dir := AvatarsPaths[0] as IPath;
  Dir.CreateDirectory(true);
  Result := Dir.Append(S + '-' + FormatDateTime('yyyymmdd-hhnnss', Now) + '.jpg');
end;

{ Square crop with area averaging, Turn as in Orientation }
function Store(Src: PByte; W, H, Stride, Turn: integer; const PlayerName: UTF8String): IPath;
var
  Out_: PSDL_Surface;
  Cut, OX, OY, X, Y, U, V, SX, SY, SX2, SY2, N, R, G, B: integer;
  P, Q: PByte;
begin
  Result := PATH_NONE;
  if (Src = nil) or (W < 16) or (H < 16) then
    Exit;
  Cut := Min(W, H);
  OX := (W - Cut) div 2;
  OY := (H - Cut) div 2;
  case Turn of // in portrait format faces are usually in the upper part
    1: OY := (H - Cut) div 3;
    3: OY := (H - Cut) * 2 div 3;
    6: OX := (W - Cut) div 3;
    8: OX := (W - Cut) * 2 div 3;
  end;
  Out_ := SDL_CreateRGBSurface(0, EDGE, EDGE, 24, $0000FF, $00FF00, $FF0000, 0);
  if Out_ = nil then
    Exit;
  for Y := 0 to EDGE - 1 do
  begin
    // WriteJPGImage expects the bottom row first (like the frame buffer)
    Q := PByte(Out_^.pixels) + (EDGE - 1 - Y) * Out_^.pitch;
    for X := 0 to EDGE - 1 do
    begin
      case Turn of
        3: begin U := EDGE - 1 - X; V := EDGE - 1 - Y; end;
        6: begin U := Y; V := EDGE - 1 - X; end;
        8: begin U := EDGE - 1 - Y; V := X; end;
      else
        begin U := X; V := Y; end;
      end;
      SX := OX + U * Cut div EDGE;
      SY := OY + V * Cut div EDGE;
      SX2 := Min(W - 1, Max(SX, OX + (U + 1) * Cut div EDGE - 1));
      SY2 := Min(H - 1, Max(SY, OY + (V + 1) * Cut div EDGE - 1));
      // a few samples are enough for very large pictures
      R := 0; G := 0; B := 0; N := 0;
      V := SY;
      while V <= SY2 do
      begin
        U := SX;
        while U <= SX2 do
        begin
          P := Src + V * Stride + U * 3;
          R := R + P[0];
          G := G + P[1];
          B := B + P[2];
          Inc(N);
          U := U + 1 + (SX2 - SX) div 4;
        end;
        V := V + 1 + (SY2 - SY) div 4;
      end;
      Q[0] := R div N;
      Q[1] := G div N;
      Q[2] := B div N;
      Inc(Q, 3);
    end;
  end;
  Result := FileName(PlayerName);
  if not WriteJPGImage(Result, Out_, 92) then
  begin
    Log.LogError('Could not save the photo: ' + Result.ToNative, 'UPhoto.Store');
    Result := PATH_NONE;
  end;
  SDL_FreeSurface(Out_);
end;

function StorePixels(Data: PByte; W, H, Stride: integer; const PlayerName: UTF8String): IPath;
begin
  Result := Store(Data, W, H, Stride, 1, PlayerName);
end;

function StorePhoto(const Source: IPath; const PlayerName: UTF8String): IPath;
var
  Raw, RGB: PSDL_Surface;
begin
  Result := PATH_NONE;
  if (Source = nil) or (not Source.IsFile) then
    Exit;
  Raw := LoadImage(Source);
  if Raw = nil then
    Exit;
  RGB := SDL_ConvertSurfaceFormat(Raw, SDL_PIXELFORMAT_RGB24, 0);
  SDL_FreeSurface(Raw);
  if RGB = nil then
    Exit;
  SDL_LockSurface(RGB);
  Result := Store(RGB^.pixels, RGB^.w, RGB^.h, RGB^.pitch, Orientation(Source), PlayerName);
  SDL_UnlockSurface(RGB);
  SDL_FreeSurface(RGB);
end;

function CanChoosePhoto: boolean;
begin
  Result := {$IFDEF MSWINDOWS}true{$ELSE}false{$ENDIF};
end;

function ChoosePhoto: IPath;
{$IFDEF MSWINDOWS}
var
  Info: TOpenFileNameW;
  Buf: array[0..2047] of WideChar;
  Filter: WideString;
begin
  Result := PATH_NONE;
  FillChar(Info, SizeOf(Info), 0);
  FillChar(Buf, SizeOf(Buf), 0);
  Filter := WideString('Images'#0'*.jpg;*.jpeg;*.png;*.webp;*.bmp'#0#0);
  Info.lStructSize := SizeOf(Info);
  Info.hwndOwner := GetActiveWindow;
  Info.lpstrFilter := PWideChar(Filter);
  Info.lpstrFile := @Buf[0];
  Info.nMaxFile := Length(Buf);
  Info.Flags := OFN_FILEMUSTEXIST or OFN_PATHMUSTEXIST or OFN_NOCHANGEDIR or OFN_EXPLORER or OFN_HIDEREADONLY;
  if GetOpenFileNameW(@Info) then
    Result := Path(UTF8Encode(WideString(PWideChar(@Buf[0]))));
end;
{$ELSE}
begin
  Result := PATH_NONE;
end;
{$ENDIF}

end.
