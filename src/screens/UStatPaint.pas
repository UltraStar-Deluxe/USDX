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

{ Statistics pages: one entry with its picture, and the tiles for it.
  Reads the statistics and changes nothing. }

unit UStatPaint;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  Classes,
  UDataBase,
  UPaint;

type
  TStatEntry = record
    Place:  integer;     // from 1 on
    Singer: UTF8String;  // empty: picture of the song instead of a face
    Artist: UTF8String;
    Song:   UTF8String;
    Main:   UTF8String;  // name, title or artist
    Sub:    UTF8String;  // second line
    Info:   array[0..2] of UTF8String;
    Value:  UTF8String;  // the number that the list is sorted by
    ValueUnit: UTF8String;
    Share:  single;      // 0..1 for the bar, below 0: none
  end;
  TStatEntries = array of TStatEntry;

{ Converts a list of the database. FirstPlace is the place of the first entry, Step is -1
  for the reverse order, Top is the highest value of the whole list. }
function StatEntries(List: TList; FirstPlace, Step, Top: integer): TStatEntries;

function CountText(const Key: string; N: integer): UTF8String;
function Points(N: integer): UTF8String;

procedure StatHeader(const Title, Page: UTF8String; A: single);
procedure StatImage(const E: TStatEntry; Place: integer; CX, CY, D, A: single);
procedure StatCard(const E: TStatEntry; X, Y, W, H, A: single; const Head: UTF8String = '');
procedure StatRow(const E: TStatEntry; X, Y, W, H, A: single);
procedure StatNumber(const Icon: string; const Value, Caption: UTF8String; X, Y, W, H, A: single);

{ call before every frame: loads at most one song picture to avoid stuttering }
procedure StatFrame;

implementation

uses
  Math,
  SysUtils,
  ULanguage,
  UPath,
  URenderer,
  USong,
  USongs,
  USkins,
  UStage,
  UThemes,
  UUnicodeUtils,
  UGraphic;

type
  TCoverEntry = record
    Key: UTF8String;
    Tex: TTexture;
  end;

const
  MAX_COVERS = 48;

var
  CoverList:  array of TCoverEntry;
  MayLoad:    boolean;

procedure StatFrame;
begin
  MayLoad := true;
end;

{ Picture of a song, without a title the first picture of the artist }
function CoverOf(const Artist, Title: UTF8String): TTexture;
var
  I: integer;
  Key: UTF8String;
  F: IPath;
  S: TSong;
begin
  Result := nil;
  Key := Artist + #9 + Title;
  for I := 0 to High(CoverList) do
    if CoverList[I].Key = Key then
      Exit(CoverList[I].Tex);
  if not MayLoad then
    Exit;
  MayLoad := false;

  for I := 0 to Songs.SongList.Count - 1 do
  begin
    S := TSong(Songs.SongList[I]);
    if (Length(S.Artist) = Length(Artist)) and (S.Cover <> nil) and S.Cover.IsSet and (UTF8CompareText(S.Artist, Artist) = 0) and
       ((Title = '') or (UTF8CompareText(S.Title, Title) = 0)) then
    begin
      F := S.Path.Append(S.Cover);
      if F.IsFile then
      begin
        Result := Renderer.LoadTexture(F);
        Break;
      end;
    end;
  end;

  if Length(CoverList) >= MAX_COVERS then
  begin
    CoverList[0].Tex.Free;
    for I := 1 to High(CoverList) do
      CoverList[I - 1] := CoverList[I];
    SetLength(CoverList, High(CoverList));
  end;
  SetLength(CoverList, Length(CoverList) + 1);
  CoverList[High(CoverList)].Key := Key;
  CoverList[High(CoverList)].Tex := Result;
end;

function Points(N: integer): UTF8String;
begin
  Result := IntToStr(N);
end;

function CountText(const Key: string; N: integer): UTF8String;
begin
  if N = 1 then
    Result := Format(Language.Translate(Key), [N])
  else
    Result := Format(Language.Translate(Key + 'S'), [N]);
end;

function StatEntries(List: TList; FirstPlace, Step, Top: integer): TStatEntries;
var
  I, Value: integer;
begin
  SetLength(Result, 0);
  if List = nil then
    Exit;
  SetLength(Result, List.Count);
  for I := 0 to List.Count - 1 do
  begin
    Value := 0;
    Result[I].Place := FirstPlace + I * Step;
    Result[I].Share := -1;
    case TStatResult(List[I]).Typ of
      stBestScores:
        with TStatResultBestScores(List[I]) do
        begin
          Result[I].Singer := Singer;
          Result[I].Main := Singer;
          Result[I].Artist := SongArtist;
          Result[I].Song := SongTitle;
          Result[I].Sub := SongArtist + ' - ' + SongTitle;
          Result[I].Info[0] := Theme.ILevel[Min(Difficulty, High(Theme.ILevel))];
          Result[I].Info[1] := Date;
          Result[I].Value := Points(Score);
        end;
      stBestSingers:
        with TStatResultBestSingers(List[I]) do
        begin
          Result[I].Singer := Player;
          Result[I].Main := Player;
          Result[I].Info[0] := CountText('STAT_COUNT_SONG', Songs);
          Result[I].Info[1] := CountText('SONG_STAT_RUN', Runs);
          Result[I].Info[2] := Language.Translate('STAT_BEST') + ' ' + Points(Best);
          Result[I].Value := Points(AverageScore);
          Result[I].ValueUnit := Language.Translate('SONG_STAT_AVERAGE');
          Result[I].Share := AverageScore / 10000;
        end;
      stMostSungSong:
        with TStatResultMostSungSong(List[I]) do
        begin
          Result[I].Artist := Artist;
          Result[I].Song := Title;
          Result[I].Main := Title;
          Result[I].Sub := Artist;
          Value := TimesSung;
        end;
      stMostPopBand:
        with TStatResultMostPopBand(List[I]) do
        begin
          Result[I].Artist := ArtistName;
          Result[I].Main := ArtistName;
          Value := TimesSungTot;
        end;
    end;
    if TStatResult(List[I]).Typ in [stMostSungSong, stMostPopBand] then
    begin
      Result[I].Value := IntToStr(Value);
      Result[I].ValueUnit := Language.Translate('STAT_TIMES_SUNG');
      Result[I].Share := Value / Max(1, Top);
    end;
  end;
end;

function PlaceInk(Place: integer): TInk;
begin
  case Place of
    1: Result := INK_GOLD;
    2: Result := INK_SILVER;
    3: Result := INK_BRONZE;
  else
    Result := INK_GLASS;
  end;
end;

procedure StatHeader(const Title, Page: UTF8String; A: single);
begin
  Symbol('StatIcon', 48, 40, 40, INK_ACCENT);
  Write(74, 12, 46, 0, Title, INK_WHITE, 1, true, 430);
  // left of the card with the QR code
  Write(708, 30, 20, 2, Page, INK_SOFT, A, false, 190);
end;

{ Place from 0 on gives edge and badge in gold, silver, bronze }
procedure StatImage(const E: TStatEntry; Place: integer; CX, CY, D, A: single);
var
  Tex: TTexture;
  C: TInk;
  W, B: single;
begin
  if E.Singer <> '' then
  begin
    SingerFace(E.Singer, Place, CX, CY, D, A);
    Exit;
  end;
  W := Square(D);
  if Place = 0 then
    Shine(CX - W / 2, CY - D / 2, W, D, INK_GOLD, (0.4 + 0.2 * Stage.Beat) * A, D * 0.25, D * 0.14);
  Tex := CoverOf(E.Artist, E.Song);
  if (Tex <> nil) and not Tex.IsEmpty then
    Picture(Tex, CX - W / 2, CY - D / 2, W, D, INK_WHITE, D * 0.14, A)
  else
  begin
    Glass(CX - W / 2, CY - D / 2, W, D, Blend(INK_GLASS, INK_SOFT, 0.2), 0, D * 0.14, A);
    Symbol('SongCD', CX, CY, D * 0.6, INK_SOFT, 0.7 * A);
  end;
  if Place < 0 then
    Exit;
  C := PlaceInk(Place + 1);
  B := D * 0.36;
  Glass(CX + W * 0.34, CY + D * 0.24, Square(B), B, C, 0.8, -1, A);
  Write(CX + W * 0.34 + Square(B) / 2, CY + D * 0.24 + B * 0.09, B * 0.78, 1, IntToStr(Place + 1), Ink(0.05, 0.07, 0.09), A, true);
end;

procedure ShareBar(X, Y, W, H, Share: single; const C: TInk; A: single);
begin
  Glass(X, Y, W, H, INK_GLASS, 0, -1, 0.9 * A);
  if Share > 0 then
    Glass(X, Y, Max(H, W * Min(1, Share) * A), H, C, 1, -1, A);
end;

{ Large tile: picture on the left, details on the right. Head is a heading above it. }
procedure StatCard(const E: TStatEntry; X, Y, W, H, A: single; const Head: UTF8String);
var
  C: TInk;
  D, TX, TW, Top: single;
  S: UTF8String;
begin
  C := PlaceInk(E.Place);
  if E.Place = 1 then
    Shine(X, Y, W, H, C, (0.20 + 0.08 * Stage.Beat) * A, 22, 16);
  Glass(X, Y, W, H, Blend(INK_GLASS, C, 0.26), 0.12, 16, A);
  Top := Y;
  if Head <> '' then
  begin
    Write(X + W / 2, Y + 8, 19, 1, Head, INK_SAND, A, false, W - 20);
    Top := Y + 26;
  end;
  D := Min(Y + H - Top - 34, 92);
  StatImage(E, E.Place - 1, X + 16 + Square(D) / 2, Top + 14 + D / 2, D, A);
  TX := X + 46 + Square(D);
  TW := X + W - 12 - TX;
  Write(TX, Top + 9, 23, 0, E.Main, INK_WHITE, A, true, TW);
  S := E.Sub;
  if E.Singer <> '' then
    S := E.Song;
  if S <> '' then
    Write(TX, Top + 34, 16, 0, S, INK_SOFT, A, false, TW)
  else if E.Info[0] <> '' then
    Write(TX, Top + 34, 18, 0, E.Info[0], INK_WHITE, A, false, TW);
  Write(TX, Top + 51, 34, 0, E.Value, Blend(INK_WHITE, C, 0.75 * Ord(E.Place = 1)), A, true, TW);
  if E.ValueUnit <> '' then
    Write(TX + WriteWidth(34, E.Value, true) + 7, Top + 65, 15, 0, E.ValueUnit, INK_SOFT, A, false, Max(20, TW - WriteWidth(34, E.Value, true) - 7));
  // footer: bar or difficulty and date
  if E.Share >= 0 then
  begin
    if E.Info[1] <> '' then
      Write(TX, Y + H - 34, 15, 0, E.Info[1] + ', ' + E.Info[2], INK_SOFT, A, false, TW);
    ShareBar(X + 14, Y + H - 14, W - 28, 6, E.Share, Blend(INK_ACCENT, C, 0.6 * Ord(E.Place <= 3)), A);
  end
  else
    Write(TX, Y + H - 30, 15, 0, E.Info[0] + ', ' + E.Info[1], INK_SOFT, A, false, TW);
end;

procedure StatRow(const E: TStatEntry; X, Y, W, H, A: single);
var
  S, TX, TY, R: single;
begin
  Glass(X, Y, W, H, Blend(INK_GLASS, PlaceInk(E.Place), 0.3 * Ord(E.Place <= 3)), 0, Min(12, H / 2), A);
  S := H * 0.54;
  TY := Y + H / 2 - S * 0.57;
  Write(X + 24, TY, S, 1, IntToStr(E.Place), INK_SAND, A, true, 36);
  StatImage(E, -1, X + 48 + Square(H) * 0.42, Y + H / 2, H * 0.80, A);
  TX := X + 58 + Square(H) * 0.84;
  R := X + W - 14;
  Write(R, TY, S, 2, E.Value, INK_WHITE, A, true, 70);
  if (E.Singer <> '') and (E.Share >= 0) then          // singers
  begin
    Write(TX, TY, S, 0, E.Main, INK_WHITE, A, true, 160);
    Write(X + 330, TY, S, 2, E.Info[0], INK_WHITE, A, false, 110);
    Write(X + 440, TY + 1, S * 0.86, 2, E.Info[1], INK_SOFT, A, false, 100);
    Write(X + 552, TY + 1, S * 0.86, 2, E.Info[2], INK_SOFT, A, false, 104);
    ShareBar(X + 566, Y + H / 2 - 3, 90, 6, E.Share, INK_ACCENT, A);
  end
  else if E.Singer <> '' then                          // high scores
  begin
    Write(TX, TY, S, 0, E.Main, INK_WHITE, A, true, 120);
    Write(TX + 130, TY + 1, S * 0.88, 0, E.Sub, INK_SOFT, A, false, X + W - 230 - TX - 130);
    Write(X + W - 160, TY + 2, S * 0.8, 2, E.Info[0], INK_SOFT, A, false, 60);
    Write(X + W - 84, TY + 2, S * 0.8, 2, E.Info[1], INK_SOFT, A, false, 72);
  end
  else                                                 // songs and bands
  begin
    if E.Sub <> '' then
    begin
      Write(TX, TY, S, 0, E.Main, INK_WHITE, A, true, 260);
      Write(TX + 270, TY + 1, S * 0.88, 0, E.Sub, INK_SOFT, A, false, 180);
    end
    else
      Write(TX, TY, S, 0, E.Main, INK_WHITE, A, true, 430);
    ShareBar(X + W - 180, Y + H / 2 - 3, 116, 6, E.Share, INK_ACCENT, A);
  end;
end;

procedure StatNumber(const Icon: string; const Value, Caption: UTF8String; X, Y, W, H, A: single);
begin
  Glass(X, Y, W, H, Blend(INK_GLASS, INK_ACCENT, 0.08), 0, 16, A);
  Symbol(Icon, X + 34, Y + H / 2, 44, INK_SAND, 0.9 * A);
  Write(X + 64, Y + H * 0.13, 38, 0, Value, INK_WHITE, A, true, W - 74);
  Write(X + 64, Y + H * 0.61, 17, 0, Caption, INK_SOFT, A, false, W - 74);
end;

end.
