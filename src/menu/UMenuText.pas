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
 *
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/menu/UMenuText.pas $
 * $Id: UMenuText.pas 2293 2010-04-23 22:39:26Z tobigun $
 *}

unit UMenuText;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  math,
  SysUtils,
  sdl2,
  UText,
  UMenuInteract;

type
  TText = class
    private
      SelectBool:  boolean;
      TextString:  UTF8String;
      TextTiles:   array of UTF8String;

      STicks:      cardinal;
      SelectBlink: boolean;
    public
      X:       single;
      Y:       single;
      Z:       single;
      MoveX:   single;       // some modifier for x - position that don't affect the single Y
      MoveY:   single;       // some modifier for y - position that don't affect the single Y
      W:       single;       // text wider than W is wrapped, including overlong words
      H:       single;       // excess lines are truncated; ellipsis is added when it fits
      Size:    single;
      ColR:    single;
      ColG:    single;
      ColB:    single;

      Alpha:   single;
      Int:     single;
      Font:    integer;
      Style:   integer;
      Visible: boolean;
      Align:   integer; // 0 = left, 1 = center, 2 = right

      // reflection
      Reflection:        boolean;
      ReflectionSpacing: single;

      Writable: boolean;

      procedure SetSelect(Value: boolean);
      property Selected: boolean read SelectBool write SetSelect;

      procedure SetText(Value: UTF8String);
      property  Text: UTF8String read TextString write SetText;

      procedure DeleteLastLetter; //< Deletes the rightmost letter

      procedure Draw;
      constructor Create; overload;
      constructor Create(X, Y: single; const Text: UTF8String); overload;
      constructor Create(ParX, ParY, ParW, ParH: single; ParFont, ParStyle: integer; ParSize, ParColR, ParColG, ParColB: single; ParAlign: integer; const ParText: UTF8String; ParReflection: boolean; ParReflectionSpacing: single; ParZ: single; Writable: boolean); overload;

      function GetMouseOverArea: TMouseOverRect;
  end;

implementation

uses
  UGraphic,
  UDisplay,
  UUnicodeStringHelper,
  UUnicodeUtils,
  StrUtils;

const
  TEXT_LINE_SPACING = 1.2;

procedure TText.SetSelect(Value: boolean);
begin
  SelectBool := Value;

  // set cursor visible
  SelectBlink := true;
  STicks := SDL_GetTicks() div 550;
end;

procedure TText.SetText(Value: UTF8String);
var
  NextPos:     cardinal;  // next pos of a space etc.
  LastPos:     cardinal;  // last pos "
  LastBreak:   cardinal;  // last break
  isBreak:     boolean;   // true if the break is not caused because the text is out of the area
  FirstWord:   integer;   // is first word after break?
  Len:         integer;   // length of the tiles array
  LineHeight:  single;
  MaxLines:    integer;
  Candidate,
  Ellipsis:    UTF8String;

  function GetNextPos: boolean;
  var
    T1, {T2,} T3: cardinal;
  begin
    LastPos := NextPos;

    // next space (if width is given)
    if (W > 0) then
      T1 := PosEx(' ', Value, LastPos + 1)
    else
      T1 := Length(Value);

    {// next -
    T2 := PosEx('-', Value, LastPos + 1);}

    // next break
    T3 := PosEx('\n', Value, LastPos + 1);

    if T1 = 0 then
      T1 := Length(Value);
    {if T2 = 0 then
      T2 := Length(Value); }
    if T3 = 0 then
      T3 := Length(Value);

    // get nearest pos
    NextPos := min(T1, T3{min(T2, T3)});

    if (LastPos = cardinal(Length(Value))) then
      NextPos := 0;

    isBreak := (NextPos = T3) and (NextPos <> cardinal(Length(Value)));
    Result := (NextPos <> 0);
  end;

  procedure AddBreak(const From, bTo: cardinal);
  begin
    if (isBreak) or (bTo - From >= 1) then
    begin
      Inc(Len);
      SetLength (TextTiles, Len);
      TextTiles[Len-1] := Trim(Copy(Value, From, bTo - From));

      if isBreak then
        LastBreak := bTo + 2
      else
        LastBreak := bTo + 1;
      FirstWord := 0;
    end;
  end;

  procedure SplitOverwideTiles;
  var
    SourceTiles, WrappedTiles: array of UTF8String;
    TileIndex, CharacterCount, CharacterStart, CandidateLength: integer;
    FittingLength, WrappedLength: integer;
    Candidate: UTF8String;

  begin
    if (W <= 0) or (Length(TextTiles) = 0) then
      Exit;

    SourceTiles := TextTiles;
    SetLength(WrappedTiles, 0);

    for TileIndex := 0 to High(SourceTiles) do
    begin
      if (TextWidth(SourceTiles[TileIndex]) <= W) then
      begin
        WrappedLength := Length(WrappedTiles);
        SetLength(WrappedTiles, WrappedLength + 1);
        WrappedTiles[WrappedLength] := SourceTiles[TileIndex];
        Continue;
      end;

      CharacterCount := LengthUTF8(SourceTiles[TileIndex]);
      CharacterStart := 1;
      while (CharacterStart <= CharacterCount) do
      begin
        FittingLength := 0;
        CandidateLength := 1;
        while (CharacterStart + CandidateLength - 1 <= CharacterCount) do
        begin
          Candidate := UTF8Copy(SourceTiles[TileIndex], CharacterStart, CandidateLength);
          if (TextWidth(Candidate) > W) then
          begin
            if (FittingLength = 0) then
              FittingLength := 1;
            Break;
          end;

          FittingLength := CandidateLength;
          Inc(CandidateLength);
        end;

        WrappedLength := Length(WrappedTiles);
        SetLength(WrappedTiles, WrappedLength + 1);
        WrappedTiles[WrappedLength] :=
          Trim(UTF8Copy(SourceTiles[TileIndex], CharacterStart, FittingLength));
        Inc(CharacterStart, FittingLength);
      end;
    end;

    TextTiles := WrappedTiles;
    Len := Length(TextTiles);
  end;

begin
  isBreak := false;
  // set TextString
  TextString := Value;

  // set cursor visible
  SelectBlink := true;
  STicks := SDL_GetTicks() div 550;

  // exit if there is no need to create tiles
  if (W <= 0) and (H <= 0) and (Pos('\n', Value) = 0) then
  begin
    SetLength (TextTiles, 1);
    TextTiles[0] := Value;
    Exit;
  end;

  // create tiles
  // reset text array
  SetLength (TextTiles, 0);
  Len := 0;

  // reset counter vars
  LastPos := 1;
  NextPos := 1;
  LastBreak := 1;
  FirstWord := 1;

  if (W > 0) or (H > 0) then
  begin
    // set font properties
    SetFontFamily(Font);
    SetFontStyle(Style);
    SetFontSize(Size);
  end;

  // go through text
  while (GetNextPos) do
  begin
      // break in text
      if isBreak then
      begin
        // look for break before the break
        if (TextWidth(Copy(Value, LastBreak, NextPos - LastBreak + 1)) > W) AND (NextPos-LastPos > 1) then
        begin
          isBreak := false;
          // not the first word after break, so we don't have to break within a word
          if (FirstWord > 1) then
          begin
            // add break before actual position, because there the text fits the area
            AddBreak(LastBreak, LastPos);
          end
          else // first word after break break within the word
          begin
            // to do
            // AddBreak(LastBreak, LastBreak + 155);
          end;
        end;

        isBreak := true;
        // add break from text
        AddBreak(LastBreak, NextPos);
      end
      // text comes out of the text area -> createbreak
      else if (TextWidth(Copy(Value, LastBreak, NextPos - LastBreak + 1)) > W) then
      begin
        // not the first word after break, so we don't have to break within a word
        if (FirstWord > 1) then
        begin
          // add break before actual position, because there the text fits the area
          AddBreak(LastBreak, LastPos);
        end
        else // first word after break -> break within the word
        begin
          // to do
          // AddBreak(LastBreak, LastBreak + 155);
        end;
      end;
    //end;
    Inc(FirstWord)
  end;
  // add ending
  AddBreak(LastBreak, Length(Value)+1);

  SplitOverwideTiles;

  if (W > 0) or (H > 0) then
  begin
    LineHeight := Max(Size * TEXT_LINE_SPACING, Fonts[Font][Style].Font.LineSpacing);
  end
  else
  begin
    LineHeight := Size * TEXT_LINE_SPACING;
  end;

  // Keep the font size stable and truncate only when the text box cannot show
  // every line.
  if (H > 0) and (LineHeight > 0) then
  begin
    MaxLines := Trunc(H / LineHeight);
    if (Len > MaxLines) then
    begin
      if (MaxLines <= 0) then
      begin
        SetLength(TextTiles, 0);
      end
      else
      begin
        SetLength(TextTiles, MaxLines);
        Candidate := Trim(TextTiles[MaxLines - 1]);
        Ellipsis := '...';

        if (W > 0) then
        begin
          while (Ellipsis <> '') and (TextWidth(Ellipsis) > W) do
            Ellipsis := UTF8Copy(Ellipsis, 1, LengthUTF8(Ellipsis) - 1);

          while (Candidate <> '') and (TextWidth(Candidate + Ellipsis) > W) do
            Candidate := UTF8Copy(Candidate, 1, LengthUTF8(Candidate) - 1);
        end;

        TextTiles[MaxLines - 1] := Candidate + Ellipsis;
        Len := MaxLines;
      end;
    end;
  end;
end;

procedure TText.DeleteLastLetter;
begin
  SetText(UTF8Copy(TextString, 1, LengthUTF8(TextString)-1));
end;

procedure TText.Draw;
var
  X2, Y2: single;
  tmpText2, Text2:  UTF8String;
  I:      integer;
  Ticks:  cardinal;
  LineHeight: single;
begin
  if Visible then
  begin
    SetFontFamily(Font);
    SetFontStyle(Style);
    SetFontSize(Size);
    SetFontItalic(false);

    SetFontColor(ColR*Int, ColG*Int, ColB*Int, Alpha);

    // reflection
    if Reflection then
      SetFontReflection(true, ReflectionSpacing)
    else
      SetFontReflection(false,0);

    LineHeight := Max(Size * TEXT_LINE_SPACING, Fonts[Font][Style].Font.LineSpacing);

    // if selected set blink...
    if SelectBool then
    begin
      Ticks := SDL_GetTicks() div 550;
      if Ticks <> STicks then
      begin // change visability
        STicks := Ticks;
        SelectBlink := Not SelectBlink;
      end;
    end;

    {if (false) then // no width set draw as one long string
    begin
      if not (SelectBool AND SelectBlink) then
        Text2 := Text
      else
        Text2 := Text + '|';

      case Align of
        0: X2 := X;
        1: X2 := X - TextWidth(Text2)/2;
        2: X2 := X - TextWidth(Text2);
      end;

      SetFontPos(X2, Y);
      PrintText(Text2);
      SetFontStyle(ftNormal); // reset to default
    end
    else
    begin}
    // now use always:
    // draw text as many strings
      Y2 := Y + MoveY;
      for I := 0 to High(TextTiles) do
      begin
        tmpText2 := TextTiles[I];

        if (not (SelectBool and SelectBlink)) or (I <> High(TextTiles)) then
        begin
          Text2 := TextTiles[I];
        end
        else
        begin
          if (Writable) then
            Text2 := TextTiles[I] + '|'
          else
            Text2 := TextTiles[I];
        end;

        case Align of
          1: X2 := X + MoveX - TextWidth(tmpText2)/2; { centered }
          2: X2 := X + MoveX - TextWidth(tmpText2); { right aligned }
          else X2 := X + MoveX; { left aligned (default) }
        end;

        SetFontPos(X2, Y2);

        SetFontZ(Z);

        PrintText(Text2);

        Y2 := Y2 + LineHeight;
      end;

      // reset to default
      SetFontFamily(0);
      SetFontStyle(ftRegular);

    //end;
  end;
end;

constructor TText.Create;
begin
  Create(0, 0, '');
end;

constructor TText.Create(X, Y: single; const Text: UTF8String);
begin
  Create(X, Y, 0, 0, 0, ftRegular, 30, 0, 0, 0, 0, Text, false, 0, 0, false);
end;

constructor TText.Create(ParX, ParY, ParW, ParH: single;
                         ParFont, ParStyle: integer;
                         ParSize, ParColR, ParColG, ParColB: single;
                         ParAlign: integer;
                         const ParText: UTF8String;
                         ParReflection: boolean;
                         ParReflectionSpacing: single;
                         ParZ: single;
                         Writable: boolean);
begin
  inherited Create;
  Alpha := 1;
  X := ParX;
  Y := ParY;
  W := ParW;
  H := ParH;
  Z := ParZ;
  Font := ParFont;
  Style := ParStyle;
  Size := ParSize;
  Text := ParText;
  ColR := ParColR;
  ColG := ParColG;
  ColB := ParColB;
  Int := 1;
  Align := ParAlign;
  SelectBool := false;
  Visible := true;
  Reflection := ParReflection;
  ReflectionSpacing := ParReflectionSpacing;
  Writable := Writable;
end;

function TText.GetMouseOverArea: TMouseOverRect;
var
  AreaWidth: single;
begin
  if not(Display.Cursor_HiddenByScreen) then
  begin
    AreaWidth := W;
    if AreaWidth <= 0 then
      AreaWidth := TextWidth(Text);

    case Align of
      0:
      begin
        Result.X := X;
        Result.Y := Y;
        Result.W := AreaWidth;
      end;
      1:
      begin
        Result.X := X - AreaWidth / 2;
        Result.Y := Y;
        Result.W := AreaWidth;
      end;
      2:
      begin
        Result.X := X - AreaWidth;
        Result.Y := Y;
        Result.W := AreaWidth;
      end;
      else
      begin
        Result.X := X;
        Result.Y := Y;
        Result.W := AreaWidth;
      end;
    end;

    if H > 0 then
      Result.H := H
    else
      Result.H := Size;
  end;
end;

end.
