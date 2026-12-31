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

unit UScreenPartyTicTacToe;

{ Board screen of the "Tic Tac Toe" party mode (see UPartyTicTacToe).
  The team in turn chooses a cell here; then the duel is played as a round
  of the classic party (random song, jokers, random party mode) and the
  result comes back to this screen (TPartyGame.FinishTicTacToeDuel).
  The board is drawn by hand on top of the party background, so the mode
  needs no new theme sections. }

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UCommon,
  UDisplay,
  UIni,
  UMenu,
  UMusic,
  UPartyTicTacToe,
  UThemes,
  sdl2,
  SysUtils;

type
  TScreenPartyTicTacToe = class(TMenu)
    private
      function CellAt(X, Y: integer): integer;
      function CellRectX(Index: integer): real;
      function CellRectY(Index: integer): real;
      function CellPx: real;
      function TeamColor(Team: integer): TRGB;
      function TeamName(Team: integer): UTF8String;
      function SingerName(Team: integer): UTF8String;
      function ModeText(const Suffix: string): UTF8String;
      function StatusText: UTF8String;
      function DetailText: UTF8String;
      function HintText: UTF8String;
      procedure PrintAt(const Text: UTF8String; X, Y, Size: real; Col: TRGB; Align: integer; MaxW: real = 0);
      procedure DrawMark(Team: integer; CX, CY, Half, Thickness: real);
      procedure DrawBoard;
      procedure DrawTeam(Team: integer; X: real);
      procedure StartDuel;
      procedure Advance;
    public
      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
      procedure OnShow; override;
      function Draw: boolean; override;
  end;

{ name shown on the sing screen for the singer of Team (0 or 1) }
function TicTacToeSingerLabel(Team: integer): UTF8String;

implementation

uses
  UGraphic,
  ULanguage,
  UParty,
  URenderer,
  UText;

const
  BoardLeft = 255;
  BoardTop  = 130;
  BoardSize = 290;

  AlignLeft   = 0;
  AlignCenter = 1;
  AlignRight  = 2;

  White:     TRGB = (R: 1;   G: 1;    B: 1);
  Grey:      TRGB = (R: 0.8; G: 0.8;  B: 0.8);
  Highlight: TRGB = (R: 1;   G: 0.85; B: 0.2);

function TeamIsValid(Team: integer): boolean;
begin
  Result := (Team >= 0) and (Team <= High(Party.Teams));
end;

function TicTacToeSingerLabel(Team: integer): UTF8String;
var
  P: integer;
begin
  Result := '';
  if not TeamIsValid(Team) then
    Exit;

  Result := UTF8String(Party.Teams[Team].Name);
  P := Party.Teams[Team].NextPlayer;
  if (P >= 0) and (P <= High(Party.Teams[Team].Players)) then
    Result := UTF8String(Party.Teams[Team].Players[P].Name) + ' (' + Result + ')';
end;

procedure OnFinish(Value: boolean; Data: Pointer);
begin
  if Value then
  begin
    AudioPlayback.PlaySound(SoundLib.Back);
    Display.FadeTo(@ScreenMain);
  end;
end;

{ TScreenPartyTicTacToe }

constructor TScreenPartyTicTacToe.Create;
begin
  inherited Create;
  // PartyRounds is loaded with the theme at startup. PartyNewRound is not
  // (only by TTheme.ThemePartyLoad), so its background would be empty and
  // the screen would draw over the previous frame.
  AddBackground(Theme.PartyRounds.Background);
end;

procedure TScreenPartyTicTacToe.OnShow;
begin
  inherited;

  // back from the song selection without singing: choose again
  PartyTicTacToe.CancelDuel;
end;

function TScreenPartyTicTacToe.TeamColor(Team: integer): TRGB;
begin
  if (Team >= 0) and (Team <= High(Ini.TeamColor)) then
    Result := GetPlayerColor(Ini.TeamColor[Team])
  else
    Result := White;
end;

function TScreenPartyTicTacToe.TeamName(Team: integer): UTF8String;
begin
  if TeamIsValid(Team) then
    Result := UTF8String(Party.Teams[Team].Name)
  else
    Result := '';
end;

function TScreenPartyTicTacToe.SingerName(Team: integer): UTF8String;
var
  P: integer;
begin
  Result := '';
  if not TeamIsValid(Team) then
    Exit;
  P := Party.Teams[Team].NextPlayer;
  if (P >= 0) and (P <= High(Party.Teams[Team].Players)) then
    Result := UTF8String(Party.Teams[Team].Players[P].Name);
end;

{ translated name (Suffix = '_NAME') or description ('_DESC') of the party
  mode of the next duel }
function TScreenPartyTicTacToe.ModeText(const Suffix: string): UTF8String;
var
  R: integer;
begin
  Result := '';
  R := Party.CurrentRound;
  if (R >= 0) and (R <= High(Party.Rounds)) and
     (Party.Rounds[R].Mode >= 0) and (Party.Rounds[R].Mode <= High(Party.Modes)) then
    Result := Language.Translate('MODE_' + UpperCase(Party.Modes[Party.Rounds[R].Mode].Name) + Suffix);
end;

function TScreenPartyTicTacToe.CellPx: real;
begin
  Result := BoardSize / PartyTicTacToe.Size;
end;

function TScreenPartyTicTacToe.CellRectX(Index: integer): real;
begin
  Result := BoardLeft + (Index mod PartyTicTacToe.Size) * CellPx;
end;

function TScreenPartyTicTacToe.CellRectY(Index: integer): real;
begin
  Result := BoardTop + (Index div PartyTicTacToe.Size) * CellPx;
end;

function TScreenPartyTicTacToe.CellAt(X, Y: integer): integer;
begin
  Result := TTT_NoCell;
  if (X >= BoardLeft) and (X < BoardLeft + BoardSize) and
     (Y >= BoardTop) and (Y < BoardTop + BoardSize) then
    Result := Trunc((Y - BoardTop) / CellPx) * PartyTicTacToe.Size +
              Trunc((X - BoardLeft) / CellPx);
end;

procedure TScreenPartyTicTacToe.StartDuel;
begin
  if not PartyTicTacToe.ChooseCell(PartyTicTacToe.Cursor) then
  begin
    AudioPlayback.PlaySound(SoundLib.Back); // cell already taken
    Exit;
  end;

  // classic party round: random song with jokers (or what the mode's
  // plugin does before the song selection)
  AudioPlayback.PlaySound(SoundLib.Start);
  Party.CallBeforeSongSelect;
end;

procedure TScreenPartyTicTacToe.Advance;
begin
  case PartyTicTacToe.Phase of
    tpChoosing:
      StartDuel;
    tpSinging:
      begin
        // still here: the mode could not start the song (e.g. a medley
        // without enough songs). Choose again.
        PartyTicTacToe.CancelDuel;
        StartDuel;
      end;
    tpResult:
      begin
        AudioPlayback.PlaySound(SoundLib.Option);
        PartyTicTacToe.ContinueGame;
      end;
    tpFinished:
      OnFinish(true, nil);
  end;
end;

function TScreenPartyTicTacToe.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
begin
  Result := true;
  if not PressedDown then
    Exit;

  case PressedKey of
    SDLK_Q:
      begin
        Result := false;
        Exit;
      end;

    SDLK_ESCAPE,
    SDLK_BACKSPACE:
      begin
        if PartyTicTacToe.Phase = tpFinished then
          OnFinish(true, nil)
        else
          ScreenPopupCheck.ShowPopup('MSG_END_PARTY', OnFinish, nil);
      end;

    SDLK_RETURN:
      Advance;

    SDLK_LEFT, SDLK_RIGHT, SDLK_UP, SDLK_DOWN:
      if PartyTicTacToe.Phase = tpChoosing then
      begin
        AudioPlayback.PlaySound(SoundLib.Option);
        case PressedKey of
          SDLK_LEFT:  PartyTicTacToe.MoveCursor(-1, 0);
          SDLK_RIGHT: PartyTicTacToe.MoveCursor(1, 0);
          SDLK_UP:    PartyTicTacToe.MoveCursor(0, -1);
          SDLK_DOWN:  PartyTicTacToe.MoveCursor(0, 1);
        end;
      end;
  end;
end;

function TScreenPartyTicTacToe.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  Index: integer;
begin
  Result := true;

  if RightMbESC and (MouseButton = SDL_BUTTON_RIGHT) and BtnDown then
  begin
    Result := ParseInput(SDLK_ESCAPE, 0, true);
    Exit;
  end;

  // transfer mouse coords to the 800x600 raster we draw in (as TMenu does)
  X := Round((X / (ScreenW / Screens)) * RenderW);
  if (X > RenderW) then
    X := X - RenderW;
  Y := Round((Y / ScreenH) * RenderH);

  Index := CellAt(X, Y);

  if PartyTicTacToe.Phase = tpChoosing then
  begin
    if Index <> TTT_NoCell then
    begin
      PartyTicTacToe.Cursor := Index;
      if BtnDown and (MouseButton = SDL_BUTTON_LEFT) then
        StartDuel;
    end;
  end
  else if BtnDown and (MouseButton = SDL_BUTTON_LEFT) then
    Advance;
end;

{ MaxW > 0: the text is made smaller until it fits }
procedure TScreenPartyTicTacToe.PrintAt(const Text: UTF8String; X, Y, Size: real; Col: TRGB; Align: integer; MaxW: real);
begin
  SetFontFamily(0);
  SetFontStyle(ftRegular);
  SetFontItalic(false);
  SetFontReflection(false, 0);
  SetFontSize(Size);
  SetFontColor(Col.R, Col.G, Col.B, 1);

  if MaxW > 0 then
    while (Size > 12) and (TextWidth(Text) > MaxW) do
    begin
      Size := Size - 1;
      SetFontSize(Size);
    end;

  case Align of
    AlignCenter: X := X - TextWidth(Text) / 2;
    AlignRight:  X := X - TextWidth(Text);
  end;

  SetFontPos(X, Y);
  PrintText(Text);
end;

procedure TScreenPartyTicTacToe.DrawMark(Team: integer; CX, CY, Half, Thickness: real);
const
  Segments = 32;
var
  Col: TRGB;
  I: integer;
  A, PX, PY, NX, NY: real;
begin
  Col := TeamColor(Team);

  if Team = 0 then
  begin
    Renderer.DrawLine(CX - Half, CY - Half, CX + Half, CY + Half, 0, Thickness, Col.R, Col.G, Col.B, 1);
    Renderer.DrawLine(CX - Half, CY + Half, CX + Half, CY - Half, 0, Thickness, Col.R, Col.G, Col.B, 1);
  end
  else
  begin
    PX := CX + Half;
    PY := CY;
    for I := 1 to Segments do
    begin
      A := 2 * Pi * I / Segments;
      NX := CX + Half * Cos(A);
      NY := CY + Half * Sin(A);
      Renderer.DrawLine(PX, PY, NX, NY, 0, Thickness, Col.R, Col.G, Col.B, 1);
      PX := NX;
      PY := NY;
    end;
  end;
end;

procedure TScreenPartyTicTacToe.DrawBoard;
var
  G: TPartyTicTacToe;
  I, First, Last: integer;
  C: real;
  Col: TRGB;
  Pulse: real;
begin
  G := PartyTicTacToe;
  C := CellPx;

  // background panel
  Renderer.DrawQuad(BoardLeft - 12, BoardTop - 12, 0, BoardSize + 24, BoardSize + 24, 0, 0, 0, 0.55);

  // cursor of the team in turn, or the cell of the last duel
  if G.Phase = tpChoosing then
  begin
    Pulse := 0.35 + 0.15 * Sin(SDL_GetTicks / 180);
    if G.IsFree(G.Cursor) then
      Col := TeamColor(G.Turn)
    else
      Col := Grey;
    Renderer.DrawQuad(CellRectX(G.Cursor), CellRectY(G.Cursor), 0, C, C, Col.R, Col.G, Col.B, Pulse);
  end
  else if (G.Phase = tpResult) and (G.LastCell <> TTT_NoCell) then
    Renderer.DrawQuad(CellRectX(G.LastCell), CellRectY(G.LastCell), 0, C, C,
                      Highlight.R, Highlight.G, Highlight.B, 0.3);

  // grid
  for I := 1 to G.Size - 1 do
  begin
    Renderer.DrawQuad(BoardLeft + I * C - 2, BoardTop, 0, 4, BoardSize, 1, 1, 1, 0.9);
    Renderer.DrawQuad(BoardLeft, BoardTop + I * C - 2, 0, BoardSize, 4, 1, 1, 1, 0.9);
  end;

  // coordinates
  for I := 0 to G.Size - 1 do
  begin
    PrintAt(Chr(Ord('A') + I), BoardLeft + (I + 0.5) * C, BoardTop - 36, 20, Grey, AlignCenter);
    PrintAt(IntToStr(I + 1), BoardLeft - 18, BoardTop + (I + 0.5) * C - 12, 20, Grey, AlignRight);
  end;

  // marks
  for I := 0 to G.CellCount - 1 do
    if G.Board[I] <> TTT_NoTeam then
      DrawMark(G.Board[I], CellRectX(I) + C / 2, CellRectY(I) + C / 2, C * 0.3, 7);

  // winning line
  if (G.Phase = tpFinished) and (G.WinLine >= 0) then
  begin
    First := G.LineCell(G.WinLine, 0);
    Last := G.LineCell(G.WinLine, G.Size - 1);
    Renderer.DrawLine(CellRectX(First) + C / 2, CellRectY(First) + C / 2,
                      CellRectX(Last) + C / 2, CellRectY(Last) + C / 2,
                      0, 10, Highlight.R, Highlight.G, Highlight.B, 1);
  end;
end;

procedure TScreenPartyTicTacToe.DrawTeam(Team: integer; X: real);
var
  Col: TRGB;
  Active: boolean;
begin
  Col := TeamColor(Team);
  Active := (PartyTicTacToe.Phase = tpChoosing) and (PartyTicTacToe.Turn = Team);

  if Active then
    Renderer.DrawQuad(X - 95, 125, 0, 190, 280, Col.R, Col.G, Col.B, 0.25)
  else
    Renderer.DrawQuad(X - 95, 125, 0, 190, 280, 0, 0, 0, 0.35);

  PrintAt(TeamName(Team), X, 135, 28, Col, AlignCenter, 180);
  DrawMark(Team, X, 220, 38, 8);

  if PartyTicTacToe.Phase <> tpFinished then
  begin
    PrintAt(Language.Translate('PARTY_TICTACTOE_NEXT_SINGER'), X, 275, 18, Grey, AlignCenter, 180);
    PrintAt(SingerName(Team), X, 298, 24, White, AlignCenter, 180);
  end;

  if TeamIsValid(Team) then
  begin
    PrintAt(Format(Language.Translate('PARTY_TICTACTOE_JOKERS'), [Party.Teams[Team].JokersLeft]),
            X, 345, 18, Grey, AlignCenter, 180);
    PrintAt(Format(Language.Translate('PARTY_TICTACTOE_JOKER_KEY'), [Team + 1]),
            X, 368, 16, Grey, AlignCenter, 180);
  end;
end;

function TScreenPartyTicTacToe.StatusText: UTF8String;
var
  G: TPartyTicTacToe;
begin
  G := PartyTicTacToe;
  Result := '';

  case G.Phase of
    tpChoosing:
      Result := Format(Language.Translate('PARTY_TICTACTOE_CHOOSE'), [TeamName(G.Turn)]);
    tpResult:
      case G.LastResult of
        drWon:
          Result := Format(Language.Translate('PARTY_TICTACTOE_DUEL_WON'),
            [TeamName(G.LastWinner), G.CellName(G.LastCell)]);
        drTie:
          Result := Format(Language.Translate('PARTY_TICTACTOE_DUEL_TIE'), [G.CellName(G.LastCell)]);
      end;
    tpFinished:
      Result := Format(Language.Translate('PARTY_TICTACTOE_WINNER'), [TeamName(G.Winner)]);
  end;
end;

function TScreenPartyTicTacToe.DetailText: UTF8String;
var
  G: TPartyTicTacToe;
begin
  G := PartyTicTacToe;
  Result := '';

  case G.Phase of
    tpChoosing:
      Result := Format(Language.Translate('PARTY_TICTACTOE_NEXT_MODE'), [ModeText('_NAME')]) +
                ' - ' + ModeText('_DESC');
    tpResult:
      Result := Format(Language.Translate('PARTY_TICTACTOE_SCORES'),
                  [G.LastScore[0], G.LastScore[1]]) + '   ' +
                Format(Language.Translate('PARTY_TICTACTOE_NEXT_MODE'), [ModeText('_NAME')]);
  end;
end;

function TScreenPartyTicTacToe.HintText: UTF8String;
begin
  case PartyTicTacToe.Phase of
    tpChoosing: Result := Language.Translate('PARTY_TICTACTOE_HINT_CHOOSE');
    tpFinished: Result := Language.Translate('PARTY_TICTACTOE_HINT_FINISHED');
    else        Result := Language.Translate('PARTY_TICTACTOE_HINT_CONTINUE');
  end;
end;

function TScreenPartyTicTacToe.Draw: boolean;
var
  G: TPartyTicTacToe;
begin
  G := PartyTicTacToe;

  DrawBG;

  PrintAt(Language.Translate('PARTY_MODE'), 70, 5, 60, White, AlignLeft);
  PrintAt(Format(Language.Translate('PARTY_TICTACTOE_BOARD'), [G.BoardNumber]), 70, 60, 30, White, AlignLeft);

  DrawTeam(0, 125);
  DrawTeam(1, 675);
  DrawBoard;

  if G.Phase = tpFinished then
    PrintAt(StatusText, 400, 445, 34, Highlight, AlignCenter, 760)
  else
    PrintAt(StatusText, 400, 440, 26, White, AlignCenter, 760);

  PrintAt(DetailText, 400, 475, 20, Grey, AlignCenter, 760);

  if (G.Phase = tpResult) and G.BoardFull then
    PrintAt(Language.Translate('PARTY_TICTACTOE_BOARD_FULL'), 400, 505, 22, Highlight, AlignCenter, 760);

  PrintAt(HintText, 400, 548, 20, Grey, AlignCenter, 760);

  Result := DrawFG;
end;

end.
