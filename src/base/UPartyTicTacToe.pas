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

unit UPartyTicTacToe;

{ Game state of the "Tic Tac Toe" party mode.

  Two teams fight for the cells of a board. The team whose turn it is
  chooses a free cell, one singer of each team sings a duel and the winner
  of the duel takes the cell. Each duel is a round of the classic party
  (random song, jokers and a random party mode, see UParty), so the winner
  is whoever the mode ranks first. A tie leaves the cell free. The game
  ends as soon as a team completes a row, a column or a diagonal. A full
  board without a line is cleared and play goes on.

  This unit has no dependencies on graphics or other game units, so the
  rules can be tested on their own. }

interface

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

{$I switches.inc}

const
  TTT_MinSize     = 3;
  TTT_MaxSize     = 5;
  TTT_DefaultSize = 3;
  TTT_MaxCells    = TTT_MaxSize * TTT_MaxSize;
  TTT_MaxLines    = TTT_MaxSize * 2 + 2;
  TTT_NoTeam      = -1;
  TTT_NoCell      = -1;

type
  TTicTacToePhase = (
    tpChoosing,  //< the team in turn chooses a cell
    tpSinging,   //< a cell was chosen, the duel is being sung
    tpResult,    //< showing the result of the last duel
    tpFinished   //< a team completed a line
  );

  TTicTacToeDuelResult = (drNone, drWon, drTie);

  TPartyTicTacToe = class
  private
    FLines: array [0..TTT_MaxLines - 1, 0..TTT_MaxSize - 1] of integer;
    FLineCount: integer;
    procedure BuildLines;
    procedure ClearBoard;
  public
    Active: boolean;  //< a tic tac toe party game is being played
    Size: integer;
    Board: array [0..TTT_MaxCells - 1] of integer; //< TTT_NoTeam or team index (0 = X, 1 = O)
    Phase: TTicTacToePhase;
    Turn: integer;    //< team that chooses the next cell
    Cursor: integer;  //< cell highlighted while choosing
    Cell: integer;    //< cell played in the current duel

    BoardNumber: integer;   //< starts at 1, increased when a full board is cleared
    Winner: integer;        //< team that completed a line
    WinLine: integer;       //< index of the completed line

    LastResult: TTicTacToeDuelResult;
    LastWinner: integer;
    LastCell: integer;
    LastScore: array [0..1] of integer;
    BoardFull: boolean;     //< last duel filled the board without a line

    constructor Create;
    procedure Clear;
    procedure StartGame(BoardSize, FirstTeam: integer);

    function CellCount: integer;
    function IsFree(Index: integer): boolean;
    function FreeCount: integer;
    function LineCount: integer;
    function LineCell(Line, Pos: integer): integer;
    function FindWinner(out Line: integer): integer;
    function CellName(Index: integer): string;

    procedure MoveCursor(DX, DY: integer);
    function ChooseCell(Index: integer): boolean;
    procedure CancelDuel;
    procedure FinishDuel(DuelWinner, Score1, Score2: integer);
    procedure ContinueGame;
  end;

var
  PartyTicTacToe: TPartyTicTacToe;

implementation

uses
  SysUtils;

constructor TPartyTicTacToe.Create;
begin
  inherited;
  Clear;
end;

procedure TPartyTicTacToe.Clear;
begin
  Size := TTT_DefaultSize;
  Turn := 0;
  BoardNumber := 1;
  Winner := TTT_NoTeam;
  WinLine := -1;
  LastResult := drNone;
  LastWinner := TTT_NoTeam;
  LastCell := TTT_NoCell;
  LastScore[0] := 0;
  LastScore[1] := 0;
  BoardFull := false;
  BuildLines;
  ClearBoard;
  Phase := tpChoosing;
end;

procedure TPartyTicTacToe.StartGame(BoardSize, FirstTeam: integer);
begin
  Clear;

  if BoardSize < TTT_MinSize then
    BoardSize := TTT_MinSize;
  if BoardSize > TTT_MaxSize then
    BoardSize := TTT_MaxSize;
  Size := BoardSize;
  Active := true;

  Turn := FirstTeam mod 2;

  BuildLines;
  ClearBoard;
end;

procedure TPartyTicTacToe.BuildLines;
var
  I, J: integer;
begin
  FLineCount := 0;

  for I := 0 to Size - 1 do // rows
  begin
    for J := 0 to Size - 1 do
      FLines[FLineCount, J] := I * Size + J;
    Inc(FLineCount);
  end;

  for I := 0 to Size - 1 do // columns
  begin
    for J := 0 to Size - 1 do
      FLines[FLineCount, J] := J * Size + I;
    Inc(FLineCount);
  end;

  for J := 0 to Size - 1 do // diagonals
  begin
    FLines[FLineCount, J] := J * Size + J;
    FLines[FLineCount + 1, J] := J * Size + (Size - 1 - J);
  end;
  Inc(FLineCount, 2);
end;

procedure TPartyTicTacToe.ClearBoard;
var
  I: integer;
begin
  for I := 0 to High(Board) do
    Board[I] := TTT_NoTeam;
  Cell := TTT_NoCell;
  Cursor := (Size div 2) * Size + (Size div 2);
end;

function TPartyTicTacToe.CellCount: integer;
begin
  Result := Size * Size;
end;

function TPartyTicTacToe.IsFree(Index: integer): boolean;
begin
  Result := (Index >= 0) and (Index < CellCount) and (Board[Index] = TTT_NoTeam);
end;

function TPartyTicTacToe.FreeCount: integer;
var
  I: integer;
begin
  Result := 0;
  for I := 0 to CellCount - 1 do
    if Board[I] = TTT_NoTeam then
      Inc(Result);
end;

function TPartyTicTacToe.LineCount: integer;
begin
  Result := FLineCount;
end;

function TPartyTicTacToe.LineCell(Line, Pos: integer): integer;
begin
  Result := FLines[Line, Pos];
end;

function TPartyTicTacToe.FindWinner(out Line: integer): integer;
var
  I, J, Owner: integer;
  Complete: boolean;
begin
  Result := TTT_NoTeam;
  Line := -1;

  for I := 0 to FLineCount - 1 do
  begin
    Owner := Board[FLines[I, 0]];
    if Owner = TTT_NoTeam then
      Continue;

    Complete := true;
    for J := 1 to Size - 1 do
      if Board[FLines[I, J]] <> Owner then
      begin
        Complete := false;
        Break;
      end;

    if Complete then
    begin
      Result := Owner;
      Line := I;
      Exit;
    end;
  end;
end;

function TPartyTicTacToe.CellName(Index: integer): string;
begin
  // columns A, B, C...; rows 1, 2, 3...
  Result := Chr(Ord('A') + Index mod Size) + IntToStr(Index div Size + 1);
end;

procedure TPartyTicTacToe.MoveCursor(DX, DY: integer);
var
  X, Y: integer;
begin
  X := (Cursor mod Size + DX + Size) mod Size;
  Y := (Cursor div Size + DY + Size) mod Size;
  Cursor := Y * Size + X;
end;

function TPartyTicTacToe.ChooseCell(Index: integer): boolean;
begin
  Result := (Phase = tpChoosing) and IsFree(Index);
  if Result then
  begin
    Cursor := Index;
    Cell := Index;
    Phase := tpSinging;
  end;
end;

procedure TPartyTicTacToe.CancelDuel;
begin
  if Phase = tpSinging then
  begin
    Cell := TTT_NoCell;
    Phase := tpChoosing;
  end;
end;

{ DuelWinner: team ranked first by the party mode, TTT_NoTeam for a tie }
procedure TPartyTicTacToe.FinishDuel(DuelWinner, Score1, Score2: integer);
begin
  if (Phase <> tpSinging) or (Cell = TTT_NoCell) then
    Exit;

  LastCell := Cell;
  LastScore[0] := Score1;
  LastScore[1] := Score2;
  LastWinner := TTT_NoTeam;
  BoardFull := false;
  Cell := TTT_NoCell;

  if (DuelWinner = 0) or (DuelWinner = 1) then
  begin
    LastResult := drWon;
    LastWinner := DuelWinner;
    Board[LastCell] := LastWinner;
  end
  else
    LastResult := drTie;

  Turn := 1 - Turn;

  Winner := FindWinner(WinLine);
  if Winner <> TTT_NoTeam then
  begin
    Phase := tpFinished;
    Exit;
  end;

  BoardFull := (FreeCount = 0);
  Phase := tpResult;
end;

procedure TPartyTicTacToe.ContinueGame;
begin
  if Phase <> tpResult then
    Exit;

  if BoardFull then
  begin
    ClearBoard;
    Inc(BoardNumber);
    BoardFull := false;
  end;

  Phase := tpChoosing;
end;

initialization
  PartyTicTacToe := TPartyTicTacToe.Create;

finalization
  FreeAndNil(PartyTicTacToe);

end.
