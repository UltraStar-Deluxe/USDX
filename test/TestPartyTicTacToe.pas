program TestPartyTicTacToe;

{ Rules of the "Tic Tac Toe" party mode (src/base/UPartyTicTacToe.pas).
  Build and run from the repository root:
    fpc -Mdelphi -Fusrc/base -Fisrc -FEtest/out test/TestPartyTicTacToe.pas && test/out/TestPartyTicTacToe }

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}

uses
  SysUtils,
  UPartyTicTacToe;

var
  Failures: integer = 0;
  Checks: integer = 0;

procedure Check(Condition: boolean; const Msg: string);
begin
  Inc(Checks);
  if not Condition then
  begin
    Inc(Failures);
    WriteLn('FAIL: ', Msg);
  end;
end;

{ plays one duel: chooses Cell and gives the win to Team (-1 = tie) }
procedure Duel(G: TPartyTicTacToe; Cell, Team: integer);
begin
  Check(G.ChooseCell(Cell), 'cell ' + IntToStr(Cell) + ' can be chosen');
  G.FinishDuel(Team, 5000, 5000);
  if G.Phase = tpResult then
    G.ContinueGame;
end;

procedure TestLines;
var
  G: TPartyTicTacToe;
  Size: integer;
begin
  G := TPartyTicTacToe.Create;
  for Size := TTT_MinSize to TTT_MaxSize do
  begin
    G.StartGame(Size, 0);
    Check(G.LineCount = Size * 2 + 2, 'line count for size ' + IntToStr(Size));
    Check(G.LineCell(G.LineCount - 1, 0) = Size - 1, 'anti-diagonal starts top right');
  end;
  G.Free;
end;

procedure TestRowWinEndsGame;
var
  G: TPartyTicTacToe;
begin
  G := TPartyTicTacToe.Create;
  G.StartGame(3, 0);
  Check(G.Active, 'game is active');
  Check(G.Turn = 0, 'first team chooses');
  Duel(G, 0, 0);
  Check(G.Turn = 1, 'turn alternates');
  Check(G.Board[0] = 0, 'winner takes the cell');
  Duel(G, 4, 1);
  Duel(G, 1, 0);
  Check(G.Phase = tpChoosing, 'game goes on without a line');
  Duel(G, 8, 1);
  Duel(G, 2, 0);
  Check(G.Phase = tpFinished, 'a full row ends the game');
  Check(G.Winner = 0, 'team 1 wins');
  Check(G.WinLine = 0, 'first row is the winning line');
  Check(not G.ChooseCell(3), 'no cell can be chosen after the end');
  G.Free;
end;

procedure TestDiagonalAndTeamTwo;
var
  G: TPartyTicTacToe;
begin
  G := TPartyTicTacToe.Create;
  G.StartGame(3, 1);
  Duel(G, 2, 1);
  Duel(G, 4, 1);
  Duel(G, 6, 1);
  Check(G.Phase = tpFinished, 'anti-diagonal ends the game');
  Check(G.Winner = 1, 'team 2 wins');
  G.Free;
end;

procedure TestTieAndCancel;
var
  G: TPartyTicTacToe;
begin
  G := TPartyTicTacToe.Create;
  G.StartGame(3, 0);

  Check(G.ChooseCell(4), 'choose center');
  G.FinishDuel(TTT_NoTeam, 6000, 6000);
  Check(G.LastResult = drTie, 'no winner is a tie');
  Check(G.IsFree(4), 'tie leaves the cell free');
  Check(G.Turn = 1, 'turn passes after a tie');
  Check((G.LastScore[0] = 6000) and (G.LastScore[1] = 6000), 'scores are kept');
  G.ContinueGame;

  Check(G.ChooseCell(4), 'choose center again');
  G.FinishDuel(1, 9000, 3000);
  Check(G.Board[4] = 1, 'the ranked winner takes the cell even with fewer points');
  Check(G.LastWinner = 1, 'last winner is reported');
  G.ContinueGame;

  Check(G.ChooseCell(0), 'choose a corner');
  G.CancelDuel;
  Check(G.Phase = tpChoosing, 'leaving the song screen cancels the duel');
  G.FinishDuel(0, 1, 0);
  Check(G.IsFree(0), 'a result without a chosen cell is ignored');
  Check(G.Cell = TTT_NoCell, 'no cell in play after cancel');
  G.Free;
end;

procedure TestTakenCellAndCursor;
var
  G: TPartyTicTacToe;
begin
  G := TPartyTicTacToe.Create;
  G.StartGame(3, 0);
  Check(G.Cursor = 4, 'cursor starts at the center');
  G.MoveCursor(-1, -1);
  Check(G.Cursor = 0, 'cursor moves up-left');
  G.MoveCursor(-1, 0);
  Check(G.Cursor = 2, 'cursor wraps around horizontally');
  G.MoveCursor(0, -1);
  Check(G.Cursor = 8, 'cursor wraps around vertically');

  Duel(G, 0, 0);
  Check(not G.ChooseCell(0), 'taken cell cannot be chosen');
  Check(not G.ChooseCell(9), 'cell outside the board cannot be chosen');
  Check(G.CellName(0) = 'A1', 'cell name A1');
  Check(G.CellName(5) = 'C2', 'cell name C2');
  G.Free;
end;

procedure TestFullBoardStartsNewBoard;
var
  G: TPartyTicTacToe;
begin
  G := TPartyTicTacToe.Create;
  G.StartGame(3, 0);
  { X O X
    X O O
    O X X  -> no line }
  Duel(G, 0, 0); Duel(G, 1, 1); Duel(G, 2, 0);
  Duel(G, 3, 0); Duel(G, 4, 1); Duel(G, 5, 1);
  Duel(G, 6, 1); Duel(G, 7, 0);
  Check(G.ChooseCell(8), 'last cell');
  G.FinishDuel(0, 8000, 1000);
  Check(G.Phase = tpResult, 'full board without line is not the end');
  Check(G.BoardFull, 'board full is reported');
  G.ContinueGame;
  Check(G.FreeCount = 9, 'new board is empty');
  Check(G.BoardNumber = 2, 'board number increases');
  Check(G.Phase = tpChoosing, 'play goes on');
  G.Free;
end;

begin
  TestLines;
  TestRowWinEndsGame;
  TestDiagonalAndTeamTwo;
  TestTieAndCancel;
  TestTakenCellAndCursor;
  TestFullBoardStartsNewBoard;

  WriteLn(Checks, ' checks, ', Failures, ' failures');
  if Failures > 0 then
    Halt(1);
end.
