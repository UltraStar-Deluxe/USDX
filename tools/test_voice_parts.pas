program TestVoiceParts;
{$MODE Delphi}
uses SysUtils, UVoiceParts;
var N, Columns, Rows, Voice, LeftCount, RightCount: integer;
    Assigned, Fitted: TVoiceScreenMasks;
    Counts: array[0..3] of integer;
    Screen: integer;
procedure Check(Condition: boolean);
begin
  if not Condition then Halt(1);
end;
begin
  Check(TryParseVoiceMarker('P1', Voice) and (Voice = 1));
  Check(TryParseVoiceMarker('P 24', Voice) and (Voice = 24));
  Check(TryParseVoiceMarker('P10', Voice) and (Voice = 10));
  Check(not TryParseVoiceMarker('P0', Voice));
  Check(not TryParseVoiceMarker('P-1', Voice));
  Check(not TryParseVoiceMarker('P1 text', Voice));
  Check(not TryParseVoiceMarker('P', Voice));
  Check(not TryParseVoiceMarker('P99999999999999999999', Voice));
  for N := 1 to 24 do
  begin
    GetVoiceGrid(N, Columns, Rows);
    Check((Columns > 0) and (Rows > 0) and (2 * Columns * Rows >= N));
    if N <= 4 then Check(Columns = 1);
  end;
  GetVoiceGrid(8, Columns, Rows);
  Check((Columns = 2) and (Rows = 2));
  GetVoiceGrid(12, Columns, Rows);
  Check((Columns = 3) and (Rows = 2));
  GetVoiceGrid(18, Columns, Rows);
  Check((Columns = 3) and (Rows = 3));
  SetLength(Assigned, SupportedSongVoices);
  Assigned[23] := 1;
  Fitted := FitVoiceScreens(Assigned, 1);
  LeftCount := 0;
  for N := 0 to High(Fitted) do
    if Fitted[N] = 1 then Inc(LeftCount);
  Check((LeftCount = 12) and (Fitted[23] = 1));

  Assigned[23] := 2;
  Assigned[0] := 1;
  Fitted := FitVoiceScreens(Assigned, 2);
  LeftCount := 0;
  RightCount := 0;
  for N := 0 to High(Fitted) do
    case Fitted[N] of
      1: Inc(LeftCount);
      2: Inc(RightCount);
    end;
  Check((LeftCount = 12) and (RightCount = 12) and
    (Fitted[0] = 1) and (Fitted[23] = 2));

  Assigned[0] := 3;
  Fitted := FitVoiceScreens(Assigned, 2);
  Check(Fitted[0] = 3);
  FillChar(Counts, SizeOf(Counts), 0);
  for N := 0 to High(Assigned) do Assigned[N] := 0;
  Assigned[23] := 8;
  Fitted := FitVoiceScreens(Assigned, 4);
  Check(Fitted[23] = 8);
  for N := 0 to High(Fitted) do
    for Screen := 0 to 3 do
      if Fitted[N] = 1 shl Screen then Inc(Counts[Screen]);
  for Screen := 0 to 3 do Check(Counts[Screen] = 6);
  WriteLn('Voice marker and layout tests passed');
end.
