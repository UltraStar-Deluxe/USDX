{ High scores after singing: podium for the first three, the other places below or
  beside it. Shows what ReadScore returned. }

const
  STEP_ORDER: array[0..2] of integer = (0, -1, 1);          // place 1 center, 2 left, 3 right
  STEP_H:     array[0..2] of integer = (108, 84, 66);       // height of the steps
  STEP_FACE:  array[0..2] of integer = (118, 92, 92);

{ Was this sung just now? }
function TScreenHighScores.IsNew(Index: integer): boolean;
var
  I: integer;
begin
  Result := false;
  with CurrentSong.Score[VisibleDifficulty, Index] do
    for I := 0 to PlayersPlay - 1 do
      if (Player[I].Name = Name) and (Player[I].ScoreTotalInt = Score) and
         (Player[I].Level = VisibleDifficulty) then
        Exit(true);
end;

procedure TScreenHighScores.NewTag(CX, Y, A: single);
var
  W: single;
  S: UTF8String;
begin
  S := Language.Translate('SING_HIGH_SCORES_NEW');
  W := WriteWidth(14, S, true) + 18;
  Shine(CX - W / 2, Y, W, 19, INK_ACCENT, (0.4 + 0.3 * Sin(SDL_GetTicks / 260)) * A, 12);
  Glass(CX - W / 2, Y, W, 19, INK_ACCENT, 1, -1, A);
  Write(CX, Y + 1, 14, 1, S, INK_WHITE, A, true);
end;

{ Name including the voice in duets }
function TScreenHighScores.EntryName(Index: integer): UTF8String;
var
  Track: integer;
begin
  Result := CurrentSong.Score[VisibleDifficulty, Index].Name;
  Track := TrackNumber(CurrentSong.Score[VisibleDifficulty, Index].TrackMask);
  if CurrentSong.IsDuet and (Track > 0) then
    Result := Result + ' (P' + IntToStr(Track) + ')';
end;

{ Podium: CX center, Base bottom edge, K scale }
procedure TScreenHighScores.DrawPodium(CX, Base, K: single; Count: integer);
var
  I: integer;
  T, X, W, H, D, Y, A, Pop: single;
  C: TInk;
begin
  T := (SDL_GetTicks - ShowTick) / 1000;
  W := 176 * K;
  // from back to front: place 3 first, the winner last
  for I := Min(Count, 3) - 1 downto 0 do
  begin
    A := Ease((T - (2 - I) * 0.28) / 0.45);
    if A <= 0.01 then
      Continue;
    case I of
      0: C := INK_GOLD;
      1: C := INK_SILVER;
    else
      C := INK_BRONZE;
    end;
    X := CX + STEP_ORDER[I] * (W + 8);
    H := STEP_H[I] * K * A;
    D := STEP_FACE[I] * K;
    Pop := Overshoot((T - (2 - I) * 0.28 - 0.25) / 0.5);

    // step with score and date
    if I = 0 then
      Shine(X - W / 2, Base - H, W, H, C, 0.32 + 0.12 * Stage.Beat, 34, 14);
    Glass(X - W / 2, Base - H, W, H, Blend(INK_GLASS, C, 0.42), 0.30 + 0.25 * Ord(I = 0), 14, A);
    Write(X, Base - H + 7 * K, (30 + 8 * Ord(I = 0)) * K, 1, IntToStr(CurrentSong.Score[VisibleDifficulty, I].Score), INK_WHITE, A, true, W - 14);
    Write(X, Base - 22 * K, 15 * K, 1, CurrentSong.Score[VisibleDifficulty, I].Date, INK_SOFT, A, false, W - 14);

    // name and face above it
    Write(X, Base - STEP_H[I] * K - 32 * K, 25 * K, 1, EntryName(I), INK_WHITE, A, true, W - 4);
    if Pop <= 0.02 then
      Continue;
    Y := Base - STEP_H[I] * K - 38 * K - D * 0.58;
    SingerFace(CurrentSong.Score[VisibleDifficulty, I].Name, I, X, Y, D * Pop, A);
    if I = 0 then
      Symbol('SymbolKrone', X, Y - D * 0.60 - 10 * K - 60 * (1 - Pop), 42 * K, INK_GOLD, A);
    if IsNew(I) then
      NewTag(X - Square(D) * 0.50, Y - D * 0.46, A);
  end;
end;

{ Places from 4 on in one or two columns }
procedure TScreenHighScores.DrawRows(X, Y, W, RowH: single; Columns, Count: integer);
var
  I, N: integer;
  RX, RY, CW, H, A, S: single;
begin
  CW := (W - (Columns - 1) * 12) / Columns;
  H := RowH - Min(6, RowH * 0.14);
  S := Min(23, H * 0.56);
  for I := 3 to Count - 1 do
  begin
    N := I - 3;
    A := Ease((SDL_GetTicks - ShowTick) / 350 - 2.4 - N * 0.18);
    if A <= 0.01 then
      Continue;
    RX := X + (N mod Columns) * (CW + 12) + (1 - A) * 40;
    RY := Y + (N div Columns) * RowH;
    if IsNew(I) then
      Shine(RX, RY, CW, H, INK_ACCENT, 0.45 * A, 16);
    Glass(RX, RY, CW, H, Blend(INK_GLASS, INK_ACCENT, 0.35 * Ord(IsNew(I))), 0, Min(14, H / 2), A);
    Write(RX + 22, RY + H / 2 - S * 0.56, S, 1, IntToStr(I + 1), INK_SAND, A, true);
    SingerFace(CurrentSong.Score[VisibleDifficulty, I].Name, -1, RX + 40 + Square(H) * 0.42, RY + H / 2, H * 0.80, A);
    Write(RX + 48 + Square(H) * 0.84, RY + H / 2 - S * 0.56, S, 0, EntryName(I), INK_WHITE, A, false, CW - 215 - Square(H) * 0.84);
    Write(RX + CW - 88, RY + H / 2 - S * 0.56, S, 2, IntToStr(CurrentSong.Score[VisibleDifficulty, I].Score), INK_WHITE, A, true);
    Write(RX + CW - 12, RY + H / 2 - S * 0.36, Max(12, S * 0.64), 2, CurrentSong.Score[VisibleDifficulty, I].Date, INK_SOFT, A, false, 66);
  end;
end;

function TScreenHighScores.DrawModern: boolean;
var
  I, Count: integer;
  A, RowH: single;
  S: UTF8String;
begin
  Result := true;
  Stage.TakeColors(Stage.SongCover);
  if ScreenAct = 1 then
    Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Stage.Draw(0.45);
  PaintBegin;
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0, 0.01, 0.02, 0.22);
  Stage.DrawSparks(true);
  PaintBegin;
  Renderer.CaptureBackdrop;

  Count := Min(EntryCount, Length(CurrentSong.Score[VisibleDifficulty]));
  A := Ease((SDL_GetTicks - ShowTick) / 400);

  // header: cover, title, difficulty and average on the right
  if (Stage.SongCover <> nil) and not Stage.SongCover.IsEmpty then
    Picture(Stage.SongCover, 24, 16, Square(76), 76, INK_WHITE, 12, 1);
  Write(98, 14, 40, 0, Text[TextTitle].Text, INK_WHITE, 1, true, 420);
  Write(98, 54, 25, 0, CurrentSong.Title, INK_WHITE, 1, false, 420);
  Write(98, 78, 18, 0, CurrentSong.Artist, INK_SAND, 1, false, 420);
  Glass(566, 18, 210, 40, INK_GLASS, 0, -1);
  Symbol('Select_ArrowLeft', 586, 38, 20, INK_SAND);
  Symbol('Select_ArrowRight', 756, 38, 20, INK_SAND);
  Write(671, 26, 22, 1, IDifficultyTranslated[VisibleDifficulty], INK_WHITE, 1, true, 130);
  if (Stats.Runs > 0) and not CurrentSong.IsDuet then
  begin
    if Stats.Singers = 1 then
      S := Format(Language.Translate('SONG_STAT_SINGER'), [1])
    else
      S := Format(Language.Translate('SONG_STAT_SINGERS'), [Stats.Singers]);
    Write(671, 66, 18, 1, Language.Translate('SONG_STAT_AVERAGE') + ' ' + IntToStr(Stats.Average) + ', ' + S, INK_SOFT, A, false, 240);
  end;

  if Count = 0 then
    Write(400, 300, 34, 1, Language.Translate('SONG_STAT_NONE'), INK_SOFT, A, false, 600)
  else if Count <= 5 then
  begin
    // few places: podium over the whole width, four and five below it
    if Count > 3 then
    begin
      DrawPodium(400, 470, 1.12, Count);
      DrawRows(40, 484, 720, 58, 2, Count);
    end
    else
      DrawPodium(400, 520, 1.22, Count);
  end
  else
  begin
    // many places: podium on the left, list on the right
    RowH := Min(52, 440 / (Count - 3));
    DrawPodium(222, 490, 0.74, Count);
    DrawRows(434, 108, 342, RowH, 1, Count);
  end;
  PaintEnd;

  if (Count > 0) and not Burst and (SDL_GetTicks - ShowTick > 1100) then
  begin
    Burst := true;
    if IsNew(0) then // new record
      for I := 0 to 1 do
        Stage.Confetti(20 + 760 * I, 480, 1 - 2 * I, 80);
  end;

  // footer as in the other views
  for I := 0 to High(Statics) do
    if Statics[I].Texture.Y > 545 then
      Statics[I].Draw;
  Text[TextWhereAmI].Draw;
  Text[TextContinue].Draw;
  Text[TextNavigate].Draw;
end;
