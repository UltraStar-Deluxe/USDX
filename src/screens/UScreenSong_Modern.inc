{ Song selection: high scores and average below the selected song.
  Reads the statistics and changes nothing. }

{ Gets the statistics of the selected song, the theme's texts stay off }
procedure TScreenSong.LoadStats;
var
  Texts: array[0..8] of integer;
  I: integer;
begin
  Texts[0] := TextScore;
  Texts[1] := TextMaxScore;
  Texts[2] := TextMediaScore;
  Texts[3] := TextMaxScore2;
  Texts[4] := TextMediaScore2;
  Texts[5] := TextScoreUser;
  Texts[6] := TextMaxScoreLocal;
  Texts[7] := TextMediaScoreLocal;
  Texts[8] := TextScoreUserLocal;
  for I := 0 to High(Texts) do
    Text[Texts[I]].Visible := false;

  StatsShown := (Ini.ShowScores > 0) and (Interaction >= 0) and (Interaction <= High(CatSongs.Song)) and
                (not CatSongs.Song[Interaction].Main) and (Mode <> smJukebox);
  if StatsShown then
  begin
    for I := 0 to High(LevelStats) do
      LevelStats[I] := DataBase.ReadSongStats(CatSongs.Song[Interaction], I, 5);
    Stats := LevelStats[EnsureRange(Player[0].Level, 0, High(LevelStats))];
  end;
  if StatsSong <> Interaction then
    StatsTick := SDL_GetTicks;
  StatsSong := Interaction;
end;

{ In party mode the difficulty of the party options applies }
function TScreenSong.LevelSwitchable: boolean;
begin
  Result := MaterialsActive and StatsShown and (Mode = smNormal) and (not MakeMedley) and
            (CatSongs.VisibleSongs > 0) and (Length(Player) > 0);
end;

{ Sets and saves the difficulty for all players, the high scores follow }
procedure TScreenSong.SetLevel(Level: integer);
var
  I: integer;
begin
  for I := 0 to High(Player) do
    Player[I].Level := Level;
  for I := 0 to High(Ini.PlayerLevel) do
    Ini.PlayerLevel[I] := Level;
  Ini.SavePlayerLevels;
  Stats := LevelStats[Level];
  StatsTick := SDL_GetTicks;
  AudioPlayback.PlaySound(SoundLib.Option);
end;

function TScreenSong.LevelAt(X, Y: integer): integer;
var
  I: integer;
begin
  Result := -1;
  if LevelSwitchable then
    for I := 0 to High(LevelHits) do
      with LevelHits[I] do
        if (X >= X_) and (X <= X_ + W) and (Y >= Y_) and (Y <= Y_ + H) then
          Exit(Level);
end;

{ Button with the difficulty, Key shows the key in front of it. Level is the target of a click. }
function TScreenSong.LevelButton(X, Y, W, H: single; Level: integer; const Caption, Info: UTF8String; Key: boolean; A: single): boolean;
var
  TX, K: single;
begin
  SetLength(LevelHits, Length(LevelHits) + 1);
  LevelHits[High(LevelHits)].X_ := X;
  LevelHits[High(LevelHits)].Y_ := Y;
  LevelHits[High(LevelHits)].W := W;
  LevelHits[High(LevelHits)].H := H;
  LevelHits[High(LevelHits)].Level := Level;
  Result := (MouseX >= X) and (MouseX <= X + W) and (MouseY >= Y) and (MouseY <= Y + H);

  Glass(X, Y, W, H, Blend(INK_GLASS, INK_ACCENT, 0.30 + 0.35 * Ord(Result)), 0.15 + 0.25 * Ord(Result), -1, A);
  TX := X + 14;
  if Key then
  begin
    K := H - 10;
    Glass(X + 8, Y + 5, Square(K) * 1.1, K, Ink(0.75, 0.8, 0.88), 0.25, 5, A);
    Write(X + 8 + Square(K) * 0.55, Y + 5 + K * 0.08, K * 0.78, 1, 'L', Ink(0.05, 0.07, 0.09), A, true);
    TX := X + 16 + Square(K) * 1.1;
  end;
  if Info = '' then
    Write((TX + X + W - 12) / 2, Y + H * 0.17, H * 0.60, 1, Caption, INK_WHITE, A, true, X + W - 12 - TX)
  else
  begin
    Write(TX, Y + H * 0.17, H * 0.60, 0, Caption, INK_WHITE, A, true, W * 0.42);
    Write(X + W - 14, Y + H * 0.19, H * 0.55, 2, Info, INK_GOLD, A, false, W * 0.5);
  end;
end;

{ Current difficulty, below it a hint at results on other levels }
procedure TScreenSong.DrawLevel(X, Y: single);
var
  I, Level: integer;
  Others: UTF8String;
begin
  SetLength(LevelHits, 0);
  if not LevelSwitchable then
    Exit;
  Level := EnsureRange(Player[0].Level, 0, High(LevelStats));
  LevelButton(X, Y, 142, 30, (Level + 1) mod Length(LevelStats), IDifficultyTranslated[Level], '', true, 1);
  if Stats.Runs = 0 then
    Exit;
  Others := '';
  for I := 0 to High(LevelStats) do
    if (I <> Level) and (LevelStats[I].Runs > 0) then
    begin
      if Others <> '' then
        Others := Others + ', ';
      Others := Others + IDifficultyTranslated[I];
    end;
  if Others <> '' then
    Write(X + 6, Y + 34, 15, 0, Format(Language.Translate('SONG_LEVEL_ALSO'), [Others]), INK_SAND, 1, false, 190);
end;

{ Nobody sang on this level yet: show where there are results }
procedure TScreenSong.DrawOtherLevels(X, Y, W: single; A: single);
var
  I, N, Level: integer;
  BW, BX: single;
begin
  Level := EnsureRange(Player[0].Level, 0, High(LevelStats));
  N := 0;
  for I := 0 to High(LevelStats) do
    if (I <> Level) and (LevelStats[I].Runs > 0) then
      Inc(N);
  if (N = 0) or not LevelSwitchable then
  begin
    Write(X + W / 2, Y - 16, 26, 1, Language.Translate('SONG_STAT_NONE'), INK_SOFT, A, false, W - 24);
    Exit;
  end;
  if W < 300 then
    Write(X + W / 2, Y - 56, 19, 1, Format(Language.Translate('SONG_LEVEL_NONE'), [IDifficultyTranslated[Level]]), INK_SOFT, A, false, W - 20)
  else
    Write(X + W / 2, Y - 47, 24, 1, Format(Language.Translate('SONG_LEVEL_NONE'), [IDifficultyTranslated[Level]]), INK_SOFT, A, false, W - 40);
  BW := Min(290, W - 24);
  BX := X + W / 2 - BW / 2;
  if W >= 2 * BW + 12 then
    BX := X + W / 2 - (N * (BW + 12) - 12) / 2;
  N := 0;
  for I := 0 to High(LevelStats) do
    if (I <> Level) and (LevelStats[I].Runs > 0) and (Length(LevelStats[I].Top) > 0) then
    begin
      if W >= 2 * BW + 12 then
        LevelButton(BX + N * (BW + 12), Y, BW, 34, I, IDifficultyTranslated[I],
          LevelStats[I].Top[0].Name + ' ' + IntToStr(LevelStats[I].Top[0].Score), false, A)
      else
        LevelButton(BX, Y - 14 + N * 40, BW, 34, I, IDifficultyTranslated[I],
          LevelStats[I].Top[0].Name + ' ' + IntToStr(LevelStats[I].Top[0].Score), false, A);
      Inc(N);
    end;
end;

{ Tile with average, number of singers and performances.
  Flat tiles (list view) show both side by side. }
procedure TScreenSong.DrawAverage(X, Y, W, H, A: single);
var
  Number, Singers, Runs: UTF8String;
  T, Bar, BarY: single;
begin
  T := Ease((SDL_GetTicks - StatsTick) / 700);
  Number := IntToStr(Round(Stats.Average * T));
  if Stats.Singers = 1 then
    Singers := Format(Language.Translate('SONG_STAT_SINGER'), [1])
  else
    Singers := Format(Language.Translate('SONG_STAT_SINGERS'), [Stats.Singers]);
  if Stats.Runs = 1 then
    Runs := Format(Language.Translate('SONG_STAT_RUN'), [1])
  else
    Runs := Format(Language.Translate('SONG_STAT_RUNS'), [Stats.Runs]);

  Glass(X, Y, W, H, Blend(INK_GLASS, INK_ACCENT, 0.10), 0, 14, 0.75 * A);
  if H < 100 then
  begin
    Write(X + W * 0.28, Y + 8, 15, 1, Language.Translate('SONG_STAT_AVERAGE'), INK_SAND, A, false, W * 0.5);
    Write(X + W * 0.28, Y + 25, 36, 1, Number, INK_WHITE, A, true, W * 0.48);
    Write(X + W * 0.75, Y + 14, 20, 1, Singers, INK_WHITE, A, true, W * 0.44);
    Write(X + W * 0.75, Y + 38, 16, 1, Runs, INK_SOFT, A, false, W * 0.44);
    BarY := Y + H - 17;
  end
  else
  begin
    Write(X + W / 2, Y + 9, 16, 1, Language.Translate('SONG_STAT_AVERAGE'), INK_SAND, A, false, W - 16);
    Write(X + W / 2, Y + H * 0.21, H * 0.31, 1, Number, INK_WHITE, A, true, W - 16);
    Write(X + W / 2, Y + H * 0.65, 20, 1, Singers, INK_WHITE, A, true, W - 16);
    Write(X + W / 2, Y + H * 0.82, 15, 1, Runs, INK_SOFT, A, false, W - 16);
    BarY := Y + H * 0.565;
  end;
  // bar from 0 to 10000 points
  Bar := W - 28;
  Glass(X + 14, BarY, Bar, 7, INK_GLASS, 0, -1, 0.9 * A);
  if Stats.Average > 0 then
    Glass(X + 14, BarY, Max(7, Bar * Min(1, Stats.Average / 10000) * T), 7, INK_ACCENT, 1, -1, A);
end;

{ Average and the best singers side by side }
procedure TScreenSong.DrawStatsWide(X, Y, W, H: single; Places: integer);
var
  I: integer;
  Step, CX, A, Pop: single;
begin
  Places := Min(Places, 5);
  A := Ease((SDL_GetTicks - StatsTick) / 260);
  if Stats.Runs = 0 then
  begin
    DrawOtherLevels(X, Y + H / 2, W, A);
    Exit;
  end;
  DrawAverage(X, Y, 158, H, A);
  Step := (W - 166) / Places;
  for I := 0 to Min(Places, Length(Stats.Top)) - 1 do
  begin
    CX := X + 166 + (I + 0.5) * Step;
    Pop := Overshoot((SDL_GetTicks - StatsTick) / 420 - I * 0.16);
    if Pop <= 0.02 then
      Continue;
    SingerFace(Stats.Top[I].Name, I, CX, Y + H * 0.33, H * 0.54 * Pop, A);
    Write(CX, Y + H * 0.665, 18, 1, Stats.Top[I].Name, INK_WHITE, A, false, Step - 8);
    if I = 0 then
      Write(CX, Y + H * 0.80, 25, 1, IntToStr(Stats.Top[I].Score), INK_GOLD, A, true, Step - 8)
    else
      Write(CX, Y + H * 0.80, 25, 1, IntToStr(Stats.Top[I].Score), INK_WHITE, A, true, Step - 8);
  end;
end;

{ the same one below the other, for the list view }
procedure TScreenSong.DrawStatsTall(X, Y, W, H: single);
var
  I: integer;
  A, RY, RH: single;
begin
  A := Ease((SDL_GetTicks - StatsTick) / 260);
  Glass(X, Y, W, H, INK_GLASS, 0, 18, 0.95);
  if Stats.Runs = 0 then
  begin
    DrawOtherLevels(X, Y + H / 2, W, A);
    Exit;
  end;
  DrawAverage(X + 8, Y + 8, W - 16, 88, A);
  RH := (H - 106) / 5;
  for I := 0 to High(Stats.Top) do
  begin
    RY := Y + 101 + I * RH;
    SingerFace(Stats.Top[I].Name, I, X + 26, RY + RH / 2, RH * 0.84, A);
    Write(X + 48, RY + RH / 2 - 10, 18, 0, Stats.Top[I].Name, INK_WHITE, A, false, W - 118);
    if I = 0 then
      Write(X + W - 14, RY + RH / 2 - 11, 20, 2, IntToStr(Stats.Top[I].Score), INK_GOLD, A, true)
    else
      Write(X + W - 14, RY + RH / 2 - 11, 20, 2, IntToStr(Stats.Top[I].Score), INK_WHITE, A, true);
  end;
end;

procedure TScreenSong.DrawStats;
var
  Places: integer;
begin
  SetLength(LevelHits, 0);
  if not StatsShown or MakeMedley or (CatSongs.VisibleSongs = 0) then
    Exit;
  // in party mode the jokers are on the right
  Places := 5;
  if Mode in [smPartyClassic, smPartyFree, smPartyTournament] then
    Places := 3;
  PaintBegin;
  case TSongMenuMode(Ini.SongMenu) of
    smRoulette:
      if Places = 5 then
      begin
        DrawLevel(36, 351);
        DrawStatsWide(36, 410, 728, 134, 5);
      end
      else
        DrawStatsWide(36, 410, 450, 134, 3);
    smChessboard:
      if Places = 5 then
      begin
        DrawLevel(634, 364);
        Glass(240, 400, 536, 150, INK_GLASS, 0, 20, 0.95);
        DrawStatsWide(250, 408, 516, 134, 5);
      end;
    smList:
      if Places = 5 then
      begin
        DrawLevel(524, 104);
        DrawStatsTall(524, 140, 252, 226);
      end;
  end;
  PaintEnd;
end;

function TScreenSong.PhonesAt(X, Y: integer): boolean;
begin
  Result := MaterialsActive and HandyAnzeige.CardAt(X, Y);
end;

{ Up leads to the QR code when there is nothing above the selected song }
function TScreenSong.PhonesAbove: boolean;
var
  I: integer;
begin
  Result := false;
  if not MaterialsActive or not HandyAnzeige.CardShown then
    Exit;
  Result := true;
  if (CatSongs.VisibleSongs = 0) or not FreeListMode then
    Exit;
  case TSongMenuMode(Ini.SongMenu) of
    smChessboard:
      Result := CatSongs.VisibleIndex(Interaction) < Theme.Song.Cover.Cols;
    smList:
      Result := CatSongs.VisibleIndex(Interaction) = 0;
  else
    // up changes the category there, the code comes before the first one
    if (Ini.TabsAtStartup = 1) and (CatSongs.CatNumShow > -2) then
      for I := 1 to Interaction - Ord(CatSongs.Song[Interaction].Main) do
        if CatSongs.Song[I].Main then
          Exit(false);
  end;
end;

{ Keys for the QR code, true = the key is done }
function TScreenSong.PhonesKey(PressedKey: cardinal): boolean;
begin
  Result := false;
  if not PhonesFocus then
  begin
    if (PressedKey = SDLK_UP) and (SDL_GetModState and (KMOD_LCTRL or KMOD_RCTRL or KMOD_LALT or KMOD_LSHIFT or KMOD_RSHIFT) = 0) and PhonesAbove then
    begin
      PhonesFocus := true;
      AudioPlayback.PlaySound(SoundLib.Option);
      Result := true;
    end;
    Exit;
  end;
  case PressedKey of
    SDLK_RETURN:
    begin
      HandyAnzeige.Umschalten;
      Exit(true); // still selected when the panel closes
    end;
    SDLK_UP:
      // without rows or categories there is nothing further up
      Result := (TSongMenuMode(Ini.SongMenu) = smRoulette) and ((Ini.TabsAtStartup = 0) or (CatSongs.CatNumShow <= -2));
    SDLK_DOWN, SDLK_ESCAPE, SDLK_BACKSPACE:
    begin
      AudioPlayback.PlaySound(SoundLib.Option);
      PhonesFocus := false;
      Result := true;
    end;
  end;
  if not Result then
    PhonesFocus := false;
end;

{ QR code in the free top right corner, no cover may touch it (see SetRouletteScroll).
  Tiles and list begin right below the title, there the caption stands beside the code. }
procedure TScreenSong.DrawPhones;
begin
  if not HandyAnzeige.CardFree then
    PhonesFocus := false;
  HandyAnzeige.DrawCard(TSongMenuMode(Ini.SongMenu) <> smRoulette, PhonesFocus);
end;
