{ Winner ceremony: columns grow with the score, then the light moves to the winner.
  It shows the final scores and calculates nothing. }

const
  T_RISE   = 0.7;   // start and duration of the rise in seconds
  D_RISE   = 4.2;
  T_WINNER = 5.7;   // light on the winner
  T_DONE   = 7.4;

function TScreenScore.Place(Index: integer): integer;
var
  I: integer;
begin
  Result := 1;
  for I := 0 to PlayersPlay - 1 do
    if Player[I].ScoreTotalInt > Player[Index].ScoreTotalInt then
      Inc(Result);
end;

function RatingName(Score: integer): string;
begin
  case Score of
    0..2009:    Result := 'SING_SCORE_TONE_DEAF';
    2010..4009: Result := 'SING_SCORE_AMATEUR';
    4010..5009: Result := 'SING_SCORE_WANNABE';
    5010..6009: Result := 'SING_SCORE_HOPEFUL';
    6010..7509: Result := 'SING_SCORE_RISING_STAR';
    7510..8509: Result := 'SING_SCORE_LEAD_SINGER';
    8510..9009: Result := 'SING_SCORE_SUPERSTAR';
  else
    Result := 'SING_SCORE_ULTRASTAR';
  end;
  Result := Language.Translate(Result);
end;

function TScreenScore.DrawModern: boolean;
const
  WIDTHS: array[1..6] of integer = (190, 176, 160, 140, 118, 104);
  BASE   = 468;
  HIGH_  = 226;
  SOCKEL = 54;   // space for the score, the face is always above it
var
  Order: array[0..UIni.IMaxPlayerCount-1] of integer;
  I, J, K, N, P, Winners, Best, Shown, W: integer;
  T, X, Y, H, H1, H2, H3, Rise, D, Win, L, A, Pop, S1, S2, S3: single;
  C: TRGB;
  Tint, Medal: TInk;
  Names, S: UTF8String;
  Now_: cardinal;
begin
  Result := true;
  Now_ := SDL_GetTicks;
  if not ShowFinish then
    CeremonyTick := Now_;
  if (BarTime = 0) and (Now_ - CeremonyTick < Round(T_WINNER * 1000)) then
    CeremonyTick := Now_ - Round(T_WINNER * 1000);   // Enter skips the counting
  T := (Now_ - CeremonyTick) / 1000;
  FinishScreenDraw := T > T_DONE - 0.8;

  N := Min(PlayersPlay, 6);
  Best := 0;
  for I := 0 to N - 1 do
    Best := Max(Best, Player[I].ScoreTotalInt);
  Winners := 0;
  Names := '';
  for I := 0 to N - 1 do
    if Player[I].ScoreTotalInt = Best then
    begin
      Inc(Winners);
      Names := Player[I].Name;
    end;

  // from three players on the best one is in the center, the next ones beside
  for I := 0 to N - 1 do
    Order[I] := I;
  if N > 2 then
  begin
    for I := 0 to N - 2 do
      for J := I + 1 to N - 1 do
        if Player[Order[J]].ScoreTotalInt > Player[Order[I]].ScoreTotalInt then
        begin
          K := Order[I]; Order[I] := Order[J]; Order[J] := K;
        end;
  end;

  Stage.TakeColors(Stage.SongCover);
  if ScreenAct = 1 then
    Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Stage.Draw(0.35);
  Win := Ease((T - T_WINNER) / 0.9);
  PaintBegin;
  // the hall lights go down before the winner is known
  A := 0.34 * Ease((T - T_WINNER + 1.0) / 0.8) * (1 - 0.45 * Win);
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0, 0.01, 0.02, 0.18 + A);
  // confetti and fireworks behind faces, names and scores
  Stage.DrawSparks(true);
  PaintBegin;
  Renderer.CaptureBackdrop;

  W := WIDTHS[EnsureRange(N, 1, 6)];
  Rise := EnsureRange((T - T_RISE) / D_RISE, 0, 1);

  for I := 0 to N - 1 do
  begin
    P := Order[I];
    if N > 2 then // 0 center, 1 left, 2 right, 3 far left ...
    begin
      K := (I + 1) div 2;
      if I mod 2 = 1 then
        K := -K;
      X := 400 + K * (W + 14);
      if N mod 2 = 0 then
        X := X + (W + 14) / 2;
    end
    else
      X := 400 + (I - (N - 1) / 2) * (W + 70);
    CeremonyX[P] := X;
    X := X - W / 2;
    C := GetPlayerColor(Ini.SingColor[P]);
    Tint := Ink(C.R, C.G, C.B);
    L := 0;
    if (Player[P].ScoreTotalInt = Best) and (Best > 0) then
      L := Win;

    // notes, line bonus and golden notes fill up one after the other
    S1 := Player[P].ScoreInt * Ease(Rise / 0.55);
    S2 := Player[P].ScoreLineInt * Ease((Rise - 0.52) / 0.24);
    S3 := Player[P].ScoreGoldenInt * Ease((Rise - 0.74) / 0.26);
    if Rise >= 1 then
    begin
      S1 := Player[P].ScoreInt; S2 := Player[P].ScoreLineInt; S3 := Player[P].ScoreGoldenInt;
    end;
    Shown := Round(S1 + S2 + S3);
    if Rise >= 1 then
      Shown := Player[P].ScoreTotalInt;
    H1 := S1 / 10000 * (HIGH_ - SOCKEL);
    H2 := S2 / 10000 * (HIGH_ - SOCKEL);
    H3 := S3 / 10000 * (HIGH_ - SOCKEL);
    H := SOCKEL + H1 + H2 + H3;
    Y := BASE - H;

    if L > 0 then // light cone from above
    begin
      Shine(CeremonyX[P] - 26, -30, 52, Y + 10, INK_GOLD, 0.40 * L, 60, 26);
      Stage.Glow(CeremonyX[P], Y - 50, 330, 400, INK_GOLD.R, INK_GOLD.G, INK_GOLD.B, (0.42 + 0.15 * Stage.Beat) * L);
      PaintBegin;
    end;

    // glass tube and filling
    Glass(X, BASE - HIGH_ - 6, W, HIGH_ + 12, INK_GLASS, 0, 18, 0.62);
    A := 1 - 0.35 * Win * (1 - L);
    Glass(X + 5, Y, W - 10, H, Tint, 0.45 + 0.55 * L, 13, A);
    if H2 > 3 then
      Glass(X + 5, Y + H3, W - 10, H2, Blend(Tint, INK_WHITE, 0.38), 0.8, 5, 0.9 * A);
    if H3 > 3 then
      Glass(X + 5, Y, W - 10, H3, INK_GOLD, 1, 5, 0.95 * A);

    // score
    D := 34;
    if W < 130 then
      D := 27;
    Pop := 1 + 0.35 * Sin(Pi * EnsureRange((Rise - 1) * 0 + (T - T_RISE - D_RISE) / 0.35, 0, 1));
    Write(CeremonyX[P], BASE - 44 - D * (Pop - 1) / 2, D * Pop, 1, Format('%.5d', [Shown]), INK_WHITE, 1, true, W - 14);

    // the face rides on the column
    D := Min(96, W / Square(1) * 0.50) * (1 + 0.24 * L);
    Y := Y - D * 0.60 - 6 - 5 * Abs(Sin(T * 3.2)) * L;
    CeremonyY[P] := Y;
    Face(AvatarPlayerTextures[P + 1], CeremonyX[P], Y, D, Blend(Tint, INK_GOLD, L), Max(0.3, L), 1);
    if L > 0 then
    begin
      Pop := Overshoot((T - T_WINNER - 0.15) / 0.6);
      Symbol('SymbolKrone', CeremonyX[P], Y - D * 0.62 - 90 * (1 - Pop), 46, INK_GOLD, Min(1, L * 2));
    end
    else if (N > 1) and (Win > 0) then
    begin
      case Place(P) of
        2: Medal := INK_SILVER;
        3: Medal := INK_BRONZE;
      else
        Medal := INK_SOFT;
      end;
      Glass(CeremonyX[P] + Square(D) * 0.28, Y + D * 0.18, Square(31), 31, Medal, 0.7, -1, Win);
      Write(CeremonyX[P] + Square(D) * 0.28 + Square(31) / 2, Y + D * 0.18 + 5, 20, 1, IntToStr(Place(P)), Ink(0.05, 0.07, 0.1), Win, true);
    end;

    // card with name, rating and details
    Glass(X - 8, BASE + 12, W + 16, 78, Blend(INK_GLASS, Tint, 0.18), 0, 16);
    Write(CeremonyX[P], BASE + 17, 25, 1, Player[P].Name, INK_WHITE, 1, true, W);
    A := Ease((Rise - 0.98) * 50);
    Write(CeremonyX[P], BASE + 43, 17, 1, RatingName(Player[P].ScoreTotalInt), Blend(Tint, INK_WHITE, 0.55), A, false, W);
    S := Format('%d + %d + %d', [Player[P].ScoreInt, Player[P].ScoreLineInt, Player[P].ScoreGoldenInt]);
    Write(CeremonyX[P], BASE + 65, 14, 1, S, INK_SOFT, A, false, W);
  end;

  // title, later the name of the winner
  if (Length(Text) > 0) then
    S := Text[TextArtist].Text + UTF8Encode(WideString(' ' + WideChar($2013) + ' ')) + Text[TextTitle].Text
  else
    S := '';
  Write(400, 8, 18, 1, S, INK_SOFT, 1, false, 700);
  if Win > 0 then
  begin
    if N = 1 then
      S := Format(Language.Translate('SCORE_NEW_DONE'), [Names])
    else if Winners > 1 then
      S := Language.Translate('SCORE_NEW_DRAW')
    else
      S := Format(Language.Translate('SCORE_NEW_WINNER'), [Names]);
    Pop := 0.55 + 0.45 * Overshoot((T - T_WINNER) / 0.55);
    D := 58 * Pop;
    Shine(400 - 150, 54, 300, 20, INK_GOLD, 0.30 * Win, 44);
    Write(400, 64 - D / 2, D, 1, S, INK_SAND, Win, true, 640);
  end;
  PaintEnd;

  // sparks while counting, then confetti and fireworks
  if (Rise > 0) and (Rise < 1) and (Random < TimeSkip * 40) then
    for I := 0 to N - 1 do
    begin
      C := GetPlayerColor(Ini.SingColor[I]);
      Stage.Spark(CeremonyX[I] + (Random - 0.5) * (W - 20), CeremonyY[I] + 50, C.R, C.G, C.B, 1, 0.8);
    end;
  if (Win > 0) and (Best > 0) and not CeremonyBurst then
  begin
    CeremonyBurst := true;
    for K := 0 to 1 do
      Stage.Confetti(20 + 760 * K, 480, (1 - 2 * K) * 1.0, 85);
    for I := 0 to N - 1 do
      if Player[I].ScoreTotalInt = Best then
      begin
        Stage.Ring(CeremonyX[I], CeremonyY[I], 1, 0.8, 0.35, 190);
        Stage.Spark(CeremonyX[I], CeremonyY[I], 1, 0.75, 0.3, 90, 4);
      end;
  end;
  if (T > T_WINNER + 0.8) and (T < T_WINNER + 40) and (Best > 0) then
  begin
    if Random < TimeSkip * 14 then
      Stage.ConfettiRain;
    if Random < TimeSkip * 0.9 then
      Stage.Firework(90 + Random * 620, 70 + Random * 130);
  end;

  // additional buttons (send score, medley rounds) as before
  Statics[StaticNavigate].Draw;
  Text[TextNavigate].Draw;
  for I := 0 to High(Button) do
    Button[I].Draw;
end;
