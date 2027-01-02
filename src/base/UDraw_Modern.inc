{ Note lanes, notes and effects of the modern interface.
  Display only: it reads the same values as the procedures below and writes nothing
  that affects timing, pitch detection or scores. }

type
  TPopNote = record
    Track, Line, Count: integer;
  end;

var
  Heat:     array[0..UIni.IMaxPlayerCount-1] of single; // 0..1, how well it is going at the moment
  HeatTick: array[0..UIni.IMaxPlayerCount-1] of cardinal;
  LastDone: array[0..UIni.IMaxPlayerCount-1] of TPopNote;
  LineDone: array[0..UIni.IMaxPlayerCount-1] of integer;  // last line that was celebrated
  LineTick: array[0..UIni.IMaxPlayerCount-1] of cardinal;

function InkOf(PlayerIndex: integer): TInk;
var
  C: TRGB;
begin
  C := GetPlayerColor(Ini.SingColor[PlayerIndex]);
  Result := Ink(C.R, C.G, C.B);
end;

{ Note lines of one player }
procedure ModernLane(Left, Top, Right: real; PlayerIndex, LineSpacing: integer);
var
  Count: integer;
  Y: single;
  C: TInk;
begin
  if not (ScreenSing.settings.NotesVisible[PlayerIndex] or ScreenSing.Settings.InputVisible) then
    Exit;
  C := InkOf(PlayerIndex);
  PaintBegin;
  // no panel behind the notes, their shadows separate them from the video;
  // during a streak the floor glows in the player's color
  if Heat[PlayerIndex] > 0.03 then
    Shine(Left + 40, Top + 7 * LineSpacing - 4, Right - Left - 80, 8, C, 0.34 * Heat[PlayerIndex] * (0.7 + 0.3 * Stage.Beat), 34, 20);
  if (Ini.NoteLines = 1) then
    for Count := 0 to 7 do
    begin
      Y := Top + Count * LineSpacing;
      Renderer.DrawQuad(Left + 10, Y - 0.4, 0, Right - Left - 20, 0.8, 1, 1, 1, 0.16);
    end;
  PaintEnd;
end;

{ All lanes of the current screen, below avatars and scores }
procedure SingDrawLanes;
var
  I, First, Count, Rows, Row, Spacing: integer;
  L, R: real;
  Halves: boolean;
begin
  if not UseMaterials then
    Exit;
  First := 0;
  Count := PlayersPlay;
  if (Screens = 2) and (PlayersPlay in [4, 6]) then
  begin
    Count := PlayersPlay div 2;
    First := (ScreenAct - 1) * Count;
  end;
  Halves := Count > 3;
  if Halves then
    Rows := Count div 2
  else
    Rows := Count;
  Spacing := 15;
  if Rows = 3 then
    Spacing := 12;
  for I := 0 to Count - 1 do
  begin
    Row := I mod Rows;
    L := 20;
    R := 780;
    if Halves and (I < Rows) then
      R := 385
    else if Halves then
      L := 395;
    case Rows of
      1: ModernLane(L, Skin_P2_NotesB - 105, R, First + I, Spacing);
      2: ModernLane(L, Skin_P1_NotesB - 105 + Row * (Skin_P2_NotesB - Skin_P1_NotesB), R, First + I, Spacing);
    else
      ModernLane(L, 120 + Row * 125, R, First + I, Spacing);
    end;
  end;
end;

{ Note in another color than the player's, which is part of the texture }
procedure DrawInked(T: TTexture; const C: TInk);
var
  R, G, B: single;
begin
  R := T.BaseR; G := T.BaseG; B := T.BaseB;
  T.BaseR := C.R; T.BaseG := C.G; T.BaseB := C.B;
  T.ColR := 1; T.ColG := 1; T.ColB := 1;
  Renderer.DrawTexture(T);
  T.BaseR := R; T.BaseG := G; T.BaseB := B;
end;

{ Notes of the line that are not sung yet }
procedure ModernNotes(Left, Top, Right: real; PlayerIndex, LineSpacing: integer);
var
  Track, Count: integer;
  Step, X1, X2, Y, H, Now_: single;
  T: TTexture;
  Gold: boolean;
  Len: real;
begin
  if not ScreenSing.settings.NotesVisible[PlayerIndex] then
    Exit;
  Track := GetPlayerTrackIndex(PlayerIndex);
  with CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine] do
  begin
    if not HasLength(Len) then
      Exit;
    Step := (Right - Left) / Len;
    PaintBegin;

    // light line at the current position
    Now_ := Left + (LyricsState.MidBeatP[PlayerIndex] - Notes[0].StartBeat) * Step;
    if (Now_ > Left - 14) and (Now_ < Right + 14) then
    begin
      Shine(Now_ - 0.5, Top - 7 * LineSpacing, 1, 7 * LineSpacing + 12, Blend(InkOf(PlayerIndex), INK_WHITE, 0.4), 0.55, 9);
      Renderer.DrawQuad(Now_ - 0.5, Top - 7 * LineSpacing, 0, 1, 7 * LineSpacing + 12, 1, 1, 1, 0.45);
    end;

    for Count := 0 to HighNote do
      with Notes[Count] do
      begin
        if NoteType = ntFreestyle then
          Continue;
        if (NoteType = ntRap) or (NoteType = ntRapGolden) then
          T := Tex_plain_Mid_Rap[PlayerIndex + 1]
        else
          T := Tex_plain_Mid[PlayerIndex + 1];
        Gold := (NoteType = ntGolden) or (NoteType = ntRapGolden);
        H := 2 * NotesH[PlayerIndex];
        X1 := Left + (StartBeat - Notes[0].StartBeat) * Step + 0.5;
        X2 := Left + (StartBeat + Duration - Notes[0].StartBeat) * Step - 0.5;
        if X2 - X1 < NotesW[PlayerIndex] * 2 then
          X2 := X1 + NotesW[PlayerIndex] * 2;
        Y := Top - (Tone - BaseNote) * LineSpacing / 2 - NotesH[PlayerIndex];
        if Gold then
          Shine(X1, Y, X2 - X1, H, INK_GOLD, 0.30 + 0.12 * Sin(Stage.Time * 3 + X1), 13);
        T.X := X1;
        T.Y := Y;
        T.W := X2 - X1;
        T.H := H;
        T.Alpha := 1;
        T.Mat.Glow := 0;
        T.Mat.Shadow := 9;
        T.ColR := 1; T.ColG := 1; T.ColB := 1;
        if Gold then
        begin
          T.Mat.Glow := 1;
          if Ini.EffectSing = 1 then
            GoldenRec.SaveGoldenStarsRec(X1, Y, X2, Y + H);
        end;
        if Gold then
          DrawInked(T, INK_GOLD)
        else
          Renderer.DrawTexture(T);
      end;
    PaintEnd;
  end;
end;

{ Notes of the editor, the chosen one has a white rim }
procedure ModernEditNotes(Left, Top, W, LineSpacing: real; Track: integer);
var
  Count: integer;
  Step, X1, X2, Y, H: single;
  Len: real;
  T: TTexture;
  C: TInk;
begin
  with CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine] do
  begin
    if not HasLength(Len) then
      Exit;
    Step := W / Len;
    H := 2 * NotesH[0];
    PaintBegin;
    for Count := 0 to HighNote do
      with Notes[Count] do
      begin
        X1 := Left + (StartBeat - Notes[0].StartBeat) * Step + 0.5;
        X2 := Max(Left + (StartBeat + Duration - Notes[0].StartBeat) * Step - 0.5, X1 + 2 * NotesW[0]);
        Y := Top - (Tone - BaseNote) * LineSpacing / 2 - NotesH[0];
        case NoteType of
          ntFreestyle: C := Ink(0.20, 0.26, 0.32);
          ntGolden, ntRapGolden: C := INK_GOLD;
        else
          C := InkOf(Track);
        end;
        if (NoteType = ntRap) or (NoteType = ntRapGolden) then
          T := Tex_Mid_Rap[1]
        else
          T := Tex_Mid[1];
        if (Color = P1_INVERTED) then
        begin
          Shine(X1, Y, X2 - X1, H, INK_WHITE, 0.75, 14);
          Glass(X1 - 2, Y - 2.5, X2 - X1 + 4, H + 5, INK_WHITE, 1, -1);
        end;
        T.X := X1;
        T.Y := Y;
        T.W := X2 - X1;
        T.H := H;
        T.Alpha := 1;
        T.Mat.Glow := 0;
        T.Lit := 0;
        if (NoteType = ntFreestyle) then
          Glass(X1, Y, X2 - X1, H, C, 0.1, -1)
        else
          DrawInked(T, C);
        if ((NoteType = ntGolden) or (NoteType = ntRapGolden)) and (Ini.EffectSing = 1) then
          GoldenRec.SaveGoldenStarsRec(X1, Y, X2, Y + H);
      end;
    PaintEnd;
  end;
end;

{ What the players are singing right now, with glow and sparks }
procedure ModernSung(Left, Top, W: real; PlayerIndex, LineSpacing: integer);
var
  Track, N: integer;
  Step, X1, X2, Y, H, HalfH, Delta: single;
  Len: real;
  T: TTexture;
  C, Ink_: TInk;
  Active, AnyHit, Gold: boolean;
  Tick: cardinal;
  Need, Got, I: integer;
  Flash: single;
begin
  if not ScreenSing.Settings.InputVisible then
    Exit;
  Track := GetPlayerTrackIndex(PlayerIndex);
  if not CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].HasLength(Len) then
    Exit;
  Step := W / Len;
  C := InkOf(PlayerIndex);
  AnyHit := false;
  Tick := SDL_GetTicks;
  Delta := Min(0.05, (Tick - HeatTick[PlayerIndex]) / 1000);
  HeatTick[PlayerIndex] := Tick;

  Flash := 1 - (Tick - LineTick[PlayerIndex]) / 900;
  Got := 0;

  PaintBegin;
  for N := 0 to Player[PlayerIndex].HighNote do
    with Player[PlayerIndex].Note[N] do
    begin
      Active := (Start + Duration - 1 = LyricsState.CurrentBeatP[PlayerIndex]);
      Gold := (NoteType = ntGolden) or (NoteType = ntRapGolden);
      if Hit then
        HalfH := NotesH[PlayerIndex] * 1.12 // hit: slightly larger than the open note
      else
        HalfH := NotesH[PlayerIndex] * 0.55;
      H := 2 * HalfH;
      X1 := Left + (Start - CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].Notes[0].StartBeat) * Step + 0.5;
      X2 := Left + (Start + Duration - CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].Notes[0].StartBeat) * Step - 0.5;
      if Active then
        X2 := X2 - (1 - Frac(LyricsState.MidBeatP[PlayerIndex])) * Step;
      if X2 - X1 < NotesW[PlayerIndex] * 2 then
        X2 := X1 + NotesW[PlayerIndex] * 2;
      Y := Top - (Tone - CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].BaseNote) * LineSpacing / 2 - HalfH;

      if (NoteType = ntRap) or (NoteType = ntRapGolden) then
        T := Tex_Mid_Rap[PlayerIndex + 1]
      else
        T := Tex_Mid[PlayerIndex + 1];
      Ink_ := C;
      if Gold and Hit then
        Ink_ := INK_GOLD;
      if not Hit then
        Ink_ := Ink(0.40, 0.43, 0.48); // missed: gray, never in the player's color
      if Hit then
      begin
        Inc(Got, Duration);
        Shine(X1, Y, X2 - X1, H, Ink_, 0.80 + 0.20 * Stage.Beat, 20);
        // whole line hit: all notes flash
        if (Flash > 0) and (LineDone[PlayerIndex] = CurrentSong.Tracks[Track].CurrentLine) then
          Shine(X1, Y, X2 - X1, H, Blend(INK_GOLD, INK_WHITE, 0.4), Flash, 34);
      end;
      T.X := X1;
      T.Y := Y;
      T.W := X2 - X1;
      T.H := H;
      T.Alpha := 1;
      if not Hit then
        T.Alpha := 0.8;
      T.Mat.Glow := Ord(Gold and Hit);
      T.Lit := Ord(Active and Hit);
      DrawInked(T, Ink_);

      if Active and Hit then
      begin
        AnyHit := true;
        Stage.Glow(X2, Y + HalfH, Square(70), 70, Ink_.R, Ink_.G, Ink_.B, 0.75);
        PaintBegin;
        if (Ini.EffectSing = 1) and (Random < Delta * 45) then
          Stage.Spark(X2, Y + HalfH, Ink_.R, Ink_.G, Ink_.B, 1 + Ord(Gold) * 2, 1 + 0.5 * Ord(Gold));
      end;

      // note hit exactly: a ring starts
      if Perfect and (not Active) and (N = Player[PlayerIndex].HighNote) and
         ((LastDone[PlayerIndex].Line <> CurrentSong.Tracks[Track].CurrentLine) or (LastDone[PlayerIndex].Count <> N)) then
      begin
        LastDone[PlayerIndex].Line := CurrentSong.Tracks[Track].CurrentLine;
        LastDone[PlayerIndex].Count := N;
        if Ini.EffectSing = 1 then
        begin
          Stage.Ring(X2, Y + HalfH, Ink_.R, Ink_.G, Ink_.B, 34);
          Stage.Spark(X2, Y + HalfH, Ink_.R, Ink_.G, Ink_.B, 14, 1.7);
        end;
      end;
    end;
  PaintEnd;

  // whole line hit (display only, the game calculates the scores as always)
  if LineDone[PlayerIndex] > CurrentSong.Tracks[Track].CurrentLine then
    LineDone[PlayerIndex] := -1; // new song
  Need := 0;
  with CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine] do
  begin
    for I := 0 to HighNote do
      if Notes[I].NoteType <> ntFreestyle then
        Inc(Need, Notes[I].Duration);
    if (Need > 3) and (Got >= Need * 0.93) and (LineDone[PlayerIndex] <> CurrentSong.Tracks[Track].CurrentLine) then
    begin
      LineDone[PlayerIndex] := CurrentSong.Tracks[Track].CurrentLine;
      LineTick[PlayerIndex] := Tick;
      if Ini.EffectSing = 1 then
        for I := 0 to HighNote do
          if Notes[I].NoteType <> ntFreestyle then
          begin
            X1 := Left + (Notes[I].StartBeat + Notes[I].Duration / 2 - Notes[0].StartBeat) * Step;
            Y := Top - (Notes[I].Tone - BaseNote) * LineSpacing / 2;
            Stage.Spark(X1, Y, INK_GOLD.R, INK_GOLD.G, INK_GOLD.B, 9, 2.2);
            Stage.Ring(X1, Y, C.R, C.G, C.B, 40);
          end;
    end;
  end;

  if AnyHit then
    Heat[PlayerIndex] := Min(1, Heat[PlayerIndex] + Delta * 0.55)
  else
    Heat[PlayerIndex] := Max(0, Heat[PlayerIndex] - Delta * 0.35);
end;
