{ Appearance with the modern themes. One bar per setting: the name on the left, the value on the right.
  The kind of control shows at a glance what can be chosen:
    switch    on and off
    segments  a few values, the chosen one is white with a line below
    list      many values, arrows and a line that shows the position in the list
    volume    bar that is filled up to the value
    field     small line of the editor }

const
  MODERN_MIN_H = 28; // lower ones are drawn over by their screens, like the color sliders of the jukebox
  INK_DARK: TInk = (R: 0.06; G: 0.08; B: 0.11);
  INK_ON:   TInk = (R: 0.20; G: 0.78; B: 0.42);

function TSelectSlide.ModernKind: TSelectSlideKind;
var
  I, N: integer;
  Need: single;
begin
  N := Length(TextOptT);
  if not MaterialsActive then
    Exit(skClassic);
  if Field and not ClickSelectsPosition then
    Exit(skField);
  if (N = 0) then
    Exit(skClassic);
  if ClickSelectsPosition then
    Exit(skVolume);
  if (TextureSBG.H < MODERN_MIN_H) then
    Exit(skClassic);
  if (N = 2) and ((TextOptT[0] = ITabsTranslated[0]) or (TextOptT[0] = ITabs[0])) and
                 ((TextOptT[1] = ITabsTranslated[1]) or (TextOptT[1] = ITabs[1])) then
    Exit(skSwitch);
  if (N >= 2) and (N <= 7) and not Window then
  begin
    Need := 0;
    for I := 0 to N - 1 do
      Need := Need + SegmentWidth(I);
    if (Need <= TextureSBG.W - 8) then
      Exit(skSegments);
  end;
  Result := skList;
end;

// least width of a field
function TSelectSlide.SegmentWidth(I: integer): single;
begin
  Result := Max(WriteWidth(ModernSize, TextOptT[I], true) + 20, 34);
end;

{ Position of a field. All have the same width if the longest value allows that,
  otherwise the space that is left over is shared equally. }
procedure TSelectSlide.SegmentArea(I: integer; out FX, FW: single);
var
  J, N: integer;
  Sum, Widest, Space: single;
begin
  N := Length(TextOptT);
  Space := TextureSBG.W - 8;
  Sum := 0;
  Widest := 0;
  for J := 0 to N - 1 do
  begin
    Sum := Sum + SegmentWidth(J);
    Widest := Max(Widest, SegmentWidth(J));
  end;
  FX := TextureSBG.X + 4;
  if (Widest * N <= Space) then
  begin
    FW := Space / N;
    FX := FX + I * FW;
    Exit;
  end;
  for J := 0 to I - 1 do
    FX := FX + SegmentWidth(J) + (Space - Sum) / N;
  FW := SegmentWidth(I) + (Space - Sum) / N;
end;

function TSelectSlide.ModernSize: single;
begin
  Result := Min(Text.Size, TextureSBG.H * 0.72);
end;

{ Bar filled up to the value. The name stands in the bar if the screen puts it there, otherwise beside it. }
procedure TSelectSlide.DrawVolume;
var
  Part, S, TY, R, A: single;
  C: TInk;
begin
  if (TextureSBG.W <= 0) then
    Exit;
  A := TextureSBG.Alpha;
  Part := 0;
  if (Length(TextOptT) > 1) then
    Part := EnsureRange(SelectOptInt / High(TextOptT), 0, 1);
  S := Min(Text.Size, TextureSBG.H * 0.86);
  TY := TextureSBG.Y + (TextureSBG.H - S) / 2;
  R := Min(8, TextureSBG.H / 2);
  C := Ink(0.25, 0.36, 0.44);
  if SelectBool then
    C := INK_ACCENT;
  PaintBegin;
  Glass(TextureSBG.X, TextureSBG.Y, TextureSBG.W, TextureSBG.H, INK_DARK, 0, R, 0.9 * A);
  if (Part > 0) then
    Glass(TextureSBG.X, TextureSBG.Y, Max(TextureSBG.W * Part, 2 * R), TextureSBG.H, C, 0.4 * Ord(SelectBool), R, A);
  Write(TextureSBG.X + TextureSBG.W - 10, TY, S, 2, TextOptT[EnsureRange(SelectOptInt, 0, High(TextOptT))], INK_WHITE, A, true);
  if (Text.X >= TextureSBG.X) then
    Write(TextureSBG.X + 14, TY, S, 0, Text.Text, INK_WHITE, A, SelectBool)
  else
    Text.Draw;
  PaintEnd;
end;

{ The texts are drawn where the editor puts them, it finds the cursor by their position }
procedure TSelectSlide.DrawField;
var
  I: integer;
  Mid, Half: single;
begin
  PaintBegin;
  if SelectBool then
    Shine(TextureSBG.X, TextureSBG.Y, TextureSBG.W, TextureSBG.H, INK_ACCENT, 0.5, 8, 5);
  Glass(TextureSBG.X, TextureSBG.Y, TextureSBG.W, TextureSBG.H, Blend(INK_DARK, INK_ACCENT, Ord(SelectBool)), 0.5 * Ord(SelectBool), 5, 0.9);
  if showArrows and (Length(TextOptT) > 1) then
  begin
    Mid := TextureSBG.Y + TextureSBG.H / 2;
    Half := Tex_SelectS_ArrowL.W / 2;
    Symbol('Select_ArrowLeft', TextureSBG.X + Half, Mid, TextureSBG.H * 0.55, INK_WHITE, 0.2 + 0.8 * Ord(SelectOptInt > 0));
    Symbol('Select_ArrowRight', TextureSBG.X + TextureSBG.W - Half, Mid, TextureSBG.H * 0.55, INK_WHITE, 0.2 + 0.8 * Ord(SelectOptInt < High(TextOptT)));
  end;
  PaintEnd;
  Text.Draw;
  for I := 0 to High(TextOpt) do
    TextOpt[I].Draw;
end;

procedure TSelectSlide.DrawModern(Kind: TSelectSlideKind);
var
  I, N, Sel: integer;
  X1, Y1, W1, H1, X0, A, S, TY, K, P, FW: single;
  Focus: single;
  C: TInk;

  procedure Arrow(const Name: string; CX: single; Possible: boolean);
  begin
    Symbol(Name, CX, Y1 + H1 / 2, H1 * 0.62, INK_WHITE, A * (0.16 + 0.84 * Ord(Possible)));
  end;

begin
  case Kind of
    skVolume: begin DrawVolume; Exit; end;
    skField:  begin DrawField; Exit; end;
  end;

  N := Length(TextOptT);
  Sel := EnsureRange(SelectOptInt, 0, N - 1);
  Focus := Ord(SelectBool);
  A := Texture.Alpha;
  X1 := TextureSBG.X;
  Y1 := TextureSBG.Y;
  W1 := TextureSBG.W;
  H1 := TextureSBG.H;
  X0 := X1;
  if (Text.Text <> '') then
    X0 := Texture.X;
  S := ModernSize;
  TY := Y1 + (H1 - S) / 2 - S * 0.02;

  PaintBegin;
  // the whole bar lights up when the setting is selected, like every button
  if SelectBool then
    Shine(X0, Y1, X1 + W1 - X0, H1, INK_ACCENT, 0.5 * A, 12, 10);
  Glass(X0, Y1, X1 + W1 - X0, H1, Blend(INK_GLASS, INK_ACCENT, Focus), 0.55 * Focus, 10, A);
  if (Text.Text <> '') then
    Write(X0 + 16, TY, S, 0, Text.Text, Blend(INK_SOFT, INK_WHITE, Focus), A, SelectBool, X1 - X0 - 24);

  case Kind of
    skSwitch:
      begin
        K := H1 * 0.60;
        FW := Square(K) * 1.9;
        P := Y1 + (H1 - K) / 2;
        C := Ink(0.20, 0.24, 0.29);
        if (Sel = 1) then
          C := INK_ON;
        // the track needs a rim on the orange bar
        Glass(X1 + 10, P, FW, K, C, 0.25 * Sel, -1, A);
        Glass(X1 + 10 + 2 + Sel * (FW - Square(K)), P + 2, Square(K) - 4 * Square(1), K - 4, Blend(Ink(0.55, 0.60, 0.66), INK_WHITE, Sel), 0.6 + 0.4 * Sel, -1, A);
        Write(X1 + 10 + FW + 12, TY, S, 0, TextOptT[Sel], Blend(Blend(INK_SOFT, INK_WHITE, Focus), INK_WHITE, Sel), A, Sel = 1);
      end;

    skSegments:
      begin
        // no pane in the pane: the chosen value is bright and carries a line, the others step back
        for I := 0 to N - 1 do
        begin
          SegmentArea(I, P, FW);
          if (I = Sel) then
          begin
            Write(P + FW / 2, TY - 1.5, S, 1, TextOptT[I], INK_WHITE, A, true, FW - 8);
            K := Min(FW - 12, WriteWidth(S, TextOptT[I], true) + 8);
            Glass(P + (FW - K) / 2, Y1 + H1 - 6.6, K, 2.6, Blend(INK_GOLD, INK_WHITE, Focus), 1, -1, A);
          end
          else
            Write(P + FW / 2, TY - 1.5, S, 1, TextOptT[I], Blend(INK_SOFT, INK_WHITE, Focus), A * 0.7, false, FW - 8);
        end;
      end;

    skList:
      begin
        if (N > 1) then
        begin
          Arrow('Select_ArrowLeft', X1 + 18, Sel > 0);
          Arrow('Select_ArrowRight', X1 + W1 - 18, Sel < N - 1);
        end;
        // one line: screens may change the text, for example while it is edited
        if (Length(TextOpt) = 1) and (N = 1) then
          Write(X1 + W1 / 2, TY - 2.5 * Ord((N > 2) and not Window), S * 0.94, 1, TextOpt[0].Text, INK_WHITE, A, true, W1 - 70)
        else
          Write(X1 + W1 / 2, TY - 2.5 * Ord((N > 2) and not Window), S * 0.94, 1, TextOptT[Sel], INK_WHITE, A, true, W1 - 70);
        if (N > 2) and not Window then
        begin
          K := W1 - 76;
          Renderer.DrawQuad(X1 + 38, Y1 + H1 - 6.2, 0, K, 1, 1, 1, 1, 0.16 * A);
          P := K / N;
          Renderer.DrawQuad(X1 + 38 + (K - Max(P, 10)) * Sel / (N - 1), Y1 + H1 - 6.8, 0, Max(P, 10), 2.2, 1, 0.74 + 0.26 * Focus, 0.22 + 0.78 * Focus, A);
        end;
      end;
  end;
  PaintEnd;
end;

// field of the segments at X
function TSelectSlide.SegmentAt(X: single): integer;
var
  I: integer;
  FX, FW: single;
begin
  Result := High(TextOptT);
  for I := High(TextOptT) downto 0 do
  begin
    SegmentArea(I, FX, FW);
    if (X < FX + FW) then
      Result := I;
  end;
end;

function TSelectSlide.StepsTo(X: single): integer;
begin
  Result := 0;
  if (X >= TextureSBG.X) and (ModernKind = skSegments) then
    Result := Abs(SegmentAt(X) - SelectOptInt);
end;

{ A click on a switch turns it, on a field of the segments TMenu.ParseMouse repeats the step until it is reached }
function TSelectSlide.ClickModern(Kind: TSelectSlideKind; X: single): TMouseClickAction;
var
  Hit: integer;
begin
  Result := maReturn;
  if (X < TextureSBG.X) then
    Exit;
  case Kind of
    skSwitch:
      if (SelectOptInt = 0) then
        Result := maRight
      else
        Result := maLeft;
    skSegments:
      begin
        Hit := SegmentAt(X);
        if (Hit > SelectOptInt) then
          Result := maRight
        else if (Hit < SelectOptInt) then
          Result := maLeft;
      end;
    skList:
      if (X < TextureSBG.X + 60) then
        Result := maLeft
      else if (X > TextureSBG.X + TextureSBG.W - 60) then
        Result := maRight;
  end;
end;
