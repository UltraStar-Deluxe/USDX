{ Help window of the modern themes: volumes and help on glass, keys as key caps.
  Lines and texts come from TScreenPopupHelp.ShowPopup, here only their look changes. }

const
  HELP_LEFT  = 14;
  HELP_WIDTH = 772;

procedure TScreenPopupHelp.DrawModern;
var
  Y, H: single;
begin
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0.01, 0.02, 0.04, 0.72);

  PaintBegin;
  Glass(HELP_LEFT, 10, HELP_WIDTH, 88, INK_GLASS, 0, 14);
  Glass(HELP_LEFT, Rect.Top - 12, HELP_WIDTH, Rect.Bottom - Rect.Top + 20, INK_GLASS, 0, 14);
  PaintEnd;

  SelectsS[VolumeAudioSelectId].Draw;
  SelectsS[VolumeVocalsSelectId].Draw;
  SelectsS[VolumeSfxSelectId].Draw;
  SelectsS[VolumePreviewSelectId].Draw;

  Renderer.SetScissorRect(round((Rect.left-1)*(ScreenWPerScreen)/RenderW+(ScreenWPerScreen)*(ScreenAct-1)),
    round((RenderH-Rect.bottom-1)*ScreenH/RenderH),
    round((Rect.right-Rect.left+2)*(ScreenWPerScreen)/RenderW),
    round((Rect.bottom-Rect.top+2)*ScreenH/RenderH));
  Renderer.ScissorTest := true;
  DrawTable;
  Renderer.ScissorTest := false;

  if (step < 1) then
  begin
    H := (Rect.Bottom - Rect.Top) * barH;
    Y := Rect.Top + (Rect.Bottom - Rect.Top - H) * Help.GetScrollPos;
    PaintBegin;
    Glass(Rect.Right + 5, Rect.Top, 5, Rect.Bottom - Rect.Top, Ink(0.06, 0.08, 0.11), 0, -1, 0.8);
    Glass(Rect.Right + 5, Y, 5, H, Ink(0.55, 0.62, 0.68), 0.5, -1);
    PaintEnd;
  end;
end;

// a row with keys has a divider between the keys and their description
function TScreenPopupHelp.DividerOf(Line: integer): integer;
var
  I: integer;
begin
  Result := 0;
  with TextsGFX[Line] do
    for I := 0 to High(Lines) do
      if (Lines[I].fX = Lines[I].tX) and (Lines[I].fX > Rect.Left) and (Lines[I].fX < Rect.Right) then
        Exit(Lines[I].fX);
end;

{ Only the horizontal lines remain, and of the two at the title only one }
procedure TScreenPopupHelp.DrawLineModern(Line, Index, Y: integer);
begin
  with TextsGFX[Line].Lines[Index] do
    if (fY = tY) and (Line >= 2) and not ((Line = 3) and (Length(TextsGFX[Line].Texts) = 0)) then
      Renderer.DrawQuad(fX, fY - Y, 0, tX - fX, 0.8, 1, 1, 1, 0.14);
end;

{ Title white, headings sand, keys as caps: "[Ctrl]+[S]" }
procedure TScreenPopupHelp.DrawTextModern(Line, Index, Y: integer);
const
  KEY_SIZE = 15;
var
  T: TText;
  X, W, TY: single;
  S: UTF8String;
  P: integer;
begin
  T := TextsGFX[Line].Texts[Index];
  S := T.text;
  TY := T.Y - Y;
  PaintBegin;
  if (T.Size > 30) then
    Write(T.X, TY, T.Size, 0, S, INK_WHITE, 1, true, Rect.Right - Rect.Left - 10)
  else if (T.Size > 20) then
    Write(T.X, TY, T.Size, 0, S, INK_SAND, 1, true)
  else if (DividerOf(Line) = 0) or (T.X > DividerOf(Line)) then
    Write(T.X, TY, T.Size - 1, 0, S, INK_WHITE, 0.92)
  else
  begin
    X := T.X;
    while (S <> '') do
    begin
      P := 0;
      if (S[1] = '[') then
        P := Pos(']', Copy(S, 3, Length(S)));
      if (P > 0) then
      begin
        // P + 2 is the closing bracket, the key itself may be one
        W := Max(WriteWidth(KEY_SIZE, Copy(S, 2, P), true) + 14, 24);
        Glass(X, TY - 0.5, W, 18, Ink(0.24, 0.30, 0.36), 0.35, 5);
        Write(X + W / 2, TY + 0.5, KEY_SIZE, 1, Copy(S, 2, P), INK_WHITE, 1, true);
        X := X + W + 3;
        Delete(S, 1, P + 2);
      end
      else
      begin
        // what stands between the keys
        P := Pos('[', Copy(S, 2, Length(S)));
        if (P = 0) then
          P := Length(S);
        Write(X, TY, T.Size - 2, 0, Copy(S, 1, P), INK_SOFT);
        X := X + WriteWidth(T.Size - 2, Copy(S, 1, P)) + 3;
        Delete(S, 1, P);
      end;
    end;
  end;
  PaintEnd;
end;
