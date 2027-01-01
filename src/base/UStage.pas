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

{ Light show: stage behind the menus and while singing, light above videos, sparks and
  glow at the notes.

  This unit only reads. For every frame it gets the spectrum of the current music and
  the beats, but it changes neither playback nor recording, timing or scores. }

unit UStage;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  URenderer;

type
  TSpark = record
    X, Y, VX, VY: single;
    Born, Life:   single;
    Size:         single;
    R, G, B:      single;
    Ring:         boolean;
    Paper:        boolean;        // confetti: rotates and floats
    Spin:         single;
  end;

  TStage = class
    private
      State:      TStageState;
      Cover:      TTexture;       // only valid for the current frame
      Keep:       boolean;        // do not reset the light colors
      LastTick:   cardinal;
      LastMusic:  cardinal;
      Slow:       single;         // smoothed frame time in milliseconds
      SlowSince:  cardinal;
      BassLong:   single;
      Peak:       single;
      Sparks:     array of TSpark;
      SparksDone: boolean;
      SparkCount: integer;
      SparkTick:  cardinal;
      Soft:       TTexture;       // soft light dot
      RingTex:    TTexture;       // light ring
      PaperTex:   TTexture;
      CometTex:   TTexture;
      CoverTex:   TTexture;
      CoverName:  UTF8String;
      Mood:       TMoodColors;

      procedure Update;
      procedure Listen(Delta: single);
      procedure MakeTextures;
    public
      constructor Create;
      destructor Destroy; override;

      // stage in full size. Calm 0 = show while singing, 1 = calm in the menus
      procedure Draw(Calm: single);
      // light at the edges if there is a video or picture already
      procedure DrawLight;

      // light colors from a cover, only valid for the current frame
      procedure TakeColors(Tex: TTexture);
      procedure KeepColors;
      // cover of the current song, nil if it has none
      function SongCover: TTexture;

      procedure Spark(X, Y, R, G, B: single; Count: integer; Force: single = 1);
      procedure Ring(X, Y, R, G, B, Size: single);
      procedure Confetti(X, Y, Aim: single; Count: integer);
      procedure ConfettiRain;
      procedure Firework(X, Y: single);
      procedure Glow(X, Y, W, H, R, G, B, A: single);
      { thin golden frame that sparkles like the golden notes, Radius < 0 = round }
      procedure GoldFrame(X, Y, W, H, Radius, A: single);
      { Light trail: head at X, the trail fades to the left }
      procedure Comet(X, Y, Len, H, R, G, B, A: single);
      { Draws the particles. A view can do this itself with Behind = true before it draws
        its texts; then it is skipped at the end of the frame. }
      procedure DrawSparks(Behind: boolean = false);
      procedure Clear;
      // confetti and fireworks while a winner is shown
      procedure Celebrate(Delta: single);

      function Beat: single;
      function Time: single;
  end;

function Stage: TStage;
procedure FreeStage;

implementation

uses
  sdl2,
  Math,
  SysUtils,
  UGraphic,
  UMaterial,
  UMusic,
  UPath,
  USong,
  USongs,
  UNote,
  ULog;

const
  MAX_SPARKS = 900;

var
  TheStage: TStage = nil;

function Stage: TStage;
begin
  if TheStage = nil then
    TheStage := TStage.Create;
  Result := TheStage;
end;

procedure FreeStage;
begin
  FreeAndNil(TheStage);
end;

constructor TStage.Create;
begin
  inherited;
  State.Scale := 1;
  if Renderer.SoftwareRendering then
    State.Scale := 0.4;
  Peak := 0.05;
  Slow := 16;
  SetLength(Sparks, MAX_SPARKS);
end;

destructor TStage.Destroy;
begin
  Soft.Free;
  RingTex.Free;
  PaperTex.Free;
  CometTex.Free;
  CoverTex.Free;
  inherited;
end;

function TStage.Beat: single;
begin
  Result := State.Beat;
end;

function TStage.Time: single;
begin
  Result := State.Time;
end;

procedure TStage.MakeTextures;
const
  N = 64;
var
  Data: array of byte;
  X, Y, I: integer;
  D, A, B: single;

  function Make(IsRing: boolean): TTexture;
  var
    X, Y: integer;
  begin
    for Y := 0 to N - 1 do
      for X := 0 to N - 1 do
      begin
        D := Sqrt(Sqr((X + 0.5) / N * 2 - 1) + Sqr((Y + 0.5) / N * 2 - 1));
        if IsRing then
          A := Exp(-Sqr((D - 0.82) / 0.07))
        else
          A := Sqr(Max(0, 1 - D)) * 0.55 + 0.75 * Exp(-Sqr(D / 0.13));
        B := EnsureRange(A, 0, 1);
        I := (Y * N + X) * 4;
        Data[I] := 255;
        Data[I + 1] := 255;
        Data[I + 2] := 255;
        Data[I + 3] := Round(255 * B);
      end;
    Result := Renderer.CreateTexture(PChar(@Data[0]), PATH_NONE, N, N, TEXTURE_TYPE_TRANSPARENT, true);
  end;

begin
  SetLength(Data, N * N * 4);
  Soft := Make(false);
  RingTex := Make(true);
  for I := 0 to N * N * 4 - 1 do
    Data[I] := 255;
  PaperTex := Renderer.CreateTexture(PChar(@Data[0]), PATH_NONE, 8, 8, TEXTURE_TYPE_TRANSPARENT, false);
  // trail: thinner and weaker to the left, round at the front
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
    begin
      A := (X + 0.5) / N;
      D := (Y + 0.5) / N * 2 - 1;
      B := Power(A, 1.7) * Exp(-Sqr(D / (0.14 + 0.36 * A))) * Min(1, (1 - A) * 5) * EnsureRange((1 - Abs(D)) * 4, 0, 1);
      Data[(Y * N + X) * 4 + 3] := Round(255 * EnsureRange(B, 0, 1));
    end;
  CometTex := Renderer.CreateTexture(PChar(@Data[0]), PATH_NONE, N, N, TEXTURE_TYPE_TRANSPARENT, true);
end;

procedure TStage.Confetti(X, Y, Aim: single; Count: integer);
const
  COLORS: array[0..5, 0..2] of single = ((1, 0.74, 0.22), (1, 0.32, 0.20), (0.20, 0.72, 0.95), (0.98, 0.95, 0.88), (0.30, 0.85, 0.55), (0.96, 0.42, 0.66));
var
  I, C: integer;
begin
  for I := 1 to Count do
  begin
    if SparkCount >= MAX_SPARKS then
      Exit;
    C := Random(6);
    FillChar(Sparks[SparkCount], SizeOf(TSpark), 0);
    Sparks[SparkCount].X := X + (Random - 0.5) * 20;
    Sparks[SparkCount].Y := Y;
    Sparks[SparkCount].VX := Aim * (90 + Random * 420);
    Sparks[SparkCount].VY := -(190 + Random * 420) * Abs(Aim);
    Sparks[SparkCount].Born := State.Time;
    Sparks[SparkCount].Life := 4 + Random * 3;
    Sparks[SparkCount].Size := 3.5 + Random * 4;
    Sparks[SparkCount].R := COLORS[C, 0];
    Sparks[SparkCount].G := COLORS[C, 1];
    Sparks[SparkCount].B := COLORS[C, 2];
    Sparks[SparkCount].Paper := true;
    Sparks[SparkCount].Spin := 3 + Random * 9;
    Inc(SparkCount);
  end;
end;

procedure TStage.ConfettiRain;
var
  N: integer;
begin
  N := SparkCount;
  Confetti(Random * 800, -10, 0.0001, 1);
  if SparkCount > N then
  begin
    Sparks[N].VX := (Random - 0.5) * 40;
    Sparks[N].VY := 40 + Random * 40;
    Sparks[N].Life := 8;
  end;
end;

procedure TStage.Firework(X, Y: single);
var
  C: integer;
begin
  C := Random(4);
  Ring(X, Y, LightColors[C, 0], LightColors[C, 1], LightColors[C, 2], 70);
  Spark(X, Y, LightColors[C, 0], LightColors[C, 1], LightColors[C, 2], 46, 2.4);
end;

{ Spectrum and bass of the current music }
procedure TStage.Listen(Delta: single);
const
  EDGE: array[0..16] of integer = (1, 2, 3, 4, 5, 7, 9, 12, 16, 21, 28, 37, 49, 65, 86, 113, 150);
var
  Data: TFFTData;
  I, J: integer;
  V, Bass, Sum, Fall: single;
begin
  FillChar(Data, SizeOf(Data), 0);
  if (AudioPlayback <> nil) and (not AudioPlayback.Finished) then
  begin
    try
      AudioPlayback.GetFFTData(Data);
    except
      FillChar(Data, SizeOf(Data), 0);
    end;
  end;
  Fall := Exp(-Delta * 5);
  Sum := 0;
  for I := 0 to 15 do
  begin
    V := 0;
    for J := EDGE[I] to EDGE[I + 1] - 1 do
      if not (IsNan(Data[J]) or IsInfinite(Data[J])) then
        V := Max(V, Data[J]);
    V := V * (1 + I * 0.45);
    Sum := Sum + V / 16;
    V := Min(1, V / Peak * 0.9);
    State.Bands[I] := Max(V, State.Bands[I] * Fall);
  end;
  Peak := Max(0.03, Max(Peak * Exp(-Delta * 0.15), Sum * 2.2));
  State.Level := State.Level + (Min(1, Sum / Peak * 1.8) - State.Level) * Min(1, Delta * 6);

  Bass := (State.Bands[0] + State.Bands[1] + State.Bands[2]) / 3;
  BassLong := BassLong + (Bass - BassLong) * Min(1, Delta * 1.6);
  V := EnsureRange((Bass - BassLong) * 2.6, 0, 1);
  State.Beat := Max(V, State.Beat * Exp(-Delta * 4.5));
end;

procedure TStage.Update;
var
  Now: cardinal;
  Delta: single;
begin
  Now := SDL_GetTicks;
  if (Now = LastTick) then
    Exit;
  Delta := (Now - LastTick) / 1000;
  if (LastTick = 0) or (Delta > 0.5) then
    Delta := 0.016;
  LastTick := Now;
  // the time restarts after an hour to keep the shaders precise
  State.Time := State.Time + Delta;
  if State.Time > 3600 then
    State.Time := State.Time - 3600;

  if Now - LastMusic >= 15 then
  begin
    Listen(Min(0.1, (Now - LastMusic) / 1000));
    LastMusic := Now;
  end;

  // if the graphics card is too slow, the stage gets coarser first
  Slow := Slow + (Delta * 1000 - Slow) * 0.03;
  if (Slow < 24) then
    SlowSince := Now
  else if (Now - SlowSince > 2500) and (State.Scale > 0.34) then
  begin
    State.Scale := Max(0.33, State.Scale * 0.7);
    SlowSince := Now;
    Slow := 16;
    Log.LogInfo('Resolution of the stage reduced to ' + IntToStr(Round(State.Scale * 100)) + ' %', 'TStage.Update');
  end;

  Move(LightColors, Mood, SizeOf(Mood));
  if Assigned(Cover) or not Keep then
    Renderer.UpdateMood(Cover, Mood, 1 - Exp(-Delta * 2.4));
  Cover := nil;
  Keep := false;
end;

procedure TStage.TakeColors(Tex: TTexture);
begin
  Cover := Tex;
end;

function TStage.SongCover: TTexture;
var
  Name: UTF8String;
  F: IPath;
begin
  Result := nil;
  if CurrentSong = nil then
    Exit;
  F := PATH_NONE;
  if (CurrentSong.Cover <> nil) and CurrentSong.Cover.IsSet then
    F := CurrentSong.Path.Append(CurrentSong.Cover);
  Name := F.ToUTF8;
  if Name <> CoverName then
  begin
    CoverName := Name;
    FreeAndNil(CoverTex);
    if (Name <> '') and F.IsFile then
      CoverTex := Renderer.LoadTexture(F);
  end;
  if (CoverTex <> nil) and not CoverTex.IsEmpty then
    Result := CoverTex;
end;

procedure TStage.KeepColors;
begin
  Keep := true;
end;

procedure TStage.Draw(Calm: single);
begin
  Update;
  State.Calm := Calm;
  Renderer.DrawStage(State);
end;

procedure TStage.DrawLight;
begin
  Update;
  State.Calm := 0;
  Renderer.DrawStageLight(State);
end;

procedure TStage.Spark(X, Y, R, G, B: single; Count: integer; Force: single);
var
  I: integer;
  W, S: single;
begin
  for I := 1 to Count do
  begin
    if SparkCount >= MAX_SPARKS then
      Exit;
    W := Random * 2 * Pi;
    S := (18 + Random * 62) * Force;
    Sparks[SparkCount].X := X;
    Sparks[SparkCount].Y := Y;
    Sparks[SparkCount].VX := Cos(W) * S - 14 * Force;
    Sparks[SparkCount].VY := Sin(W) * S - 22 * Force;
    Sparks[SparkCount].Born := State.Time;
    Sparks[SparkCount].Life := 0.35 + Random * 0.65;
    Sparks[SparkCount].Size := 2.5 + Random * 5;
    Sparks[SparkCount].R := R + (1 - R) * 0.35;
    Sparks[SparkCount].G := G + (1 - G) * 0.35;
    Sparks[SparkCount].B := B + (1 - B) * 0.35;
    Sparks[SparkCount].Ring := false;
    Sparks[SparkCount].Paper := false;
    Inc(SparkCount);
  end;
end;

procedure TStage.Ring(X, Y, R, G, B, Size: single);
begin
  if SparkCount >= MAX_SPARKS then
    Exit;
  FillChar(Sparks[SparkCount], SizeOf(TSpark), 0);
  Sparks[SparkCount].X := X;
  Sparks[SparkCount].Y := Y;
  Sparks[SparkCount].Born := State.Time;
  Sparks[SparkCount].Life := 0.7;
  Sparks[SparkCount].Size := Size;
  Sparks[SparkCount].R := R;
  Sparks[SparkCount].G := G;
  Sparks[SparkCount].B := B;
  Sparks[SparkCount].Ring := true;
  Inc(SparkCount);
end;

procedure TStage.Glow(X, Y, W, H, R, G, B, A: single);
begin
  if not Renderer.SupportsMaterials then
    Exit;
  if Soft = nil then
    MakeTextures;
  Soft.X := X - W / 2;
  Soft.Y := Y - H / 2;
  Soft.W := W;
  Soft.H := H;
  Soft.ColR := R;
  Soft.ColG := G;
  Soft.ColB := B;
  Soft.Alpha := A;
  Renderer.DepthTest := false;
  Renderer.SetAdditive(true);
  Renderer.DrawTexture(Soft);
  Renderer.SetAdditive(false);
  Renderer.DepthTest := true;
end;

procedure TStage.GoldFrame(X, Y, W, H, Radius, A: single);
const
  DOT  = 2.2;  // distance of the light dots that form the line
  STAR = 15;   // average distance of the sparkling stars
var
  List: TParticleList;
  Q, PW, L, S, T, SX, SY, Size, Run: single;
  I, Dots, Stars: integer;

  { Point on the outline, S runs clockwise from the top left }
  procedure Point(S: single);
  var
    Corner: single;
    Side: integer;
    Len, Ang: single;
  begin
    Corner := Radius * Pi / 2;
    Side := 0;
    repeat
      if Odd(Side) then
        Len := H - 2 * Radius
      else
        Len := PW - 2 * Radius;
      if S <= Len then
      begin
        case Side of
          0: begin SX := Radius + S; SY := 0; end;
          1: begin SX := PW; SY := Radius + S; end;
          2: begin SX := PW - Radius - S; SY := H; end;
        else
          SX := 0;
          SY := H - Radius - S;
        end;
        Exit;
      end;
      S := S - Len;
      if (S <= Corner) or (Side = 3) then
      begin
        Ang := (Side - 1) * Pi / 2 + Min(S, Corner) / Max(0.01, Radius);
        if Side in [0, 1] then SX := PW - Radius else SX := Radius;
        if Side in [1, 2] then SY := H - Radius else SY := Radius;
        SX := SX + Cos(Ang) * Radius;
        SY := SY + Sin(Ang) * Radius;
        Exit;
      end;
      S := S - Corner;
      Inc(Side);
    until false;
  end;

  procedure Put(Index: integer; Size, G, B, Alpha: single);
  begin
    List[Index].W := Size * Q;
    List[Index].H := Size;
    List[Index].X := X + SX * Q - List[Index].W / 2;
    List[Index].Y := Y + SY - Size / 2;
    List[Index].TexX1 := 0;
    List[Index].TexY1 := 0;
    List[Index].TexX2 := 1;
    List[Index].TexY2 := 1;
    List[Index].ColR := 1;
    List[Index].ColG := G;
    List[Index].ColB := B;
    List[Index].Alpha := Alpha * A;
  end;

begin
  if (A <= 0.01) or not Renderer.SupportsMaterials then
    Exit;
  if Soft = nil then
    MakeTextures;
  Q := VertexH / VertexW;
  PW := W / Q;
  if Radius < 0 then
    Radius := Min(PW, H) / 2;
  Radius := Min(Radius, Min(PW, H) / 2);
  L := 2 * (PW + H) - 8 * Radius + 2 * Pi * Radius;
  T := SDL_GetTicks / 1000;
  Dots := Max(8, Round(L / DOT));
  Stars := Max(6, Round(L / STAR));
  SetLength(List, Dots + Stars);
  Run := Frac(T / 3.2);
  for I := 0 to Dots - 1 do
  begin
    Point(I / Dots * L);
    // two highlights move around the frame on opposite sides
    S := Frac((I / Dots - Run) * 2 + 4);
    S := Power(S, 7);
    Put(I, 6.5 + 2.5 * S, 0.66 + 0.22 * S, 0.12 + 0.45 * S, 0.7 + 0.3 * S);
  end;
  for I := 0 to Stars - 1 do
  begin
    // fixed irregular places, every star has its own rhythm
    S := Frac(Sin((I + 1) * 12.9898) * 43758.5453);
    S := Abs(S);
    Point(EnsureRange((I + S) / Stars, 0, 0.9999) * L);
    Size := Sqr(Sqr(Sin(T * (1.3 + S * 1.4) + I * 2.4)));
    SX := SX + (S - 0.5) * 5;
    SY := SY + (Frac(S * 7.3) - 0.5) * 5;
    Put(Dots + I, 5 + 15 * Size, 0.88, 0.55, Size);
  end;
  Renderer.DepthTest := false;
  // opaque first, so that gold stays golden on blue and red glass
  Renderer.DrawParticles(Soft, List);
  Renderer.SetAdditive(true);
  for I := 0 to Dots - 1 do
    List[I].Alpha := List[I].Alpha * 0.35;
  Renderer.DrawParticles(Soft, List);
  Renderer.SetAdditive(false);
  Renderer.DepthTest := true;
end;

procedure TStage.Comet(X, Y, Len, H, R, G, B, A: single);
begin
  if (Len <= 0) or (A <= 0) or not Renderer.SupportsMaterials then
    Exit;
  if Soft = nil then
    MakeTextures;
  CometTex.X := X - Len;
  CometTex.Y := Y - H / 2;
  CometTex.W := Len;
  CometTex.H := H;
  CometTex.ColR := R;
  CometTex.ColG := G;
  CometTex.ColB := B;
  CometTex.Alpha := A;
  Renderer.DepthTest := false;
  // once opaque, once additive: stays colored in front of bright videos
  Renderer.DrawTexture(CometTex);
  Renderer.SetAdditive(true);
  CometTex.Alpha := 0.6 * A;
  Renderer.DrawTexture(CometTex);
  Renderer.SetAdditive(false);
  Renderer.DepthTest := true;
  // round bright head
  Glow(X - H * 0.12, Y, H * 0.62 * VertexH / VertexW, H * 0.62, 0.5 + 0.5 * R, 0.5 + 0.5 * G, 0.5 + 0.5 * B, A);
end;

procedure TStage.Celebrate(Delta: single);
begin
  if Random < Delta * 14 then
    ConfettiRain;
  if Random < Delta * 1.1 then
    Firework(90 + Random * 620, 70 + Random * 200);
end;

procedure TStage.Clear;
begin
  SparkCount := 0;
end;

procedure TStage.DrawSparks(Behind: boolean);
var
  I, N: integer;
  Now: cardinal;
  Delta, Age, S: single;
  List, Rings, Papers: TParticleList;
  NumRings, NumPapers, M: integer;
  P: TParticleInfo;
begin
  if SparksDone and not Behind then
  begin
    SparksDone := false;
    Exit;
  end;
  SparksDone := Behind;
  if (SparkCount = 0) or not Renderer.SupportsMaterials then
  begin
    SparkCount := 0;
    SparkTick := SDL_GetTicks;
    Exit;
  end;
  if Soft = nil then
    MakeTextures;
  Now := SDL_GetTicks;
  Delta := Min(0.05, (Now - SparkTick) / 1000);
  SparkTick := Now;

  SetLength(List, SparkCount);
  SetLength(Rings, SparkCount);
  SetLength(Papers, SparkCount);
  N := 0;
  NumRings := 0;
  NumPapers := 0;
  for I := 0 to SparkCount - 1 do
  begin
    Age := (State.Time - Sparks[I].Born) / Sparks[I].Life;
    if (Age >= 1) or (Age < 0) then
      Continue;
    M := N + NumRings + NumPapers;
    if M <> I then
      Sparks[M] := Sparks[I];
    with Sparks[M] do
    begin
      X := X + VX * Delta;
      Y := Y + VY * Delta;
      if Paper then
      begin
        VY := VY + (62 - VY) * Min(1, Delta * 1.7);
        VX := VX * (1 - 1.5 * Delta) + Sin(State.Time * Spin * 0.4 + Spin) * 60 * Delta;
      end
      else
      begin
        VY := VY + 70 * Delta;
        VX := VX * (1 - 1.2 * Delta);
      end;
      P.TexX1 := 0;
      P.TexY1 := 0;
      P.TexX2 := 1;
      P.TexY2 := 1;
      P.ColR := R;
      P.ColG := G;
      P.ColB := B;
      if Paper then
      begin
        S := Size;
        P.Alpha := Min(1, (1 - Age) * 5);
        // the underside is darker, this shows how the paper tumbles
        P.ColR := R * (0.72 + 0.28 * Sin(State.Time * Spin));
        P.ColG := G * (0.72 + 0.28 * Sin(State.Time * Spin));
        P.ColB := B * (0.72 + 0.28 * Sin(State.Time * Spin));
      end
      else if Ring then
      begin
        S := Size * (0.2 + 0.8 * Sqrt(Age));
        P.Alpha := Sqr(1 - Age) * 0.9;
      end
      else
      begin
        S := Size * (1.2 - 0.7 * Age) * 1.6;
        P.Alpha := (1 - Age) * 0.95;
      end;
      P.W := S * 2;
      P.H := S * 2 * (VertexW / VertexH);
      if Paper then
      begin
        P.W := P.W * (0.25 + 0.75 * Abs(Cos(State.Time * Spin * 0.7)));
        P.H := P.H * (0.20 + 0.80 * Abs(Sin(State.Time * Spin)));
      end;
      P.X := X - P.W / 2;
      P.Y := Y - P.H / 2;
      if Paper then
      begin
        Papers[NumPapers] := P;
        Inc(NumPapers);
      end
      else if Ring then
      begin
        Rings[NumRings] := P;
        Inc(NumRings);
      end
      else
      begin
        List[N] := P;
        Inc(N);
      end;
    end;
  end;
  SparkCount := N + NumRings + NumPapers;
  SetLength(Papers, NumPapers);
  SetLength(List, N);
  SetLength(Rings, NumRings);
  Renderer.DepthTest := false;
  Renderer.DrawParticles(PaperTex, Papers);
  Renderer.SetAdditive(true);
  Renderer.DrawParticles(Soft, List);
  Renderer.DrawParticles(RingTex, Rings);
  Renderer.SetAdditive(false);
  Renderer.DepthTest := true;
end;

finalization
  // the textures belong to the renderer and are freed with it
end.
