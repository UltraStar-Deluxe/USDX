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
    Kind:         (skSpark, skPyro, skGold); // note spark, burning spark with a trail, falling gold
    Spin:         single;         // rhythm of the twinkling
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
      StarTex:    TTexture;       // glint with four rays
      FountainEnd: single;        // the spark fountains burn until then
      FountainDue: single;
      GoldDue:    single;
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
      // two spark fountains at the sides of the stage
      procedure Fountains(Seconds: single);
      // falling gold, the amount does not depend on the frame rate
      procedure GoldRain(Delta: single);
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
      // falling gold and fireworks while a winner is shown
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
  MAX_SPARKS = 2200;
  TRAIL      = 6;      // light dots per burning spark
  GOLD: array[0..3, 0..2] of single = ((1, 0.66, 0.22), (1, 0.78, 0.36), (1, 0.90, 0.64), (1, 0.97, 0.88));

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
  StarTex.Free;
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
  // glint: bright core with four thin rays that fade out
  for Y := 0 to N - 1 do
    for X := 0 to N - 1 do
    begin
      A := Abs((X + 0.5) / N * 2 - 1);
      D := Abs((Y + 0.5) / N * 2 - 1);
      B := Exp(-D / 0.035) * Sqr(1 - A) + Exp(-A / 0.035) * Sqr(1 - D) + Exp(-(Sqr(A) + Sqr(D)) / 0.012);
      Data[(Y * N + X) * 4 + 3] := Round(255 * EnsureRange(B, 0, 1));
    end;
  StarTex := Renderer.CreateTexture(PChar(@Data[0]), PATH_NONE, N, N, TEXTURE_TYPE_TRANSPARENT, true);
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

procedure TStage.Fountains(Seconds: single);
begin
  FountainEnd := State.Time + Seconds;
  FountainDue := 0;
end;

procedure TStage.GoldRain(Delta: single);
var
  C: integer;
  Depth: single;
begin
  GoldDue := Min(8, GoldDue + Delta * 44);
  while (GoldDue >= 1) and (SparkCount < MAX_SPARKS) do
  begin
    GoldDue := GoldDue - 1;
    // Depth 0 = far away and small, 1 = close, large and out of focus
    Depth := Sqr(Random);
    C := Random(4);
    FillChar(Sparks[SparkCount], SizeOf(TSpark), 0);
    with Sparks[SparkCount] do
    begin
      Kind := skGold;
      X := Random * 820 - 10;
      Y := -12 - Random * 20;
      VX := (Random - 0.5) * 16;
      VY := 52 + 78 * Depth + Random * 20;
      Born := State.Time;
      Life := 640 / VY;
      Size := 1.3 + 1.5 * Random;
      if Depth > 0.72 then
        Size := 9 + 9 * Random;
      Spin := 1.6 + Random * 3.4;
      R := GOLD[C, 0];
      G := GOLD[C, 1];
      B := GOLD[C, 2];
    end;
    Inc(SparkCount);
  end;
end;

{ Chrysanthemum: an even ball of burning sparks, hot white inside, colored outside }
procedure TStage.Firework(X, Y: single);
var
  C, I: integer;
  W, V, Mix: single;
begin
  C := Random(4);
  Ring(X, Y, LightColors[C, 0], LightColors[C, 1], LightColors[C, 2], 46);
  for I := 0 to 89 do
  begin
    if SparkCount >= MAX_SPARKS then
      Exit;
    W := I * 2.39996; // golden angle, spreads the sparks evenly
    V := 190 * Sqrt((I + 0.5) / 90) * (0.92 + 0.16 * Random);
    Mix := 0.35 * Random;
    FillChar(Sparks[SparkCount], SizeOf(TSpark), 0);
    Sparks[SparkCount].Kind := skPyro;
    Sparks[SparkCount].X := X;
    Sparks[SparkCount].Y := Y;
    Sparks[SparkCount].VX := Cos(W) * V * VertexH / VertexW * 1.33;
    Sparks[SparkCount].VY := Sin(W) * V - 24;
    Sparks[SparkCount].Born := State.Time;
    Sparks[SparkCount].Life := 1.0 + Random * 0.9;
    Sparks[SparkCount].Size := 1.5 + Random * 1.1;
    Sparks[SparkCount].Spin := 9 + Random * 14;
    Sparks[SparkCount].R := LightColors[C, 0] + (1 - LightColors[C, 0]) * Mix;
    Sparks[SparkCount].G := LightColors[C, 1] + (1 - LightColors[C, 1]) * Mix;
    Sparks[SparkCount].B := LightColors[C, 2] + (1 - LightColors[C, 2]) * Mix;
    Inc(SparkCount);
  end;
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
    Sparks[SparkCount].Kind := skSpark;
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
  GoldRain(Delta);
  if Random < Delta * 1.1 then
    Firework(90 + Random * 620, 70 + Random * 200);
end;

procedure TStage.Clear;
begin
  SparkCount := 0;
  FountainEnd := 0;
end;

procedure TStage.DrawSparks(Behind: boolean);
var
  I, N: integer;
  Now: cardinal;
  Delta, Age, S: single;
  List, Rings, Stars: TParticleList;
  Kept, NumRings, NumStars, K, Steps: integer;
  P: TParticleInfo;
  Ratio, Twinkle, Px, Py, Ax, Ay: single;

  procedure Put(CX, CY, Size, Alpha: single);
  begin
    P.W := Size * 2;
    P.H := Size * 2 * Ratio;
    P.X := CX - P.W / 2;
    P.Y := CY - P.H / 2;
    P.Alpha := EnsureRange(Alpha, 0, 1);
  end;

begin
  if SparksDone and not Behind then
  begin
    SparksDone := false;
    Exit;
  end;
  SparksDone := Behind;
  if ((SparkCount = 0) and (State.Time > FountainEnd)) or not Renderer.SupportsMaterials then
  begin
    SparkCount := 0;
    SparkTick := SDL_GetTicks;
    Exit;
  end;
  if Soft = nil then
    MakeTextures;
  Now := SDL_GetTicks;
  Delta := Min(0.25, (Now - SparkTick) / 1000);
  Steps := Max(1, Ceil(Delta / 0.02));
  SparkTick := Now;

  // the fountains burn strongly at first and then go out
  if State.Time < FountainEnd then
  begin
    FountainDue := FountainDue + Delta * 340 * Min(1, (FountainEnd - State.Time) / 0.9);
    while (FountainDue >= 1) and (SparkCount < MAX_SPARKS) do
    begin
      FountainDue := FountainDue - 1;
      K := 1 - 2 * Random(2); // 1 = left, -1 = right
      FillChar(Sparks[SparkCount], SizeOf(TSpark), 0);
      Sparks[SparkCount].Kind := skPyro;
      Sparks[SparkCount].X := 400 - K * 345;
      Sparks[SparkCount].Y := 560;
      Sparks[SparkCount].VX := K * 26 + (Random + Random - 1) * 85;
      Sparks[SparkCount].VY := -(350 + 300 * Sqrt(Random));
      Sparks[SparkCount].Born := State.Time;
      Sparks[SparkCount].Life := 1.1 + Random * 0.9;
      Sparks[SparkCount].Size := 1.9 + Random * 1.7;
      Sparks[SparkCount].Spin := 9 + Random * 14;
      N := Random(4);
      Sparks[SparkCount].R := GOLD[N, 0];
      Sparks[SparkCount].G := GOLD[N, 1];
      Sparks[SparkCount].B := GOLD[N, 2];
      // sparks of one frame leave the nozzle one after the other
      S := (Random - 1) * Delta;
      Sparks[SparkCount].X := Sparks[SparkCount].X + Sparks[SparkCount].VX * S;
      Sparks[SparkCount].Y := Sparks[SparkCount].Y + Sparks[SparkCount].VY * S;
      Sparks[SparkCount].VY := Sparks[SparkCount].VY + 330 * S;
      Inc(SparkCount);
    end;
  end;

  SetLength(List, SparkCount * TRAIL);
  SetLength(Rings, SparkCount);
  SetLength(Stars, SparkCount);
  Ratio := VertexW / VertexH;
  N := 0;
  Kept := 0;
  NumRings := 0;
  NumStars := 0;
  for I := 0 to SparkCount - 1 do
  begin
    Age := (State.Time - Sparks[I].Born) / Sparks[I].Life;
    if (Age >= 1) or (Age < 0) then
      Continue;
    if Kept <> I then
      Sparks[Kept] := Sparks[I];
    with Sparks[Kept] do
    begin
      // small steps, the flight path is the same at every frame rate
      for K := 1 to Steps do
      begin
        S := Delta / Steps;
        X := X + VX * S;
        Y := Y + VY * S;
        if Ring or (Kind = skGold) then
          Continue;
        if Kind = skPyro then
        begin
          VX := VX * (1 - 1.1 * S);
          VY := VY * (1 - 0.7 * S) + 330 * S;
        end
        else
        begin
          VY := VY + 70 * S;
          VX := VX * (1 - 1.2 * S);
        end;
      end;
      P.TexX1 := 0;
      P.TexY1 := 0;
      P.TexX2 := 1;
      P.TexY2 := 1;
      P.ColR := R;
      P.ColG := G;
      P.ColB := B;
      if Ring then
      begin
        Put(X, Y, Size * (0.2 + 0.8 * Sqrt(Age)), Sqr(1 - Age) * 0.9);
        Rings[NumRings] := P;
        Inc(NumRings);
      end
      else if Kind = skPyro then
      begin
        // burns white, cools down to its color and crackles at the end
        S := Max(0, 1 - Age * 3);
        P.ColR := R + (1 - R) * S;
        P.ColG := G + (1 - G) * S;
        P.ColB := B + (1 - B) * S;
        Twinkle := 1;
        if Age > 0.55 then
          Twinkle := 0.35 + 0.65 * Abs(Sin(State.Time * Spin + Spin * 7));
        Px := X;
        Py := Y;
        Ax := VX;
        Ay := VY;
        for K := 0 to TRAIL - 1 do
        begin
          Put(Px, Py, Size * (1.7 - 0.2 * K), (1 - Age) * Twinkle * Sqr(1 - K / TRAIL));
          List[N] := P;
          Inc(N);
          // the trail follows the flight path backwards
          Px := Px - Ax * 0.011;
          Py := Py - Ay * 0.011;
          Ay := Ay - 330 * 0.011;
        end;
      end
      else if Kind = skGold then
      begin
        S := Min(1, Min(Age * 8, (1 - Age) * 5));
        Px := X + Sin(State.Time * Spin * 0.35 + Spin * 5) * 9;
        if Size > 5 then // close to the eye: large soft disc
        begin
          Put(Px, Y, Size, 0.16 * S);
          List[N] := P;
          Inc(N);
        end
        else
        begin
          // a flake flashes when its surface points to the light
          Twinkle := Power(Abs(Sin(State.Time * Spin + Spin * 11)), 14);
          Put(Px, Y, Size * 1.5, (0.30 + 0.70 * Twinkle) * S);
          List[N] := P;
          Inc(N);
          if Twinkle > 0.05 then
          begin
            Put(Px, Y, Size * (2.5 + 4.5 * Twinkle), Twinkle * S);
            Stars[NumStars] := P;
            Inc(NumStars);
          end;
        end;
      end
      else
      begin
        Put(X, Y, Size * (1.2 - 0.7 * Age) * 1.6, (1 - Age) * 0.95);
        List[N] := P;
        Inc(N);
      end;
    end;
    Inc(Kept);
  end;
  SparkCount := Kept;
  SetLength(List, N);
  SetLength(Rings, NumRings);
  SetLength(Stars, NumStars);
  Renderer.DepthTest := false;
  Renderer.SetAdditive(true);
  Renderer.DrawParticles(Soft, List);
  Renderer.DrawParticles(StarTex, Stars);
  Renderer.DrawParticles(RingTex, Rings);
  Renderer.SetAdditive(false);
  if State.Time < FountainEnd then
  begin
    S := Min(1, (FountainEnd - State.Time) / 0.9) * (0.8 + 0.2 * Sin(State.Time * 41));
    for K := 0 to 1 do
      Glow(55 + 690 * K, 556, 150, 190, 1, 0.72, 0.32, 0.55 * S);
  end;
  Renderer.DepthTest := true;
end;

finalization
  // the textures belong to the renderer and are freed with it
end.
