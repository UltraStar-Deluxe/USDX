{* UltraStar Deluxe - Karaoke Game
 *
 * SPDX-License-Identifier: GPL-2.0-or-later
 *
 * Tells singing from the sound of the loudspeakers and sets the gain of the local mics.
 *
 * Every mic also hears the song. With enough gain the voice on the recording would sing for the
 * player. The game knows what it plays, so it can compare: where no note is due, a mic hears only
 * the loudspeakers, and the ratio of both levels shows how strongly. Under a note the mic has to be
 * clearly louder than this ratio lets expect, otherwise nobody sings. As it is a ratio, turning up
 * the gain or the amplifier does not help.
 *
 * Levels are those of the band from 200 to 3000 Hz. The constants were tuned with simulated rooms
 * (see doc/ModernUI.md): less than 4 % of the beats pass without singing, 97 % and more with
 * a voice that is 15 dB louder than the loudspeakers, also if people talk between the lines.
 *}

unit UMicGuard;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UIni;

const
  GUARD_PLAYERS = UIni.IMaxPlayerCount;

type
  TMicLevels = record
    Values: array of single;
    Next:   integer;
  end;

  TMicGuard = class
    private
      // what the loudspeakers play: power of blocks of 10 ms, written by the audio thread
      Power:  array[0..255] of single;
      Ends:   array[0..255] of double;   // ms
      Blocks: cardinal;                  // number of written blocks
      Sum:    double;
      Count:  integer;
      LowHP, LowLP: double;

      // notes of the song in ms
      Notes:  array[0..1] of array of record Start, Stop: integer; end;
      Song:   TObject;
      Loudest: single;
      LastFrame: cardinal;

      Mic: array[0..GUARD_PLAYERS-1] of record
        Source:   string;     // a new source starts over
        Ratios:   TMicLevels; // level of the mic to that of the loudspeakers, without the gain
        Ratio:    single;     // learned from it, 0 = not known yet
        Expected: single;     // level that the loudspeakers alone would cause
        Sings:    single;     // 0..1, how much of the last half second was singing
        Echo:     cardinal;   // ms in which only the loudspeakers were heard under notes
        Gain:     single;     // of a phone, set by the helper
        // peaks for the gain of local mics
        Peak:     single;
        PeakTick: cardinal;
        PeakNote: integer;    // 1 under a note, -1 in a pause, 0 between
        Loud, Quiet: TMicLevels;
        GainTick: cardinal;
      end;

      function  Played(Time: double): single;
      procedure LoadNotes;
      function  NoteState(Player: integer; Ms: double): integer;
      procedure LearnGain(Player: integer);
    public
      constructor Create;
      // called by the mixer with everything that goes to the loudspeakers, 16 bit or float
      procedure Feed(Buffer: PByte; Frames, Channels: integer; Floats: boolean; SampleRate: double);

      procedure SongStarts;
      procedure SongEnds;
      procedure Frame; // once per picture while singing

      // true if the samples hold more than the sound of the loudspeakers
      function  IsVoice(Player: integer; Samples: PSmallInt; N: integer; Rate: double): boolean;
      // somebody tries to score with the loudspeakers, or sings far too quietly
      function  OnlyEcho(Player: integer): boolean;
      procedure SetPhoneGain(Player: integer; Gain: single);
  end;

function MicGuard(): TMicGuard;

implementation

uses
  Math,
  sdl2,
  SysUtils,

  UMusic,
  UNote,
  URecord,
  USong,
  UUsdxPhone;

const
  RATIO_COUNT = 400;  // values of 20 ms
  ENOUGH     = 25;
  QUANTILE   = 0.2;  // talking and singing along in the pauses must not count
  HARD       = 3.0;  // somebody starts to sing
  SOFT       = 1.8;  // somebody is singing already
  WINDOW     = 9;    // blocks, like the 85 ms of the pitch detection
  HOLD       = 300;  // ms, covers the way from the mixer to the mic
  // gain
  MIN_GAIN   = 0.25;
  MAX_GAIN   = 8;
  TARGET     = 0.45;
  ABOVE      = 2.5;  // quiet singing to the threshold

var
  Single_: TMicGuard = nil;

function MicGuard(): TMicGuard;
begin
  Result := Single_;
end;

function NowMs: double;
begin
  Result := HandyJetzt() * 1000.0 / HANDY_RATE;
end;

procedure Push(var L: TMicLevels; V: single; Size: integer);
begin
  if Length(L.Values) < Size then
  begin
    SetLength(L.Values, Length(L.Values) + 1);
    L.Values[High(L.Values)] := V;
    Exit;
  end;
  L.Values[L.Next] := V;
  L.Next := (L.Next + 1) mod Size;
end;

procedure Empty(var L: TMicLevels);
begin
  L.Values := nil;
  L.Next := 0;
end;

// value below which the share P of the values lies, only those from Least on count
function Share(const L: TMicLevels; P: single; Least: single; out N: integer): single;
var
  S: array of single;
  I: integer;

  procedure Sort(A, B: integer);
  var
    I, J: integer;
    M, T: single;
  begin
    I := A;
    J := B;
    M := S[(A + B) div 2];
    repeat
      while S[I] < M do Inc(I);
      while S[J] > M do Dec(J);
      if I <= J then
      begin
        T := S[I]; S[I] := S[J]; S[J] := T;
        Inc(I);
        Dec(J);
      end;
    until I > J;
    if A < J then Sort(A, J);
    if I < B then Sort(I, B);
  end;

begin
  Result := 0;
  N := 0;
  SetLength(S, Length(L.Values));
  for I := 0 to High(L.Values) do
    if L.Values[I] >= Least then
    begin
      S[N] := L.Values[I];
      Inc(N);
    end;
  if N = 0 then
    Exit;
  Sort(0, N - 1);
  Result := S[Trunc(P * (N - 1))];
end;

// level of the band from 200 to 3000 Hz, full scale is 1
function BandLevel(Samples: PSmallInt; N: integer; Rate: double): single;
var
  I, Skip: integer;
  A, B, X, H, L, S: double;
begin
  Result := 0;
  Skip := Round(Rate * 0.01); // until the filters have settled
  if N <= 2 * Skip then
    Exit;
  A := 1 - Exp(-2 * Pi * 200 / Rate);
  B := 1 - Exp(-2 * Pi * 3000 / Rate);
  H := Samples^ / 32768;
  L := 0;
  S := 0;
  for I := 0 to N - 1 do
  begin
    X := Samples^ / 32768;
    Inc(Samples);
    H := H + A * (X - H);
    L := L + B * (X - H - L);
    if I >= Skip then
      S := S + L * L;
  end;
  Result := Sqrt(S / (N - Skip));
end;

constructor TMicGuard.Create;
var
  I: integer;
begin
  inherited;
  for I := 0 to High(Mic) do
    Mic[I].Gain := 1;
end;

procedure TMicGuard.Feed(Buffer: PByte; Frames, Channels: integer; Floats: boolean; SampleRate: double);
var
  P: PSmallInt;
  F: PSingle;
  I, R, Block: integer;
  X, A, B, Start: double;
begin
  if (SampleRate < 8000) or (Channels < 1) then
    Exit;
  P := PSmallInt(Buffer);
  F := PSingle(Buffer);
  R := Min(1, Channels - 1); // right channel
  Block := Round(SampleRate / 100);
  A := 1 - Exp(-2 * Pi * 200 / SampleRate);
  B := 1 - Exp(-2 * Pi * 3000 / SampleRate);
  Start := NowMs;
  for I := 0 to Frames - 1 do
  begin
    if Floats then
    begin
      X := (F[0] + F[R]) / 2;
      Inc(F, Channels);
    end
    else
    begin
      X := (P[0] + P[R]) / 65536;
      Inc(P, Channels);
    end;
    LowHP := LowHP + A * (X - LowHP);
    LowLP := LowLP + B * (X - LowHP - LowLP);
    Sum := Sum + LowLP * LowLP;
    Inc(Count);
    if Count >= Block then
    begin
      Power[Blocks and High(Power)] := Sum / Count;
      Ends[Blocks and High(Ends)] := Start + I * 1000 / SampleRate;
      Inc(Blocks);
      Sum := 0;
      Count := 0;
    end;
  end;
  // keep the filters away from denormal numbers
  if Abs(LowHP) < 1e-12 then LowHP := 0;
  if Abs(LowLP) < 1e-12 then LowLP := 0;
end;

// loudest window that a mic can have heard until Time
function TMicGuard.Played(Time: double): single;
var
  I, J, Last, K: integer;
  S: double;
begin
  Result := 0;
  Last := integer(Blocks and $7FFFFFFF) - 1;
  for I := Last downto Max(WINDOW, Last - 120) do
  begin
    K := I and High(Ends);
    if Ends[K] > Time + 20 then
      Continue;
    if Ends[K] < Time - HOLD then
      Break;
    S := 0;
    for J := 0 to WINDOW - 1 do
      S := S + Power[(I - J) and High(Power)];
    Result := Max(Result, S / WINDOW);
  end;
  Result := Sqrt(Result);
end;

procedure TMicGuard.LoadNotes;
var
  T, L, N, K: integer;
begin
  Song := CurrentSong;
  for T := 0 to 1 do
  begin
    Notes[T] := nil;
    if T > High(CurrentSong.Tracks) then
      Continue;
    K := 0;
    for L := 0 to High(CurrentSong.Tracks[T].Lines) do
      for N := 0 to High(CurrentSong.Tracks[T].Lines[L].Notes) do
        with CurrentSong.Tracks[T].Lines[L].Notes[N] do
          if NoteType <> ntFreestyle then
          begin
            if K > High(Notes[T]) then
              SetLength(Notes[T], K * 2 + 64);
            Notes[T][K].Start := Round(GetTimeFromBeat(StartBeat) * 1000);
            Notes[T][K].Stop := Round(GetTimeFromBeat(StartBeat + Duration) * 1000);
            Inc(K);
          end;
    SetLength(Notes[T], K);
  end;
end;

// 1 under a note, -1 if none is near, otherwise 0: breathing, early or late singing
function TMicGuard.NoteState(Player: integer; Ms: double): integer;
var
  I, T: integer;
begin
  T := 0;
  if CurrentSong.isDuet and (PlayersPlay <> 1) then
    T := Player mod 2;
  Result := -1;
  for I := 0 to High(Notes[T]) do
  begin
    if (Ms >= Notes[T][I].Start + 50) and (Ms <= Notes[T][I].Stop) then
      Exit(1);
    if (Ms > Notes[T][I].Start - 500) and (Ms < Notes[T][I].Stop + 800) then
      Result := 0;
  end;
end;

procedure TMicGuard.SongStarts;
var
  I: integer;
begin
  Song := nil;
  Loudest := 0;
  for I := 0 to High(Mic) do
    with Mic[I] do
    begin
      // the ratio of the last song holds until this one has shown its own
      Empty(Ratios);
      Empty(Loud);
      Empty(Quiet);
      Expected := 0;
      Sings := 0;
      Echo := 0;
      Peak := 0;
    end;
end;

procedure TMicGuard.SongEnds;
begin
  Ini.SaveMicLevels;
end;

procedure TMicGuard.SetPhoneGain(Player: integer; Gain: single);
begin
  if (Player >= 0) and (Player <= High(Mic)) then
    Mic[Player].Gain := EnsureRange(Gain, 0.05, 50);
end;

procedure TMicGuard.Frame;
var
  P, N, Due: integer;
  Buffer: array[0..4095] of smallint;
  Sound: TCaptureBuffer;
  Rate, Ms, Heard: double;
  Level, Playing, Gain: single;
  Name: string;
  Tick, Passed: cardinal;
  Voice: boolean;
begin
  Tick := SDL_GetTicks;
  Passed := Tick - LastFrame;
  if (Passed < 20) or (CurrentSong = nil) then
    Exit;
  LastFrame := Tick;
  Passed := Min(Passed, 100);
  if TObject(CurrentSong) <> Song then
    LoadNotes;

  for P := 0 to Min(PlayersPlay, Length(AudioInputProcessor.Sound)) - 1 do
    with Mic[P] do
    begin
      Sound := AudioInputProcessor.Sound[P];
      if not Sound.Newest(@Buffer[0], Rate) then
        Continue;
      if UsdxPhone.Aktiv(P) then
      begin
        Name := 'phone ' + UsdxPhone.Platz[P].Name;
        Heard := NowMs - UsdxPhone.Platz[P].Verzug;
        Gain := Self.Mic[P].Gain;
      end
      else
      begin
        Name := 'mic';
        Heard := NowMs;
        Gain := Sound.TotalGain;
      end;
      if Name <> Source then
      begin
        Source := Name;
        Empty(Ratios);
        Ratio := 0;
      end;

      Level := BandLevel(@Buffer[0], Length(Buffer), Rate) / Gain;
      Playing := Played(Heard);
      Loudest := Max(Loudest, Playing);
      Ms := LyricsState.GetCurrentTime * 1000 - Ini.MicDelay - UsdxPhone.Versatz(P);
      Due := NoteState(P, Ms);

      if (Due < 0) and (Playing > 0.05 * Loudest) and (Playing > 1e-4) then
      begin
        Push(Ratios, Level / Playing, RATIO_COUNT);
        if Length(Ratios.Values) >= ENOUGH then
          Ratio := Share(Ratios, QUANTILE, 0, N);
      end;
      Expected := Ratio * Playing;
      Voice := Level > HARD * Expected;
      Sings := Sings + (Ord(Voice) - Sings) * Min(1, Passed / 500);
      Voice := Voice or ((Sings > 0.35) and (Level > SOFT * Expected));

      // peaks of 100 ms
      for N := 0 to High(Buffer) do
        Peak := Max(Peak, Abs(integer(Buffer[N])) / 32768);
      if (Due > 0) and (Peak >= IThresholdVals[Ini.ThresholdIndex]) then
        if Voice then
          Echo := 0
        else
          Inc(Echo, Passed);
      if Due <> PeakNote then
      begin
        PeakNote := Due; // the window of the pitch detection still reaches into the past
        PeakTick := Tick;
        Peak := 0;
      end
      else if Tick - PeakTick >= 100 then
      begin
        if (Due > 0) and Voice then
          Push(Loud, Peak / Gain, 900)
        else if Due < 0 then
          Push(Quiet, Peak / Gain, 300);
        PeakTick := Tick;
        Peak := 0;
      end;
      if (Ini.MicGainAuto = 1) and not UsdxPhone.Aktiv(P) and (Tick - GainTick >= 1000) then
      begin
        GainTick := Tick;
        LearnGain(P);
      end;
    end;
end;

// Same rule as for the phones (usdx_phone/helfer/pegel.go): quiet singing has to pass the threshold,
// the loudspeakers must not
procedure TMicGuard.LearnGain(Player: integer);
var
  N, M: integer;
  High_, Low_, Room, Threshold, V, Boost: single;
  Sound: TCaptureBuffer;
begin
  with Mic[Player] do
  begin
    Sound := AudioInputProcessor.Sound[Player];
    Boost := Sound.TotalGain / Sound.Gain;
    Threshold := IThresholdVals[Ini.ThresholdIndex];
    Room := Share(Quiet, 0.8, 0, M);
    if M < 10 then
      Room := 0;
    High_ := Share(Loud, 0.8, Max(0.002, 1.6 * Room), N);
    if (N < 15) or (High_ < 2 * Room) then
      Exit;
    Low_ := Share(Loud, 0.15, Max(0.002, 1.6 * Room), N);
    V := Min(Max(TARGET / High_, ABOVE * Threshold / Low_), 2 / High_);
    if Room > 0 then
      V := Min(V, Max(0.7 * Threshold / Room, 1.3 * Threshold / Low_));
    V := EnsureRange(V / Boost, MIN_GAIN, MAX_GAIN) / Sound.Gain;
    // not louder before it is known what the loudspeakers alone cause
    if (Length(Ratios.Values) < ENOUGH) and (Ratio = 0) then
      V := Min(V, 1);
    if (V > 1.1) or (V < 0.9) then
      Sound.Gain := EnsureRange(Sound.Gain * EnsureRange(V, 0.85, 1.25), MIN_GAIN, MAX_GAIN);
  end;
end;

function TMicGuard.IsVoice(Player: integer; Samples: PSmallInt; N: integer; Rate: double): boolean;
var
  Level, Gain: single;
begin
  Result := true;
  // with the playback of the mics the loudspeakers play the voice itself
  if (Ini.SpeakerFilter = 0) or (Ini.VoicePassthrough = 1) or (Player < 0) or (Player > High(Mic)) then
    Exit;
  with Mic[Player] do
  begin
    if Expected <= 0 then
      Exit;
    if UsdxPhone.Aktiv(Player) then
      Gain := Self.Mic[Player].Gain
    else
      Gain := AudioInputProcessor.Sound[Player].TotalGain;
    Level := BandLevel(Samples, N, Rate) / Gain;
    Result := (Level > HARD * Expected) or ((Sings > 0.35) and (Level > SOFT * Expected));
  end;
end;

function TMicGuard.OnlyEcho(Player: integer): boolean;
begin
  Result := (Ini.SpeakerFilter = 1) and (Ini.VoicePassthrough = 0) and (Player >= 0) and (Player <= High(Mic)) and
            (Mic[Player].Echo > 2500);
end;

initialization
  // not on demand, the audio thread uses it too
  Single_ := TMicGuard.Create;

end.
