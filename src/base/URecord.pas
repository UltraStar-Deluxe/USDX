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
 *
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/base/URecord.pas $
 * $Id: URecord.pas 2814 2011-04-06 23:31:15Z k-m_schindler $
 *}

unit URecord;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  Classes,
  Math,
  sdl2,
  SysUtils,
  UCommon,
  UMusic,
  UIni;

const
  BaseToneFreq = 440; // A4 concert pitch of 440 Hz
  NumHalftones = 49;  // C2 to C6 (1046.5023 Hz)

type
  // pitch detection algorithm (PDA)
  TPDAType = (
    PDA_AMDF,   // average magnitude difference function
    PDA_CAMDF  // circular average magnitude difference function
  );

  TFrequencyArray   = array[0..NumHalftones-1] of real;
  TDelayArray       = array[0..NumHalftones-1] of integer;
  TCorrelationArray = array[0..NumHalftones-1] of real;

  TCaptureBuffer = class
    private
      fVoiceStream: TAudioVoiceStream; // stream for voice passthrough
      fAnalysisBufferLock: PSDL_Mutex;
      fAudioFormat: TAudioFormatInfo;
      Frequencies: TFrequencyArray;
      Delays: TDelayArray;          // period of each halftone in analysis samples (rounded, for AMDF)
      FractionalDelays: TFrequencyArray; // same, unrounded (for CAMDF)

      // Capture rates of 88.2 kHz and above are averaged down by this factor
      // before analysis, so the 4096-sample window stays ~85-93 ms long
      // (at 192 kHz it would otherwise shrink to 21 ms).
      fAnalysisDecimation: integer;
      fDecimationSum:      integer;
      fDecimationCount:    integer;
      fAnalysisRate:       double; // sample rate of the data in AnalysisBuffer

      function GetToneString: string; // converts a tone to its string representation;

      procedure BoostBuffer(Buffer: PByteArray; Size: integer);
      procedure ProcessNewBuffer(Buffer: PByteArray; BufferSize: integer);

      procedure StartCapture(Format: TAudioFormatInfo);
      procedure StopCapture();

      procedure SetFrequenciesAndDelays;
      // we call it to analyze sound by checking AMDF
      function AnalyzePitch(PDA: TPDAType): boolean;
      // fills the analysis buffer from a phone if one sings for this player
      function FetchPhone(): boolean;
      // use this to check one frequency by AMDF
      function AverageMagnitudeDifference(): TCorrelationArray;
      function CircularAverageMagnitudeDifference(): TCorrelationArray;
      function ArrayIndexOfMinimum(const AValues: array of real): Integer;
    public
      AnalysisBuffer:  array[0..4095] of smallint; // newest 4096 samples (MUST BE POWER OF TWO!)
      AnalysisBufferSize: integer; // number of samples of BufferArray to analyze

      LogBuffer:   TMemoryStream;              // full buffer
      PlayerIndex: integer;                    // -1: not bound to a player (preview)
      Gain:        single;                     // of this mic, learned by UMicGuard or 1

      // pitch detection
      // TODO: remove ToneValid, set Tone/ToneAbs=-1 if invalid instead
      ToneValid: boolean;    // true if Tone contains a valid value (otherwise it contains noise)
      Tone:      integer;    // tone relative to one octave (e.g. C2=C3=C4). Range: 0-11
      ToneAbs:   integer;    // absolute (full range) tone (e.g. C2<>C3). Range: 0..NumHalftones-1

      // methods
      constructor Create;
      destructor Destroy; override;

      procedure Clear;

      // gain including the boost that is set for all mics
      function TotalGain: single;
      // copies the newest samples of the mic or phone, Samples has the size of AnalysisBuffer
      function Newest(Samples: PSmallInt; out Rate: double): boolean;
      // silence for the pitch detection, keeps the recorded voice
      procedure ClearAnalysisBuffer;

      // use to analyze sound from buffers to get new pitch
      procedure AnalyzeBuffer;
      procedure LockAnalysisBuffer();
      procedure UnlockAnalysisBuffer();

      function MaxSampleVolume: single;
      property AnalysisRate: double READ fAnalysisRate;
      property ToneString: string READ GetToneString;
      property AudioFormat: TAudioFormatInfo READ fAudioFormat;
  end;

const
  DEFAULT_SOURCE_NAME = '[Default]';

type
  // soundcard input-devices information
  TAudioInputDevice = class
    public
      CfgIndex:      integer;   // index of this device in Ini.InputDeviceConfig
      Name:          UTF8String;    // soundcard name
      Disconnected:  boolean;   // capturing was started, but the device does not deliver audio right now

      AudioFormat:     TAudioFormatInfo; // capture format info (e.g. 44.1kHz SInt16 stereo)
      CaptureChannel:  array of TCaptureBuffer; // sound-buffer references used for mono or stereo channel's capture data
      ChannelName:     array of UTF8String; // optional channel names from the driver (e.g. ASIO), '' or missing if unknown
      LastError:       UTF8String; // reason of the last failed Start(), shown to the user

      destructor Destroy; override;

      procedure LinkCaptureBuffer(ChannelIndex: integer; Sound: TCaptureBuffer);
      // "2" or "2: <driver channel name>" (ChannelIndex counts from 0)
      function ChannelLabel(ChannelIndex: integer): UTF8String;

      // TODO: add Open/Close functions so Start/Stop becomes faster
      //function Open():    boolean; virtual; abstract;
      //function Close():   boolean; virtual; abstract;
      function Start():   boolean; virtual; abstract;
      function Stop():    boolean; virtual; abstract;
  end;

  TBooleanDynArray = array of boolean;

  TAudioInputProcessor = class
    public
      Sound:  array of TCaptureBuffer; // sound-buffers for every player
      DeviceList: array of TAudioInputDevice;

      constructor Create;
      destructor Destroy; override;

      procedure UpdateInputDeviceConfig;

      {**
       * Validates the mic settings.
       * If a player was assigned to multiple mics a popup will be displayed
       * with the ID of the player.
       * The return value is the player number of the first player that is not
       * configured correctly or 0 if all players are correct.
       *}
      function ValidateSettings: integer;

      {**
       * Checks if players 1 to PlayerCount are configured correctly.
       * A player is configured if a device's channel is assigned to him.
       * For each player (up to PlayerCount) the state will be in PlayerState.
       * If a player's state is true the player is configured, otherwise not.
       * The return value is the player number of the first player that is not
       * configured correctly or 0 if all players are correct.
       * The PlayerState array is zero based (index 0 for player 1).
       *}
      function CheckPlayersConfig(PlayerCount: cardinal;
          var PlayerState: TBooleanDynArray): integer; overload;

      {**
       * Same as the array version but it does not output a state for each player.
       *}
      function CheckPlayersConfig(PlayerCount: cardinal): integer; overload;

      {**
       * Returns true if a device that is assigned to one of the players
       * 1 to PlayerCount was not found by the last device scan.
       *}
      function HasMissingDevices(PlayerCount: integer): boolean;

      {**
       * Returns the players (bit 0 for player 1) whose device stopped
       * delivering audio while capturing.
       *}
      function DisconnectedPlayers(PlayerCount: integer): cardinal;

      {**
       * How much later than Ini.MicDelay the mic of a player is analyzed in ms,
       * because its device is slower than the others. Both channels of an adapter
       * with two mics (SingStar) share it.
       *}
      function DelayOffset(Player: integer): integer;

      {**
       * Handle microphone input
       *}
      procedure HandleMicrophoneData(Buffer: PByteArray; Size: integer;
                                     InputDevice: TAudioInputDevice);
  end;

  TAudioInputBase = class( TInterfacedObject, IAudioInput )
    private
      Started: boolean;
    protected
      ScanMode: TAudioInputScanMode;
      SeenDeviceNames: array of UTF8String;
      LastError: UTF8String;

      procedure PrepareDeviceScan(AScanMode: TAudioInputScanMode);
      function IsDeviceAssigned(const name: UTF8String): boolean;
      function IsDeviceKnown(const name: UTF8String): boolean;
      function ShouldProbeDevice(const name: UTF8String): boolean;
      function UnifyDeviceName(const name: UTF8String; deviceIndex: integer): UTF8String;
    public
      function GetName: String;           virtual; abstract;
      function InitializeRecord(ScanMode: TAudioInputScanMode): boolean; virtual; abstract;
      function FinalizeRecord: boolean;   virtual;

      function GetBackendIds(): TAudioInputBackendIds; virtual; abstract;
      function SelectBackend(const Id: UTF8String): boolean; virtual; abstract;
      function GetLastError(): UTF8String;
      // devices the backend reported in the last scan, probed or not
      function GetFoundDeviceCount(): integer;
      function BackendKnownUnavailable(const Id: UTF8String; out Reason: UTF8String): boolean; virtual;

      procedure CaptureStart;
      procedure CaptureStop;
      procedure CheckDevices; virtual;
  end;

  // sees all samples of the local mics (used to measure the delay of the phones)
  TCaptureListener = procedure(Player: integer; Samples: PSmallInt; Count: integer; SampleRate: double) of object;

  TSmallIntArray = array [0..(MaxInt div SizeOf(SmallInt))-1] of SmallInt;
  PSmallIntArray = ^TSmallIntArray;

  function AudioInputProcessor(): TAudioInputProcessor;

var
  CaptureListener: TCaptureListener = nil;

implementation

uses
  UGraphic,
  ULanguage,
  UMicGuard,
  UUsdxPhone,
  ULog,
  UNote;

var
  singleton_AudioInputProcessor : TAudioInputProcessor = nil;

{ Global }

function AudioInputProcessor(): TAudioInputProcessor;
begin
  if singleton_AudioInputProcessor = nil then
    singleton_AudioInputProcessor := TAudioInputProcessor.create();

  result := singleton_AudioInputProcessor;
end;

{ TAudioInputDevice }

destructor TAudioInputDevice.Destroy;
begin
  Stop();
  CaptureChannel := nil;
  FreeAndNil(AudioFormat);
  inherited Destroy;
end;

function TAudioInputDevice.ChannelLabel(ChannelIndex: integer): UTF8String;
begin
  Result := IntToStr(ChannelIndex+1);
  if (ChannelIndex >= 0) and (ChannelIndex <= High(ChannelName)) and
     (ChannelName[ChannelIndex] <> '') then
    Result := Result + ': ' + ChannelName[ChannelIndex];
end;

procedure TAudioInputDevice.LinkCaptureBuffer(ChannelIndex: integer; Sound: TCaptureBuffer);
var
  OldSound: TCaptureBuffer;
begin
  // check bounds
  if ((ChannelIndex < 0) or (ChannelIndex > High(CaptureChannel))) then
    Exit;

  // reset previously assigned (old) capture-buffer
  OldSound := CaptureChannel[ChannelIndex];
  if (OldSound <> nil) then
  begin
    OldSound.StopCapture();
  end;

  // set audio-format of new capture-buffer
  if (Sound <> nil) then
  begin
    Sound.StartCapture(AudioFormat);
  end;

  // replace old with new buffer (Note: Sound might be nil)
  CaptureChannel[ChannelIndex] := Sound;
end;

{ TSound }

constructor TCaptureBuffer.Create;
begin
  inherited;
  LogBuffer := TMemoryStream.Create;
  fAnalysisBufferLock := SDL_CreateMutex();
  AnalysisBufferSize := Length(AnalysisBuffer);
  fAnalysisDecimation := 1;
  fAnalysisRate := 44100;
  PlayerIndex := -1;
  Gain := 1;
end;

destructor TCaptureBuffer.Destroy;
begin
  FreeAndNil(LogBuffer);
  FreeAndNil(fVoiceStream);
  FreeAndNil(fAudioFormat);
  SDL_UnlockMutex(fAnalysisBufferLock);
  SDL_DestroyMutex(fAnalysisBufferLock);
  fAnalysisBufferLock:=nil;
  inherited;
end;

procedure TCaptureBuffer.LockAnalysisBuffer();
begin
  SDL_LockMutex(fAnalysisBufferLock);
end;

procedure TCaptureBuffer.UnlockAnalysisBuffer();
begin
  SDL_UnlockMutex(fAnalysisBufferLock);
end;

procedure TCaptureBuffer.Clear;
begin
  if assigned(LogBuffer) then
    LogBuffer.Clear;
  ClearAnalysisBuffer;
end;

procedure TCaptureBuffer.ClearAnalysisBuffer;
begin
  LockAnalysisBuffer();
  FillChar(AnalysisBuffer[0], Length(AnalysisBuffer) * SizeOf(SmallInt), 0);
  UnlockAnalysisBuffer();
end;

procedure TCaptureBuffer.ProcessNewBuffer(Buffer: PByteArray; BufferSize: integer);
var
  SampleOffset: integer;
  SampleCount:  integer;
  Samples:      PSmallIntArray;
  Decimated:    array of SmallInt;
  i, j:         integer;
begin
  // apply software boost
  BoostBuffer(Buffer, BufferSize);

  // voice passthrough (send data to playback-device)
  if (assigned(fVoiceStream)) then
    fVoiceStream.WriteData(Buffer, BufferSize);

  // we assume that samples are in S16Int format
  // TODO: support float too
  if (AudioFormat.Format <> asfS16) then
    Exit;

  // process BufferArray
  Samples := PSmallIntArray(Buffer);
  SampleCount := BufferSize div SizeOf(SmallInt);

  if Assigned(CaptureListener) and (PlayerIndex >= 0) then
    CaptureListener(PlayerIndex, PSmallInt(Buffer), SampleCount, AudioFormat.SampleRate);

  // average high capture rates down (see fAnalysisDecimation)
  if (fAnalysisDecimation > 1) then
  begin
    SetLength(Decimated, SampleCount div fAnalysisDecimation + 1);
    j := 0;
    for i := 0 to SampleCount-1 do
    begin
      Inc(fDecimationSum, Samples^[i]);
      Inc(fDecimationCount);
      if (fDecimationCount = fAnalysisDecimation) then
      begin
        Decimated[j] := fDecimationSum div fAnalysisDecimation;
        Inc(j);
        fDecimationSum := 0;
        fDecimationCount := 0;
      end;
    end;
    Samples := PSmallIntArray(@Decimated[0]);
    SampleCount := j;
  end;

  // check if we have more new samples than we can store
  SampleOffset := 0;
  if (SampleCount > Length(AnalysisBuffer)) then
  begin
    // discard the oldest of the new samples
    SampleOffset := SampleCount - Length(AnalysisBuffer);
    SampleCount := Length(AnalysisBuffer);
  end;

  LockAnalysisBuffer();
  try

    // move old samples to the beginning of the array (if necessary)
    for i := 0 to High(AnalysisBuffer)-SampleCount do
      AnalysisBuffer[i] := AnalysisBuffer[i+SampleCount];

    // copy new samples to analysis buffer
    if (SampleCount > 0) then
    begin
      Move(Samples^[SampleOffset], AnalysisBuffer[Length(AnalysisBuffer)-SampleCount],
           SampleCount * SizeOf(SmallInt));
    end;

  finally
    UnlockAnalysisBuffer();
  end;

  // save capture-data to BufferLong if enabled
  if (Ini.SavePlayback = 1) then
  begin
    // this is just for debugging (approx 15MB per player for a 3min song!!!)
    // For an in-game replay-mode we need to compress data so we do not
    // waste that much memory. Maybe ogg-vorbis with voice-preset in fast-mode?
    // Or we could use a faster but not that efficient lossless compression.
    LogBuffer.Write(Buffer^, BufferSize);
  end;
end;

function TCaptureBuffer.FetchPhone(): boolean;
begin
  Result := (PlayerIndex >= 0) and UsdxPhone.Fenster(PlayerIndex, @AnalysisBuffer[0], Length(AnalysisBuffer));
end;

function TCaptureBuffer.Newest(Samples: PSmallInt; out Rate: double): boolean;
begin
  LockAnalysisBuffer();
  try
    Result := true;
    if FetchPhone() then
      Rate := HANDY_RATE
    else if Assigned(fAudioFormat) then
      Rate := AudioFormat.SampleRate / fAnalysisDecimation
    else
      Exit(false); // neither a mic nor a phone
    Move(AnalysisBuffer[0], Samples^, SizeOf(AnalysisBuffer));
  finally
    UnlockAnalysisBuffer();
  end;
end;

procedure TCaptureBuffer.AnalyzeBuffer;
var
  Volume:      single;
  MaxVolume:   single;
  SampleIndex: integer;
  Threshold:   single;
begin
  ToneValid := false;
  ToneAbs := -1;
  Tone    := -1;

  LockAnalysisBuffer();
  try
    if FetchPhone() then
      fAnalysisRate := HANDY_RATE
    else if Assigned(fAudioFormat) then
      fAnalysisRate := AudioFormat.SampleRate / fAnalysisDecimation
    else
      Exit; // neither a mic nor a phone

    // find maximum volume across the analysis buffer
    MaxVolume := 0;
    for SampleIndex := 0 to AnalysisBufferSize - 1 do
    begin
      Volume := Abs(AnalysisBuffer[SampleIndex]) / -Low(Smallint);
      if Volume > MaxVolume then
         MaxVolume := Volume;
    end;

    Threshold := IThresholdVals[Ini.ThresholdIndex];

    // check if signal has an acceptable volume (ignore background-noise)
    // and if it is not just the song from the loudspeakers
    if (MaxVolume >= Threshold) and MicGuard.IsVoice(PlayerIndex, @AnalysisBuffer[0], AnalysisBufferSize, fAnalysisRate) then
    begin
      // analyse the current voice pitch
      //ToneValid := AnalyzePitch(PDA_AMDF);
      //Write('AMDF: ',ToneAbs:2,' (f: ',Frequencies[ToneAbs]:7:2,' Hz)');
      //Write(Tone:2);
      ToneValid := AnalyzePitch(PDA_CAMDF);
      //Writeln('   /   CAMDF: ',ToneAbs:2,' (f: ',Frequencies[ToneAbs]:7:2,' Hz)');
      //Writeln(' ',Tone:2);
    end;

  finally
    UnlockAnalysisBuffer();
  end;
end;

function TCaptureBuffer.ArrayIndexOfMinimum(const AValues: array of real): Integer;
var
  LValIdx: Integer;
  LMinIdx: Integer = 0;
begin
  if Length(AValues) = 0 then Exit(-1);

  for LValIdx := 1 to High(AValues) do
    if AValues[LValIdx] <= AValues[LMinIdx] then
      LMinIdx := LValIdx;

  Result := LMinIdx;
end;

procedure TCaptureBuffer.SetFrequenciesAndDelays;
var
  ToneIndex:    integer;
begin
  for ToneIndex := 0 to NumHalftones-1 do
  begin
    // Freq(ToneIndex) = 440 Hz * 2^((ToneIndex-33)/12) --> Freq(ToneIndex=0) = 65.4064 Hz = C2
    Frequencies[ToneIndex] := BaseToneFreq * Power(2, (ToneIndex-33)/12);
    FractionalDelays[ToneIndex] := AnalysisRate/Frequencies[ToneIndex];
    Delays[ToneIndex] := Round(FractionalDelays[ToneIndex]);
  end;
end;

function TCaptureBuffer.AnalyzePitch(PDA: TPDAType): boolean;
var
  Correlation: TCorrelationArray;
begin
  // prepare to analyze
  SetFrequenciesAndDelays;

  // analyze halftones
  // Note: at the lowest tone (~65 Hz) and a buffer-size of 4096
  // at 44.1 (or 48 kHz) only 6 (or 5) samples are compared, this might be
  // too few samples -> use a bigger buffer-size
  case PDA of
    PDA_AMDF:
      begin
        Correlation := AverageMagnitudeDifference();
        ToneAbs := ArrayIndexOfMinimum(Correlation);
      end;
    PDA_CAMDF:
      begin
        Correlation := CircularAverageMagnitudeDifference();
        ToneAbs := ArrayIndexOfMinimum(Correlation);
      end;
  end;

  Tone := ToneAbs mod 12;
  Result := true;
end;

// Average Magnitude Difference Function (AMDF) is defined as
//   D(\tau)=\frac{1}{N-\tau-1}\sum_{n=0}^{N-\tau-1}|x(n) - x(n+\tau)|
// where \tau = Delay, n = SampleIndex, N = AnalysisBufferSize, x = AnalysisBuffer
// See: Equation (1) in http://www.utdallas.edu/~hxb076000/citing_papers/Muhammad%20Extended%20Average%20Magnitude%20Difference.pdf
function TCaptureBuffer.AverageMagnitudeDifference(): TCorrelationArray;
var
  ToneIndex:   integer;
  Correlation: TCorrelationArray;
  SampleIndex: integer; // index of sample to analyze
begin
  // accumulate the magnitude differences for samples in AnalysisBuffer
  for ToneIndex := 0 to NumHalftones-1 do
    begin
      Correlation[ToneIndex] := 0;
      for SampleIndex := 0 to (AnalysisBufferSize-Delays[ToneIndex]-1) do
      begin
        Correlation[ToneIndex] := Correlation[ToneIndex] + Abs(AnalysisBuffer[SampleIndex] - AnalysisBuffer[SampleIndex+Delays[ToneIndex]]);
      end;
      Correlation[ToneIndex] := Correlation[ToneIndex] / (AnalysisBufferSize-Delays[ToneIndex]-1);
    end;

  // return average magnitude difference
  Result := Correlation;
end;


// Circular Average Magnitude Difference Function (CAMDF) is defined as
//   D_C(\tau)=\sum_{n=0}^{N-1}|x(mod(n+\tau, N)) - x(n)|
// where \tau = Delay, n = SampleIndex, N = AnalysisBufferSize, x = AnalysisBuffer
// See: Equation (4) in http://www.utdallas.edu/~hxb076000/citing_papers/Muhammad%20Extended%20Average%20Magnitude%20Difference.pdf
// The delay \tau is fractional: x(n+\tau) is linearly interpolated between
// its two neighbouring samples. Whole-sample delays are off by up to half a
// sample, which at 16 kHz is ~3% (half a semitone) for the highest notes.
function TCaptureBuffer.CircularAverageMagnitudeDifference(): TCorrelationArray;
var
  ToneIndex:   integer;
  Correlation: TCorrelationArray;
  SampleIndex: integer; // index of sample to analyze
  Delay:       integer; // whole part of the delay
  Frac:        real;    // fractional part of the delay
  Mask:        integer;
  Delayed:     real;
begin
  // Suggestion for calculation efficiency improvement from deuteragenie:
  // Replacing 'i mod buffersize' by 'i & (buffersize-1)' when i is positive and buffersize is a power of two should speed the modulo compuation by 5x-10x
  Mask := AnalysisBufferSize-1;
  // accumulate the magnitude differences for samples in AnalysisBuffer
  for ToneIndex := 0 to NumHalftones-1 do
  begin
    Correlation[ToneIndex] := 0;
    Delay := Trunc(FractionalDelays[ToneIndex]);
    Frac := FractionalDelays[ToneIndex] - Delay;
    for SampleIndex := 0 to (AnalysisBufferSize-1) do
    begin
      Delayed := (1-Frac) * AnalysisBuffer[(SampleIndex+Delay) and Mask] +
                 Frac * AnalysisBuffer[(SampleIndex+Delay+1) and Mask];
      Correlation[ToneIndex] := Correlation[ToneIndex] + Abs(Delayed - AnalysisBuffer[SampleIndex]);
    end;
    Correlation[ToneIndex] := Correlation[ToneIndex] / AnalysisBufferSize;
  end;

  // return circular average magnitude difference
  Result := Correlation;
end;

function TCaptureBuffer.MaxSampleVolume: single;
var
  lSampleIndex: integer;
  lMaxVol:      longint;
begin;
  LockAnalysisBuffer();
  try
    lMaxVol := 0;
    for lSampleIndex := 0 to High(AnalysisBuffer) do
    begin
      if Abs(AnalysisBuffer[lSampleIndex]) > lMaxVol then
        lMaxVol := Abs(AnalysisBuffer[lSampleIndex]);
    end;
  finally
    UnlockAnalysisBuffer();
  end;

  result := lMaxVol / -Low(Smallint);
end;

const
  ToneStrings: array[0..11] of string = (
    'C', 'C#', 'D', 'D#', 'E', 'F', 'F#', 'G', 'G#', 'A', 'A#', 'B'
  );

function TCaptureBuffer.GetToneString: string;
begin
  if (ToneValid) then
    Result := ToneStrings[Tone] + IntToStr(ToneAbs div 12 + 2)
  else
    Result := '-';
end;

function TCaptureBuffer.TotalGain: single;
begin
  Result := Gain * (1 shl EnsureRange(Ini.MicBoost, 0, 3));
end;

procedure TCaptureBuffer.BoostBuffer(Buffer: PByteArray; Size: integer);
const
  KNEE = 0.7 * High(Smallint);
  REST = 0.3 * High(Smallint);
var
  i:            integer;
  Value, Boost: single;
  SampleBuffer: PSmallIntArray; // buffer handled as array of samples
begin
  Boost := TotalGain;

  // at the moment we will boost SInt16 data only
  if (AudioFormat.Format <> asfS16) or (Abs(Boost - 1) < 0.001) then
    Exit;

  SampleBuffer := PSmallIntArray(Buffer);
  for i := 0 to Size div AudioFormat.FrameSize - 1 do
  begin
    Value := SampleBuffer^[i] * Boost;
    // loud peaks are rounded and not cut off, the pitch stays clear
    if (Abs(Value) > KNEE) then
      Value := Sign(Value) * (KNEE + REST * Tanh(Min(10, (Abs(Value) - KNEE) / REST)));
    SampleBuffer^[i] := Round(Value);
  end;
end;

procedure TCaptureBuffer.StartCapture(Format: TAudioFormatInfo);
begin
  // free old audio-format info
  FreeAndNil(fAudioFormat);
  // copy the new input-device audio-format ...
  fAudioFormat := Format.Copy;
  // and adjust it because capture buffers are always mono
  fAudioFormat.Channels := 1;

  // keep the analysis rate in the 44.1-88.2 kHz range (see fAnalysisDecimation)
  fAnalysisDecimation := Max(1, Trunc(fAudioFormat.SampleRate / 44100));
  fDecimationSum := 0;
  fDecimationCount := 0;

  if (Ini.VoicePassthrough = 1) then
  begin
    // TODO: map odd players to the left and even players to the right speaker
    fVoiceStream := AudioPlayback.CreateVoiceStream(fAudioFormat);
  end;
end;

procedure TCaptureBuffer.StopCapture();
begin
  FreeAndNil(fVoiceStream);
end;

{ TAudioInputProcessor }

constructor TAudioInputProcessor.Create;
var
  i: integer;
begin
  inherited;
  SetLength(Sound, UIni.IMaxPlayerCount);
  for i := 0 to High(Sound) do
  begin
    Sound[i] := TCaptureBuffer.Create;
    Sound[i].PlayerIndex := i;
  end;
end;

destructor TAudioInputProcessor.Destroy;
var
  i: integer;
begin
  for i := 0 to High(Sound) do
    Sound[i].Free;
  SetLength(Sound, 0);
  inherited;
end;

// updates InputDeviceConfig with current input-device information
// See: TIni.LoadInputDeviceCfg()
procedure TAudioInputProcessor.UpdateInputDeviceConfig;
var
  deviceIndex:    integer;
  newDevice:      boolean;
  deviceIniIndex: integer;
  deviceCfg:      PInputDeviceConfig;
  device:         TAudioInputDevice;
  channelCount:   integer;
  channelIndex:   integer;
  i:              integer;
  seedCfg:        TInputDeviceConfig;
  newDevices:     array of integer; // DeviceList indices not in the config yet
  usedPlayers:    array of integer;

  function PlayerUsed(Player: integer): boolean;
  var
    j: integer;
  begin
    Result := false;
    for j := 0 to High(usedPlayers) do
      if (usedPlayers[j] = Player) then
        Exit(true);
  end;

begin
  newDevices := nil;
  usedPlayers := nil;

  // Input devices - append detected soundcards
  for deviceIndex := 0 to High(DeviceList) do
  begin
    newDevice := true;
    //Search for Card in List
    for deviceIniIndex := 0 to High(Ini.InputDeviceConfig) do
    begin
      deviceCfg := @Ini.InputDeviceConfig[deviceIniIndex];
      device := DeviceList[deviceIndex];

      if (deviceCfg.Name = Trim(device.Name)) then
      begin
        newDevice := false;

        // store highest channel index as an offset for the new channels
        channelIndex := High(deviceCfg.ChannelToPlayerMap);
        // add missing channels or remove non-existing ones
        SetLength(deviceCfg.ChannelToPlayerMap, device.AudioFormat.Channels);
        // assign added channels to no player
        for i := channelIndex+1 to High(deviceCfg.ChannelToPlayerMap) do
        begin
          deviceCfg.ChannelToPlayerMap[i] := CHANNEL_OFF;
        end;

        // associate ini-index with device
        device.CfgIndex := deviceIniIndex;
        break;
      end;
    end;

    //If not in List -> Add
    if newDevice then
    begin
      // resize list
      SetLength(Ini.InputDeviceConfig, Length(Ini.InputDeviceConfig)+1);
      deviceCfg := @Ini.InputDeviceConfig[High(Ini.InputDeviceConfig)];
      device := DeviceList[deviceIndex];

      // associate ini-index with device
      device.CfgIndex := High(Ini.InputDeviceConfig);

      deviceCfg.Name := Trim(device.Name);
      deviceCfg.Latency := LATENCY_AUTODETECT;

      channelCount := device.AudioFormat.Channels;
      SetLength(deviceCfg.ChannelToPlayerMap, channelCount);

      for channelIndex := 0 to channelCount-1 do
      begin
        // Do not set any default on first start of USDX.
        // Otherwise most probably the wrong device (internal sound card)
        // will be selected.
        // It is better to force the user to configure the mics himself.
        deviceCfg.ChannelToPlayerMap[channelIndex] := CHANNEL_OFF;
      end;

      SetLength(newDevices, Length(newDevices)+1);
      newDevices[High(newDevices)] := deviceIndex;
    end;
  end;

  if (Length(newDevices) = 0) then
    Exit;

  // players already on a present device of this backend
  for deviceIndex := 0 to High(DeviceList) do
  begin
    deviceCfg := @Ini.InputDeviceConfig[DeviceList[deviceIndex].CfgIndex];
    for channelIndex := 0 to High(deviceCfg.ChannelToPlayerMap) do
    begin
      if (deviceCfg.ChannelToPlayerMap[channelIndex] <> CHANNEL_OFF) then
      begin
        SetLength(usedPlayers, Length(usedPlayers)+1);
        usedPlayers[High(usedPlayers)] := deviceCfg.ChannelToPlayerMap[channelIndex];
      end;
    end;
  end;

  // A new device known under another audio input backend (e.g. after
  // switching from PortAudio to SDL) takes over its player assignment,
  // except for players that already have a microphone here.
  for i := 0 to High(newDevices) do
  begin
    deviceCfg := @Ini.InputDeviceConfig[DeviceList[newDevices[i]].CfgIndex];
    if not Ini.FindInputDeviceConfigInOtherBackends(deviceCfg.Name, seedCfg) then
      continue;
    for channelIndex := 0 to Min(Length(deviceCfg.ChannelToPlayerMap), Length(seedCfg.ChannelToPlayerMap))-1 do
    begin
      if (seedCfg.ChannelToPlayerMap[channelIndex] = CHANNEL_OFF) or
         PlayerUsed(seedCfg.ChannelToPlayerMap[channelIndex]) then
        continue;
      deviceCfg.ChannelToPlayerMap[channelIndex] := seedCfg.ChannelToPlayerMap[channelIndex];
      SetLength(usedPlayers, Length(usedPlayers)+1);
      usedPlayers[High(usedPlayers)] := seedCfg.ChannelToPlayerMap[channelIndex];
    end;
    deviceCfg.Latency := seedCfg.Latency;
    Log.LogStatus('Took over the player assignment of "' + deviceCfg.Name +
        '" from another audio input backend', 'UpdateInputDeviceConfig');
  end;
end;

function TAudioInputProcessor.ValidateSettings: integer;
var
  I, J: integer;
  PlayerID: integer;
  MaxPlayerID: integer;
  PlayerMap: array [0 .. UIni.IMaxPlayerCount - 1] of boolean;
  InputDevice: TAudioInputDevice;
  InputDeviceCfg: PInputDeviceConfig;
begin
  MaxPlayerID := Length(PlayerMap);

  // mark all players as unassigned
  for I := 0 to High(PlayerMap) do
    PlayerMap[I] := false;

  // iterate over all active devices
  for I := 0 to High(DeviceList) do
  begin
    InputDevice := DeviceList[I];
    InputDeviceCfg := @Ini.InputDeviceConfig[InputDevice.CfgIndex];
    // iterate over all channels of the current devices
    for J := 0 to High(InputDeviceCfg.ChannelToPlayerMap) do
    begin
      // get player that was mapped to the current device channel
      PlayerID := InputDeviceCfg.ChannelToPlayerMap[J];
      if (PlayerID <> CHANNEL_OFF) then
      begin
        // avoid out-of-bounds access when switching between game versions with different max player counts
        if (PlayerID < 1) or (PlayerID > MaxPlayerID) then
          continue;

        // check if player is already assigned to another device/channel
        if (PlayerMap[PlayerID - 1]) then
        begin
          Result := PlayerID;
          Exit;
        end;

        // mark player as assigned to a device
        PlayerMap[PlayerID - 1] := true;
      end;
    end;
  end;
  Result := 0;
end;

function TAudioInputProcessor.CheckPlayersConfig(PlayerCount: cardinal;
  var PlayerState: TBooleanDynArray): integer;
var
  DeviceIndex:  integer;
  ChannelIndex: integer;
  Device:       TAudioInputDevice;
  DeviceCfg:    PInputDeviceConfig;
  PlayerIndex:  integer;
  I: integer;
begin
  SetLength(PlayerState, PlayerCount);
  // set all entries to "not configured"
  for I := 0 to High(PlayerState) do
  begin
    PlayerState[I] := false;
  end;

  // check each used device
  for DeviceIndex := 0 to High(AudioInputProcessor.DeviceList) do
  begin
    Device := AudioInputProcessor.DeviceList[DeviceIndex];
    if not assigned(Device) then
      continue;
    DeviceCfg := @Ini.InputDeviceConfig[Device.CfgIndex];

    // check if device is used
    for ChannelIndex := 0 to High(DeviceCfg.ChannelToPlayerMap) do
    begin
      PlayerIndex := DeviceCfg.ChannelToPlayerMap[ChannelIndex] - 1;
      if (PlayerIndex >= 0) and (PlayerIndex < PlayerCount) then
        PlayerState[PlayerIndex] := true;
    end;
  end;

  Result := 0;
  for I := 0 to High(PlayerState) do
  begin
    if UsdxPhone.Aktiv(I) then
      PlayerState[I] := true;
    if (PlayerState[I] = false) then
    begin
      Result := I + 1;
      Break;
    end;
  end;
end;

function TAudioInputProcessor.CheckPlayersConfig(PlayerCount: cardinal): integer;
var
  PlayerState: TBooleanDynArray;
begin
  Result := CheckPlayersConfig(PlayerCount, PlayerState);
end;

function TAudioInputProcessor.HasMissingDevices(PlayerCount: integer): boolean;
var
  CfgIndex:     integer;
  ChannelIndex: integer;
  DeviceIndex:  integer;
  Player:       integer;
  Used, Found:  boolean;
begin
  Result := false;

  for CfgIndex := 0 to High(Ini.InputDeviceConfig) do
  begin
    Used := false;
    for ChannelIndex := 0 to High(Ini.InputDeviceConfig[CfgIndex].ChannelToPlayerMap) do
    begin
      Player := Ini.InputDeviceConfig[CfgIndex].ChannelToPlayerMap[ChannelIndex];
      // somebody who sings with a phone does not miss his local mic
      if (Player >= 1) and (Player <= PlayerCount) and not UsdxPhone.Aktiv(Player - 1) then
        Used := true;
    end;
    if not Used then
      continue;

    Found := false;
    for DeviceIndex := 0 to High(DeviceList) do
    begin
      if assigned(DeviceList[DeviceIndex]) and (DeviceList[DeviceIndex].CfgIndex = CfgIndex) then
        Found := true;
    end;

    if not Found then
    begin
      Result := true;
      Exit;
    end;
  end;
end;

function TAudioInputProcessor.DelayOffset(Player: integer): integer;
var
  D, C: integer;
begin
  Result := 0;
  for D := 0 to High(DeviceList) do
    if Assigned(DeviceList[D]) then
      with Ini.InputDeviceConfig[DeviceList[D].CfgIndex] do
        for C := 0 to High(ChannelToPlayerMap) do
          if (ChannelToPlayerMap[C] = Player + 1) then
            Exit(Offset);
end;

function TAudioInputProcessor.DisconnectedPlayers(PlayerCount: integer): cardinal;
var
  DeviceIndex:  integer;
  ChannelIndex: integer;
  Device:       TAudioInputDevice;
  DeviceCfg:    PInputDeviceConfig;
  Player:       integer;
begin
  Result := 0;

  for DeviceIndex := 0 to High(DeviceList) do
  begin
    Device := DeviceList[DeviceIndex];
    if (not assigned(Device)) or (not Device.Disconnected) then
      continue;

    DeviceCfg := @Ini.InputDeviceConfig[Device.CfgIndex];
    for ChannelIndex := 0 to High(DeviceCfg.ChannelToPlayerMap) do
    begin
      Player := DeviceCfg.ChannelToPlayerMap[ChannelIndex];
      if (Player >= 1) and (Player <= PlayerCount) and (Player <= 32) and not UsdxPhone.Aktiv(Player - 1) then
        Result := Result or (cardinal(1) shl (Player - 1));
    end;
  end;
end;

{*
 * Handles captured microphone input data.
 * Params:
 *   Buffer - buffer of signed 16bit interleaved stereo PCM-samples.
 *     Interleaved means that a right-channel sample follows a left-
 *     channel sample and vice versa (0:left[0],1:right[0],2:left[1],...).
 *   Length - number of bytes in Buffer
 *   InputDevice - device the data was captured from
 *}
procedure TAudioInputProcessor.HandleMicrophoneData(Buffer: PByteArray; Size: integer; InputDevice: TAudioInputDevice);
var
  MultiChannelBuffer:      PByteArray;  // buffer handled as array of bytes (offset relative to channel)
  SingleChannelBuffer:     PByteArray;  // temporary buffer for new samples per channel
  SingleChannelBufferSize: integer;
  ChannelIndex:            integer;
  CaptureChannel:          TCaptureBuffer;
  AudioFormat:             TAudioFormatInfo;
  SampleSize:              integer;
  SamplesPerChannel:       integer;
  i:                       integer;
  SourcePtr:               PByte;
  DestPtr:                 PByte;
begin
  AudioFormat := InputDevice.AudioFormat;
  if (AudioFormat = nil) then
    Exit;

  SampleSize := AudioSampleSize[AudioFormat.Format];
  if (SampleSize <= 0) or (AudioFormat.FrameSize <= 0) then
    Exit;

  SamplesPerChannel := Size div AudioFormat.FrameSize;
  if (SamplesPerChannel <= 0) then
    Exit;

  SingleChannelBufferSize := SamplesPerChannel * SampleSize;
  if (SingleChannelBufferSize <= 0) then
    Exit;

  GetMem(SingleChannelBuffer, SingleChannelBufferSize);
  try
    // process channels
    for ChannelIndex := 0 to High(InputDevice.CaptureChannel) do
    begin
      CaptureChannel := InputDevice.CaptureChannel[ChannelIndex];
      // check if a capture buffer was assigned, otherwise there is nothing to do
      if (CaptureChannel <> nil) then
      begin
        // Use pointer arithmetic instead of open-array indexing to avoid range
        // checks on bogus channel layouts reported by some devices.
        MultiChannelBuffer := Buffer;
        SourcePtr := PByte(MultiChannelBuffer);
        Inc(SourcePtr, ChannelIndex * SampleSize);

        DestPtr := PByte(SingleChannelBuffer);

        // separate channel-data from interleaved multi-channel (e.g. stereo) data
        for i := 0 to SamplesPerChannel-1 do
        begin
          Move(SourcePtr^, DestPtr^, SampleSize);
          Inc(SourcePtr, AudioFormat.FrameSize);
          Inc(DestPtr, SampleSize);
        end;
        CaptureChannel.ProcessNewBuffer(SingleChannelBuffer, SingleChannelBufferSize);
      end;
    end;
  finally
    FreeMem(SingleChannelBuffer);
  end;
end;

{ TAudioInputBase }

function TAudioInputBase.FinalizeRecord: boolean;
var
  i: integer;
begin
  for i := 0 to High(AudioInputProcessor.DeviceList) do
    AudioInputProcessor.DeviceList[i].Free();
  AudioInputProcessor.DeviceList := nil;
  SeenDeviceNames := nil;
  Result := true;
end;

procedure TAudioInputBase.PrepareDeviceScan(AScanMode: TAudioInputScanMode);
begin
  ScanMode := AScanMode;
  SeenDeviceNames := nil;
  LastError := '';
end;

function TAudioInputBase.GetLastError(): UTF8String;
begin
  Result := LastError;
end;

function TAudioInputBase.GetFoundDeviceCount(): integer;
begin
  // every enumerated input device passes UnifyDeviceName() before probing
  Result := Length(SeenDeviceNames);
end;

function TAudioInputBase.BackendKnownUnavailable(const Id: UTF8String; out Reason: UTF8String): boolean;
begin
  // unknown until the backend is started
  Reason := '';
  Result := false;
end;

function TAudioInputBase.IsDeviceAssigned(const name: UTF8String): boolean;
var
  DeviceIniIndex: integer;
  ChannelIndex: integer;
  DeviceCfg: PInputDeviceConfig;
begin
  Result := false;

  for DeviceIniIndex := 0 to High(Ini.InputDeviceConfig) do
  begin
    DeviceCfg := @Ini.InputDeviceConfig[DeviceIniIndex];
    if (DeviceCfg.Name <> Trim(name)) then
      continue;

    for ChannelIndex := 0 to High(DeviceCfg.ChannelToPlayerMap) do
    begin
      if (DeviceCfg.ChannelToPlayerMap[ChannelIndex] <> CHANNEL_OFF) then
      begin
        Result := true;
        Exit;
      end;
    end;

    Exit;
  end;
end;

function TAudioInputBase.IsDeviceKnown(const name: UTF8String): boolean;
var
  DeviceIniIndex: integer;
begin
  Result := false;
  for DeviceIniIndex := 0 to High(Ini.InputDeviceConfig) do
  begin
    if (Ini.InputDeviceConfig[DeviceIniIndex].Name = Trim(name)) then
    begin
      Result := true;
      Exit;
    end;
  end;
end;

function TAudioInputBase.ShouldProbeDevice(const name: UTF8String): boolean;
var
  OtherCfg: TInputDeviceConfig;
begin
  // A device this backend has not seen yet is also opened if it has players
  // under another backend: UpdateInputDeviceConfig takes them over (e.g. after
  // a fallback at start to a backend that was never set up).
  Result := (ScanMode = aimFull) or IsDeviceAssigned(name) or
      (not IsDeviceKnown(name) and Ini.FindInputDeviceConfigInOtherBackends(Trim(name), OtherCfg));
end;

{*
 * Start capturing on all used input-device.
 *}
procedure TAudioInputBase.CaptureStart;
var
  S:            integer;
  DeviceIndex:  integer;
  ChannelIndex: integer;
  Device:       TAudioInputDevice;
  DeviceCfg:    PInputDeviceConfig;
  DeviceUsed:   boolean;
  Player:       integer;
  FailedDevices: UTF8String;
begin
  if (Started) then
    CaptureStop();

  FailedDevices := '';

  // reset buffers
  for S := 0 to High(AudioInputProcessor.Sound) do
    AudioInputProcessor.Sound[S].Clear;

  // start capturing on each used device
  for DeviceIndex := 0 to High(AudioInputProcessor.DeviceList) do
  begin
    Device := AudioInputProcessor.DeviceList[DeviceIndex];
    if not assigned(Device) then
      continue;
    DeviceCfg := @Ini.InputDeviceConfig[Device.CfgIndex];

    DeviceUsed := false;

    // check if device is used
    for ChannelIndex := 0 to High(DeviceCfg.ChannelToPlayerMap) do
    begin
      Player := DeviceCfg.ChannelToPlayerMap[ChannelIndex] - 1;
      if (Player < 0) or (Player >= PlayersPlay) then
      begin
        Device.LinkCaptureBuffer(ChannelIndex, nil);
      end
      else
      begin
        Device.LinkCaptureBuffer(ChannelIndex, AudioInputProcessor.Sound[Player]);
        AudioInputProcessor.Sound[Player].Gain := 1;
        if (Ini.MicGainAuto = 1) and (ChannelIndex <= High(DeviceCfg.Gain)) then
          AudioInputProcessor.Sound[Player].Gain := DeviceCfg.Gain[ChannelIndex];
        DeviceUsed := true;
      end;
    end;

    // start device if used
    if (DeviceUsed) then
    begin
      Device.LastError := '';
      if not Device.Start() then
      begin
        Log.LogError('Could not start "' + Device.Name + '": ' + Device.LastError, 'TAudioInputBase.CaptureStart');
        if (FailedDevices <> '') then
          FailedDevices := FailedDevices + ', ';
        FailedDevices := FailedDevices + '"' + Device.Name + '"';
        if (Device.LastError <> '') then
          FailedDevices := FailedDevices + ' (' + Device.LastError + ')';
      end;
    end;
  end;

  // The other players keep working; tell the user which mic is silent.
  if (FailedDevices <> '') and assigned(ScreenPopupError) then
    ScreenPopupError.ShowPopup(Format(Language.Translate('AUDIO_INPUT_ERROR_DEVICE_START'), [FailedDevices]));

  Started := true;
end;

{*
 * Stop input-capturing on all soundcards.
 *}
procedure TAudioInputBase.CaptureStop;
var
  DeviceIndex:  integer;
  ChannelIndex: integer;
  Device:       TAudioInputDevice;
  DeviceCfg:    PInputDeviceConfig;
begin
  for DeviceIndex := 0 to High(AudioInputProcessor.DeviceList) do
  begin
    Device := AudioInputProcessor.DeviceList[DeviceIndex];
    if not assigned(Device) then
      continue;

    Device.Stop();

    // disconnect capture buffers
    DeviceCfg := @Ini.InputDeviceConfig[Device.CfgIndex];
    for ChannelIndex := 0 to High(DeviceCfg.ChannelToPlayerMap) do
      Device.LinkCaptureBuffer(ChannelIndex, nil);
  end;

  Started := false;
end;

procedure TAudioInputBase.CheckDevices;
begin
  // backends that can detect and recover lost devices override this
end;

function TAudioInputBase.UnifyDeviceName(const name: UTF8String; deviceIndex: integer): UTF8String;
var
  count: integer; // count of devices with this name

  function IsDuplicate(const name: UTF8String): boolean;
  var
    i: integer;
  begin
    Result := false;
    // search already seen devices with same description
    for i := 0 to High(SeenDeviceNames) do
    begin
      if (SeenDeviceNames[i] = name) then
      begin
        Result := true;
        Break;
      end;
    end;
  end;

begin
  count := 1;
  result := name;

  // if there is another device with the same ID, search for an available name
  while (IsDuplicate(result)) do
  begin
    Inc(count);
    // set description
    result := name + ' ('+IntToStr(count)+')';
  end;

  SetLength(SeenDeviceNames, Length(SeenDeviceNames) + 1);
  SeenDeviceNames[High(SeenDeviceNames)] := result;
end;

end.
