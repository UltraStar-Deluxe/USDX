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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/media/UAudioPlayback_SDL.pas $
 * $Id: UAudioPlayback_SDL.pas 2475 2010-06-10 18:27:53Z brunzelchen $
 *}

unit UAudioPlayback_SDL;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

implementation

uses
  Classes,
  sdl2,
  SysUtils,
  UAudioPlayback_SoftMixer,
  UMediaCore_SDL,
  UMusic,
  ULog,
  UIni,
  UMain;

type
  TAudioPlayback_SDL = class(TAudioPlayback_SoftMixer)
    private
      Latency: double;
      DeviceID: TSDL_AudioDeviceID;
      DeviceSpec: TSDL_AudioSpec;  // format the mixer was set up for, used again for a reopen
      Running: boolean;            // started and not stopped
      DeviceLost: boolean;
      ReopenAttempts: integer;
      LastReopenTicks: UInt32;
      function EnumDevices(): boolean;
    protected
      function InitializeAudioPlaybackEngine(): boolean; override;
      function StartAudioPlaybackEngine(): boolean;      override;
      procedure StopAudioPlaybackEngine();               override;
      function FinalizeAudioPlaybackEngine(): boolean;   override;
      function GetLatency(): double;                     override;
    public
      function GetName: String;                          override;
      procedure CheckOutputDevice;                       override;
      procedure MixBuffers(dst, src: PByteArray; size: Cardinal; volume: Single); override;
  end;

  
{ TAudioPlayback_SDL }

procedure SDLAudioCallback(userdata: Pointer; stream: PByteArray; len: integer); cdecl;
var
  Engine: TAudioPlayback_SDL;
begin
  Engine := TAudioPlayback_SDL(userdata);
  Engine.AudioCallback(stream, len);
end;

function TAudioPlayback_SDL.GetName: String;
begin
  Result := 'SDL_Playback';
end;

function TAudioPlayback_SDL.EnumDevices(): boolean;
begin
  // Note: SDL does not provide Device-Selection capabilities (will be introduced in 1.3)
  ClearOutputDeviceList();
  SetLength(OutputDeviceList, 1);
  OutputDeviceList[0] := TAudioOutputDevice.Create();
  OutputDeviceList[0].Name := '[SDL Default-Device]';
  Result := true;
end;

function TAudioPlayback_SDL.InitializeAudioPlaybackEngine(): boolean;
var
  DesiredAudioSpec, ObtainedAudioSpec: TSDL_AudioSpec;
  Format: TAudioSampleFormat;
  SampleBufferSize: integer;
begin
  Result := false;

  EnumDevices();

  if (SDL_InitSubSystem(SDL_INIT_AUDIO) = -1) then
  begin
    Log.LogError('SDL_InitSubSystem failed!', 'TAudioPlayback_SDL.InitializeAudioPlaybackEngine');
    Exit;
  end;

  LogSDLAudioInfo(false);

  SampleBufferSize := IAudioOutputBufferSizeVals[Ini.AudioOutputBufferSizeIndex];
  if (SampleBufferSize <= 0) then
  begin
    // Automatic setting default
    // FIXME: too much glitches with 1024 samples
    SampleBufferSize := 2048; //1024;
  end;

  FillChar(DesiredAudioSpec, SizeOf(DesiredAudioSpec), 0);
  with DesiredAudioSpec do
  begin
    freq := 44100;
    format := AUDIO_S16SYS;
    channels := 2;
    samples := SampleBufferSize;
    callback := @SDLAudioCallback;
    userdata := Self;
  end;

  // Note: always use the "obtained" parameter, otherwise SDL might try to convert
  // the samples itself if the desired format is not available. This might lead
  // to problems if for example ALSA does not support 44100Hz and proposes 48000Hz.
  // Without the obtained parameter, SDL would try to convert 44.1kHz to 48kHz with
  // its crappy (non working) converter resulting in a wrong (too high) pitch.
  // A device id (not SDL_OpenAudio's fixed device 1) lets CheckOutputDevice open
  // a new device while the lost one is still open. Same allowed changes as
  // SDL_OpenAudio with an obtained spec, so the device keeps its buffer size.
  DeviceID := SDL_OpenAudioDevice(nil, 0, @DesiredAudioSpec, @ObtainedAudioSpec, SDL_AUDIO_ALLOW_ANY_CHANGE);
  if (DeviceID = 0) then
  begin
    Log.LogStatus('SDL_OpenAudioDevice: ' + SDL_GetError(), 'TAudioPlayback_SDL.InitializeAudioPlaybackEngine');
    Exit;
  end;

  if(ConvertAudioFormatFromSDL(ObtainedAudioSpec.format, Format) = false) then
  begin
    Log.LogStatus('Unknown audio format', 'TAudioPlayback_SDL.InitializeAudioPlaybackEngine');
    SDL_CloseAudioDevice(DeviceID);
    DeviceID := 0;
    Exit;
  end;
  DeviceSpec := ObtainedAudioSpec;
  DeviceSpec.callback := @SDLAudioCallback;
  DeviceSpec.userdata := Self;
  DeviceLost := false;
  FormatInfo := TAudioFormatInfo.Create(
    ObtainedAudioSpec.channels,
    ObtainedAudioSpec.freq,
    Format
  );

  // Note: SDL does not provide info of the internal buffer state.
  // So we use the average buffer-size.
  Latency := (ObtainedAudioSpec.samples/2) / FormatInfo.SampleRate;

  Log.LogStatus('Opened default audio device: ' + SDLAudioSpecToStr(ObtainedAudioSpec) +
                ', ' + IntToStr(ObtainedAudioSpec.samples) + ' samples (' +
                IntToStr(Round(ObtainedAudioSpec.samples * 1000 / ObtainedAudioSpec.freq)) +
                'ms) per callback', 'TAudioPlayback_SDL.InitializeAudioPlaybackEngine');

  Result := true;
end;

function TAudioPlayback_SDL.StartAudioPlaybackEngine(): boolean;
begin
  SDL_PauseAudioDevice(DeviceID, 0);
  Running := true;
  Result := true;
end;

procedure TAudioPlayback_SDL.StopAudioPlaybackEngine();
begin
  Running := false;
  SDL_PauseAudioDevice(DeviceID, 1);
end;

function TAudioPlayback_SDL.FinalizeAudioPlaybackEngine(): boolean;
begin
  if (DeviceID <> 0) then
    SDL_CloseAudioDevice(DeviceID);
  DeviceID := 0;
  SDL_QuitSubSystem(SDL_INIT_AUDIO);
  Result := true;
end;

// When SDL loses the output device (unplugged, audio server restarted, or
// taken exclusively, e.g. by an ASIO driver like ASIO4ALL), it marks it as
// stopped but keeps calling our callback with the timing of the old device,
// so songs keep running silently. The game then stays silent until a restart,
// because SDL does not reopen it by itself.
// So: open a new default device with the same format, and only switch to it
// if that worked. Otherwise the lost device keeps the timing and we try again
// a bit later (e.g. until the ASIO driver releases the sound card).
// sdl2-compat never reports a lost device here, SDL3 moves it by itself.
procedure TAudioPlayback_SDL.CheckOutputDevice;
const
  REOPEN_INTERVAL_MS = 2000;
var
  Spec: TSDL_AudioSpec;
  NewDeviceID: TSDL_AudioDeviceID;
begin
  if (not Running) or (DeviceID = 0) then
    Exit;

  if (not DeviceLost) then
  begin
    if (SDL_GetAudioDeviceStatus(DeviceID) <> SDL_AUDIO_STOPPED) then
      Exit;
    DeviceLost := true;
    ReopenAttempts := 0;
    Log.LogWarn('Audio output device lost, trying to reopen it', 'TAudioPlayback_SDL.CheckOutputDevice');
  end;

  // also right after a reopen: a device that is lost again at once (e.g. the
  // card is still taken) must not be reopened on every frame
  if (UInt32(SDL_GetTicks() - LastReopenTicks) < REOPEN_INTERVAL_MS) then
    Exit;

  LastReopenTicks := SDL_GetTicks();
  Inc(ReopenAttempts);

  // no changes allowed: SDL converts to the format the mixer works with
  Spec := DeviceSpec;
  NewDeviceID := SDL_OpenAudioDevice(nil, 0, @Spec, nil, 0);
  if (NewDeviceID = 0) then
  begin
    if (ReopenAttempts = 1) then
      Log.LogWarn('Could not reopen the audio output device, will keep trying: ' + SDL_GetError(),
          'TAudioPlayback_SDL.CheckOutputDevice');
    Exit;
  end;

  // close the lost device first (waits for its callback to end), so the
  // mixer is never read by two devices at the same time
  SDL_CloseAudioDevice(DeviceID);
  DeviceID := NewDeviceID;
  DeviceLost := false;
  SDL_PauseAudioDevice(DeviceID, 0);
  Log.LogStatus('Audio output device reopened after ' + IntToStr(ReopenAttempts) + ' attempt(s)',
      'TAudioPlayback_SDL.CheckOutputDevice');
end;

function TAudioPlayback_SDL.GetLatency(): double;
begin
  Result := Latency;
end;

procedure TAudioPlayback_SDL.MixBuffers(dst, src: PByteArray; size: Cardinal; volume: Single);
begin
  // SDL_MixAudio only knows the format of SDL_OpenAudio's device 1
  SDL_MixAudioFormat(PUInt8(dst), PUInt8(src), DeviceSpec.format, size, Round(volume * SDL_MIX_MAXVOLUME));
end;


initialization
  MediaManager.add(TAudioPlayback_SDL.Create);

end.
