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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/media/UAudioInput_Portaudio.pas $
 * $Id: UAudioInput_Portaudio.pas 2665 2010-10-14 08:00:23Z k-m_schindler $
 *}

unit UAudioInput_Portaudio;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I ../switches.inc}

uses
  Classes,
  SysUtils,
  UMusic;

implementation

uses
  portaudio,
  ctypes,
{$IF Defined(MSWINDOWS)}
  Windows,
{$ELSEIF Defined(UNIX) and not Defined(DARWIN)}
  dl,
{$IFEND}
  UAudioCore_Portaudio,
  UUnicodeUtils,
  UTextEncoding,
  UIni,
  ULanguage,
  ULog,
  UMain,
  URecord;

type
  TAudioInput_Portaudio = class(TAudioInputBase)
    private
      AudioCore: TAudioCore_Portaudio;
      Initialized: boolean;
      HostApiType: TPaHostApiTypeId; // selected by SelectBackend()
      function EnumDevices(): boolean;
    public
      function GetName: string; override;
      function GetBackendIds(): TAudioInputBackendIds; override;
      function SelectBackend(const Id: UTF8String): boolean; override;
      function BackendKnownUnavailable(const Id: UTF8String; out Reason: UTF8String): boolean; override;
      function InitializeRecord(ScanMode: TAudioInputScanMode): boolean; override;
      function FinalizeRecord: boolean; override;
  end;

  TPortaudioInputDevice = class(TAudioInputDevice)
    private
      RecordStream: PPaStream;
      PaDeviceIndex:  TPaDeviceIndex;
    public
      function Open():  boolean;
      function Close(): boolean;
      function Start(): boolean; override;
      function Stop():  boolean; override;

      function DetermineInputLatency(Info: PPaDeviceInfo): TPaTime;
  end;

function MicrophoneCallback(input: pointer; output: pointer; frameCount: culong;
      timeInfo: PPaStreamCallbackTimeInfo; statusFlags: TPaStreamCallbackFlags;
      inputDevice: TAudioInputDevice): cint; cdecl; forward;

function MicrophoneTestCallback(input: pointer; output: pointer; frameCount: culong;
      timeInfo: PPaStreamCallbackTimeInfo; statusFlags: TPaStreamCallbackFlags;
      inputDevice: pointer): cint; cdecl; forward;

{**
 * Converts a string returned by Portaudio into UTF8.
 * If the string already is in UTF8 no conversion is performed, otherwise
 * the local encoding is used. 
 *}
function ConvertPaStringToUTF8(const Str: RawByteString): UTF8String;
begin
  if (IsUTF8String(Str)) then
    Result := Str
  else
    Result := DecodeStringUTF8(Str, encLocale);  
end;

{$IF Defined(MSWINDOWS)}
type
  TPaAsio_GetInputChannelName = function(device: TPaDeviceIndex; channelIndex: cint;
      channelName: PPAnsiChar): TPaError; cdecl;

// Fills Device.ChannelName with the names the ASIO driver gives its inputs.
// ASIO shows a whole driver as one device (ASIO4ALL even merges several
// sound cards), so the names are the only way to tell the channels apart.
// PortAudio reads them in Pa_Initialize, so this does not call the driver.
// Looked up at runtime: only PortAudio builds with ASIO export the function.
procedure ReadAsioChannelNames(Device: TAudioInputDevice; PaDeviceIndex: TPaDeviceIndex);
var
  GetInputChannelName: TPaAsio_GetInputChannelName;
  Lib: HMODULE;
  ChannelIndex: integer;
  Name: PAnsiChar;
begin
  Lib := GetModuleHandle(PChar(LibName));
  if (Lib = 0) then
    Exit;
  GetInputChannelName := TPaAsio_GetInputChannelName(GetProcAddress(Lib, 'PaAsio_GetInputChannelName'));
  if not Assigned(GetInputChannelName) then
    Exit;

  SetLength(Device.ChannelName, Device.AudioFormat.Channels);
  for ChannelIndex := 0 to High(Device.ChannelName) do
  begin
    Name := nil;
    if (GetInputChannelName(PaDeviceIndex, ChannelIndex, @Name) = paNoError) and (Name <> nil) then
      Device.ChannelName[ChannelIndex] := Trim(ConvertPaStringToUTF8(Name));
    Log.LogStatus('Channel ' + Device.ChannelLabel(ChannelIndex), 'Portaudio.EnumDevices');
  end;
end;
{$IFEND}


{ TPortaudioInputDevice }

function TPortaudioInputDevice.DetermineInputLatency(Info: PPaDeviceInfo): TPaTime;
begin
  if (Ini.InputDeviceConfig[CfgIndex].Latency <> -1) then
  begin
    // autodetection off -> set user latency
    Result := Ini.InputDeviceConfig[CfgIndex].Latency / 1000
  end
  else
  begin
    // on vista and xp the defaultLowInputLatency may be set to 0 but it works.
    // TODO: correct too low latencies (what is a too low latency, maybe < 10ms?)
    // TODO: retry with input-latency set to 20ms (defaultLowInputLatency might
    //       not be set correctly in OSS)

    // FIXME: according to the portaudio headers defaultHighInputLatency (approx. 40ms) is
    // for robust non-interactive  applications and defaultLowInputLatency (approx. 15ms)
    // for interactive performance.
    // We need defaultLowInputLatency here but this setting is far too buggy. If the callback
    // does not return quickly the stream will be stuck after returning from the callback
    // and the callback will not be called anymore and mic-capturing stops.
    // Audacity (in AudioIO.cpp) uses defaultHighInputLatency if software playthrough is on
    // and even higher latencies (100ms) without playthrough so this should be ok for now.
    //Result := Info^.defaultLowInputLatency;
    Result := Info^.defaultHighInputLatency;
  end;
end;

function TPortaudioInputDevice.Open(): boolean;
var
  Error:       TPaError;
  inputParams: TPaStreamParameters;
  deviceInfo:  PPaDeviceInfo;
begin
  Result := false;

  // get input latency info
  deviceInfo := Pa_GetDeviceInfo(PaDeviceIndex);

  // set input stream parameters
  with inputParams do
  begin
    device := PaDeviceIndex;
    channelCount := AudioFormat.Channels;
    sampleFormat := paInt16;
    suggestedLatency := DetermineInputLatency(deviceInfo);
    hostApiSpecificStreamInfo := nil;
  end;

  Log.LogStatus('Open ' + deviceInfo^.name, 'Portaudio');
  Log.LogStatus('Latency of ' + deviceInfo^.name + ': ' + floatToStr(inputParams.suggestedLatency), 'Portaudio');

  // open input stream
  Error := Pa_OpenStream(RecordStream, @inputParams, nil,
      AudioFormat.SampleRate,
      paFramesPerBufferUnspecified, paNoFlag,
      @MicrophoneCallback, pointer(Self));
  if (Error <> paNoError) then
  begin
    LastError := Pa_GetErrorText(Error);
    Log.LogError('Error opening stream: ' + LastError, 'TPortaudioInputDevice.Open');
    Exit;
  end;

  Result := true;
end;

function TPortaudioInputDevice.Start(): boolean;
var
  Error: TPaError;
begin
  Result := false;

  // recording already started -> stop first
  if (RecordStream <> nil) then
    Stop();

  // TODO: Do not open the device here (takes too much time).
  if (not Open()) then
    Exit;

  // start capture
  Error := Pa_StartStream(RecordStream);
  if (Error <> paNoError) then
  begin
    LastError := Pa_GetErrorText(Error);
    Log.LogError('Error starting stream: ' + LastError, 'TPortaudioInputDevice.Start');
    Close();
    RecordStream := nil;
    Exit;
  end;

  Result := true;
end;

function TPortaudioInputDevice.Stop(): boolean;
var
  Error: TPaError;
begin
  Result := false;

  if (RecordStream = nil) then
    Exit;

  // Note: do NOT call Pa_StopStream here!
  // It gets stuck on devices with non-working callback as Pa_StopStream
  // waits until all buffers have been handled (which never occurs in that case).
  Error := Pa_AbortStream(RecordStream);
  if (Error <> paNoError) then
  begin
    Log.LogError('Pa_AbortStream: ' + Pa_GetErrorText(Error), 'TPortaudioInputDevice.Stop');
  end;

  Result := Close();
end;

function TPortaudioInputDevice.Close(): boolean;
var
  Error: TPaError;
begin
  Error := Pa_CloseStream(RecordStream);
  if (Error <> paNoError) then
  begin
    Log.LogError('Pa_CloseStream: ' + Pa_GetErrorText(Error), 'TPortaudioInputDevice.Close');
    Result := false;
  end
  else
  begin
    Result := true;
  end;

  RecordStream := nil;
end;


{ TAudioInput_Portaudio }

function TAudioInput_Portaudio.GetName: String;
begin
  result := 'Portaudio';
end;

function TAudioInput_Portaudio.EnumDevices(): boolean;
var
  i:            integer;
  deviceName:   UTF8String;
  paApiIndex:   TPaHostApiIndex;
  paApiInfo:    PPaHostApiInfo;
  paDeviceIndex:TPaDeviceIndex;
  paDeviceInfo: PPaDeviceInfo;
  channelCnt:   integer;
  deviceIndex:  integer;
  err:          TPaError;
  errMsg:       string;
  paDevice:     TPortaudioInputDevice;
  inputParams:  TPaStreamParameters;
  stream:       PPaStream;
  streamInfo:   PPaStreamInfo;
  sampleRate:   double;
  latency:      TPaTime;
  unifiedDeviceName: UTF8String;
const
  MIN_TEST_LATENCY = 100 / 1000; // min. test latency of 100 ms to avoid removal of working devices
begin
  Result := false;

  // use exactly the host API the user selected, never silently another one
  paApiIndex := Pa_HostApiTypeIdToHostApiIndex(HostApiType);
  if (paApiIndex < 0) then
  begin
    LastError := Language.Translate('AUDIO_INPUT_ERROR_HOSTAPI_MISSING');
    Log.LogError('PortAudio host API ' + IntToStr(HostApiType) +
        ' is not available in this PortAudio library', 'TAudioInput_Portaudio.EnumDevices');
    Exit;
  end;

  paApiInfo := Pa_GetHostApiInfo(paApiIndex);

  deviceIndex := 0;

  // init array-size to max. input-devices count
  SetLength(AudioInputProcessor.DeviceList, paApiInfo^.deviceCount);
  for i:= 0 to High(AudioInputProcessor.DeviceList) do
  begin
    // convert API-specific device-index to global index
    paDeviceIndex := Pa_HostApiDeviceIndexToDeviceIndex(paApiIndex, i);
    paDeviceInfo := Pa_GetDeviceInfo(paDeviceIndex);

    channelCnt := paDeviceInfo^.maxInputChannels;

    // current device is no input device -> skip
    if (channelCnt <= 0) then
      continue;

    // workaround for https://github.com/alsa-project/alsa-plugins/issues/13
    if CompareStr(paDeviceInfo^.name, 'vdownmix') = 0 then
    begin
      Log.LogWarn('Skipping vdownmix device because of alsa-plugins Github issue 13', 'Portaudio.EnumDevices');
      continue;
    end;

    // ASIO4ALL takes all sound cards it wraps for itself while recording, so
    // the game would have no sound while singing. It only wraps devices that
    // are usable through WASAPI/MME anyway.
    if (HostApiType = paASIO) and (Pos('ASIO4ALL', UpperCase(string(paDeviceInfo^.name))) = 1) then
    begin
      Log.LogWarn('Skipping "' + paDeviceInfo^.name + '", it blocks the sound output while recording. Use WASAPI or MME instead', 'Portaudio.EnumDevices');
      continue;
    end;

    // retrieve device-name before running expensive tests
    deviceName := ConvertPaStringToUTF8(paDeviceInfo^.name);
    unifiedDeviceName := UnifyDeviceName(deviceName, i);
    if not ShouldProbeDevice(unifiedDeviceName) then
      continue;

    paDevice := TPortaudioInputDevice.Create();
    AudioInputProcessor.DeviceList[deviceIndex] := paDevice;

    paDevice.Name := unifiedDeviceName;
    Log.LogStatus('Attempting to configure InputDevice "' + paDevice.Name + '"', 'Portaudio.EnumDevices');
    paDevice.PaDeviceIndex := paDeviceIndex;

    sampleRate := paDeviceInfo^.defaultSampleRate;

    // use a stable (high) latency so we do not remove working devices
    if (paDeviceInfo^.defaultHighInputLatency > MIN_TEST_LATENCY) then
      latency := paDeviceInfo^.defaultHighInputLatency
    else
      latency := MIN_TEST_LATENCY;

    // setup desired input parameters
    with inputParams do
    begin
      device := paDeviceIndex;
      channelCount := channelCnt;
      sampleFormat := paInt16;
      suggestedLatency := latency;
      hostApiSpecificStreamInfo := nil;
    end;

    // check souncard and adjust sample-rate
    if (not AudioCore.TestDevice(@inputParams, nil, sampleRate)) then
    begin
      // ignore device if it does not work
      Log.LogError('Device "'+paDevice.Name+'" does not work',
                   'TAudioInput_Portaudio.EnumDevices');
      paDevice.Free();
      continue;
    end;

    // open device for further info
    err := Pa_OpenStream(stream, @inputParams, nil, sampleRate,
        paFramesPerBufferUnspecified, paNoFlag, @MicrophoneTestCallback, nil);
    if (err <> paNoError) then
    begin
      // unable to open device -> skip
      errMsg := Pa_GetErrorText(err);
      Log.LogError('Device error: "'+ deviceName +'" ('+ errMsg +')',
                   'TAudioInput_Portaudio.EnumDevices');
      paDevice.Free();
      continue;
    end;

    // adjust sample-rate (might be changed by portaudio)
    streamInfo := Pa_GetStreamInfo(stream);
    if (streamInfo <> nil) then
    begin
      if (sampleRate <> streamInfo^.sampleRate) then
      begin
        Log.LogStatus('Portaudio changed Samplerate from ' + FloatToStr(sampleRate) +
            ' to ' + FloatToStr(streamInfo^.sampleRate),
            'TAudioInput_Portaudio.InitializeRecord');
        sampleRate := streamInfo^.sampleRate;
      end;
    end;
    
    // create audio-format info and resize capture-buffer array
    paDevice.AudioFormat := TAudioFormatInfo.Create(
        channelCnt,
        sampleRate,
        asfS16
    );
    SetLength(paDevice.CaptureChannel, paDevice.AudioFormat.Channels);

    Log.LogStatus('InputDevice "'+paDevice.Name+'"@' +
        IntToStr(paDevice.AudioFormat.Channels)+'x'+
        FloatToStr(paDevice.AudioFormat.SampleRate)+'Hz ('+
        FloatTostr(inputParams.suggestedLatency)+'sec)' ,
        'Portaudio.EnumDevices');

{$IF Defined(MSWINDOWS)}
    if (HostApiType = paASIO) then
      ReadAsioChannelNames(paDevice, paDeviceIndex);
{$IFEND}

    // close test-stream
    Pa_CloseStream(stream);

    Inc(deviceIndex);
  end;

  // adjust size to actual input-device count
  SetLength(AudioInputProcessor.DeviceList, deviceIndex);

  Log.LogStatus('#Input-Devices: ' + inttostr(deviceIndex), 'Portaudio');

  Result := true;
end;

{$IF Defined(MSWINDOWS) or (Defined(UNIX) and not Defined(DARWIN))}
{**
 * True if the loaded PortAudio library contains a host API. Each host API
 * exports its own Pa<Api>_* functions, so this needs no Pa_Initialize (which
 * would load every ASIO driver). E.g. the AppImage's PortAudio has no JACK.
 * If the library cannot be inspected, the host API is assumed to be there.
 *}
function HostApiInLibrary(const Symbol: AnsiString): boolean;
{$IF Defined(MSWINDOWS)}
var
  Lib: HMODULE;
begin
  Lib := GetModuleHandle(PChar(LibName));
  Result := (Lib = 0) or (GetProcAddress(Lib, 'Pa_Initialize') = nil) or
      (GetProcAddress(Lib, PAnsiChar(Symbol)) <> nil);
end;
{$ELSE}
var
  Lib: Pointer;
begin
  // the program's handle also finds the symbols of its libraries
  Lib := dlopen(nil, RTLD_LAZY);
  if (Lib = nil) then
  begin
    Result := true;
    Exit;
  end;
  Result := (dlsym(Lib, 'Pa_Initialize') = nil) or (dlsym(Lib, PAnsiChar(Symbol)) <> nil);
  dlclose(Lib);
end;
{$IFEND}

procedure AddIfInLibrary(var Ids: TAudioInputBackendIds; const Id: UTF8String; const Symbol: AnsiString);
begin
  if HostApiInLibrary(Symbol) then
  begin
    SetLength(Ids, Length(Ids)+1);
    Ids[High(Ids)] := Id;
  end
  else
    Log.LogStatus('PortAudio library has no ' + Id + ', not offered', 'PortAudio');
end;
{$IFEND}

function TAudioInput_Portaudio.GetBackendIds(): TAudioInputBackendIds;
begin
  // Without starting PortAudio, so the options screen does not load every
  // installed ASIO driver. If a listed host API does not work on this system,
  // selecting it fails with a message.
  Result := nil;
{$IF Defined(MSWINDOWS)}
  AddIfInLibrary(Result, AUDIO_INPUT_PORTAUDIO_WASAPI, 'PaWasapi_GetFramesPerHostBuffer');
  AddIfInLibrary(Result, AUDIO_INPUT_PORTAUDIO_ASIO, 'PaAsio_ShowControlPanel');
{$ELSEIF Defined(DARWIN)}
  SetLength(Result, 1);
  Result[0] := AUDIO_INPUT_PORTAUDIO_COREAUDIO;
{$ELSEIF Defined(UNIX)}
  AddIfInLibrary(Result, AUDIO_INPUT_PORTAUDIO_ALSA, 'PaAlsa_EnableRealtimeScheduling');
  AddIfInLibrary(Result, AUDIO_INPUT_PORTAUDIO_JACK, 'PaJack_SetClientName');
{$IFEND}
end;

function HostApiTypeOf(const Id: UTF8String; out HostApi: TPaHostApiTypeId): boolean;
begin
  Result := true;
  if (Id = AUDIO_INPUT_PORTAUDIO_WASAPI) then
    HostApi := paWASAPI
  else if (Id = AUDIO_INPUT_PORTAUDIO_ASIO) then
    HostApi := paASIO
  else if (Id = AUDIO_INPUT_PORTAUDIO_ALSA) then
    HostApi := paALSA
  else if (Id = AUDIO_INPUT_PORTAUDIO_JACK) then
    HostApi := paJACK
  else if (Id = AUDIO_INPUT_PORTAUDIO_COREAUDIO) then
    HostApi := paCoreAudio
  else
    Result := false;
end;

function TAudioInput_Portaudio.SelectBackend(const Id: UTF8String): boolean;
begin
  Result := HostApiTypeOf(Id, HostApiType);
end;

function TAudioInput_Portaudio.BackendKnownUnavailable(const Id: UTF8String; out Reason: UTF8String): boolean;
var
  HostApi: TPaHostApiTypeId;
begin
  Reason := '';
  Result := false;
  // Only while PortAudio runs (for another host API) its host API list is
  // known. Starting PortAudio just to check would e.g. load every ASIO driver.
  if not Initialized or not HostApiTypeOf(Id, HostApi) then
    Exit;
  if (Pa_HostApiTypeIdToHostApiIndex(HostApi) < 0) then
  begin
    Reason := Language.Translate('AUDIO_INPUT_ERROR_HOSTAPI_MISSING');
    Result := true;
  end;
end;

function TAudioInput_Portaudio.InitializeRecord(ScanMode: TAudioInputScanMode): boolean;
begin
  Result := false;
  LastError := '';
  AudioCore := TAudioCore_Portaudio.GetInstance();

  // initialize portaudio
  if (not AudioCore.Initialize()) then
  begin
    LastError := AudioCore.LastErrorText;
    Exit;
  end;
  Initialized := true;
  PrepareDeviceScan(ScanMode);
  Result := EnumDevices();
end;

function TAudioInput_Portaudio.FinalizeRecord: boolean;
begin
  CaptureStop;
  // FinalizeMedia finalizes every input module, also ones never initialized
  if Initialized and assigned(AudioCore) then
     AudioCore.Terminate();
  Initialized := false;
  Result := inherited FinalizeRecord();
end;

{*
 * Portaudio input capture callback.
 *}
function MicrophoneCallback(input: pointer; output: pointer; frameCount: culong;
      timeInfo: PPaStreamCallbackTimeInfo; statusFlags: TPaStreamCallbackFlags;
      inputDevice: TAudioInputDevice): cint; cdecl;
var
  AudioFormat:             TAudioFormatInfo;
begin
  AudioFormat := inputDevice.AudioFormat;
  AudioInputProcessor.HandleMicrophoneData(input, frameCount * AudioFormat.FrameSize, inputDevice);
  result := paContinue;
end;

{*
 * Portaudio test capture callback.
 *}
function MicrophoneTestCallback(input: pointer; output: pointer; frameCount: culong;
      timeInfo: PPaStreamCallbackTimeInfo; statusFlags: TPaStreamCallbackFlags;
      inputDevice: pointer): cint; cdecl;
begin
  // this callback is called only once
  result := paAbort;
end;

initialization
  MediaManager.add(TAudioInput_Portaudio.Create);

end.
