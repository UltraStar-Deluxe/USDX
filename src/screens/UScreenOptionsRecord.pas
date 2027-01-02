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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/screens/UScreenOptionsRecord.pas $
 * $Id: UScreenOptionsRecord.pas 3068 2014-01-01 19:17:11Z k-m_schindler $
 *}

unit UScreenOptionsRecord;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UMenu,
  UMenuWidget,
  UMusic,
  URecord,
  UThemes;

type
  TDrawState = record
    ChannelIndex: integer;
    R, G, B: real;    // mapped player color (normal)
    RD, GD, BD: real; // mapped player color (dark)
  end;

  TPeakInfo = record
    Volume: single;
    Time: cardinal;
  end;

  TVUMeter = class(ISimpleMenuWidget)
    private
      procedure DrawMeter;
      procedure DrawPitch;
      procedure DrawModern;

    public
      Visible: boolean;
      RowX: single; // left end of the bar with the modern themes
      procedure SetHeight(H: single);
      constructor Create(PosX, PosY, Width, Height: single);
      procedure Draw; override;
  end;

  TScreenOptionsRecord = class(TOptionsMenu)
    private
      // current input device
      CurrentDeviceIndex: integer;
      PreviewDeviceIndex: integer;
      CurrentChannel: array of integer;

      // string arrays for select-slide options
      InputDeviceNames: array of UTF8String;
      SelectChannelOptions: array of UTF8String;

      // audio input backend selection (SDL, PortAudio ...)
      AudioInputIds: TAudioInputBackendIds;
      AudioInputLabels: array of UTF8String;
      AudioInputIndex: integer;
      // switch is applied a moment after the last Left/Right press
      // (starting a backend can take seconds, e.g. ASIO)
      SwitchDueTime: cardinal;   // 0 = no switch pending
      SwitchNextFrame: boolean;  // "switching..." is shown, switch on the next frame
      FailedAudioInputId: UTF8String; // last switch target that failed, see ContinueAfterFailedSwitch
      CardIndex: integer;        // card slide data when there is no device

      // indices for widget-updates
      SelectAudioInputID: integer;
      SelectCardID: integer;
      SelectChannelID: integer;
      SelectAssigneeID: integer;
      SelectThresholdID: integer;
      SelectDelayID: integer;
      DelayOptInt:   integer;
      DelayTexts:    array of UTF8String;

      // interaction IDs
      ExitButtonIID: integer;

      // dummy data for non-available channels
      ChannelToPlayerMapDummy: integer;

      VUMeter: TVUMeter;

      procedure StartPreview;
      procedure StopPreview;
      procedure UpdateInputDevice;
      procedure UpdateDeviceWidgets;
      procedure ApplyAudioInputSwitch;
      procedure BuildAudioInputList;
      procedure ContinueAfterFailedSwitch(Direction: integer);
      procedure SelectActiveAudioInput;
      procedure UpdateDelay(Init: boolean);
      function ValidateSettings: boolean;
      procedure LeaveScreen;

    protected
      PreviewChannel: TCaptureBuffer;
      ChannelPeak: TPeakInfo;
      State: TDrawState;

      procedure LoadWidgets; override;

    public
      constructor Create; override;
      destructor Destroy; override;
      function    Draw: boolean; override;
      function    ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      procedure   OnShow; override;
      procedure   OnHide; override;
  end;

const
  PeakDecay = 0.2; // strength of peak-decay (reduction after one sec)

const
  BarHeight  = 11.0; // height of each bar (volume/vu-meter/pitch)
  BarUpperSpacing = 1.0;  // spacing between a bar-area and the previous widget
  BarLowerSpacing = 7.0;  // spacing between a bar-area and the next widget
  ChannelBarsTotalHeight = 2*BarHeight + BarUpperSpacing + BarLowerSpacing;

const
  ID='ID_077';   //for help system

implementation

uses
  UDisplay,
  UDraw,
  UFiles,
  UGraphic,
  UHandyAnzeige,
  UHelp,
  UIni,
  ULanguage,
  ULog,
  UScreenOptionsGame,
  UMain,
  UMenuSelectSlide,
  UMenuText,
  UMaterial,
  UPaint,
  URenderer,
  UUnicodeUtils,
  Math,
  sdl2,
  SysUtils,
  UText;

const
  AUDIO_INPUT_SWITCH_DELAY_MS = 600;

type
  InteractionID = (
    iAudioInputSlide,
    iCardSlide,
    iChannelSlide,
    iAssigneeSlide,
    iDelaySlide,
    iThresholdSlide,
    iMicBoostSlide,
    iGainAutoSlide,
    iSpeakerFilterSlide,
    iMeasureButton,
    iBackButton
  );

function GetDelayText(var Param: integer; Offset: integer; Modify: boolean; OptText: PUTF8String): boolean;
begin
  if Param + Offset * 10 < 0 then
    Result := false
  else
  begin
    if OptText <> nil then
      OptText^ := Format('%d ms', [Param + Offset * 10]);
    if Modify then
      Param := Param + Offset * 10;
    Result := true;
  end;
end;

constructor TVUMeter.Create(PosX, PosY, Width, Height: single);
begin
  inherited;
end;

procedure TVUMeter.SetHeight(H: single);
begin
  Height := H;
end;

{ One bar like the settings above: name of the tone, level with the threshold, pitch as a scale }
procedure TVUMeter.DrawModern;
const
  TONE_W = 62;
var
  Sound: TCaptureBuffer;
  BX, BW, BY, Volume, Peak, Delta, Mark, Step, S: single;
  I: integer;
  C: TInk;
begin
  Sound := ScreenOptionsRecord.PreviewChannel;
  Sound.AnalyzeBuffer();
  Volume := EnsureRange(Sound.MaxSampleVolume(), 0, 1);
  with ScreenOptionsRecord do
  begin
    Delta := (SDL_GetTicks() - ChannelPeak.Time) / 1000;
    Peak := ChannelPeak.Volume - Delta * Delta * PeakDecay;
    if (Volume > Peak) then
    begin
      Peak := Volume;
      ChannelPeak.Volume := Volume;
      ChannelPeak.Time := SDL_GetTicks();
    end;
    C := Ink(State.R, State.G, State.B);
  end;

  BX := PosX + TONE_W;
  BW := Width - TONE_W - 18;
  BY := PosY + Height * 0.28;
  S := Min(Theme.OptionsSub.SelectS.TextSize, Height * 0.72); // like the settings
  PaintBegin;
  Glass(RowX, PosY, PosX + Width - RowX, Height, INK_GLASS, 0, 10);
  Write(RowX + 16, PosY + (Height - S) / 2, S, 0, Language.Translate('SING_OPTIONS_RECORD_INPUT'), INK_SOFT, 1, false, PosX - RowX - 24);
  if Sound.ToneValid then
    Write(PosX + 30, PosY + (Height - S) / 2, S, 1, Sound.ToneString, INK_WHITE, 1, true, TONE_W - 8)
  else
    Write(PosX + 30, PosY + (Height - S) / 2, S, 1, '-', INK_SOFT, 0.6, false);

  // level: below the threshold nothing counts, so the bar stays pale there
  Mark := IThresholdVals[Ini.ThresholdIndex];
  Renderer.DrawQuad(BX, BY, 0, BW, 5, 1, 1, 1, 0.14);
  if (Volume < Mark) then
    Renderer.DrawQuad(BX, BY, 0, BW * Volume, 5, C.R, C.G, C.B, 0.45)
  else
    Renderer.DrawQuad(BX, BY, 0, BW * Volume, 5, C.R, C.G, C.B, 1);
  if (Peak > 0.005) then
    Renderer.DrawQuad(BX + (BW - 2) * EnsureRange(Peak, 0, 1), BY, 0, 2, 5, 1, 1, 1, 0.9);
  Renderer.DrawQuad(BX + BW * Mark, BY - 3, 0, 1.5, 11, 1, 1, 1, 0.75);

  // pitch
  BY := PosY + Height * 0.66;
  Step := BW / NumHalftones;
  for I := 0 to NumHalftones - 1 do
    if Sound.ToneValid and (Sound.ToneAbs = I) then
      Renderer.DrawQuad(BX + I * Step, BY - 2, 0, Step - 2, 8, INK_GOLD.R, INK_GOLD.G, INK_GOLD.B, 1)
    else
      Renderer.DrawQuad(BX + I * Step, BY, 0, Step - 2, 4, 1, 1, 1, 0.22);
  PaintEnd;
end;

procedure TVUMeter.Draw;
begin
  if not Visible then
    Exit;
  if MaterialsActive then
  begin
    DrawModern;
    Exit;
  end;
  DrawMeter;
  DrawPitch;
end;

procedure TVUMeter.DrawMeter;
var
  x1, y1, x2, y2: single;
  Volume, PeakVolume: single;
  Delta: single;
  VolBarInnerWidth: integer;
  QuadList: TQuadList;
const
  VolBarInnerHSpacing = 2;
  VolBarInnerVSpacing = 1;
begin
  SetLength(QuadList, 4);

  // coordinates for black rect
  x1 := PosX;
  y1 := PosY;
  x2 := x1 + Width;
  y2 := y1 + BarHeight;

  // draw black background-rect
  with QuadList[0] do
  begin
    X := x1;
    Y := y1;
    Z := 0;
    W := x2 - x1;
    H := y2 - y1;
    Gradient := gdNone;
    ColR := 0;
    ColG := 0;
    ColB := 0;
    Alpha := 0.8;
  end;

  VolBarInnerWidth := Trunc(Width - 2*VolBarInnerHSpacing);

  // vertical positions
  y1 := y1 + VolBarInnerVSpacing;
  y2 := y2 - VolBarInnerVSpacing;

  // coordinates for bevel
  x1 := PosX + VolBarInnerHSpacing;
  x2 := x1 + VolBarInnerWidth;

  Volume := ScreenOptionsRecord.PreviewChannel.MaxSampleVolume();

  // coordinates for volume bar
  x1 := PosX + VolBarInnerHSpacing;
  x2 := x1 + VolBarInnerWidth * Volume;

  // draw volume bar
  with QuadList[1] do
  begin
    X := x1;
    Y := y1;
    Z := 0;
    W := x2 - x1;
    H := y2 - y1;
    Gradient := gdHorizontal;

    // Left color
    ColR := ScreenOptionsRecord.State.RD;
    ColG := ScreenOptionsRecord.State.GD;
    ColB := ScreenOptionsRecord.State.BD;
    Alpha := 1;

    // Right color
    ColR2 := ScreenOptionsRecord.State.R;
    ColG2 := ScreenOptionsRecord.State.G;
    ColB2 := ScreenOptionsRecord.State.B;
    Alpha2 := 1;
  end;

  Delta := (SDL_GetTicks() - ScreenOptionsRecord.ChannelPeak.Time)/1000;
  PeakVolume := ScreenOptionsRecord.ChannelPeak.Volume - Delta*Delta*PeakDecay;

  // determine new peak-volume
  if (Volume > PeakVolume) then
  begin
    PeakVolume := Volume;
    ScreenOptionsRecord.ChannelPeak.Volume := Volume;
    ScreenOptionsRecord.ChannelPeak.Time := SDL_GetTicks();
  end;

  x1 := PosX + VolBarInnerHSpacing + VolBarInnerWidth * PeakVolume;
  x2 := x1 + 2;

  // draw peak
  with QuadList[2] do
  begin
    X := x1;
    Y := y1;
    Z := 0;
    W := x2 - x1;
    H := y2 - y1;
    Gradient := gdNone;
    ColR := 0.8;
    ColG := 0.8;
    ColB := 0.8;
    Alpha := 1;
  end;

  // draw threshold
  x1 := PosX + VolBarInnerHSpacing;
  x2 := x1 + VolBarInnerWidth * IThresholdVals[Ini.ThresholdIndex];

  with QuadList[3] do
  begin
    X := x1;
    Y := y1;
    Z := 0;
    W := x2 - x1;
    H := y2 - y1;
    Gradient := gdNone;
    ColR := 0.3;
    ColG := 0.3;
    ColB := 0.3;
    Alpha := 0.6;
  end;

  Renderer.DrawQuads(QuadList);
end;

procedure TVUMeter.DrawPitch;
var
  x1, y1, x2, y2: single;
  i: integer;
  ToneBoxWidth: single;
  ToneString: string;
  ToneStringWidth, ToneStringHeight: single;
  ToneStringMaxWidth: single;
  ToneStringCenterXOffset: single;
  QuadList: TQuadList;
const
  PitchBarInnerHSpacing = 2;
  PitchBarInnerVSpacing = 1;
begin
  SetLength(QuadList, NumHalftones + 1);

  // calc tone pitch
  ScreenOptionsRecord.PreviewChannel.AnalyzeBuffer();

  // coordinates for black rect
  x1 := PosX;
  y1 := PosY + BarHeight;
  x2 := x + Width;
  y2 := PosY + 2.0*BarHeight;

  // draw black background-rect
  with QuadList[0] do
  begin
    X := x1;
    Y := y1;
    Z := 0;
    W := x2 - x1;
    H := y2 - y1;
    Gradient := gdNone;
    ColR := 0;
    ColG := 0;
    ColB := 0;
    Alpha := 0.8;
  end;

  // coordinates for tone boxes
  ToneBoxWidth := Width / NumHalftones;
  y1 := y1 + PitchBarInnerVSpacing;
  y2 := y2 - PitchBarInnerVSpacing;

    // draw tone boxes
    for i := 0 to NumHalftones-1 do
    begin
      x1 := PosX + i * ToneBoxWidth + PitchBarInnerHSpacing;
      x2 := x1 + ToneBoxWidth - 2*PitchBarInnerHSpacing;

    with QuadList[i + 1] do
    begin
      X := x1;
      Y := y1;
      Z := 0;
      W := x2 - x1;
      H := y2 - y1;
      Gradient := gdNone;
      if ((ScreenOptionsRecord.PreviewChannel.ToneValid) and
          (ScreenOptionsRecord.PreviewChannel.ToneAbs = i)) then
      begin
        // highlight current tone-pitch
        ColR := 1;
        ColG := i / (NumHalftones-1);
        ColB := 0;
        Alpha := 1;
      end
      else
      begin
        // grey other tone-pitches
        ColR := 0.3;
        ColG := i / (NumHalftones-1) * 0.3;
        ColB := 0;
        Alpha := 1;
      end;
    end;
  end;

  Renderer.DrawQuads(QuadList);

  ///
  // draw the name of the tone
  ///////

  ToneString := ScreenOptionsRecord.PreviewChannel.ToneString;
  ToneStringHeight := ChannelBarsTotalHeight;

  // initialize font
  // TODO: what about reflection, italic etc.?
  SetFontSize(ToneStringHeight);

  // center
  // Note: for centering let us assume that G#4 has the max. horizontal extent
  ToneStringWidth := TextWidth(ToneString);
  ToneStringMaxWidth := TextWidth('G#4');
  ToneStringCenterXOffset := (ToneStringMaxWidth-ToneStringWidth) / 2;

  // draw
  SetFontPos(PosX-ToneStringWidth-ToneStringCenterXOffset, PosY + BarHeight - ToneStringHeight/2);
  SetFontColor(1, 1, 1, 1);
  PrintText(ToneString);

end;

function TScreenOptionsRecord.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down
    // check normal keys
    case PressedKey of
      SDLK_Q:
        begin
          Result := false;
          Exit;
        end;
      SDLK_T:
        begin
          if ((SDL_GetModState() and KMOD_SHIFT) <> 0) then
            Ini.ThresholdIndex := (Ini.ThresholdIndex + Length(IThresholdVals) - 1) mod Length(IThresholdVals)
          else
            Ini.ThresholdIndex := (Ini.ThresholdIndex + 1) mod Length(IThresholdVals);
          UpdateSelectSlideOptions(SelectThresholdID, IThreshold, Ini.ThresholdIndex);
        end;
    end;

    // check special keys
    case PressedKey of
      SDLK_ESCAPE,
      SDLK_BACKSPACE:
        begin
          // TODO: Show Save/Abort screen
          LeaveScreen;
        end;
      SDLK_TAB:
      begin
        ScreenPopupHelp.ShowPopup();
      end;
      SDLK_RETURN:
        begin
          if (SelInteraction = ExitButtonIID) then
            LeaveScreen
          else if (SelInteraction = ord(iMeasureButton)) and (Length(AudioInputProcessor.DeviceList) > 0) and ValidateSettings() then
          begin
            // the panel measures all mics, it needs the devices for itself
            StopPreview();
            HandyAnzeige.Einmessen;
          end;
        end;
      SDLK_DOWN:
        InteractNext;
      SDLK_UP :
        InteractPrev;
      SDLK_RIGHT:
        begin
          if (Interactions[SelInteraction].Typ = iSelectS) then
          begin
            AudioPlayback.PlaySound(SoundLib.Option);
            if (SelInteraction = ord(iAudioInputSlide)) then
              ContinueAfterFailedSwitch(1);
            InteractInc;
          end;
          if (SelInteraction = ord(iAudioInputSlide)) then
            SwitchDueTime := SDL_GetTicks() + AUDIO_INPUT_SWITCH_DELAY_MS
          else
            UpdateInputDevice;
        end;
      SDLK_LEFT:
        begin
          if (Interactions[SelInteraction].Typ = iSelectS) then
          begin
            AudioPlayback.PlaySound(SoundLib.Option);
            if (SelInteraction = ord(iAudioInputSlide)) then
              ContinueAfterFailedSwitch(-1);
            InteractDec;
          end;
          if (SelInteraction = ord(iAudioInputSlide)) then
            SwitchDueTime := SDL_GetTicks() + AUDIO_INPUT_SWITCH_DELAY_MS
          else
            UpdateInputDevice;
        end;
    end;
  end;
end;

procedure TScreenOptionsRecord.LeaveScreen;
begin
  // a backend change still waiting for its delay is applied before leaving
  if (SwitchDueTime <> 0) or SwitchNextFrame then
    ApplyAudioInputSwitch;

  if (ValidateSettings()) then
  begin
    Ini.Save;
    AudioPlayback.PlaySound(SoundLib.Back);
    FadeTo(@ScreenOptions);
  end;
end;

function TScreenOptionsRecord.ValidateSettings: boolean;
var
  BadPlayer: integer;
begin
  BadPlayer := AudioInputProcessor.ValidateSettings();
  if (BadPlayer <> 0) then
  begin
    ScreenPopupError.ShowPopup(
        Format(Language.Translate('ERROR_PLAYER_DEVICE_ASSIGNMENT'),
        [BadPlayer]));
    Result := false;
  end
  else
  begin
    Result := true;
  end;
end;

constructor TScreenOptionsRecord.Create;
begin
  inherited Create;
  Description := Language.Translate('SING_OPTIONS_RECORD_DESC');
  WhereAmI := Language.Translate('SING_OPTIONS_RECORD_WHEREAMI');
  Load;

  // store InteractionID (all widgets always exist, unused ones are hidden)
  ExitButtonIID := ord(iBackButton);

  // set focus
  Interaction := 0;
end;

procedure TScreenOptionsRecord.UpdateInputDevice;
var
  InputDevice: TAudioInputDevice;
  InputDeviceCfg: PInputDeviceConfig;
  ChannelIndex: integer;
begin
  //Log.LogStatus('Update input-device', 'TScreenOptionsRecord.UpdateCard') ;

  StopPreview();

  // set CurrentDeviceIndex to a valid device
  if (CurrentDeviceIndex > High(AudioInputProcessor.DeviceList)) then
    CurrentDeviceIndex := 0;

  if (CurrentDeviceIndex < 0) and (Length(AudioInputProcessor.DeviceList) > 0) then
    CurrentDeviceIndex := 0;

  // update sliders if at least one device was detected
  if (Length(AudioInputProcessor.DeviceList) > 0) then
  begin
    InputDevice := AudioInputProcessor.DeviceList[CurrentDeviceIndex];
    InputDeviceCfg := @Ini.InputDeviceConfig[InputDevice.CfgIndex];

    SetLength(SelectChannelOptions, InputDevice.AudioFormat.Channels);
    for ChannelIndex := 0 to InputDevice.AudioFormat.Channels-1 do
    begin
      SelectChannelOptions[ChannelIndex] := InputDevice.ChannelLabel(ChannelIndex);
    end;
    UpdateSelectSlideOptions(SelectChannelID, SelectChannelOptions, CurrentChannel[CurrentDeviceIndex]);

    ChannelIndex := CurrentChannel[CurrentDeviceIndex];

    // update channel-to-player mapping slider
    // show/hide widgets depending on whether the channel exists
    if (ChannelIndex < Length(InputDeviceCfg.ChannelToPlayerMap)) then
    begin
      // current device has this channel

      // show slider
      UpdateSelectSlideOptions(SelectAssigneeID, IChannelPlayerTranslated, InputDeviceCfg.ChannelToPlayerMap[ChannelIndex]);
      SelectsS[SelectAssigneeID].Visible := true;
    end
    else
    begin
      // current device does not have that many channels,
      // which is a weird corner case,
      // as we only allow the selection of available channels

      // hide slider and assign a dummy variable to it
      UpdateSelectSlideOptions(SelectAssigneeID, IChannelPlayerTranslated, ChannelToPlayerMapDummy);
      SelectsS[SelectAssigneeID].Visible := false;
    end;
    UpdateDelay(false);
  end;

  StartPreview();
end;

// Delay of the selected device. Both mics of an adapter with two channels share it.
procedure TScreenOptionsRecord.UpdateDelay(Init: boolean);
var
  Delay: integer;
begin
  Delay := Ini.MicDelay;
  if (CurrentDeviceIndex >= 0) and (CurrentDeviceIndex <= High(AudioInputProcessor.DeviceList)) then
    with Ini.InputDeviceConfig[AudioInputProcessor.DeviceList[CurrentDeviceIndex].CfgIndex] do
    begin
      Delay := Max(0, Ini.MicDelay + Offset);
      CalculateSelectSlide(Init or (SelInteraction <> ord(iDelaySlide)), @GetDelayText, Delay, DelayOptInt, UTF8StringArray(DelayTexts));
      Offset := Delay - Ini.MicDelay;
    end
  else
    CalculateSelectSlide(true, @GetDelayText, Delay, DelayOptInt, UTF8StringArray(DelayTexts));
  if Init then
  begin
    SelectDelayID := AddSelectSlide('SING_OPTIONS_GAME_MICDELAY', DelayOptInt, DelayTexts);
    SelectsS[SelectDelayID].Window := true;
  end
  else
    UpdateSelectSlideOptions(SelectDelayID, DelayTexts, DelayOptInt);
end;

destructor TScreenOptionsRecord.Destroy;
begin
  VUMeter.Free;
  StopPreview;
  PreviewChannel.Free;
  inherited;
end;

procedure TScreenOptionsRecord.OnShow;
begin
  inherited;

  // BgMusic distracts too much, pause it
  SoundLib.PauseBgMusic;

  Interaction := 0;
  SwitchDueTime := 0;
  SwitchNextFrame := false;
  FailedAudioInputId := '';

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenOptionsRecord');

  // create preview sound-buffer
  PreviewChannel := TCaptureBuffer.Create();

  // the rescan before this screen may have fallen back to another backend
  SelectActiveAudioInput;
  if (AudioInputMessage <> '') then
  begin
    ScreenPopupError.ShowPopup(AudioInputMessage);
    AudioInputMessage := '';
  end
  else
    ValidateSettings();
  UpdateInputDevice();
end;

// Backend list with the running backend selected. If none runs (all failed),
// an extra first entry "none" (id '') shows that.
procedure TScreenOptionsRecord.BuildAudioInputList;
var
  Ids: TAudioInputBackendIds;
  i:   integer;
begin
  Ids := AudioInputBackendIds();
  AudioInputIds := nil;
  if (ActiveAudioInputBackend() = '') or (Length(Ids) = 0) then
  begin
    SetLength(AudioInputIds, 1);
    AudioInputIds[0] := '';
  end;
  for i := 0 to High(Ids) do
  begin
    SetLength(AudioInputIds, Length(AudioInputIds)+1);
    AudioInputIds[High(AudioInputIds)] := Ids[i];
  end;

  SetLength(AudioInputLabels, Length(AudioInputIds));
  AudioInputIndex := 0;
  for i := 0 to High(AudioInputIds) do
  begin
    AudioInputLabels[i] := AudioInputBackendLabel(AudioInputIds[i]);
    if (AudioInputIds[i] = ActiveAudioInputBackend()) then
      AudioInputIndex := i;
  end;
end;

{**
 * After a failed switch the slide shows the running backend again. A
 * Left/Right towards the backend that failed then moves on from that one, so
 * a backend that does not work never blocks the ones behind it (e.g. WASAPI
 * before ASIO). The other direction moves normally from the running backend.
 *}
procedure TScreenOptionsRecord.ContinueAfterFailedSwitch(Direction: integer);
var
  i: integer;
begin
  if (FailedAudioInputId = '') then
    Exit;
  for i := 0 to High(AudioInputIds) do
  begin
    if (AudioInputIds[i] = FailedAudioInputId) then
    begin
      // only towards the failed entry; at the end of the list stay put, so
      // the failed one can be retried
      if ((i - AudioInputIndex) * Direction > 0) and
         (i + Direction >= 0) and (i + Direction <= High(AudioInputIds)) then
      begin
        AudioInputIndex := i;
        UpdateSelectSlideOptions(SelectAudioInputID, AudioInputLabels, AudioInputIndex);
      end;
      break;
    end;
  end;
  FailedAudioInputId := '';
end;

// sets the backend slide to the backend that is running now
procedure TScreenOptionsRecord.SelectActiveAudioInput;
begin
  BuildAudioInputList;
  UpdateSelectSlideOptions(SelectAudioInputID, AudioInputLabels, AudioInputIndex);
end;

procedure TScreenOptionsRecord.ApplyAudioInputSwitch;
var
  ErrorMsg: UTF8String;
  ShowedSwitching: boolean;
begin
  ShowedSwitching := SwitchNextFrame;
  SwitchDueTime := 0;
  SwitchNextFrame := false;

  if (AudioInputIndex < 0) or (AudioInputIndex > High(AudioInputIds)) then
    Exit;
  if (AudioInputIds[AudioInputIndex] = ActiveAudioInputBackend()) then
  begin
    // The user chose the running backend. After a fallback at start that
    // makes the fallback the configured backend, so its message stops.
    if (ActiveAudioInputBackend() <> '') and (Ini.AudioInput <> ActiveAudioInputBackend()) then
    begin
      Ini.AudioInput := ActiveAudioInputBackend();
      Ini.Save;
    end;
    // the device slide already shows "switching...": show the devices again
    if ShowedSwitching then
    begin
      UpdateDeviceWidgets;
      UpdateInputDevice;
    end;
    Exit;
  end;

  // the old backend must be completely stopped before the new one starts
  StopPreview();
  if not SwitchAudioInput(AudioInputIds[AudioInputIndex], ErrorMsg) then
  begin
    FailedAudioInputId := AudioInputIds[AudioInputIndex];
    ScreenPopupError.ShowPopup(ErrorMsg);
  end;

  // after a failed switch another backend may run
  SelectActiveAudioInput;
  CurrentDeviceIndex := 0;
  UpdateDeviceWidgets;
  UpdateInputDevice;
end;

// device list changed (other backend): refresh device-dependent widgets
procedure TScreenOptionsRecord.UpdateDeviceWidgets;
var
  DeviceIndex: integer;
  HasDevices:  boolean;
begin
  HasDevices := (Length(AudioInputProcessor.DeviceList) > 0);

  SetLength(CurrentChannel, Max(Length(AudioInputProcessor.DeviceList), 1));
  for DeviceIndex := 0 to High(CurrentChannel) do
    CurrentChannel[DeviceIndex] := 0;

  if HasDevices then
  begin
    CurrentDeviceIndex := 0;
    SetLength(InputDeviceNames, Length(AudioInputProcessor.DeviceList));
    for DeviceIndex := 0 to High(AudioInputProcessor.DeviceList) do
      InputDeviceNames[DeviceIndex] := AudioInputProcessor.DeviceList[DeviceIndex].Name;
  end
  else
  begin
    CurrentDeviceIndex := -1;
    SetLength(InputDeviceNames, 1);
    InputDeviceNames[0] := Language.Translate('SING_OPTIONS_RECORD_NO_DEVICE');
  end;

  CardIndex := 0;
  if HasDevices then
    UpdateSelectSlideOptions(SelectCardID, InputDeviceNames, CurrentDeviceIndex)
  else
  begin
    // the slide only shows the "no microphone" text; point hidden slides at dummies
    UpdateSelectSlideOptions(SelectCardID, InputDeviceNames, CardIndex);
    SetLength(SelectChannelOptions, 1);
    SelectChannelOptions[0] := '1';
    UpdateSelectSlideOptions(SelectChannelID, SelectChannelOptions, CurrentChannel[0]);
    ChannelToPlayerMapDummy := CHANNEL_OFF;
    UpdateSelectSlideOptions(SelectAssigneeID, IChannelPlayerTranslated, ChannelToPlayerMapDummy);
  end;

  SelectsS[SelectChannelID].Visible := HasDevices;
  SelectsS[SelectAssigneeID].Visible := HasDevices;
  SelectsS[SelectDelayID].Visible := HasDevices;
  VUMeter.Visible := HasDevices;
end;

procedure TScreenOptionsRecord.OnHide;
begin
  StopPreview();

  // free preview buffer
  PreviewChannel.Free;
  PreviewChannel := nil;
end;

procedure TScreenOptionsRecord.StartPreview;
var
  Device: TAudioInputDevice;
begin
  if ((CurrentDeviceIndex >= 0) and
      (CurrentDeviceIndex <= High(AudioInputProcessor.DeviceList))) then
  begin
    Device := AudioInputProcessor.DeviceList[CurrentDeviceIndex];

    // set preview channel as active capture channel
    PreviewChannel.Clear();
    PreviewChannel.Gain := 1;
    with Ini.InputDeviceConfig[Device.CfgIndex] do
      if (Ini.MicGainAuto = 1) and (CurrentChannel[CurrentDeviceIndex] <= High(Gain)) then
        PreviewChannel.Gain := Gain[CurrentChannel[CurrentDeviceIndex]];
    Device.LinkCaptureBuffer(CurrentChannel[CurrentDeviceIndex], PreviewChannel);
    FillChar(ChannelPeak, SizeOf(TPeakInfo), 0);
    Device.Start();
    PreviewDeviceIndex := CurrentDeviceIndex;
  end;
end;

procedure TScreenOptionsRecord.StopPreview;
var
  ChannelIndex: integer;
  Device: TAudioInputDevice;
begin
  if ((PreviewDeviceIndex >= 0) and
      (PreviewDeviceIndex <= High(AudioInputProcessor.DeviceList))) then
  begin
    Device := AudioInputProcessor.DeviceList[PreviewDeviceIndex];
    Device.Stop;
    for ChannelIndex := 0 to High(Device.CaptureChannel) do
      Device.LinkCaptureBuffer(ChannelIndex, nil);
  end;
  PreviewDeviceIndex := -1;
end;

function TScreenOptionsRecord.Draw: boolean;
var
  Device: TAudioInputDevice;
  DeviceCfg: PInputDeviceConfig;
  ChannelIndex: integer;
  SwitchingText: array of UTF8String;
begin
  // pending backend switch: first show "switching..." for one frame,
  // because the switch blocks until the new backend has scanned its devices
  if SwitchNextFrame then
    ApplyAudioInputSwitch
  else if (SwitchDueTime <> 0) and (SDL_GetTicks() >= SwitchDueTime) then
  begin
    SwitchDueTime := 0;
    if (AudioInputIndex >= 0) and (AudioInputIndex <= High(AudioInputIds)) and
       (AudioInputIds[AudioInputIndex] <> ActiveAudioInputBackend()) then
    begin
      SwitchNextFrame := true;
      SetLength(SwitchingText, 1);
      SwitchingText[0] := Language.Translate('AUDIO_INPUT_SWITCHING');
      UpdateSelectSlideOptions(SelectCardID, SwitchingText, CardIndex);
    end
    else
      ApplyAudioInputSwitch; // back on the running backend: keep it as the choice
  end;

  // after the measurement
  if (PreviewDeviceIndex < 0) and not HandyAnzeige.Visible and Assigned(PreviewChannel) and (Length(AudioInputProcessor.DeviceList) > 0) then
  begin
    StartPreview();
    UpdateDelay(false);
  end;

  if ((PreviewDeviceIndex >= 0) and
      (PreviewDeviceIndex <= High(AudioInputProcessor.DeviceList))) then
  begin
    Device := AudioInputProcessor.DeviceList[PreviewDeviceIndex];
    DeviceCfg := @Ini.InputDeviceConfig[Device.CfgIndex];

    ChannelIndex := CurrentChannel[CurrentDeviceIndex];

    // load player color mapped to current input channel
    if (DeviceCfg.ChannelToPlayerMap[ChannelIndex] <> CHANNEL_OFF) then
    begin
      // set mapped channel to corresponding player-color
      LoadColor(State.R, State.G, State.B, 'P'+ IntToStr(DeviceCfg.ChannelToPlayerMap[ChannelIndex]) + 'Dark');
    end
    else
    begin
      // set non-mapped channel to white
      State.R := 1; State.G := 1; State.B := 1;
    end;

    // dark player colors
    State.RD := 0.2 * State.R;
    State.GD := 0.2 * State.G;
    State.BD := 0.2 * State.B;
    State.ChannelIndex := ChannelIndex;
  end;
  Result := inherited;
end;

procedure TScreenOptionsRecord.LoadWidgets;
var
  NumWidgets: integer;
begin
  PreviewDeviceIndex := -1;

  // audio input backend (InteractionID: iAudioInputSlide)
  BuildAudioInputList;
  SelectAudioInputID := AddSelectSlide('SING_OPTIONS_RECORD_AUDIO_INPUT', AudioInputIndex, AudioInputLabels);

  // All other widgets always exist; without devices the device-dependent
  // ones are hidden (see UpdateDeviceWidgets). The device list can change
  // while the screen is open (backend switch).
  SetLength(InputDeviceNames, 1);
  InputDeviceNames[0] := '';
  CardIndex := 0;
  SelectCardID := AddSelectSlide('SING_OPTIONS_RECORD_CARD', CardIndex, InputDeviceNames);

  SetLength(SelectChannelOptions, 1);
  SelectChannelOptions[0] := '1';
  SetLength(CurrentChannel, 1);
  CurrentChannel[0] := 0;
  SelectChannelID := AddSelectSlide('SING_OPTIONS_RECORD_CHANNEL', CurrentChannel[0], SelectChannelOptions);

  ChannelToPlayerMapDummy := CHANNEL_OFF;
  SelectAssigneeID := AddSelectSlide('SING_OPTIONS_RECORD_ASSIGNEE', ChannelToPlayerMapDummy, IChannelPlayerTranslated);
  SelectsS[SelectAssigneeID].showArrows := false;
  SelectsS[SelectAssigneeID].oneItemOnly := false;

  YNextWidget := Round(SelectsS[SelectAssigneeID].Y + SelectsS[SelectAssigneeID].H + BarUpperSpacing);
  VUMeter := TVUMeter.Create(SelectsS[SelectAssigneeID].TextureSBG.X, YNextWidget, SelectsS[SelectAssigneeID].TextureSBG.W, 2.0*BarHeight);
  YNextWidget := Round(VUMeter.Y + VUMeter.H + BarLowerSpacing);
  if MaterialsActive then
    with SelectsS[SelectAssigneeID] do
    begin
      VUMeter.Y := Round(TextureSBG.Y + TextureSBG.H) + Theme.OptionsSub.WidgetVSpacing;
      VUMeter.YInit := VUMeter.Y;
      VUMeter.SetHeight(TextureSBG.H);
      VUMeter.RowX := Texture.X;
      YNextWidget := Round(VUMeter.Y + VUMeter.H) + Theme.OptionsSub.WidgetVSpacing;
    end;
  NumWidgets := Length(Widgets);
  SetLength(Widgets, NumWidgets + 1);
  Widgets[NumWidgets] := VUMeter;

  UpdateDelay(true);
  SelectThresholdID := AddSelectSlide('SING_OPTIONS_SOUND_THRESHOLD', Ini.ThresholdIndex, IThreshold);
  AddSelectSlide('SING_OPTIONS_SOUND_MIC_BOOST', Ini.MicBoost, IMicBoostTranslated);

  AddSelectSlide('SING_OPTIONS_RECORD_GAIN_AUTO', Ini.MicGainAuto, IVoicePassthroughTranslated);
  AddSelectSlide('SING_OPTIONS_RECORD_SPEAKER_FILTER', Ini.SpeakerFilter, IVoicePassthroughTranslated);
  AddButton('SING_OPTIONS_RECORD_MEASURE');

  UpdateDeviceWidgets;
end;

end.
