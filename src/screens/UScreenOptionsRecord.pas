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
  UMenuText,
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

    public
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

      // indices for widget-updates
      SelectChannelID: integer;
      SelectAssigneeID: integer;
      SelectThresholdID: integer;

      // interaction IDs
      ExitButtonIID: integer;

      // dummy data for non-available channels
      ChannelToPlayerMapDummy: integer;

      VUMeter: TVUMeter;
      DeviceDropdownOpen: boolean;
      DeviceDropdownIndex: integer;
      DeviceDropdownFirst: integer;
      DeviceDropdownText: array of TText;

      procedure StartPreview;
      procedure StopPreview;
      procedure UpdateInputDevice;
      procedure UpdateDeviceDropdownText;
      procedure CloseDeviceDropdown;
      procedure CommitDeviceDropdownSelection;
      function ValidateSettings: boolean;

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
      function    ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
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
  DeviceDropdownMaxRows = 6;
  DeviceDropdownRowHeight = 32.0;

const
  ID='ID_077';   //for help system

implementation

uses
  UDisplay,
  UDraw,
  UFiles,
  UGraphic,
  UHelp,
  UIni,
  ULanguage,
  ULog,
  UMain,
  UMenuSelectSlide,
  UMenuInteract,
  URenderer,
  UUnicodeUtils,
  Math,
  sdl2,
  SysUtils,
  UText;

type
  InteractionID = (
    iCardSlide,
    iChannelSlide,
    iAssigneeSlide,
    iThresholdSlide,
    iMicBoostSlide,
    iBackButton
  );

constructor TVUMeter.Create(PosX, PosY, Width, Height: single);
begin
  inherited;
end;

procedure TVUMeter.Draw;
begin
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
  SetFontColor(0, 0, 0, 1);
  PrintText(ToneString);

end;

function TScreenOptionsRecord.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
begin
  Result := true;

  if DeviceDropdownOpen then
  begin
    if not PressedDown then
      Exit;

    case PressedKey of
      SDLK_ESCAPE:
        CloseDeviceDropdown;
      SDLK_UP:
        begin
          DeviceDropdownIndex := (DeviceDropdownIndex + Length(InputDeviceNames) - 1) mod Length(InputDeviceNames);
          UpdateDeviceDropdownText;
        end;
      SDLK_DOWN:
        begin
          DeviceDropdownIndex := (DeviceDropdownIndex + 1) mod Length(InputDeviceNames);
          UpdateDeviceDropdownText;
        end;
      SDLK_RETURN, SDLK_SPACE:
        CommitDeviceDropdownSelection;
    end;
    Exit;
  end;

  if PressedDown and (PressedKey in [SDLK_RETURN, SDLK_SPACE]) and
     (Length(InputDeviceNames) > 0) then
  begin
    if (SelInteraction >= 0) and (SelInteraction < Length(Interactions)) then
    begin
      if (Interactions[SelInteraction].Typ = iSelectS) and
         (Interactions[SelInteraction].Num = 0) then
      begin
        DeviceDropdownOpen := true;
        DeviceDropdownIndex := CurrentDeviceIndex;
        DeviceDropdownFirst := Max(0, Min(DeviceDropdownIndex, Length(InputDeviceNames) - DeviceDropdownMaxRows));
        UpdateDeviceDropdownText;
        Exit;
      end;
    end;
  end;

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
          if (ValidateSettings()) then
          begin
            Ini.Save;
            AudioPlayback.PlaySound(SoundLib.Back);
            FadeTo(@ScreenOptions);
          end;
        end;
      SDLK_TAB:
      begin
        ScreenPopupHelp.ShowPopup();
      end;
      SDLK_RETURN:
        begin
          if (SelInteraction = ExitButtonIID) then
          begin
            if (ValidateSettings()) then
            begin
              Ini.Save;
              AudioPlayback.PlaySound(SoundLib.Back);
              FadeTo(@ScreenOptions);
            end;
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
            InteractInc;
          end;
          UpdateInputDevice;
        end;
      SDLK_LEFT:
        begin
          if (Interactions[SelInteraction].Typ = iSelectS) then
          begin
            AudioPlayback.PlaySound(SoundLib.Option);
            InteractDec;
          end;
          UpdateInputDevice;
        end;
    end;
  end;
end;

function TScreenOptionsRecord.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  MouseX, MouseY: integer;
  FirstRowY: real;
  RowIndex: integer;
  DeviceArea: TMouseOverRect;
begin
  if not BtnDown or (MouseButton <> SDL_BUTTON_LEFT) then
  begin
    if DeviceDropdownOpen then
      Result := true
    else
      Result := inherited ParseMouse(MouseButton, BtnDown, X, Y);
    Exit;
  end;

  MouseX := Round((X / (ScreenW / Screens)) * RenderW);
  if MouseX > RenderW then
    MouseX := MouseX - RenderW;
  MouseY := Round((Y / ScreenH) * RenderH);

  if DeviceDropdownOpen then
  begin
    FirstRowY := SelectsS[0].TextureSBG.Y + SelectsS[0].TextureSBG.H;
    DeviceArea.X := SelectsS[0].TextureSBG.X;
    DeviceArea.Y := FirstRowY;
    DeviceArea.W := SelectsS[0].TextureSBG.W;
    DeviceArea.H := Length(DeviceDropdownText) * DeviceDropdownRowHeight;

    if InRegion(MouseX, MouseY, DeviceArea) then
    begin
      RowIndex := Trunc((MouseY - FirstRowY) / DeviceDropdownRowHeight);
      DeviceDropdownIndex := DeviceDropdownFirst + RowIndex;
      CommitDeviceDropdownSelection;
      Result := true;
      Exit;
    end;

    DeviceArea := SelectsS[0].GetMouseOverArea;
    if InRegion(MouseX, MouseY, DeviceArea) then
    begin
      CloseDeviceDropdown;
      Result := true;
      Exit;
    end;

    CloseDeviceDropdown;
  end
  else if Length(InputDeviceNames) > 0 then
  begin
    DeviceArea := SelectsS[0].GetMouseOverArea;
    if InRegion(MouseX, MouseY, DeviceArea) then
    begin
      DeviceDropdownOpen := true;
      DeviceDropdownIndex := CurrentDeviceIndex;
      DeviceDropdownFirst := Max(0, Min(DeviceDropdownIndex, Length(InputDeviceNames) - DeviceDropdownMaxRows));
      UpdateDeviceDropdownText;
      Result := true;
      Exit;
    end;
  end;

  Result := inherited ParseMouse(MouseButton, BtnDown, X, Y);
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
  DeviceDropdownOpen := false;
  DeviceDropdownIndex := 0;
  DeviceDropdownFirst := 0;
  Description := Language.Translate('SING_OPTIONS_RECORD_DESC');
  WhereAmI := Language.Translate('SING_OPTIONS_RECORD_WHEREAMI');
  Load;

  // store InteractionID
  if (Length(AudioInputProcessor.DeviceList) > 0) then
    ExitButtonIID := ord(iBackButton)
  else
    ExitButtonIID := 0; // only the back button exists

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

  // update sliders if at least one device was detected
  if (Length(AudioInputProcessor.DeviceList) > 0) then
  begin
    InputDevice := AudioInputProcessor.DeviceList[CurrentDeviceIndex];
    InputDeviceCfg := @Ini.InputDeviceConfig[InputDevice.CfgIndex];

    SetLength(SelectChannelOptions, InputDevice.AudioFormat.Channels);
    for ChannelIndex := 0 to InputDevice.AudioFormat.Channels-1 do
    begin
      SelectChannelOptions[ChannelIndex] := IntToStr(ChannelIndex+1);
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
  end;

  StartPreview();
end;

destructor TScreenOptionsRecord.Destroy;
begin
  CloseDeviceDropdown;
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

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenOptionsRecord');

  // create preview sound-buffer
  PreviewChannel := TCaptureBuffer.Create();

  ValidateSettings();
  UpdateInputDevice();
end;

procedure TScreenOptionsRecord.OnHide;
begin
  CloseDeviceDropdown;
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
begin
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
  if DeviceDropdownOpen then
  begin
    Renderer.DrawQuad(
      SelectsS[0].TextureSBG.X,
      SelectsS[0].TextureSBG.Y + SelectsS[0].TextureSBG.H,
      0,
      SelectsS[0].TextureSBG.W,
      Length(DeviceDropdownText) * DeviceDropdownRowHeight,
      0.025, 0.04, 0.08, 0.96
    );

    for ChannelIndex := 0 to High(DeviceDropdownText) do
    begin
      if (DeviceDropdownFirst + ChannelIndex) = DeviceDropdownIndex then
        Renderer.DrawQuad(
          SelectsS[0].TextureSBG.X,
          SelectsS[0].TextureSBG.Y + SelectsS[0].TextureSBG.H + ChannelIndex * DeviceDropdownRowHeight,
          0,
          SelectsS[0].TextureSBG.W,
          DeviceDropdownRowHeight,
          0.12, 0.32, 0.58, 0.9
        );
      DeviceDropdownText[ChannelIndex].Draw;
    end;
  end;
end;

procedure TScreenOptionsRecord.UpdateDeviceDropdownText;
var
  I: integer;
  VisibleRows: integer;
  RowY: real;
  TextStyle: TText;
begin
  for I := 0 to High(DeviceDropdownText) do
    DeviceDropdownText[I].Free;
  SetLength(DeviceDropdownText, 0);

  if not DeviceDropdownOpen or (Length(InputDeviceNames) = 0) then
    Exit;

  DeviceDropdownFirst := Max(0, Min(DeviceDropdownIndex, Length(InputDeviceNames) - DeviceDropdownMaxRows));
  VisibleRows := Min(DeviceDropdownMaxRows, Length(InputDeviceNames) - DeviceDropdownFirst);
  SetLength(DeviceDropdownText, VisibleRows);
  TextStyle := SelectsS[0].Text;

  for I := 0 to VisibleRows - 1 do
  begin
    RowY := SelectsS[0].TextureSBG.Y + SelectsS[0].TextureSBG.H + I * DeviceDropdownRowHeight;
    DeviceDropdownText[I] := TText.Create(
      SelectsS[0].TextureSBG.X + 10,
      RowY,
      SelectsS[0].TextureSBG.W - 20,
      DeviceDropdownRowHeight,
      TextStyle.Font,
      TextStyle.Style,
      TextStyle.Size,
      TextStyle.ColR,
      TextStyle.ColG,
      TextStyle.ColB,
      0,
      InputDeviceNames[DeviceDropdownFirst + I],
      false,
      0,
      0,
      false
    );
  end;
end;

procedure TScreenOptionsRecord.CloseDeviceDropdown;
var
  I: integer;
begin
  DeviceDropdownOpen := false;
  for I := 0 to High(DeviceDropdownText) do
    DeviceDropdownText[I].Free;
  SetLength(DeviceDropdownText, 0);
end;

procedure TScreenOptionsRecord.CommitDeviceDropdownSelection;
begin
  if (DeviceDropdownIndex >= 0) and (DeviceDropdownIndex < Length(InputDeviceNames)) then
  begin
    SelectsS[0].SetSelectOpt(DeviceDropdownIndex);
    UpdateInputDevice;
  end;
  CloseDeviceDropdown;
end;

procedure TScreenOptionsRecord.LoadWidgets;
var
  DeviceIndex:  integer;
  ChannelIndex: integer;
  InputDevice: TAudioInputDevice;
  InputDeviceCfg: PInputDeviceConfig;
  NumWidgets: integer;
begin
  // set CurrentDeviceIndex to a valid device
  if (Length(AudioInputProcessor.DeviceList) > 0) then
    CurrentDeviceIndex := 0
  else
    CurrentDeviceIndex := -1;

  PreviewDeviceIndex := -1;

  // init sliders if at least one device was detected
  if (Length(AudioInputProcessor.DeviceList) > 0) then
  begin
    SetLength(CurrentChannel, Length(AudioInputProcessor.DeviceList));

    InputDevice := AudioInputProcessor.DeviceList[CurrentDeviceIndex];
    InputDeviceCfg := @Ini.InputDeviceConfig[InputDevice.CfgIndex];

    // init device-selection slider
    SetLength(InputDeviceNames, Length(AudioInputProcessor.DeviceList));
    for DeviceIndex := 0 to High(AudioInputProcessor.DeviceList) do
      InputDeviceNames[DeviceIndex] := AudioInputProcessor.DeviceList[DeviceIndex].Name;

    // add device-selection slider (InteractionID: 0)
    AddSelectSlide('SING_OPTIONS_RECORD_CARD', CurrentDeviceIndex, InputDeviceNames);

    // compute list of selectable channels
    SetLength(SelectChannelOptions, InputDevice.AudioFormat.Channels);
    for ChannelIndex := 0 to InputDevice.AudioFormat.Channels-1 do
    begin
      SelectChannelOptions[ChannelIndex] := IntToStr(ChannelIndex + 1);
    end;

    SelectChannelID := AddSelectSlide('SING_OPTIONS_RECORD_CHANNEL', CurrentChannel[CurrentDeviceIndex], SelectChannelOptions);

    // show/hide widgets depending on whether the channel exists
    if (Length(InputDeviceCfg.ChannelToPlayerMap) > 0) then
    begin
      // current device has a channel
      // add slider, assign to first channel of the device
      SelectAssigneeID := AddSelectSlide('SING_OPTIONS_RECORD_ASSIGNEE', InputDeviceCfg.ChannelToPlayerMap[0], IChannelPlayerTranslated);
      SelectsS[SelectAssigneeID].showArrows := false;
      SelectsS[SelectAssigneeID].oneItemOnly := false;
    end
    else
    begin
      // current device does not have any channels
      // add slider but hide it and assign a dummy variable to it
      SelectAssigneeID := AddSelectSlide('SING_OPTIONS_RECORD_ASSIGNEE', ChannelToPlayerMapDummy, IChannelPlayerTranslated);
      SelectsS[SelectAssigneeID].Visible := false;
      SelectsS[SelectAssigneeID].showArrows := false;
    end;

    YNextWidget := Round(SelectsS[SelectAssigneeID].Y + SelectsS[SelectAssigneeID].H + BarUpperSpacing);
    VUMeter := TVUMeter.Create(SelectsS[SelectAssigneeID].TextureSBG.X, YNextWidget, SelectsS[SelectAssigneeID].TextureSBG.W, 2.0*BarHeight);
    YNextWidget := Round(VUMeter.Y + VUMeter.H + BarLowerSpacing);
    NumWidgets := Length(Widgets);
    SetLength(Widgets, NumWidgets + 1);
    Widgets[NumWidgets] := VUMeter;

    SelectThresholdID := AddSelectSlide('SING_OPTIONS_SOUND_THRESHOLD', Ini.ThresholdIndex, IThreshold);
    AddSelectSlide('SING_OPTIONS_SOUND_MIC_BOOST', Ini.MicBoost, IMicBoostTranslated);
  end;
end;

end.
