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
 * $URL: https://ultrastardx.svn.sourceforge.net/svnroot/ultrastardx/trunk/src/screens/UScreenOptionsGraphics.pas $
 * $Id: UScreenOptionsGraphics.pas 2338 2010-05-03 21:58:30Z k-m_schindler $
 *}

unit UScreenOptionsGraphics;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UDisplay,
  UDisplayRoles,
  UFiles,
  UIni,
  UMenu,
  UMusic,
  UThemes,
  sdl2;

type
  TScreenOptionsGraphics = class(TOptionsMenu)
    private
      SelectWindowMode:    cardinal;
      SelectResolution:    cardinal;

      IResolutionEmpty:    array of UTF8String;
      ResolutionEmpty:     integer; // not used, only to prevent changing original by-ref passed variable

      OldWindowMode: integer;
      UseDesktopFullscreenResolution: boolean;
      DisplayAssignments: TDisplayRoles;
      DisplayNames: TDisplayNames;
      DisplaySelections: array of integer;
      DisplaySliders: array of cardinal;
      DisplayChoices: array of TDisplayRoles;
      DisplayRolesChanged: boolean;
      DetectDisplaysButton, ApplyDisplaysButton: integer;
{$IFDEF UseMpvVideo}
      SelectVideoBackend, SelectVideoHardware: cardinal;
      VideoBackendIndex: integer;
      VideoHardwareIndex: integer;
      VideoBackendOptions: array of UTF8String;
      VideoHardwareOptions: array of UTF8String;
      procedure StoreVideoOptions;
{$ENDIF}

      procedure RefreshDisplayOptions;
      procedure UpdateDisplayRole;
      procedure ApplyDisplays;
      procedure ApplyOptions;
      procedure ChangeDisplayOption(Increment: boolean);
      procedure UpdateWindowMode;
      procedure UpdateResolution;

    public
      constructor Create; override;
      function DisplayCount: integer;
      procedure SetInteraction(Num: integer); override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      procedure OnShow; override;
      procedure OnHide; override;
      procedure OnWindowResized; override;

    protected
      procedure LoadWidgets; override;
  end;

const
  ID='ID_072';   //for help system

implementation

uses
  UGraphic,
  UCommandLine,
  UHelp,
  ULanguage,
  ULog,
  UMain,
  UUnicodeUtils,
  SysUtils;

procedure RedetectGraphicsDisplays(Data: Pointer);
var
  OldMenu, NewMenu: TScreenOptionsGraphics;
begin
  if not Assigned(Display) or (Display.CurrentScreen <> @ScreenOptionsGraphics) or
     Assigned(Display.NextScreen) then Exit;
  OldMenu := ScreenOptionsGraphics;
  OldMenu.UpdateDisplayRole;

  SDL_PumpEvents;
  NewMenu := TScreenOptionsGraphics.Create;
  if OldMenu.DisplayRolesChanged then
    NewMenu.DisplayAssignments := ReadDisplayRoles(WriteDisplayRoles(OldMenu.DisplayAssignments),
      OldMenu.DisplayNames, NewMenu.DisplayNames);
  NewMenu.DisplayRolesChanged := OldMenu.DisplayRolesChanged;
  NewMenu.OldWindowMode := OldMenu.OldWindowMode;
  NewMenu.UseDesktopFullscreenResolution := OldMenu.UseDesktopFullscreenResolution;
{$IFDEF UseMpvVideo}
  NewMenu.VideoBackendIndex := OldMenu.VideoBackendIndex;
  NewMenu.VideoHardwareIndex := OldMenu.VideoHardwareIndex;
  NewMenu.UpdateSelectSlideOptions(NewMenu.SelectVideoBackend, NewMenu.VideoBackendOptions, NewMenu.VideoBackendIndex);
  NewMenu.UpdateSelectSlideOptions(NewMenu.SelectVideoHardware, NewMenu.VideoHardwareOptions, NewMenu.VideoHardwareIndex);
{$ENDIF}
  NewMenu.ShowFinish := OldMenu.ShowFinish;
  NewMenu.UpdateResolution;
  NewMenu.RefreshDisplayOptions;
  NewMenu.Interaction := NewMenu.DetectDisplaysButton;
  NewMenu.TakeBackgroundFrom(OldMenu);
  ScreenOptionsGraphics := NewMenu;
  OldMenu.Free;
end;

procedure TScreenOptionsGraphics.SetInteraction(Num: integer);
begin
  if Num <> SelInteraction then UpdateDisplayRole;
  inherited SetInteraction(Num);
end;

function TScreenOptionsGraphics.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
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
    end;
    
    // check special keys
    case PressedKey of
      SDLK_ESCAPE,
      SDLK_BACKSPACE :
        begin
          ApplyOptions;
          AudioPlayback.PlaySound(SoundLib.Back);
          FadeTo(@ScreenOptions);
        end;
      SDLK_TAB:
      begin
        ScreenPopupHelp.ShowPopup();
      end;
      SDLK_RETURN:
        begin
          if SelInteraction = High(Interactions) then
          begin
            ApplyOptions;
            AudioPlayback.PlaySound(SoundLib.Back);
            FadeTo(@ScreenOptions);
          end
          else if SelInteraction = DetectDisplaysButton then
          begin
            AudioPlayback.PlaySound(SoundLib.Option);
            MainThreadExec(@RedetectGraphicsDisplays, nil);
          end
          else if SelInteraction = ApplyDisplaysButton then
          begin
            AudioPlayback.PlaySound(SoundLib.Option);
            ApplyDisplays;
          end
          else
            UpdateDisplayRole;
        end;
      SDLK_DOWN:
        InteractNext;
      SDLK_UP :
        InteractPrev;
      SDLK_RIGHT: ChangeDisplayOption(true);
      SDLK_LEFT: ChangeDisplayOption(false);
    end;
  end;
end;

procedure TScreenOptionsGraphics.ChangeDisplayOption(Increment: boolean);
var
  PreviousMode, PreviousResolution: integer;
begin
  if Interactions[SelInteraction].Typ <> iSelectS then Exit;
  PreviousMode := Ini.FullScreen;
  PreviousResolution := Ini.ResolutionFullscreen;
  AudioPlayback.PlaySound(SoundLib.Option);
  if Increment then InteractInc else InteractDec;

  if Interactions[SelInteraction].Num = SelectWindowMode then
  begin
    if PreviousMode <> Ini.FullScreen then
      UseDesktopFullscreenResolution := Ini.FullScreen = 1;
    UpdateResolution;
  end
  else if (Interactions[SelInteraction].Num = SelectResolution) and
     (PreviousResolution <> Ini.ResolutionFullscreen) then
    UseDesktopFullscreenResolution := false;
end;

constructor TScreenOptionsGraphics.Create;
begin
  inherited Create;
  DisplayNames := GetDisplayNames;
  DisplayAssignments := Ini.GetDisplayAssignments(DisplayNames);
  SetLength(DisplaySelections, Length(DisplayAssignments));
  SetLength(DisplaySliders, Length(DisplayAssignments));
  SetLength(DisplayChoices, Length(DisplayAssignments));
  ResolutionEmpty := 0;
  SetLength(IResolutionEmpty, 1);
  IResolutionEmpty[0] := '---';
{$IFDEF UseMpvVideo}
  SetLength(VideoBackendOptions, 2);
  VideoBackendOptions[0] := 'FFmpeg';
  VideoBackendOptions[1] := 'MPV';
  SetLength(VideoHardwareOptions, 2);
  VideoHardwareOptions[0] := Language.Translate('OPTION_VALUE_OFF');
  VideoHardwareOptions[1] := Language.Translate('OPTION_VALUE_AUTO');
  VideoBackendIndex := Ord(Ini.VideoBackend = 'mpv');
  VideoHardwareIndex := Ord(Ini.VideoHardwareDecoding = 'auto');
{$ENDIF}
  Description := Language.Translate('SING_OPTIONS_GRAPHICS_DESC');
  WhereAmI := Language.Translate('SING_OPTIONS_GRAPHICS_WHEREAMI');
  Load;
  RefreshDisplayOptions;
end;

function TScreenOptionsGraphics.DisplayCount: integer;
begin
  Result := Length(DisplayNames);
end;

procedure TScreenOptionsGraphics.OnShow;
var
  W, H: integer;
begin
  inherited;
  DisplayRolesChanged := false;
  UseDesktopFullscreenResolution := false;
  DisplayAssignments := Ini.GetDisplayAssignments(DisplayNames);
  RefreshDisplayOptions;

  if CurrentWindowMode = Mode_Windowed then
  begin
    SDL_GetWindowSize(Screen, @W, @H);
    if (W > 0) and (H > 0) then Ini.SetResolution(W, H, false, true);
  end;
  UpdateWindowMode();
  UpdateResolution();

  Interaction := 0;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenOptionsGraphics');
end;

procedure TScreenOptionsGraphics.OnHide;
begin
  inherited;
  Ini.ClearCustomResolutions();
end;

procedure TScreenOptionsGraphics.OnWindowResized;
begin
  inherited;
  UpdateResolution;
end;

procedure TScreenOptionsGraphics.UpdateWindowMode;
begin

  UpdateSelectSlideOptions(SelectWindowMode, IFullScreenTranslated, Ini.FullScreen);
  OldWindowMode := integer(Ini.FullScreen);
end;

procedure TScreenOptionsGraphics.UpdateResolution;
begin

  if Ini.Fullscreen = 2 then
    UpdateSelectSlideOptions(SelectResolution, IResolutionEmpty, ResolutionEmpty)
  else if Ini.Fullscreen = 1 then
  begin
    if UseDesktopFullscreenResolution then
      Ini.SelectDesktopFullscreenResolution(DisplayForRole(DisplayAssignments, drPlayer1));
    UpdateSelectSlideOptions(SelectResolution, IResolutionFullScreen, Ini.ResolutionFullscreen);
  end
  else
    UpdateSelectSlideOptions(SelectResolution, IResolution, Ini.Resolution);

end;

{$IFDEF UseMpvVideo}
procedure TScreenOptionsGraphics.StoreVideoOptions;
begin
  if VideoBackendIndex = 1 then Ini.VideoBackend := 'mpv'
  else Ini.VideoBackend := 'ffmpeg';
  if VideoHardwareIndex = 1 then Ini.VideoHardwareDecoding := 'auto'
  else Ini.VideoHardwareDecoding := 'no';
end;
{$ENDIF}

procedure TScreenOptionsGraphics.LoadWidgets;
var
  I: integer;
  Caption: UTF8String;
begin
  SelectWindowMode := AddSelectSlide('SING_OPTIONS_GRAPHICS_FULLSCREEN', Ini.Fullscreen, IFullScreenTranslated);
  SelectResolution := AddSelectSlide('SING_OPTIONS_GRAPHICS_RESOLUTION', Ini.Resolution, IResolution);
  AddButton('SING_OPTIONS_DISPLAY_DETECT');
  DetectDisplaysButton := High(Interactions);
  for I := 0 to High(DisplaySliders) do
  begin
    DisplaySliders[I] := AddSelectSlide('SING_OPTIONS_DISPLAY', DisplaySelections[I], ['']);
    Caption := Format(Language.Translate('SING_OPTIONS_DISPLAY'), [I + 1]);
    if DisplayNames[I] <> '' then Caption := Caption + ' - ' + DisplayNames[I];
    SelectsS[DisplaySliders[I]].Text.Text := Caption;
  end;
  AddButton('SING_OPTIONS_DISPLAY_APPLY');
  ApplyDisplaysButton := High(Interactions);
  AddSelectSlide('SING_OPTIONS_GRAPHICS_VISUALIZER', Ini.VisualizerOption, IVisualizerTranslated);
  AddSelectSlide('SING_OPTIONS_GRAPHICS_OSCILLOSCOPE', Ini.Oscilloscope, IOscilloscopeTranslated);
  AddSelectSlide('SING_OPTIONS_GRAPHICS_PITCH_TRACE', Ini.PitchTrace, IOscilloscopeTranslated);
  AddSelectSlide('SING_OPTIONS_GRAPHICS_MOVIE_SIZE', Ini.MovieSize, IMovieSizeTranslated);
{$IFDEF UseMpvVideo}
  SelectVideoBackend := AddSelectSlide('SING_OPTIONS_GRAPHICS_VIDEO_BACKEND', VideoBackendIndex, VideoBackendOptions);
  SelectVideoHardware := AddSelectSlide('SING_OPTIONS_GRAPHICS_VIDEO_HWDEC', VideoHardwareIndex, VideoHardwareOptions);
{$ENDIF}
end;

procedure TScreenOptionsGraphics.RefreshDisplayOptions;
var
  Values: array of UTF8String;
  Role: TDisplayRole;
  I, J: integer;
  LastPlayerRole: TDisplayRole;

  procedure AddRole(Value: TDisplayRole; const Caption: UTF8String);
  var
    Index: integer;
  begin
    Index := Length(Values);
    SetLength(Values, Index + 1);
    SetLength(DisplayChoices[I], Index + 1);
    Values[Index] := Caption;
    DisplayChoices[I][Index] := Value;
  end;

begin
  for I := 0 to High(DisplayAssignments) do
  begin
    Values := nil;
    DisplayChoices[I] := nil;
    if (DisplayAssignments[I] = drPlayer1) and
       (DisplayForRole(DisplayAssignments, drPlayer2) = -1) and
       (CountDisplayRole(DisplayAssignments, drPlayer1) = 1) then
      AddRole(drPlayer1, Format(Language.Translate('SING_OPTIONS_DISPLAY_PLAYER'), [1]))
    else
    begin
      AddRole(drUnused, Language.Translate('SING_OPTIONS_DISPLAY_UNUSED'));
      LastPlayerRole := NextPlayerRole(DisplayAssignments);
      if (DisplayAssignments[I] in [drPlayer1..drPlayer4]) and
         (DisplayForRole(DisplayAssignments, LastPlayerRole) < 0) and
         (CountDisplayRole(DisplayAssignments, DisplayAssignments[I]) = 1) then
        LastPlayerRole := Pred(LastPlayerRole);
      for Role := drPlayer1 to LastPlayerRole do
        AddRole(Role, Format(Language.Translate('SING_OPTIONS_DISPLAY_PLAYER'), [Ord(Role)]));
      AddRole(drLyrics, Language.Translate('SING_OPTIONS_DISPLAY_LYRICS'));
      AddRole(drVideo, Language.Translate('SING_OPTIONS_DISPLAY_VIDEO'));
    end;

    for J := 0 to High(DisplayChoices[I]) do
      if DisplayChoices[I][J] = DisplayAssignments[I] then
      begin
        DisplaySelections[I] := J;
        Break;
      end;
    UpdateSelectSlideOptions(DisplaySliders[I], Values, DisplaySelections[I]);
  end;
end;

procedure TScreenOptionsGraphics.UpdateDisplayRole;
var
  I: integer;
begin
  if (SelInteraction < 0) or (SelInteraction > High(Interactions)) or
     (Interactions[SelInteraction].Typ <> iSelectS) then Exit;
  for I := 0 to High(DisplaySliders) do
    if Interactions[SelInteraction].Num = DisplaySliders[I] then
    begin
      if Length(DisplayChoices[I]) = 0 then Exit;
      if DisplayAssignments[I] <> DisplayChoices[I][DisplaySelections[I]] then
      begin
        AssignDisplayRole(DisplayAssignments, I, DisplayChoices[I][DisplaySelections[I]]);
        DisplayRolesChanged := true;
        if UseDesktopFullscreenResolution then UpdateResolution;
      end;
      RefreshDisplayOptions;
      Exit;
    end;
end;

procedure TScreenOptionsGraphics.ApplyDisplays;
begin
  UpdateDisplayRole;
  if DisplayRolesChanged then
  begin
    Ini.DisplayRoles := WriteDisplayRoles(DisplayAssignments);
    Ini.DisplayRoleNames := DisplayNames;
    Params.LegacyScreens := 0;
    DisplayRolesChanged := false;
  end;
  UGraphic.UpdateDisplayWindows;
  if OldWindowMode <> Ini.FullScreen then UGraphic.UpdateVideoMode;
  UGraphic.UpdateResolution;
  OldWindowMode := Ini.FullScreen;
  Ini.SaveDisplaySettings;
end;

procedure TScreenOptionsGraphics.ApplyOptions;
begin
{$IFDEF UseMpvVideo}
  StoreVideoOptions;
{$ENDIF}
  ApplyDisplays;
  Ini.Save;
end;

end.
