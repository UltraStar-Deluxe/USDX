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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/menu/UDisplay.pas $
 * $Id: UDisplay.pas 3150 2015-10-20 00:07:57Z basisbit $
 *}

unit UDisplay;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UDisplayRoles,
  UCommon,
  Math,
  sdl2,
  SysUtils,
  UMenu,
  UPath,
  UMusic,
  URenderer,
  UHookableEvent,
  UMenuText, USong, USongProblems;

type
  TDisplay = class
    private
      ePreDraw: THookableEvent;
      eDraw: THookableEvent;

      // fade-to-black
      BlackScreen:   boolean;

      FadeEnabled:   boolean;  // true if fading is enabled
      FadeFailed:    boolean;  // true if fading is possible (enough memory, etc.)
      FadeStartTime: cardinal; // time when fading starts, 0 means that the fade texture must be initialized
      ShownScreen: PMenu; // target that has received OnShow for this transition

      OpaqueFadeTex: array[1..MaxPlayerDisplays] of TTexture;
      FadeTex: array[1..MaxPlayerDisplays] of TTexture;
      FadeForeground: array[1..MaxPlayerDisplays] of boolean;
      FadeWidth, FadeHeight: array[1..MaxPlayerDisplays] of integer;
      CursorScreen: integer;
 
      FPSCounter:    cardinal;
      NextFPSSwap:   cardinal;

      OSD_LastError: string;
      ProblemFlags: TSongProblems;
      ProblemFlagsUnavailable: boolean;
      SongProblemTexture: TTexture;
      procedure DrawMenu(Screen: PMenu);
      procedure DrawPopup;
      procedure CaptureFade(View: integer);
      procedure DrawFade(View: integer; Progress: real);
      procedure ResizeFadeTextures(View: integer);
      procedure DrawAuxiliaryViews;
      function InitializeNextScreen: boolean;
      function ProblemSong: TSong;
      function EnsureProblemFlags: boolean;
      procedure DrawSongProblem;
    private

      { software cursor data }
      Cursor_X:              double;
      Cursor_Y:              double;
      Cursor_Pressed:        boolean;

      // used for cursor fade out when there is no movement
      Cursor_Visible:      boolean;
      Cursor_LastMove:     cardinal;
      Cursor_Fade:         boolean;

      Cursor_Update:       boolean;

      ScreenshotNotice: UTF8String;
      ScreenshotNoticeStarted: cardinal;
      procedure DrawScreenshotNotice;
      procedure DrawDebugInformation;

      { called by MoveCursor and OnMouseButton to update last move and start fade in }
      procedure UpdateCursorFade;

    public
      Cursor_HiddenByScreen: boolean; // hides software cursor and deactivate auto fade in, must be public for access in UMenuButton

      NextScreen:          PMenu;
      CurrentScreen:       PMenu;

      // popup data
      NextScreenWithCheck: Pmenu;
      CheckOK:             boolean;

      // FIXME: Fade is set to 0 in UMain and other files but not used here anymore.
      Fade:                real;

      constructor Create;
      destructor  Destroy; override;


      procedure SaveScreenShot;
      procedure HandleSDLScreenshotKey(Key: cardinal; KeyModifiers: word);

      function  Draw: boolean;

      // TODO rewrite ParseInput to include handling/suppressing input as return, use KeepGoing as by-reference
      { checks if display is handling the passed key in ParseInput. calls HandleInput of cur or next Screen if assigned }
      function ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown : boolean; out SuppressKey: boolean): boolean;

      { calls ParseInput of cur or next Screen if assigned }
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown : boolean; Repeated : boolean = false): boolean;

      { calls ParseMouse of cur or next Screen if assigned }
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;

      { sets SDL_ShowCursor depending on options set in Ini }
      procedure SetCursor;

      { called when cursor moves, positioning of software cursor }
      procedure MoveCursor(View: integer; X, Y: double);
      procedure MouseLeftWindow(View: integer);

      { called when left or right mousebutton is pressed or released }
      procedure OnMouseButton(Pressed: boolean);
      { fades to specific screen (playing specified sound) }
      function FadeTo(Screen: PMenu; const aSound: TAudioPlaybackStream = nil): PMenu;

      { abort fading to the current screen, may be used in OnShow, or during fade process }
      procedure AbortScreenChange;

      { draws software cursor }
      procedure DrawCursor;

      { forces to update cursor (position and set visibility) }
      procedure UpdateCursor;

      { returns whether this display is requesting an cursor update }
      function NeedsCursorUpdate(): boolean;

      { called when the window has been resized }
      procedure OnWindowResized(); virtual;

  end;

var
  Display: TDisplay;
  LastFPS:       cardinal;

const
  { constants for screen transition
    time in milliseconds }
  FADE_DURATION = 400;
  { constants for software cursor effects
    time in milliseconds }
  CURSOR_FADE_IN_TIME = 100;      // milliseconds the fade in effect lasts
  CURSOR_FADE_OUT_TIME = 150;    // milliseconds the fade out effect lasts
  CURSOR_AUTOHIDE_TIME = 1000;   // milliseconds until auto fade out starts if there is no mouse movement

implementation

uses UDuplicateSongUI, UMenuBackground,
  UPlatform, USongs, UThemes, UNote, USkins,
  UText,
  StrUtils,
  UCommandLine,
  UGraphic,
  UIni,
  UImage,
  ULog,
  UMain,
  URemoteOverlay,
  UTime,
  ULanguage,
  UPathUtils,
  UScale
  {$IFDEF MSWINDOWS}
  ,Windows
  {$ENDIF}
  ;

{$IFDEF MSWINDOWS}
const
  PRINTSCREEN_HOTKEY_ID = 1;
  {$IFNDEF MOD_NOREPEAT}
  MOD_NOREPEAT = $4000;
  {$ENDIF}

var
  PrintScreenHotKeyRegistered: boolean = false;
  PrintScreenHookInstalled: boolean = false;

procedure HandlePrintScreenHotKey(Data: Pointer);
begin
  if Assigned(Display) then
    Display.SaveScreenShot;
end;

procedure PrintScreenWindowsMessageHook(userdata, hWnd: Pointer; mesage: UInt32; wParam: UInt64; lParam: SInt64); cdecl;
begin
  if (mesage = WM_HOTKEY) and (wParam = PRINTSCREEN_HOTKEY_ID) then
  begin
    MainThreadExec(@HandlePrintScreenHotKey, nil);
  end;
end;

procedure RegisterPrintScreenHotKey;
begin
  if not PrintScreenHookInstalled then
  begin
    SDL_SetWindowsMessageHook(@PrintScreenWindowsMessageHook, nil);
    PrintScreenHookInstalled := true;
  end;

  if not PrintScreenHotKeyRegistered then
    PrintScreenHotKeyRegistered := RegisterHotKey(0, PRINTSCREEN_HOTKEY_ID, MOD_NOREPEAT, VK_SNAPSHOT);
end;

procedure UnregisterPrintScreenHotKey;
begin
  if PrintScreenHotKeyRegistered then
  begin
    UnregisterHotKey(0, PRINTSCREEN_HOTKEY_ID);
    PrintScreenHotKeyRegistered := false;
  end;

  if PrintScreenHookInstalled then
  begin
    SDL_SetWindowsMessageHook(nil, nil);
    PrintScreenHookInstalled := false;
  end;
end;
{$ENDIF}

procedure TDisplay.HandleSDLScreenshotKey(Key: cardinal; KeyModifiers: word);
begin
  {$IFDEF MSWINDOWS}
  // RegisterHotKey owns unmodified PrintScreen only. Keep SDL handling for
  // modified keys and as a fallback if native registration failed.
  if PrintScreenHotKeyRegistered and (Key = SDLK_PRINTSCREEN) and
    ((KeyModifiers and (KMOD_CTRL or KMOD_SHIFT or KMOD_ALT or KMOD_GUI)) = 0) then
    Exit;
  {$ENDIF}
  SaveScreenShot;
end;

constructor TDisplay.Create;
begin
  inherited Create;

  // create events for plugins
  ePreDraw := THookableEvent.Create('Display.PreDraw');
  eDraw := THookableEvent.Create('Display.Draw');

  // init popup
  CheckOK             := false;
  NextScreen          := nil;
  NextScreenWithCheck := nil;
  BlackScreen         := false;

  // init fade
  FadeStartTime := 0;
  FadeEnabled := (Ini.ScreenFade = 1);
  FadeFailed  := false;
  ShownScreen := nil;


  // set LastError for OSD to No Error
  OSD_LastError := 'No Errors';

  // software cursor default values
  Cursor_LastMove := 0;
  Cursor_Visible  := false;
  Cursor_Pressed  := false;
  Cursor_X        := -1;
  Cursor_Y        := -1;
  Cursor_Fade     := false;
  Cursor_HiddenByScreen := false;
  Cursor_Update   := false;

  {$IFDEF MSWINDOWS}
  RegisterPrintScreenHotKey;
  {$ENDIF}
end;

destructor TDisplay.Destroy;
var
  I: integer;
begin
  SongProblemTexture.Free;
  for I := 1 to MaxPlayerDisplays do
  begin
    FadeTex[I].Free;
    OpaqueFadeTex[I].Free;
  end;
  {$IFDEF MSWINDOWS}
  UnregisterPrintScreenHotKey;
  {$ENDIF}
  inherited Destroy;
end;

procedure TDisplay.ResizeFadeTextures(View: integer);
begin
  if (FadeWidth[View] = ScreenW) and (FadeHeight[View] = ScreenH) then Exit;
  FreeAndNil(FadeTex[View]);
  FreeAndNil(OpaqueFadeTex[View]);
  FadeWidth[View] := ScreenW;
  FadeHeight[View] := ScreenH;
  FadeTex[View] := Renderer.CreateTexture(nil, PATH_NONE, ScreenW, ScreenH,
    TEXTURE_TYPE_TRANSPARENT, false);
end;

procedure TDisplay.DrawAuxiliaryViews;
var
  Role: TDisplayRole;
begin
  for Role := drLyrics to drVideo do
    if DisplayWindowActive(Role) and ActivateDisplayView(Ord(Role)) then
    begin
      Renderer.SetViewPort(0, 0, ScreenW, ScreenH);
      Renderer.SetClearColor(0, 0, 0, 1);
      Renderer.ClearFrameBuffer(CLEAR_COLOR or CLEAR_DEPTH);
      if not BlackScreen and Assigned(ScreenSing) and Assigned(CurrentScreen) and
         (CurrentScreen^ = ScreenSing) and ScreenSing.ShowFinish then
        ScreenSing.DrawDisplayRole(Role);
      PresentDisplayView;
    end;
end;

function TDisplay.InitializeNextScreen: boolean;
var Target: PMenu;
begin
  Target := NextScreen;
  Result := Target <> nil;
  if not Result then Exit;
  if ShownScreen <> Target then
  begin
    // Set before the callback: OnShow may request another destination.
    ShownScreen := Target;
    Target.OnShow;
  end;
  Result := NextScreen = Target;
  if not Result then
  begin
    ShownScreen := nil;
    FadeStartTime := 0;
  end;
end;

procedure TDisplay.DrawMenu(Screen: PMenu);
begin
  ePreDraw.CallHookChain(false);
  Screen.Draw;
  eDraw.CallHookChain(false);
end;

procedure TDisplay.DrawPopup;
begin
  if (ScreenPopupError <> nil) and ScreenPopupError.Visible then
    ScreenPopupError.Draw
  else if (ScreenPopupInfo <> nil) and ScreenPopupInfo.Visible then
    ScreenPopupInfo.Draw
  else if (ScreenPopupCheck <> nil) and ScreenPopupCheck.Visible then
    ScreenPopupCheck.Draw
  else if (DuplicateSongPopup <> nil) and DuplicateSongPopup.Visible then
    DuplicateSongPopup.Draw
  else if (ScreenPopupInsertUser <> nil) and ScreenPopupInsertUser.Visible then
    ScreenPopupInsertUser.Draw
  else if (ScreenPopupSendScore <> nil) and ScreenPopupSendScore.Visible then
    ScreenPopupSendScore.Draw
  else if (ScreenPopupScoreDownload <> nil) and ScreenPopupScoreDownload.Visible then
    ScreenPopupScoreDownload.Draw
  else if (ScreenPopupHelp <> nil) and ScreenPopupHelp.Visible then
    ScreenPopupHelp.Draw;
end;

procedure TDisplay.CaptureFade(View: integer);
begin
  ResizeFadeTextures(View);
  Renderer.GetError;
  FadeForeground[View] := not BlackScreen and
    Renderer.BeginTextureCapture(FadeTex[View], ScreenW, ScreenH);
  if FadeForeground[View] then
  begin
    Renderer.SetViewPort(0, 0, ScreenW, ScreenH);
    Renderer.SetClearColor(0, 0, 0, 0);
    Renderer.ClearFrameBuffer(CLEAR_COLOR or CLEAR_DEPTH);
    TMenuBackground.SuppressDrawing := true;
  end;
  try
    // An aborted destination may not have finished initialization.
    if CurrentScreen.ShowFinish then DrawMenu(CurrentScreen);
  finally
    TMenuBackground.SuppressDrawing := false;
    if FadeForeground[View] then Renderer.EndTextureCapture;
  end;
  if not FadeForeground[View] then
  begin
    if OpaqueFadeTex[View] = nil then
      OpaqueFadeTex[View] := Renderer.CreateTexture(nil, PATH_NONE,
        ScreenW, ScreenH, TEXTURE_TYPE_PLAIN, false);
    OpaqueFadeTex[View].CopyFrameBuffer(0, 0, ScreenW, ScreenH);
  end;

  if Renderer.Error then
  begin
    FadeFailed := true;
    Log.LogError('Fading disabled: $' + IntToHex(Renderer.GetErrorCode(), 4), 'TDisplay.Draw');
  end;
end;

procedure TDisplay.DrawFade(View: integer; Progress: real);
var
  Snapshot: TTexture;
  Zoom: real;
begin
  if FadeForeground[View] then
  begin
    Snapshot := FadeTex[View];
    Zoom := Progress;
  end
  else
  begin
    Snapshot := OpaqueFadeTex[View];
    Zoom := 0;
  end;
  if Snapshot = nil then Exit;

  with Snapshot do
  begin
    X := 0;
    Y := 0;
    W := RenderW;
    H := RenderH;
    Alpha := 1 - Progress;
    if FadeForeground[View] then
    begin
      ColR := Alpha;
      ColG := Alpha;
      ColB := Alpha;
    end
    else
    begin
      ColR := 1;
      ColG := 1;
      ColB := 1;
    end;
    TexX1 := Zoom / 2;
    TexY1 := 1 - Zoom / 2;
    TexX2 := TexY1;
    TexY2 := TexX1;
  end;
  Renderer.DepthTest := false;
  Renderer.SetPremultipliedAlpha(FadeForeground[View]);
  try
    Renderer.DrawTexture(Snapshot);
  finally
    Renderer.SetPremultipliedAlpha(false);
    Renderer.DepthTest := true;
  end;
end;

function TDisplay.Draw: boolean;
var
  View: integer;
  Target, ScreenAtStart: PMenu;
  Transition: boolean;
  Progress: real;
begin
  Result := true;
  if CheckOK then
  begin
    if Assigned(NextScreenWithCheck) then
    begin
      NextScreen := NextScreenWithCheck;
      NextScreenWithCheck := nil;
      CheckOK := false;
    end
    else
      BlackScreen := true;
  end;

  ScreenAtStart := CurrentScreen;
  Target := NextScreen;
  Transition := Assigned(Target) or BlackScreen;
  if not Transition then
  begin
    FadeStartTime := 0;
    ShownScreen := nil;
    FadeEnabled := (Ini.ScreenFade = 1) and not FadeFailed;
  end;

  try
    Progress := 1;
    if Transition then
    begin
      if FadeEnabled and not FadeFailed then
      begin
        if (FadeStartTime = 0) or (not BlackScreen and (ShownScreen <> Target)) then
        begin
          for View := 1 to Screens do
          begin
            if not ActivateDisplayView(View) then Continue;
            Renderer.SetViewPort(0, 0, ScreenW, ScreenH);
            CaptureFade(View);
            if FadeFailed or (NextScreen <> Target) then Break;
          end;
          if NextScreen <> Target then Exit;
          FadeStartTime := SDL_GetTicks;
        end;
        if not FadeFailed then Progress := Sqr((SDL_GetTicks - FadeStartTime) / FADE_DURATION);
      end;

      if not BlackScreen then
      begin
        ActivateDisplayView(1);
        Renderer.SetViewPort(0, 0, ScreenW, ScreenH);
        if not InitializeNextScreen then Exit;
        if Progress >= 1 then
        begin
          FadeStartTime := 0;
          ShownScreen := nil;
          CurrentScreen.OnHide;
          CurrentScreen.ShowFinish := false;
          CurrentScreen := Target;
          NextScreen := nil;
          CurrentScreen.OnShowFinish;
          CurrentScreen.ShowFinish := true;
          Cursor_Update := true;
          ScreenAtStart := CurrentScreen;
          Transition := false;
        end;
      end;
    end;

    for View := 1 to Screens do
    begin
      if not ActivateDisplayView(View) then Continue;
      Renderer.SetViewPort(0, 0, ScreenW, ScreenH);

      if BlackScreen then
      begin
        Renderer.SetClearColor(0, 0, 0, 1);
        Renderer.ClearFrameBuffer(CLEAR_COLOR or CLEAR_DEPTH);
      end
      else if Transition then
        DrawMenu(Target)
      else
      begin
        ePreDraw.CallHookChain(false);
        ScreenAtStart.Draw;
        DrawPopup;
        eDraw.CallHookChain(false);
      end;

      if Transition and (NextScreen <> Target) then
      begin
        ShownScreen := nil;
        FadeStartTime := 0;
        Exit;
      end;
      if Progress < 1 then DrawFade(View, Progress);

      DrawRemoteRoomOverlay;
      if (View = 1) and ((Ini.Debug = 1) or Params.Debug) then DrawDebugInformation;
      if not BlackScreen then
      begin
        DrawSongProblem;
        if View = 1 then DrawScreenshotNotice;
        DrawCursor;
      end;
      PresentDisplayView;
    end;

    if BlackScreen and (Progress >= 1) then
    begin
      ActivateDisplayView(1);
      CurrentScreen.OnHide;
      CurrentScreen.ShowFinish := false;
      CurrentScreen := nil;
      Result := false;
    end;
    DrawAuxiliaryViews;
  finally
    if ActivateDisplayView(1) then Renderer.SetViewPort(0, 0, ScreenW, ScreenH);
  end;
end;

{ sets SDL_ShowCursor depending on options set in Ini }
procedure TDisplay.SetCursor;
begin
  Cursor_HiddenByScreen := false;
  SDL_ShowCursor(0);
end;

{ called by MoveCursor and OnMouseButton to update last move and start fade in }
procedure TDisplay.UpdateCursorFade;
var
  Ticks: cardinal;
begin
  Ticks := SDL_GetTicks;

  { fade in on movement or button press, including the first movement }
  if (not Cursor_Visible) then
  begin
    if Cursor_Fade then // we use a trick here to consider progress of fade out
      Cursor_LastMove := Ticks - round(CURSOR_FADE_IN_TIME * (1 - (Ticks - Cursor_LastMove)/CURSOR_FADE_OUT_TIME))
    else
      Cursor_LastMove := Ticks;

    Cursor_Visible := true;
    Cursor_Fade := true;
  end
  else if not Cursor_Fade then
  begin
    Cursor_LastMove := Ticks;
  end;
end;

{ called when cursor moves, positioning of software cursor }
procedure TDisplay.MoveCursor(View: integer; X, Y: double);
begin
  if (View <> CursorScreen) or (X <> Cursor_X) or (Y <> Cursor_Y) then
  begin
    CursorScreen := View;
    Cursor_X := X;
    Cursor_Y := Y;

    UpdateCursorFade;
  end;
end;

procedure TDisplay.MouseLeftWindow(View: integer);
begin
  if CursorScreen = View then CursorScreen := 0;
end;

{ called when left or right mousebutton is pressed or released }
procedure TDisplay.OnMouseButton(Pressed: boolean);
begin
  Cursor_Pressed := Pressed;
  UpdateCursorFade;
end;

{ draws software cursor }
procedure TDisplay.DrawCursor;
var
  Alpha: single;
  Ticks: cardinal;
  CursorW: single;
  Texture: TTexture;
begin
  if ScreenAct = CursorScreen then
  begin // draw software cursor
    Ticks := SDL_GetTicks;

    if (Cursor_Visible) and (Ticks - Cursor_LastMove >= CURSOR_AUTOHIDE_TIME) then
    begin // start fading after one second without activity
      Cursor_Visible := false;
      Cursor_LastMove := Ticks;
      Cursor_Fade := true;
    end;

    // fading
    if Cursor_Fade then
    begin
      if Cursor_Visible then
      begin // fade in
        if (Ticks - Cursor_LastMove >= CURSOR_FADE_IN_TIME) then
          Cursor_Fade := false
        else
          Alpha := sin((Ticks - Cursor_LastMove) * 0.5 * pi / CURSOR_FADE_IN_TIME) * 0.7;
      end
      else
      begin //fade out
        if (Ticks - Cursor_LastMove >= CURSOR_FADE_OUT_TIME) then
          Cursor_Fade := false
        else
          Alpha := cos((Ticks - Cursor_LastMove) * 0.5 * pi / CURSOR_FADE_OUT_TIME) * 0.7;
      end;
    end;

    // no else if here because we may turn off fade in if block
    if not Cursor_Fade then
    begin
      if Cursor_Visible then
        Alpha := 0.7 // alpha when cursor visible and not fading
      else
        Alpha := 0;  // alpha when cursor is hidden
    end;

    if (Alpha > 0) and (not Cursor_HiddenByScreen) then
    begin
      if (Cursor_Pressed) and (Tex_Cursor_Pressed <> nil) then
        Texture := Tex_Cursor_Pressed
      else
        Texture := Tex_Cursor_Unpressed;
      if (GetLayoutScaleX > 0) and (GetLayoutScaleY > 0) then
        CursorW := 32 * GetLayoutScaleY / GetLayoutScaleX
      else
        CursorW := 32;
      with Texture do
      begin
        X := Cursor_X;
        Y := Cursor_Y;
        W := CursorW;
        H := 32;
      end;
      Texture.Alpha := Alpha;
      Renderer.DepthTest := false;
      Renderer.DrawTexture(Texture);
      Renderer.DepthTest := true;
    end;
  end;
end;

function TDisplay.ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown : boolean; out SuppressKey: boolean): boolean;
begin
  if (assigned(NextScreen)) then
    Result := NextScreen^.ShouldHandleInput(PressedKey, CharCode, PressedDown, SuppressKey)
  else if (assigned(CurrentScreen)) then
    Result := CurrentScreen^.ShouldHandleInput(PressedKey, CharCode, PressedDown, SuppressKey)
  else
    Result := True;
end;

function TDisplay.ProblemSong: TSong;
var SongIndex: integer;
begin
  Result := nil;
  if NextScreen <> nil then Exit;
  if (CurrentScreen = @ScreenSong) or
     ((CurrentScreen = @ScreenName) and ScreenName.Goto_SingScreen) then
  begin
    if ScreenSongMenu.Visible or ScreenSongJumpto.Visible then Exit;
    if CurrentScreen = @ScreenSong then SongIndex := ScreenSong.Interaction
    else SongIndex := CatSongs.Selected;
    if (SongIndex >= 0) and (SongIndex < Length(CatSongs.Song)) and
       not CatSongs.Song[SongIndex].Main then Result := CatSongs.Song[SongIndex];
  end
  else if (CurrentScreen = @ScreenSing) or (CurrentScreen = @ScreenScore) or
          (CurrentScreen = @ScreenHighScores) then Result := CurrentSong;
end;

function TDisplay.EnsureProblemFlags: boolean;
begin
  if (ProblemFlags = nil) and not ProblemFlagsUnavailable then
    try
      ProblemFlags := GetSongProblems;
    except
      on E: Exception do
      begin
        ProblemFlagsUnavailable := true;
        Log.LogError(E.Message, 'SongProblems');
        ScreenPopupError.ShowPopup(Language.Translate('SONG_PROBLEM_SAVE_FAILED'));
      end;
    end;
  Result := (ProblemFlags <> nil) and ProblemFlags.Available;
end;

procedure TDisplay.DrawSongProblem;
var
  Song: TSong;
  Style: TThemeStatic;
  IconPath: IPath;
begin
  Song := ProblemSong;
  if (Song = nil) or not EnsureProblemFlags then Exit;
  if not ProblemFlags.IsFlagged(Song.Path.Append(Song.FileName)) then Exit;
  Style := Theme.SongProblemIndicator;
  if (Style.W = 0) or (Style.H = 0) or (Style.Alpha = 0) then Exit;
  IconPath := Skin.GetTextureFileName(Style.Tex);
  if IconPath.IsUnset or not IconPath.IsFile then Exit;
  if (SongProblemTexture = nil) or not SongProblemTexture.Name.Equals(IconPath) then
  begin
    FreeAndNil(SongProblemTexture);
    SongProblemTexture := Renderer.GetTexture(IconPath, TEXTURE_TYPE_TRANSPARENT);
  end;
  if SongProblemTexture.IsEmpty then Exit;
  with SongProblemTexture do
  begin
    X := Style.X;
    Y := Style.Y;
    W := Style.W;
    H := Style.H;
    Z := Style.Z;
    ColR := Style.ColR;
    ColG := Style.ColG;
    ColB := Style.ColB;
    Alpha := Style.Alpha;
  end;
  Renderer.DrawTexture(SongProblemTexture);
end;

function TDisplay.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown : boolean; Repeated : boolean = false): boolean;
var Song: TSong;
begin
  if (PressedKey = SDLK_INSERT) and (SDL_GetModState and (KMOD_CTRL or KMOD_ALT or KMOD_SHIFT) = 0) then
  begin
    Song := ProblemSong;
    if Song <> nil then
    begin
      if PressedDown and not Repeated and EnsureProblemFlags then
        try ProblemFlags.Toggle(Song.Path.Append(Song.FileName));
        except on E: Exception do
          begin
            Log.LogError(E.Message, 'SongProblems');
            ScreenPopupError.ShowPopup(Language.Translate('SONG_PROBLEM_SAVE_FAILED'));
          end;
        end;
      Exit(true);
    end;
  end;
  if (assigned(NextScreen)) then
    Result := NextScreen^.ParseInput(PressedKey, CharCode, PressedDown, Repeated)
  else if (assigned(CurrentScreen)) then
    Result := CurrentScreen^.ParseInput(PressedKey, CharCode, PressedDown, Repeated)
  else
    Result := True;
end;

function TDisplay.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
begin
  if (assigned(NextScreen)) then
    Result := NextScreen^.ParseMouse(MouseButton, BtnDown, X, Y)
  else
  if (assigned(CurrentScreen)) then
    Result := CurrentScreen^.ParseMouse(MouseButton, BtnDown, X, Y)
  else
    Result := True;
end;

{ abort fading to the next screen, may be used in OnShow, or during fade process }
procedure TDisplay.AbortScreenChange;
  var
    Temp: PMenu;
begin
  // this is some kind of "hack" it is based on the
  // code that is used to change the screens in TDisplay.Draw
  // we should rewrite this whole behaviour, as it is not well
  // structured and not well extendable. Also we should offer
  // a possibility to change screens to plugins
  // change this code when restructuring is done
  if (assigned(NextScreen)) then
  begin
    // we have to swap the screens
    Temp := CurrentScreen;
    CurrentScreen := NextScreen;
    NextScreen := Temp;

    // and call the OnShow procedure of the previous screen
    // because it was already called by default fade procedure
    NextScreen.OnShow;
    
  end;
end;

{ fades to specific screen (playing specified sound)
  returns old screen }
function TDisplay.FadeTo(Screen: PMenu; const aSound: TAudioPlaybackStream = nil): PMenu;
begin
  Result := CurrentScreen;
  if (Result <> nil) then
  begin
    if (aSound <> nil) then
      Result.FadeTo(Screen, aSound)
    else
      Result.FadeTo(Screen);
  end;
end;

procedure TDisplay.UpdateCursor;
begin
  UpdateCursorFade;
  Cursor_Update := true;
end;

function TDisplay.NeedsCursorUpdate: boolean;
begin
  Result := Cursor_Update and Cursor_Visible and not Cursor_Fade;
  Cursor_Update := false;
end;

procedure TDisplay.OnWindowResized();
begin
  // update cursor position once the window has been resized, otherwise the cursor jumps
  Cursor_Update := true;

  if (assigned(NextScreen)) then NextScreen^.OnWindowResized()
  else if (assigned(CurrentScreen)) then CurrentScreen^.OnWindowResized()

end;

procedure TDisplay.DrawScreenshotNotice;
const
  Duration = 4000;
  Margin = 12;
  Padding = 8;
  NoticeHeight = 26;
var
  Width, X, Y: real;
begin
  if ScreenshotNotice = '' then Exit;
  if SDL_GetTicks - ScreenshotNoticeStarted >= Duration then
  begin
    ScreenshotNotice := '';
    Exit;
  end;

  Renderer.DepthTest := false;
  SetFont(0, ftRegular);
  SetFontSize(12);
  SetFontItalic(false);
  SetFontReflection(false, 0);
  SetFontZ(0);
  SetFontColor(1, 1, 1, 1);
  Width := TextWidth(ScreenshotNotice);
  X := RenderW - Margin - Width - 2 * Padding;
  Y := RenderH - 48 - NoticeHeight;
  Renderer.DrawQuad(X, Y, 0, Width + 2 * Padding, NoticeHeight, 0, 0, 0, 0.8);
  SetFontPos(X + Padding, Y + 5);
  PrintText(ScreenshotNotice);
end;

procedure TDisplay.SaveScreenShot;
var
  Num:        integer;
  FileName:   IPath;
  Prefix:     UTF8String;
  ScreenData: PByte;
  Surface:    PSDL_Surface;
  Success:    boolean;
  RowSize:    integer;
begin

  // Exit if Screenshot-path does not exist or read-only
  if (ScreenshotsPath.IsUnset) then
    Exit;

  for Num := 1 to 9999 do
  begin
    // fill prefix to 4 digits with leading '0', e.g. '0001'
    Prefix := Format('screenshot%.4d', [Num]);
    FileName := ScreenshotsPath.Append(Prefix + '.jpg');
    if not FileName.Exists() then
      break;
  end;
  ScreenData := Renderer.GetFrameBufferData(RowSize);

  // on big endian machines (powerpc) this may need to be changed to
  // Needs to be tested. KaMiSchi Sept 2008
  // in this case one may have to add " glext, " to the list of used units
  //  glReadPixels(0, 0, ScreenW, ScreenH, GL_BGR, GL_UNSIGNED_BYTE, ScreenData);
  Surface := SDL_CreateRGBSurfaceFrom(
      ScreenData, ScreenW, ScreenH, 24, RowSize,
      $0000FF, $00FF00, $FF0000, 0);

   Success := WriteJPGImage(FileName, Surface, 95);
  //  Success := WriteBMPImage(FileName, Surface);
  //Success := WritePNGImage(FileName, Surface);
  if Success then
    ScreenshotNotice := Format(Language.Translate('SCREENSHOT_SAVED'), [FileName.GetName.ToUTF8()])
  else
    ScreenshotNotice := Language.Translate('SCREENSHOT_FAILED');
  ScreenshotNoticeStarted := SDL_GetTicks;

  SDL_FreeSurface(Surface);
  FreeMem(ScreenData);

end;

//------------
// DrawDebugInformation - procedure draw fps and some other informations on screen
//------------
procedure TDisplay.DrawDebugInformation;
var
  Ticks: cardinal;
begin
  Renderer.DepthTest := false;
  // Some White Background for information
  Renderer.DrawQuad(690, 0, 0, 110, 35, 1, 1, 1, 0.5);

  // set font specs
  SetFontFamily(0);
  SetFontStyle(ftRegular);
  SetFontSize(21);
  SetFontItalic(false);
  SetFontColor(0, 0, 0, 1);

  // calculate fps
  Ticks := SDL_GetTicks();
  if (Ticks >= NextFPSSwap) then
  begin
    LastFPS := FPSCounter * 4;
    FPSCounter := 0;
    NextFPSSwap := Ticks + 250;
  end;

  Inc(FPSCounter);

  // draw text

  // fps
  SetFontPos(695, 0);
  PrintText ('FPS: ' + InttoStr(LastFPS));

  SetFontPos(695, 13);
  SetFontColor(0.8, 0.5, 0.2, 1);
  PrintText ('Game.Debug');
  Renderer.DepthTest := true;
end;

end.
