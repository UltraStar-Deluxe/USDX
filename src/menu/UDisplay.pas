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

      OpaqueFadeTex: array[0..1] of TTexture;
      FadeTex:       array[0..1] of TTexture;
      FadeForeground: array[0..1] of boolean;
      TexW, TexH:    Cardinal;
 
      FPSCounter:    cardinal;
      NextFPSSwap:   cardinal;

      OSD_LastError: string;
      ProblemFlags: TSongProblems;
      ProblemFlagsUnavailable: boolean;
      SongProblemTexture: TTexture;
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

      procedure InitFadeTextures();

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
      procedure MoveCursor(X, Y: double);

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

  InitFadeTextures();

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
begin
  SongProblemTexture.Free;
  FadeTex[0].Free;
  FadeTex[1].Free;
  OpaqueFadeTex[0].Free;
  OpaqueFadeTex[1].Free;
  {$IFDEF MSWINDOWS}
  UnregisterPrintScreenHotKey;
  {$ENDIF}
  inherited Destroy;
end;

procedure TDisplay.InitFadeTextures();
var
  i: integer;
begin
  TexW := ScreenWPerScreen;
  TexH := ScreenH;
  for i := 0 to 1 do
  begin
    FreeAndNil(OpaqueFadeTex[i]);
    FadeTex[i] := Renderer.CreateTexture(nil, PATH_NONE, TexW, TexH, TEXTURE_TYPE_TRANSPARENT, false);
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

function TDisplay.Draw: boolean;
var
  S:               integer;
  Snapshot: TTexture;
  FadeStateSquare, FadeZoom: real;
  FadeW, FadeH:    real;
  FadeCopyW, FadeCopyH: integer;
  DrawnScreen: PMenu;

begin
  Result := true;

  for S := 1 to Screens do
  begin
    ScreenAct := S;
    Renderer.SetViewPort((S-1) * ScreenWPerScreen, 0, ScreenWPerScreen, ScreenH);

    // popup check was successful... move on
    if CheckOK then
    begin
      if assigned(NextScreenWithCheck) then
      begin
        NextScreen := NextScreenWithCheck;
        NextScreenWithCheck := nil;
        CheckOk := false;
      end
      else
      begin
        // on end of game fade to black before exit
        BlackScreen := true;
      end;
    end;

    if (not assigned(NextScreen)) and (not BlackScreen) then
    begin
      ePreDraw.CallHookChain(false);
      CurrentScreen.Draw;

      // popup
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

      // fade
      FadeStartTime := 0;
      ShownScreen := nil;
      if ((Ini.ScreenFade = 1) and (not FadeFailed)) then
        FadeEnabled := true
      else
        FadeEnabled := false;

      eDraw.CallHookChain(false);
    end
    else
    begin
      // disable fading if initialization failed
      if (FadeEnabled and FadeFailed) then
      begin
        FadeEnabled := false;
      end;
      
      if not BlackScreen and (S = 1) and (ShownScreen <> NextScreen) then FadeStartTime := 0;

      if (FadeEnabled and not FadeFailed) then
      begin
        // create fading texture if we're just starting
        if FadeStartTime = 0 then
        begin
          FadeCopyW := ScreenWPerScreen;
          FadeCopyH := ScreenH;
          if (TexW < FadeCopyW) or (TexH < FadeCopyH) then
          begin
            FreeAndNil(FadeTex[0]);
            FreeAndNil(FadeTex[1]);
            InitFadeTextures();
          end;

          Renderer.GetError();
          FadeForeground[S-1] := not BlackScreen and
            Renderer.BeginTextureCapture(FadeTex[S-1], TexW, TexH);
          if FadeForeground[S-1] then
          begin
            Renderer.SetViewPort(0, 0, FadeCopyW, FadeCopyH);
            Renderer.SetClearColor(0, 0, 0, 0);
            Renderer.ClearFrameBuffer(CLEAR_COLOR or CLEAR_DEPTH);
            TMenuBackground.SuppressDrawing := true;
          end;
          try
            ePreDraw.CallHookChain(false);
            // An aborted destination may not have finished initialization.
            if CurrentScreen.ShowFinish then CurrentScreen.Draw;
            eDraw.CallHookChain(false);
          finally
            TMenuBackground.SuppressDrawing := false;
            if FadeForeground[S-1] then Renderer.EndTextureCapture;
          end;
          if not FadeForeground[S-1] then
          begin
            // Composited framebuffer snapshots must have opaque alpha.
            if OpaqueFadeTex[S-1] = nil then
              OpaqueFadeTex[S-1] := Renderer.CreateTexture(nil, PATH_NONE,
                  TexW, TexH, TEXTURE_TYPE_PLAIN, false);
            OpaqueFadeTex[S-1].CopyFrameBuffer((S-1) * ScreenWPerScreen, 0, FadeCopyW, FadeCopyH);
          end;

          if (Renderer.Error) then
          begin
            FadeFailed := true;
            Log.LogError('Fading disabled: $' + IntToHex(Renderer.GetErrorCode(), 4), 'TDisplay.Draw');
          end;

          if not BlackScreen and (S = 1) then
            if not InitializeNextScreen then Exit;


          // set fade time once on second screen (or first if screens = 1)
          if (Screens = 1) or (S = 2) then
            FadeStartTime := SDL_GetTicks;
        end; // end texture creation in first fading step

        if not BlackScreen then
        begin
          ePreDraw.CallHookChain(false);
          DrawnScreen := NextScreen;
          DrawnScreen.Draw; // draw next screen
          if NextScreen <> DrawnScreen then
          begin
            ShownScreen := nil;
            FadeStartTime := 0;
            Exit;
          end;
          eDraw.CallHookChain(false);
        end
        else if ScreenAct = 1 then
        begin
          // draw black screen
          Renderer.SetClearColor(0, 0, 0, 1);
          Renderer.ClearFrameBuffer(CLEAR_COLOR or CLEAR_DEPTH);
        end;

        // and draw old screen over it... slowly fading out
        if (FadeStartTime = 0) then
          FadeStateSquare := 0 // for first screen if screens = 2
        else
          FadeStateSquare := sqr((SDL_GetTicks - FadeStartTime) / FADE_DURATION);

        if (FadeStateSquare < 1) then
        begin
          FadeW := (ScreenWPerScreen)/TexW;
          FadeH := ScreenH/TexH;
          if FadeForeground[S-1] then FadeZoom := FadeStateSquare
          else FadeZoom := 0; // Older renderers still crossfade, without zooming the background.
          if FadeForeground[S-1] then Snapshot := FadeTex[S-1]
          else Snapshot := OpaqueFadeTex[S-1];
          with Snapshot do
          begin
            X := 0;
            Y := 0;
            W := RenderW;
            H := RenderH;
            Alpha := 1 - FadeStateSquare;
            if FadeForeground[S-1] then
            begin
              ColR := Alpha; ColG := Alpha; ColB := Alpha;
            end
            else begin ColR := 1; ColG := 1; ColB := 1; end;
            TexX1 := (0+FadeZoom/2)*FadeW;
            TexY1 := (1-FadeZoom/2)*FadeH;
            TexX2 := (1-FadeZoom/2)*FadeW;
            TexY2 := (0+FadeZoom/2)*FadeH;
          end;
          Renderer.DepthTest := false;
          Renderer.SetPremultipliedAlpha(FadeForeground[S-1]);
          try
            Renderer.DrawTexture(Snapshot);
          finally
            Renderer.SetPremultipliedAlpha(false);
          end;
          Renderer.DepthTest := true;
        end;
      end

      // there is no need to init next screen if it is a black screen
      else if not BlackScreen then
      begin
        if not InitializeNextScreen then Exit;
      end;

      if ((FadeStartTime + FADE_DURATION < SDL_GetTicks) or
          (not FadeEnabled) or FadeFailed) and
         ((Screens = 1) or (S = 2)) then
      begin
        // fade out complete...
        FadeStartTime := 0;
        ShownScreen := nil;
        CurrentScreen.onHide;
        CurrentScreen.ShowFinish := false;
        CurrentScreen := NextScreen;
        NextScreen := nil;
        if not BlackScreen then
        begin
          CurrentScreen.OnShowFinish;
          CurrentScreen.ShowFinish := true;
          Cursor_Update := true;
        end
        else
        begin
          Result := false;
          Break;
        end;
      end;
    end; // if

    DrawRemoteRoomOverlay;

    // Draw OSD only on first Screen if Debug Mode is enabled
    if ((Ini.Debug = 1) or (Params.Debug)) and (S = 1) then
    begin
      DrawDebugInformation;
    end;

    if not BlackScreen then
    begin
      DrawSongProblem;
      if S = 1 then DrawScreenshotNotice;
      DrawCursor;
    end;
  end; // for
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
procedure TDisplay.MoveCursor(X, Y: double);
begin
  if (X <> Cursor_X) or (Y <> Cursor_Y) then
  begin
    Cursor_X := X;
    Cursor_Y := Y;

    UpdateCursorFade;
  end;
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
  DrawX: double;
  CursorW: single;
  Texture: TTexture;
begin
  if ((Screens = 1) or ((ScreenAct - 1) = (Round(Cursor_X+16) div RenderW))) then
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
      DrawX := Cursor_X;
      if (ScreenAct = 2) then
        DrawX := DrawX - RenderW;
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
        X := DrawX;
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
