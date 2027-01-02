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

{ Short drawing commands for the modern views: glass, faces, symbols, text.
  Everything is drawn on top of each other in the order of the calls.
  Coordinates on the 800 x 600 raster as everywhere. }

unit UWindow;

{ The game window: windowed, borderless fullscreen or exclusive fullscreen.

  There is one place for each fact:
  - Mode is what the game wants, nobody else calls the SDL functions for it.
  - The size of the picture is read from the window once per frame (UpdateWindow). Resize events come late
    and in different orders on every system, after a switch they may still tell the previous size.
  - Normal is the window while it is neither maximized nor fullscreen. Leaving fullscreen returns to it. }

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

type
  // the order is that of the option "Fullscreen"
  TWindowMode = (wmWindowed, wmExclusive, wmBorderless);

function  WindowMode: TWindowMode;
procedure CreateGameWindow;
procedure ShowGameWindow;
procedure UpdateWindow;      // once per frame
procedure ToggleFullscreen;  // Alt+Enter and F11
procedure ApplyWindowOptions; // mode and resolution of the options
procedure StoreWindow;       // window to the options, without saving the file

implementation

uses
  Math,
  SysUtils,
  SDL2,
  UCommandLine,
  UCommon,
  UDisplay,
  UGraphic,
  UIni,
  ULog;

const
  LOG_NAME  = 'UWindow';
  SETTLE_MS = 700; // the window manager may need this long after a switch
  MIN_W     = 320;
  MIN_H     = 240;

type
  TBox = record
    X, Y, W, H: integer;
  end;

var
  Mode:       TWindowMode = wmWindowed;
  LastFull:   TWindowMode = wmBorderless; // where the keys lead to from the window
  Normal:     TBox;
  Maximized:  boolean;
  ExclusiveW: integer; // resolution asked for in exclusive fullscreen
  ExclusiveH: integer;
  Settled:    cardinal; // the window is not remembered before
  Desktop:    TSDL_Rect; // of the display filled by the borderless window

function WindowMode: TWindowMode;
begin
  Result := Mode;
end;

// two screens side by side in one window
function Spanning: boolean;
begin
  Result := (Screens > 1) and not ((Params.Split = spmSplit) or ((Params.Split <> spmNoSplit) and (Ini.Split = 1)));
end;

// part of the display without the task bar
function UsableArea(Display: integer): TBox;
var
  I: integer;
  R: TSDL_Rect;
  X2, Y2: integer;

  function Get(Index: integer): boolean;
  begin
    Result := (SDL_GetDisplayUsableBounds(Index, @R) = 0) or (SDL_GetDisplayBounds(Index, @R) = 0);
  end;

begin
  Result.X := 0;
  Result.Y := 0;
  Result.W := 0;
  Result.H := 0;
  if Get(Max(Display, 0)) then
  begin
    Result.X := R.x;
    Result.Y := R.y;
    Result.W := R.w;
    Result.H := R.h;
  end;
  if Spanning then
    for I := 0 to SDL_GetNumVideoDisplays() - 1 do
      if Get(I) then
      begin
        X2 := Max(Result.X + Result.W, R.x + R.w);
        Y2 := Max(Result.Y + Result.H, R.y + R.h);
        Result.X := Min(Result.X, R.x);
        Result.Y := Min(Result.Y, R.y);
        Result.W := X2 - Result.X;
        Result.H := Y2 - Result.Y;
      end;
end;

// display that shows the title bar, -1 if none does, for example because a monitor was unplugged
function DisplayOf(const Box: TBox): integer;
var
  I: integer;
  R: TSDL_Rect;
  X: integer;
begin
  X := Box.X + Box.W div 2;
  for I := 0 to SDL_GetNumVideoDisplays() - 1 do
    if (SDL_GetDisplayBounds(I, @R) = 0) and (X >= R.x) and (X < R.x + R.w) and (Box.Y >= R.y) and (Box.Y < R.y + R.h - 40) then
      Exit(I);
  Result := -1;
end;

{ Makes the window fit on its display, including title bar and frame. A size that is too large keeps its
  shape. That is also the case for the size of the whole desktop, which former versions stored. }
procedure Fit(var Box: TBox; Center: boolean);
var
  Display: integer;
  Area: TBox;
  Top, Left, Bottom, Right: sInt32;
  F: double;
begin
  Display := DisplayOf(Box);
  if (Display < 0) then
  begin
    Display := 0;
    Center := true;
  end;
  Area := UsableArea(Display);
  if (Area.W <= 0) or (Area.H <= 0) then
    Exit;
  Top := 0;
  Left := 0;
  Bottom := 0;
  Right := 0;
  if (Screen = nil) or (SDL_GetWindowBordersSize(Screen, @Top, @Left, @Bottom, @Right) <> 0) then
    Top := 0;
  Area.X := Area.X + Left;
  Area.Y := Area.Y + Top;
  Area.W := Area.W - Left - Right;
  Area.H := Area.H - Top - Bottom;

  Box.W := Max(Box.W, MIN_W);
  Box.H := Max(Box.H, MIN_H);
  if (Box.W > Area.W) or (Box.H > Area.H) then
  begin
    F := Min(Area.W / Box.W, Area.H / Box.H) * 0.9;
    Box.W := Round(Box.W * F);
    Box.H := Round(Box.H * F);
  end;
  if Center then
  begin
    Box.X := Area.X + (Area.W - Box.W) div 2;
    Box.Y := Area.Y + (Area.H - Box.H) div 2;
  end
  else
  begin
    Box.X := EnsureRange(Box.X, Area.X, Area.X + Area.W - Box.W);
    Box.Y := EnsureRange(Box.Y, Area.Y, Area.Y + Area.H - Box.H);
  end;
end;

procedure PlaceWindow;
begin
  SDL_SetWindowSize(Screen, Normal.W, Normal.H);
  SDL_SetWindowPosition(Screen, Normal.X, Normal.Y);
end;

function CurrentDisplay: integer;
begin
  Result := Max(SDL_GetWindowDisplayIndex(Screen), 0);
end;

function EnterBorderless: boolean;
begin
  Result := SDL_SetWindowFullscreen(Screen, SDL_WINDOW_FULLSCREEN_DESKTOP) = 0;
  if Result then
    SDL_GetDisplayBounds(CurrentDisplay, @Desktop)
  else
    Log.LogError('Borderless fullscreen failed: ' + SDL_GetError, LOG_NAME);
end;

// the display may not support the resolution, then the nearest larger one is used
function EnterExclusive: boolean;
var
  Want, Best, Current: TSDL_DisplayMode;
  D: integer;
begin
  Result := false;
  D := CurrentDisplay;
  FillChar(Want, SizeOf(Want), 0);
  Want.w := ExclusiveW;
  Want.h := ExclusiveH;
  if (SDL_GetDesktopDisplayMode(D, @Current) = 0) then
    Want.refresh_rate := Current.refresh_rate;
  if (SDL_GetClosestDisplayMode(D, @Want, @Best) <> nil) and (SDL_SetWindowDisplayMode(Screen, @Best) = 0) then
    Result := SDL_SetWindowFullscreen(Screen, SDL_WINDOW_FULLSCREEN) = 0;
  if Result then
    Log.LogStatus(Format('Exclusive fullscreen %dx%d at %d Hz', [Best.w, Best.h, Best.refresh_rate]), LOG_NAME)
  else
    Log.LogError(Format('Exclusive fullscreen %dx%d is not possible: %s', [ExclusiveW, ExclusiveH, SDL_GetError]), LOG_NAME);
end;

procedure EnterFullscreen(NewMode: TWindowMode);
begin
  if (NewMode = wmExclusive) and not EnterExclusive then
  begin
    NewMode := wmBorderless;
    Ini.FullScreen := Ord(NewMode);
  end;
  if (NewMode = wmBorderless) and not EnterBorderless then
  begin
    NewMode := wmWindowed;
    Ini.FullScreen := Ord(NewMode);
  end;
  Mode := NewMode;
  if (Mode <> wmWindowed) then
    LastFull := Mode;
end;

// Again: also if the mode stays, for another resolution
procedure SetMode(NewMode: TWindowMode; Again: boolean = false);
begin
  if (NewMode = Mode) and not Again then
    Exit;
  Settled := SDL_GetTicks + SETTLE_MS;
  // also between the two kinds of fullscreen, so that the desktop gets its own resolution back first
  if (Mode <> wmWindowed) then
  begin
    SDL_SetWindowFullscreen(Screen, 0);
    Mode := wmWindowed;
    if (NewMode = wmWindowed) then
    begin
      if (DisplayOf(Normal) < 0) then
        Fit(Normal, true);
      PlaceWindow;
      if Maximized then
        SDL_MaximizeWindow(Screen);
    end;
  end;
  if (NewMode <> wmWindowed) then
  begin
    // SDL would come back from fullscreen to a window of full size that only looks maximized
    if (SDL_GetWindowFlags(Screen) and SDL_WINDOW_MAXIMIZED <> 0) then
      SDL_RestoreWindow(Screen);
    EnterFullscreen(NewMode);
  end;
  UpdateWindow;
end;

procedure UpdateWindow;
var
  Flags: UInt32;
  W, H:  integer;
  R:     TSDL_Rect;
begin
  if (Screen = nil) then
    Exit;
  Flags := SDL_GetWindowFlags(Screen);
  if (Flags and SDL_WINDOW_MINIMIZED <> 0) then
    Exit;

  W := 0;
  H := 0;
  SDL_GetWindowSize(Screen, @W, @H);
  if (W > 0) and (H > 0) and ((W <> ScreenW) or (H <> ScreenH)) then
  begin
    ScreenW := W;
    ScreenH := H;
    CalculateScreenMetrics;
    Log.LogStatus(Format('Picture %dx%d', [W, H]), LOG_NAME);
    if Assigned(Display) then
      Display.OnWindowResized;
  end;

  if (SDL_GetTicks < Settled) then
    Exit;
  case Mode of
    wmWindowed:
      if (Flags and SDL_WINDOW_FULLSCREEN = 0) then
      begin
        Maximized := Flags and SDL_WINDOW_MAXIMIZED <> 0;
        if not Maximized and (W > 0) and (H > 0) then
        begin
          Normal.W := W;
          Normal.H := H;
          SDL_GetWindowPosition(Screen, @Normal.X, @Normal.Y);
        end;
      end;
    wmBorderless:
      // the desktop got another resolution, for example because a TV was switched on
      if (SDL_GetDisplayBounds(CurrentDisplay, @R) = 0) and ((R.w <> Desktop.w) or (R.h <> Desktop.h)) then
      begin
        Desktop := R;
        if (W <> R.w) or (H <> R.h) then
          SetMode(wmBorderless, true);
      end;
  end;
end;

procedure CreateGameWindow;
var
  S: string;
  W, H: integer;
  FromParams: boolean;
begin
  if (Params.Screens <> -1) then
    Screens := Params.Screens + 1
  else
    Screens := Ini.Screens + 1;

  Ini.GetResolution(Normal.W, Normal.H);
  Ini.GetResolutionFullscreen(ExclusiveW, ExclusiveH);
  FromParams := ParseResolutionString(Params.CustomResolution, W, H) or
                (Ini.GetResolution(Params.Resolution, S) and ParseResolutionString(S, W, H));
  if FromParams then
  begin
    ExclusiveW := W;
    ExclusiveH := H;
    Normal.W := W;
    Normal.H := H;
    if Spanning then
      Normal.W := Normal.W * Screens;
  end;
  Normal.X := Ini.PositionX;
  Normal.Y := Ini.PositionY;
  Maximized := Ini.Maximized and not FromParams;

  // The window is made hidden in its normal size. So there is always a sane one to come back to,
  // and nothing flickers while OpenGL starts.
  Fit(Normal, (Normal.X = 0) and (Normal.Y = 0));
  Screen := SDL_CreateWindow('UltraStar Deluxe loading...', Normal.X, Normal.Y, Normal.W, Normal.H,
    SDL_WINDOW_OPENGL or SDL_WINDOW_RESIZABLE or SDL_WINDOW_HIDDEN);
  if (Screen = nil) then
  begin
    Log.LogCritical('Creating window failed: ' + SDL_GetError, LOG_NAME);
    Exit;
  end;
  SDL_SetWindowMinimumSize(Screen, MIN_W, MIN_H);
  Fit(Normal, (Ini.PositionX = 0) and (Ini.PositionY = 0)); // now the frame is known
  PlaceWindow;
  ScreenW := Normal.W;
  ScreenH := Normal.H;
  CalculateScreenMetrics;
end;

procedure ShowGameWindow;
var
  Start: TWindowMode;
begin
  Start := TWindowMode(EnsureRange(Ini.FullScreen, 0, 2));
  if (Start <> wmWindowed) then
    LastFull := Start;
  // the command line takes precedence over the options
  case Params.ScreenMode of
    scmFullscreen: if (Start = wmWindowed) then Start := wmExclusive;
    scmWindowed:   Start := wmWindowed;
  end;
  Ini.FullScreen := Ord(Start);

  SDL_ShowWindow(Screen);
  Settled := SDL_GetTicks + SETTLE_MS;
  if (Start <> wmWindowed) then
    EnterFullscreen(Start)
  else if Maximized then
    SDL_MaximizeWindow(Screen);
  SDL_RaiseWindow(Screen);
  SDL_PumpEvents;
  UpdateWindow;
  Log.LogStatus(Format('Mode %d, picture %dx%d, window %dx%d at %d,%d', [Ord(Mode), ScreenW, ScreenH, Normal.W, Normal.H, Normal.X, Normal.Y]), LOG_NAME);
end;

procedure ToggleFullscreen;
begin
  if (Mode = wmWindowed) then
    Ini.FullScreen := Ord(LastFull)
  else
    Ini.FullScreen := Ord(wmWindowed);
  SetMode(TWindowMode(Ini.FullScreen));
  Ini.Save;
  Display.SetCursor;
  Display.OnWindowResized; // the options show the new mode
end;

procedure ApplyWindowOptions;
var
  Box: TBox;
  W, H: integer;
  Other: boolean;
begin
  Box := Normal;
  Ini.GetResolution(Box.W, Box.H);
  if (Box.W <> Normal.W) or (Box.H <> Normal.H) then
  begin
    // around the same middle
    Box.X := Normal.X + (Normal.W - Box.W) div 2;
    Box.Y := Max(Normal.Y + (Normal.H - Box.H) div 2, 0);
    Fit(Box, false);
    Normal := Box;
    Maximized := false;
    if (Mode = wmWindowed) then
    begin
      SDL_RestoreWindow(Screen);
      PlaceWindow;
      Settled := SDL_GetTicks + SETTLE_MS;
    end;
  end;

  Ini.GetResolutionFullscreen(W, H);
  Other := (W <> ExclusiveW) or (H <> ExclusiveH);
  ExclusiveW := W;
  ExclusiveH := H;

  SetMode(TWindowMode(EnsureRange(Ini.FullScreen, 0, 2)), Other and (Mode = wmExclusive));
  Display.SetCursor;
end;

procedure StoreWindow;
begin
  // a size from the command line is for this start only
  if (Screen = nil) or (Params.CustomResolution <> '') or (Params.Resolution >= 0) then
    Exit;
  Ini.SetResolution(Normal.W, Normal.H, false, true);
  Ini.PositionX := Normal.X;
  Ini.PositionY := Normal.Y;
  Ini.Maximized := Maximized;
end;

end.
