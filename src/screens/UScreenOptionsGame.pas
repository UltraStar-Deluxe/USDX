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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/screens/UScreenOptionsGame.pas $
 * $Id: UScreenOptionsGame.pas 2203 2010-03-16 19:25:13Z brunzelchen $
 *}

unit UScreenOptionsGame;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UDisplay,
  UFiles,
  UIni,
  UMenu,
  UMusic,
  UScreensong,
  USongs,
  UThemes,
  sdl2;

type
  TScreenOptionsGame = class(TOptionsMenu)
    private
      old_Language:  integer;
      old_SongMenu:  integer;
      old_Sorting:   integer;
      old_Tabs:      integer;
      old_SongFolderMenu: integer;
      AVDelayOptInt: integer;
      AVDelaySelectNum:  integer;

      procedure Leave;
      procedure ReloadCurrentScreen;
      procedure ReloadAllScreens;
      procedure ReloadSongMenu;
      procedure UpdateCalculatedSelectSlides(Init: boolean);

      // picture and sound side by side, the player moves the picture until both fit
      procedure OpenSync;
      procedure CloseSync;
      procedure DrawSync;
    private
      Sync:     boolean;
      SyncTone: TAudioPlaybackStream;

    protected
      procedure LoadWidgets; override;

    public
      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      procedure OnShow; override;
      procedure OnHide; override;
      function Draw: boolean; override;
      function Steer(PressedKey: cardinal): boolean; override;
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
      destructor Destroy; override;
  end;

type
  TGetTextFunc = function(var Param: integer; Offset: integer; Modify: boolean; OptText: PUtf8String): boolean;
  UTF8StringArray = array of UTF8String;

// shows only the neighbors of a number as options, Texts stays small even without a limit
procedure CalculateSelectSlide(Init: boolean; GetText: TGetTextFunc; var Param: integer; var OptInt: integer; var Texts: UTF8StringArray);

const
  ID='ID_071';   //for help system

implementation

uses
  UConfig,
  UGraphic,
  UHelp,
  ULanguage,
  ULog,
  Math,
  UPaint,
  UPathUtils,
  UPlaylist,
  URenderer,
  UUnicodeUtils,
  SysUtils;

type
  InteractionID = (
    iLanguageSlide,
    iSongMenuSlide,
    iSongFolderMenuSlide,
    iTabsSlide,
    iSortingSlide,
    iShowScoresSlide,
    iDebugSlide,
    iAVDelaySlide,
    iAVSyncButton,
    iBackButton
  );

function TScreenOptionsGame.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
begin
  Result := true;
  if Sync then
  begin
    if PressedDown then
      case PressedKey of
        SDLK_LEFT, SDLK_MINUS, SDLK_KP_MINUS: Ini.SetAVDelay(Ini.AVDelay - 10);
        SDLK_RIGHT, SDLK_PLUS, SDLK_KP_PLUS:  Ini.SetAVDelay(Ini.AVDelay + 10);
        SDLK_RETURN, SDLK_KP_ENTER, SDLK_ESCAPE, SDLK_BACKSPACE: CloseSync;
      end;
    Exit;
  end;

  if PressedDown then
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
          Leave;
      SDLK_TAB:
        begin
          ScreenPopupHelp.ShowPopup();
        end;
      SDLK_RETURN:
        begin
          if SelInteraction = ord(iBackButton) then
            Leave
          else if SelInteraction = ord(iAVSyncButton) then
            OpenSync;
        end;
      SDLK_DOWN:
        InteractNext;
      SDLK_UP :
        InteractPrev;
      SDLK_RIGHT:
        begin
          if Interactions[SelInteraction].Typ = iSelectS then
          begin
            AudioPlayback.PlaySound(SoundLib.Option);
            InteractInc;
          end;
          UpdateCalculatedSelectSlides(false);
          if (SelInteraction = ord(iLanguageSlide)) then
          begin
            ReloadCurrentScreen;
          end;
        end;
      SDLK_LEFT:
        begin
          if Interactions[SelInteraction].Typ = iSelectS then
          begin
            AudioPlayback.PlaySound(SoundLib.Option);
            InteractDec;
          end;
          UpdateCalculatedSelectSlides(false);
          if (SelInteraction = ord(iLanguageSlide)) then
          begin
            ReloadCurrentScreen;
          end;
        end;
    end;
  end;
end;

procedure CalculateSelectSlide(Init: boolean; GetText: TGetTextFunc; var Param: integer; var OptInt: integer; var Texts: UTF8StringArray);
var
  Idx: integer;
  NumOpts: integer;
begin
  if not GetText(Param, 0, true, nil) then
  begin
    SetLength(Texts, 0);
    Exit;
  end;
  if GetText(Param, -1, false, nil) then
    Idx := 1
  else
    Idx := 0;
  if not Init then
  begin
    if OptInt = Idx then
      Exit;
    GetText(Param, OptInt - Idx, true, nil);
    if GetText(Param, -1, false, nil) then
      Idx := 1
    else
      Idx := 0;
  end;
  OptInt := Idx;
  if GetText(Param, 1, false, nil) then
    NumOpts := Idx + 2
  else
    NumOpts := Idx + 1;
  SetLength(Texts, NumOpts);
  for Idx := 0 to High(Texts) do
    GetText(Param, Idx - OptInt, false, @Texts[Idx]);
end;

function GetAVDelayOptText(var Param: integer; Offset: integer; Modify: boolean; OptText: PUTF8String): boolean;
begin
  if OptText <> nil then
    OptText^ := Format('%d ms', [Param + Offset * 10]);
  if Modify then
    Param := Param + Offset * 10;
  Result := true;
end;

procedure TScreenOptionsGame.UpdateCalculatedSelectSlides(Init: boolean);
var
  AVDelay: integer;
begin
  AVDelay := Ini.AVDelay;
  CalculateSelectSlide(Init, @GetAVDelayOptText, AVDelay, AVDelayOptInt, IAVDelay);
  Ini.SetAVDelay(AVDelay);
  if Init then
  begin
    AVDelaySelectNum := AddSelectSlide('SING_OPTIONS_GAME_AVDELAY', AVDelayOptInt, IAVDelay);
    SelectsS[AVDelaySelectNum].Window := true;
  end
  else
  begin
    UpdateSelectSlideOptions(AVDelaySelectNum, IAVDelay, AVDelayOptInt);
  end;
end;

constructor TScreenOptionsGame.Create;
begin
  inherited Create;
  Description := Language.Translate('SING_OPTIONS_GAME_DESC');
  WhereAmI := Language.Translate('SING_OPTIONS_GAME_WHEREAMI');
  Load;
end;

procedure TScreenOptionsGame.OnShow;
begin
  inherited;

  // save current settings in order to determine if a refresh is required
  old_Language := Ini.Language;
  old_SongMenu := Ini.SongMenu;
  old_Sorting  := Ini.Sorting;
  old_Tabs     := Ini.Tabs;
  old_SongFolderMenu := Ini.SongFolderMenu;

  Interaction := 0;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenOptionsGame');
end;

destructor TScreenOptionsGame.Destroy;
begin
  SyncTone.Free;
  inherited;
end;

procedure TScreenOptionsGame.OnHide;
begin
  inherited;
  if Sync then
    CloseSync;
end;

{ Only eyes and ears can tell whether picture and sound fit, a microphone does not see the screen.
  The ticking runs through the same stream as the songs, the ball through the same calculation as
  lyrics and notes: what fits here fits while singing. }
procedure TScreenOptionsGame.OpenSync;
begin
  if not Assigned(SyncTone) then
    SyncTone := AudioPlayback.OpenSound(SoundPath.Append('avsync.wav'));
  if not Assigned(SyncTone) then
    Exit;
  SoundLib.PauseBgMusic;
  SyncTone.Loop := true;
  SyncTone.Volume := 1;
  SyncTone.Position := 0;
  SyncTone.Play;
  Sync := true;
end;

procedure TScreenOptionsGame.CloseSync;
begin
  Sync := false;
  SyncTone.Stop;
  SoundLib.StartBgMusic;
  CalculateSelectSlide(true, @GetAVDelayOptText, Ini.AVDelay, AVDelayOptInt, IAVDelay);
  UpdateSelectSlideOptions(AVDelaySelectNum, IAVDelay, AVDelayOptInt);
end;

// the arrows belong to the panel while it is open
function TScreenOptionsGame.Steer(PressedKey: cardinal): boolean;
begin
  Result := not Sync and inherited Steer(PressedKey);
end;

function TScreenOptionsGame.Draw: boolean;
begin
  Result := inherited Draw;
  if Sync then
    DrawSync;
end;

const
  SYNC_X = 100; SYNC_W = 600; SYNC_Y = 110; SYNC_H = 380;
  SYNC_KEY_Y = 418; SYNC_KEY_H = 44; SYNC_KEY_W = 92;

function TScreenOptionsGame.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
begin
  if not Sync then
    Exit(inherited ParseMouse(MouseButton, BtnDown, X, Y));
  Result := true;
  if not BtnDown then
    Exit;
  if (MouseButton = SDL_BUTTON_RIGHT) then
  begin
    CloseSync;
    Exit;
  end;
  if (MouseButton <> SDL_BUTTON_LEFT) then
    Exit;
  X := Round(X / (ScreenW / Screens) * RenderW) mod RenderW;
  Y := Round(Y / ScreenH * RenderH);
  if (Y < SYNC_KEY_Y) or (Y > SYNC_KEY_Y + SYNC_KEY_H) then
    Exit;
  if (X >= SYNC_X + 28) and (X <= SYNC_X + 28 + SYNC_KEY_W) then
    Ini.SetAVDelay(Ini.AVDelay - 10)
  else if (X >= SYNC_X + 262) and (X <= SYNC_X + 262 + SYNC_KEY_W) then
    Ini.SetAVDelay(Ini.AVDelay + 10)
  else if (X >= SYNC_X + 400) and (X <= SYNC_X + SYNC_W - 28) then
    CloseSync;
end;

procedure TScreenOptionsGame.DrawSync;
var
  T, X, Near, Mid: single;
begin
  // -0.5..0.5, 0 = the tick sounds
  T := Frac(SyncTone.Position - Ini.AVDelay / 1000 + 10) - 0.5;
  Near := EnsureRange(1 - Abs(T) / 0.06, 0, 1);
  Mid := SYNC_X + SYNC_W / 2;
  X := Mid + T * (SYNC_W - 100);

  Renderer.CaptureBackdrop;
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0, 0.01, 0.02, 0.6);
  PaintBegin;
  Glass(SYNC_X, SYNC_Y, SYNC_W, SYNC_H, INK_GLASS, 0, 24);
  Write(Mid, SYNC_Y + 18, 32, 1, Language.Translate('AVSYNC_TITLE'), INK_WHITE, 1, true, SYNC_W - 60);
  Write(Mid, SYNC_Y + 62, 23, 1, Language.Translate('AVSYNC_HOWTO'), INK_SAND, 1, false, SYNC_W - 60);

  Glass(SYNC_X + 50, SYNC_Y + 158, SYNC_W - 100, 4, INK_SOFT, 0.3, -1, 0.5);
  if Near > 0 then
    Shine(Mid - Square(30), SYNC_Y + 130, Square(60), 60, INK_GOLD, Near, 30, 18);
  Glass(Mid - 1.5, SYNC_Y + 110, 3, 100, INK_WHITE, 1, -1);
  Glass(X - Square(15), SYNC_Y + 145, Square(30), 30, Blend(INK_ACCENT, INK_GOLD, Near), 1, -1);

  Write(SYNC_X + 50, SYNC_Y + 226, 21, 0, Language.Translate('AVSYNC_EARLY'), INK_WHITE, 1, false, SYNC_W - 100);
  Write(SYNC_X + 50, SYNC_Y + 254, 21, 0, Language.Translate('AVSYNC_LATE'), INK_WHITE, 1, false, SYNC_W - 100);

  Glass(SYNC_X + 28, SYNC_KEY_Y, SYNC_KEY_W, SYNC_KEY_H, INK_GLASS, 0, -1);
  Write(SYNC_X + 28 + SYNC_KEY_W / 2, SYNC_KEY_Y + 7, 26, 1, '<', INK_WHITE, 1, true);
  Write(SYNC_X + 191, SYNC_KEY_Y + 7, 26, 1, Format('%d ms', [Ini.AVDelay]), INK_WHITE, 1, true, 130);
  Glass(SYNC_X + 262, SYNC_KEY_Y, SYNC_KEY_W, SYNC_KEY_H, INK_GLASS, 0, -1);
  Write(SYNC_X + 262 + SYNC_KEY_W / 2, SYNC_KEY_Y + 7, 26, 1, '>', INK_WHITE, 1, true);
  Glass(SYNC_X + 400, SYNC_KEY_Y, SYNC_W - 428, SYNC_KEY_H, INK_ACCENT, 1, -1);
  Write(SYNC_X + 400 + (SYNC_W - 428) / 2, SYNC_KEY_Y + 9, 24, 1, Language.Translate('AVSYNC_DONE'), INK_WHITE, 1, true, SYNC_W - 450);
  PaintEnd;
end;

procedure TScreenOptionsGame.Leave;
begin
  Ini.Save;
  ReloadAllScreens;
  ReloadSongMenu;

  // the playlists store indices into the song list, which may have changed
  if (PlaylistMan <> nil) then
  begin
    PlaylistMan.CurPlayList := -1;
    PlaylistMan.SongListReloaded;
  end;

  AudioPlayback.PlaySound(SoundLib.Back);
  FadeTo(@ScreenOptions);
end;

procedure TScreenOptionsGame.ReloadCurrentScreen;
begin
  ScreenOptionsGame.Free;
  Language.ChangeLanguage(ILanguage[Ini.Language]);
  Help.ChangeLanguage(ILanguage[Ini.Language]);
  Ini.TranslateOptionValues;
  Theme.LoadTheme(Ini.Theme, Ini.Color);
  ScreenOptionsGame := TScreenOptionsGame.Create;
end;

procedure TScreenOptionsGame.ReloadAllScreens;
begin
  // Reload all screens after language changed
  if (old_Language <> Ini.Language) then
  begin
    UGraphic.UnloadScreens;

    Theme.LoadTheme(Ini.Theme, Ini.Color);
    UGraphic.LoadScreens(USDXVersionStr);

    old_Language := Ini.Language;
    old_SongMenu := Ini.SongMenu;
    old_Sorting  := Ini.Sorting;
    old_Tabs     := Ini.Tabs;
    old_SongFolderMenu := Ini.SongFolderMenu;
  end;
end;

procedure TScreenOptionsGame.ReloadSongMenu;
begin
  if (Ini.Sorting <> old_Sorting) or (Ini.Tabs <> old_Tabs) or (old_SongMenu <> Ini.SongMenu) or (old_SongFolderMenu <> Ini.SongFolderMenu) then
  begin
    Ini.TabsAtStartup := Ini.Tabs;
    Theme.ThemeSongReload;
    ScreenSong.Free;
    ScreenSong := TScreenSong.Create;
  end;
end;

procedure TScreenOptionsGame.LoadWidgets;
begin
  // when editing this, also update the InteractionID enum declaration
  AddSelectSlide('SING_OPTIONS_GAME_LANGUAGE', Ini.Language, ILanguageTranslated);
  AddSelectSlide('SING_OPTIONS_GAME_SONGMENU', Ini.SongMenu, ISongMenuTranslated);
  AddSelectSlide('SING_OPTIONS_GAME_SONGFOLDERMENU', Ini.SongFolderMenu, ISongFolderMenuTranslated);
  AddSelectSlide('SING_OPTIONS_GAME_TABS', Ini.Tabs, ITabsTranslated);
  AddSelectSlide('SING_OPTIONS_GAME_SORTING', Ini.Sorting, ISortingTranslated);
  AddSelectSlide('SING_OPTIONS_GAME_SHOWSCORES', Ini.ShowScores, IShowScoresTranslated);
  AddSelectSlide('SING_OPTIONS_GAME_DEBUG', Ini.Debug, IDebugTranslated);
  UpdateCalculatedSelectSlides(true);
  AddButton('SING_OPTIONS_GAME_AVSYNC');
end;

end.
