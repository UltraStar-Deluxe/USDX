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
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *}

unit UScreenOptions;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UDisplay,
  UMenu,
  UThemes,
  sdl2;

type
  TScreenOptions = class(TMenu)
    private
      // Reuse the specialized controllers as sections under this single display screen.
      ActivePage: PMenu;
      ActivePageObject: TMenu;
      ActiveCategory: integer;
      ActivePageIndex: integer;
      PageSelectorText: integer;

      function GetPageCount(Category: integer): integer;
      function GetPage(Category, PageIndex: integer): PMenu;
      procedure SelectCategory(Category: integer);
      procedure SelectAdjacentPage(Offset: integer);

    public
      constructor Create; override;
      function Draw: boolean; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
      procedure OnShow; override;
      procedure OnHide; override;
      procedure OnWindowResized; override;
      procedure SetActivePage(Page: PMenu; Category, PageIndex: integer);
  end;

const
  ID='ID_070';

implementation

uses
  Math,
  SysUtils,
  UDatabase,
  UGraphic,
  UHelp,
  UIni,
  ULanguage,
  ULog,
  UMusic,
  UMenuInteract,
  USongs,
  UScreenOptionsRecord;

function TScreenOptions.GetPageCount(Category: integer): integer;
begin
  case Category of
    0, 1, 2: Result := 3;
    3:       Result := 2;
  else
    Result := 0;
  end;
end;

function TScreenOptions.GetPage(Category, PageIndex: integer): PMenu;
begin
  case Category of
    0:
      case PageIndex of
        0: Result := @ScreenOptionsSound;
        1: Result := @ScreenOptionsRecord;
        2: Result := @ScreenOptionsInput;
      else
        Result := nil;
      end;
    1:
      case PageIndex of
        0: Result := @ScreenOptionsGame;
        1: Result := @ScreenOptionsLyrics;
        2: Result := @ScreenOptionsJukebox;
      else
        Result := nil;
      end;
    2:
      case PageIndex of
        0: Result := @ScreenOptionsGraphics;
        1: Result := @ScreenOptionsThemes;
        2: Result := @ScreenOptionsWebcam;
      else
        Result := nil;
      end;
    3:
      case PageIndex of
        0: Result := @ScreenOptionsAdvanced;
        1: Result := @ScreenOptionsNetwork;
      else
        Result := nil;
      end;
  else
    Result := nil;
  end;
end;

procedure TScreenOptions.SetActivePage(Page: PMenu; Category, PageIndex: integer);
var
  PreviousScreen: PMenu;
begin
  if Assigned(Page) then
  begin
    if (ActivePage = Page) and (ActivePageObject = Page^) then
    begin
      ActiveCategory := Category;
      ActivePageIndex := PageIndex;
      Exit;
    end;
  end;

  PreviousScreen := Display.CurrentScreen;
  try
    if Assigned(ActivePage) then
    begin
      if Assigned(ActivePageObject) and (ActivePageObject = ActivePage^) then
      begin
        Display.CurrentScreen := ActivePage;
        ActivePageObject.OnHide;
      end;
    end;

    ActivePage := Page;
    ActivePageObject := nil;
    ActiveCategory := Category;
    ActivePageIndex := PageIndex;

    if Assigned(ActivePage) then
    begin
      ActivePageObject := ActivePage^;
      Display.CurrentScreen := ActivePage;
      ActivePage^.OnShow;
    end;
  finally
    Display.CurrentScreen := PreviousScreen;
  end;
end;

procedure TScreenOptions.SelectCategory(Category: integer);
begin
  if (Category < 0) or (Category > 3) then
    Exit;
  SetActivePage(GetPage(Category, 0), Category, 0);
end;

procedure TScreenOptions.SelectAdjacentPage(Offset: integer);
var
  NewPageIndex: integer;
  NewPage: PMenu;
begin
  if not Assigned(ActivePage) then
    Exit;

  NewPageIndex := (ActivePageIndex + Offset + GetPageCount(ActiveCategory)) mod GetPageCount(ActiveCategory);
  NewPage := GetPage(ActiveCategory, NewPageIndex);

  if (NewPage = @ScreenOptionsNetwork) and (High(DataBase.NetworkUser) = -1) then
  begin
    ScreenPopupError.ShowPopup(Language.Translate('SING_OPTIONS_NETWORK_NO_DLL'));
    Exit;
  end;

  if (NewPage = @ScreenOptionsJukebox) and (Songs.SongList.Count = 0) then
  begin
    ScreenPopupError.ShowPopup(Language.Translate('ERROR_NO_SONGS'));
    Exit;
  end;

  if NewPage = @ScreenOptionsRecord then
  begin
    RefreshAudioInputDevices(aimFull);
    FreeAndNil(ScreenOptionsRecord);
    ScreenOptionsRecord := TScreenOptionsRecord.Create;
    NewPage := @ScreenOptionsRecord;
  end;

  AudioPlayback.PlaySound(SoundLib.Start);
  SetActivePage(NewPage, ActiveCategory, NewPageIndex);
end;

function TScreenOptions.Draw: boolean;
var
  PreviousScreen: PMenu;
begin
  if not Assigned(ActivePage) then
  begin
    Result := inherited Draw;
    Exit;
  end;

  PreviousScreen := Display.CurrentScreen;
  Display.CurrentScreen := ActivePage;
  try
    Result := ActivePage^.Draw;
  finally
    Display.CurrentScreen := PreviousScreen;
  end;

  if PageSelectorText >= 0 then
  begin
    Text[PageSelectorText].Text :=
      '< ' + IntToStr(ActivePageIndex + 1) + '/' +
      IntToStr(GetPageCount(ActiveCategory)) + ' >';
    Text[PageSelectorText].Draw;
  end;
end;

function TScreenOptions.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
var
  PreviousScreen: PMenu;
begin
  if not Assigned(ActivePage) then
  begin
    Result := inherited ParseInput(PressedKey, CharCode, PressedDown);
    Exit;
  end;

  Result := true;
  if PressedDown then
  begin
    case PressedKey of
      SDLK_F1: begin SelectCategory(0); Exit; end;
      SDLK_F2: begin SelectCategory(1); Exit; end;
      SDLK_F3: begin SelectCategory(2); Exit; end;
      SDLK_F4: begin SelectCategory(3); Exit; end;
      SDLK_PAGEUP: begin SelectAdjacentPage(-1); Exit; end;
      SDLK_PAGEDOWN: begin SelectAdjacentPage(1); Exit; end;
    end;
  end;

  PreviousScreen := Display.CurrentScreen;
  Display.CurrentScreen := ActivePage;
  try
    Result := ActivePage^.ParseInput(PressedKey, CharCode, PressedDown);
  finally
    Display.CurrentScreen := PreviousScreen;
  end;

  if Display.NextScreen = @ScreenOptions then
  begin
    Ini.Save;
    PreviousScreen := Display.CurrentScreen;
    Display.CurrentScreen := ActivePage;
    try
      ActivePage^.OnHide;
    finally
      Display.CurrentScreen := PreviousScreen;
    end;
    ActivePage := nil;
    ActivePageObject := nil;
    Display.NextScreen := @ScreenMain;
  end;
end;

function TScreenOptions.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  MouseX, MouseY: integer;
  I: integer;
  HitArea: TMouseOverRect;
  PreviousScreen: PMenu;
begin
  if not Assigned(ActivePage) then
  begin
    Result := inherited ParseMouse(MouseButton, BtnDown, X, Y);
    Exit;
  end;

  if BtnDown and (MouseButton = SDL_BUTTON_LEFT) then
  begin
    MouseX := Round((X / (ScreenW / Screens)) * RenderW);
    if MouseX > RenderW then
      MouseX := MouseX - RenderW;
    MouseY := Round((Y / ScreenH) * RenderH);

    for I := 0 to Min(3, High(Theme.OptionsSub.LegendStatic)) do
    begin
      HitArea.X := Theme.OptionsSub.LegendStatic[I].X;
      HitArea.Y := Theme.OptionsSub.LegendStatic[I].Y;
      HitArea.W := Theme.OptionsSub.LegendStatic[I].W;
      HitArea.H := Theme.OptionsSub.LegendStatic[I].H;
      if InRegion(MouseX, MouseY, HitArea) then
      begin
        SelectCategory(I);
        Result := true;
        Exit;
      end;
    end;

    if PageSelectorText >= 0 then
    begin
      HitArea.X := Text[PageSelectorText].X;
      HitArea.Y := Text[PageSelectorText].Y;
      HitArea.W := Text[PageSelectorText].W;
      HitArea.H := Text[PageSelectorText].H;
      if InRegion(MouseX, MouseY, HitArea) then
      begin
        if MouseX < HitArea.X + HitArea.W / 2 then
          SelectAdjacentPage(-1)
        else
          SelectAdjacentPage(1);
        Result := true;
        Exit;
      end;
    end;
  end;

  PreviousScreen := Display.CurrentScreen;
  Display.CurrentScreen := ActivePage;
  try
    Result := ActivePage^.ParseMouse(MouseButton, BtnDown, X, Y);
  finally
    Display.CurrentScreen := PreviousScreen;
  end;
end;

procedure TScreenOptions.OnShow;
var
  PreviousScreen: PMenu;
begin
  inherited;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenOptions');

  SoundLib.StartBgMusic;

  if not Assigned(ActivePage) then
    SetActivePage(@ScreenOptionsSound, 0, 0)
  else
  begin
    PreviousScreen := Display.CurrentScreen;
    ActivePageObject := ActivePage^;
    Display.CurrentScreen := ActivePage;
    try
      ActivePage^.OnShow;
    finally
      Display.CurrentScreen := PreviousScreen;
    end;
  end;
end;

procedure TScreenOptions.OnHide;
var
  PreviousScreen: PMenu;
begin
  if Assigned(ActivePage) then
  begin
    PreviousScreen := Display.CurrentScreen;
    Display.CurrentScreen := ActivePage;
    try
      ActivePage^.OnHide;
    finally
      Display.CurrentScreen := PreviousScreen;
    end;
  end;
  inherited;
end;

procedure TScreenOptions.OnWindowResized;
var
  PreviousScreen: PMenu;
begin
  inherited;
  if Assigned(ActivePage) then
  begin
    PreviousScreen := Display.CurrentScreen;
    Display.CurrentScreen := ActivePage;
    try
      ActivePage^.OnWindowResized;
    finally
      Display.CurrentScreen := PreviousScreen;
    end;
  end;
end;

constructor TScreenOptions.Create;
var
  SelectorTheme: TThemeText;
begin
  inherited Create;
  ActivePage := nil;
  ActivePageObject := nil;
  ActiveCategory := 0;
  ActivePageIndex := 0;
  PageSelectorText := -1;

  if Length(Theme.OptionsSub.LegendStatic) >= 8 then
  begin
    SelectorTheme := Theme.OptionsSub.TextDescription;
    SelectorTheme.X := Theme.OptionsSub.Area.X;
    SelectorTheme.Y := Theme.OptionsSub.TextDescription.Y;
    SelectorTheme.W := 145;
    SelectorTheme.H := 32;
    SelectorTheme.Size := 14;
    SelectorTheme.Align := 1;
    SelectorTheme.Text := '< 1/3 >';
    PageSelectorText := AddText(SelectorTheme);
  end;
end;

end.
