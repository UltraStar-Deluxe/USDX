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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/screens/UScreenMain.pas $
 * $Id: UScreenMain.pas 3128 2015-08-28 01:45:23Z basisbit $
 *}

unit UScreenMain;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UConfig,
  UDisplay,
  UFiles,
  UMenu,
  UMusic,
  UScreenSong,
  USong,
  UThemes,
  MD5,
  sdl2,
  SysUtils;

type

  TScreenMain = class(TMenu)
  public
    TextDescription:     integer;
    TextDescriptionLong: integer;
    PhonesButton:        integer; // phones as microphones, -1 without plugin

    procedure DrawPhones;
    constructor Create; override;
    function ParseInput(PressedKey: Cardinal; CharCode: UCS4Char;
      PressedDown: boolean): boolean; override;
    function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
    procedure OnShow; override;
    procedure SetInteraction(Num: integer); override;
    function Draw: boolean; override;
  end;

const
  ID = 'ID_001';   //for help system

var
  WantSoftwareRenderingMsg: boolean;

implementation

uses
  UGraphic,
  UHandyAnzeige,
  UUsdxPhone,
  UMaterial,
  UPaint,
  UHelp,
  UIni,
  ULanguage,
  ULog,
  UNote,
  UParty,
  URenderer,
  USkins,
  USongs,
  UUnicodeUtils;

function TScreenMain.ParseInput(PressedKey: Cardinal; CharCode: UCS4Char;
  PressedDown: boolean): boolean;
begin
  Result := true;

  if (PressedDown) then
  begin // Key Down
        // check normal keys
    case PressedKey of
      SDLK_S: begin
        FadeTo(@ScreenName, SoundLib.Start);
        Exit;
      end;

      SDLK_P: begin
        if (Ini.Players >= 1) and (Party.ModesAvailable) then
        begin
          FadeTo(ScreenSongFolder.Prepare(@ScreenPartyOptions), SoundLib.Start);
          Exit;
        end;
      end;

      SDLK_J: begin
        FadeTo(ScreenSongFolder.Prepare(@ScreenJukeboxPlaylist), SoundLib.Start);
        Exit;
      end;

      SDLK_R: begin
        UGraphic.UnLoadScreens();
        Theme.LoadTheme(Ini.Theme, Ini.Color);
        UGraphic.LoadScreens(USDXVersionStr);
      end;

      SDLK_F5: begin
        RequestSongReload;
        Exit;
      end;

      SDLK_T: begin
        FadeTo(@ScreenStatMain, SoundLib.Start);
        Exit;
      end;

      SDLK_E: begin
        FadeTo(@ScreenEdit, SoundLib.Start);
        Exit;
      end;

      SDLK_O: begin
        FadeTo(@ScreenOptions, SoundLib.Start);
        Exit;
      end;

      SDLK_A: begin
        FadeTo(@ScreenAbout, SoundLib.Start);
        Exit;
      end;

      SDLK_C: begin
        ScreenAbout.ShowCreditsInAbout;
        FadeTo(@ScreenAbout, SoundLib.Start);
        Exit;
      end;

      SDLK_Q: begin
        Result := false;
        Exit;
      end;
    end;

    // check special keys
    case PressedKey of
      SDLK_ESCAPE,
      SDLK_BACKSPACE:
      begin
        Result := false;
      end;

      SDLK_TAB:
      begin
        ScreenPopupHelp.ShowPopup();
      end;

      SDLK_RETURN:
      begin
        // reset
        Party.bPartyGame := false;

        //Solo
        if (Interaction = 0) then
        begin
          if (Songs.SongList.Count >= 1) then
          begin
            if (Ini.Players >= 0) and (Ini.Players <= 3) then
              PlayersPlay := Ini.Players + 1;
            if (Ini.Players = 4) then
              PlayersPlay := 6;

            if Ini.OnSongClick = sSelectPlayer then
              FadeTo(ScreenSongFolder.Prepare(@ScreenSong))
            else
            begin
              ScreenName.Goto_SingScreen := false;
              FadeTo(@ScreenName, SoundLib.Start);
            end;
          end
          else //show error message
            ScreenPopupError.ShowPopup(Language.Translate('ERROR_NO_SONGS'));
        end;

        //Party
        if Interaction = 1 then
        begin
          if (Songs.SongList.Count >= 1) then
          begin
            Party.bPartyGame := true;

            FadeTo(ScreenSongFolder.Prepare(@ScreenPartyOptions), SoundLib.Start);
          end
          else //show error message, No Songs Loaded
            ScreenPopupError.ShowPopup(Language.Translate('ERROR_NO_SONGS'));
        end;

        //Jukebox
        if Interaction = 2 then
        begin
          if (Songs.SongList.Count >= 1) then
          begin
            FadeTo(ScreenSongFolder.Prepare(@ScreenJukeboxPlaylist), SoundLib.Start);
          end
          else //show error message, No Songs Loaded
            ScreenPopupError.ShowPopup(Language.Translate('ERROR_NO_SONGS'));
        end;

        //Stats
        if Interaction = 3 then
        begin
          FadeTo(@ScreenStatMain, SoundLib.Start);
        end;

        //Editor
        if Interaction = 4 then
        begin
          {$IFDEF UseMIDIPort}
          FadeTo(@ScreenEdit, SoundLib.Start);
          {$ELSE}
          ScreenPopupError.ShowPopup(Language.Translate('ERROR_NO_EDITOR'));
          {$ENDIF}
        end;

        //Options
        if Interaction = 5 then
        begin
          FadeTo(@ScreenOptions, SoundLib.Start);
        end;

        //About
        if Interaction = 6 then
        begin
          FadeTo(@ScreenAbout, SoundLib.Start);
        end;

        //Exit
        if Interaction = 7 then
        begin
          Result := false;
        end;

        //Phones as microphones
        if Interaction = PhonesButton then
        begin
          AudioPlayback.PlaySound(SoundLib.Start);
          HandyAnzeige.Umschalten;
        end;
      end;
      {**
       * Up and Down could be done at the same time,
       * but I don't want to declare variables inside
       * functions like this one, called so many times
       *}
      SDLK_DOWN: InteractInc;
      SDLK_UP: InteractDec;
      SDLK_RIGHT: InteractNext;
      SDLK_LEFT: InteractPrev;
    end;
  end
  else // Key Up
    case PressedKey of
      SDLK_RETURN:
      begin
      end;
    end;
end;

function TScreenMain.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
begin
  // default mouse behaviour
  Result := inherited ParseMouse(MouseButton, BtnDown, X, Y);
end;

constructor TScreenMain.Create;
var
  I, Gain: integer;
  HasPhones: boolean;
  Solo, Multi, Jukebox: TThemeButton;
begin
  inherited Create;
{**
 * Attention ^^:
 * New Creation Order needed because of LoadFromTheme
 * and Button Collections.
 * At First Custom Texts and Statics
 * Then LoadFromTheme
 * after LoadFromTheme the Buttons and Selects
 *}
  TextDescription     := AddText(Theme.Main.TextDescription);
  TextDescriptionLong := AddText(Theme.Main.TextDescriptionLong);

  LoadFromTheme(Theme.Main);

  // the tile for the phones stands next to the jukebox, without plugin the first tile takes its place
  HasPhones := MaterialsActive and (Theme.Main.ButtonPhones.W > 0) and UsdxPhone.Vorhanden();
  Solo := Theme.Main.ButtonSolo;
  Multi := Theme.Main.ButtonMulti;
  Jukebox := Theme.Main.ButtonJukebox;
  if (Theme.Main.ButtonPhones.W > 0) and not HasPhones then
  begin
    Gain := Theme.Main.ButtonPhones.X - Jukebox.X;
    Solo.W := Solo.W + Gain;
    Solo.SelectW := Solo.W;
    Solo.Text := Copy(Solo.Text);
    for I := 0 to High(Solo.Text) do
      Solo.Text[I].X := Solo.Text[I].X + Gain div 2;
    Multi.X := Multi.X + Gain;
    Jukebox.X := Jukebox.X + Gain;
  end;

  AddButton(Solo);
  AddButton(Multi);
  AddButton(Jukebox);
  AddButton(Theme.Main.ButtonStat);
  AddButton(Theme.Main.ButtonEditor);
  AddButton(Theme.Main.ButtonOptions);
  AddButton(Theme.Main.ButtonAbout);
  AddButton(Theme.Main.ButtonExit);

  // only themes drawn by the program have this button, the others keep their look
  PhonesButton := -1;
  if HasPhones then
    PhonesButton := AddButton(Theme.Main.ButtonPhones);

  Interaction := 0;

  WantSoftwareRenderingMsg := Renderer.SoftwareRendering;
end;

procedure TScreenMain.OnShow;
begin
  inherited;

  SoundLib.StartBgMusic;

  ScreenSong.Mode := smNormal;
  ScreenSong.EnteredFromMain := true;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenMains');

 {**
  * Clean up TPartyGame here
  * at the moment there is no better place for this
  *}
  Party.Clear;
end;

{ Number of the connected phones on the button }
procedure TScreenMain.DrawPhones;
var
  N: integer;
begin
  if PhonesButton < 0 then
    Exit;
  N := HandyAnzeige.Telefone();
  if N = 0 then
    Exit;
  PaintBegin;
  with Button[PhonesButton] do
  begin
    Glass(X + W - 16 - Square(30), Y + 16, Square(30), 30, INK_GOLD, 1, -1);
    Write(X + W - 16 - Square(30) / 2, Y + 21, 19, 1, IntToStr(N), Ink(0.08, 0.06, 0.04), 1, true);
  end;
  PaintEnd;
end;

function TScreenMain.Draw: boolean;
begin
  Result := inherited Draw;
  DrawPhones;

  if not ScreenPopupError.Visible then
  begin
    if WantSoftwareRenderingMsg then
    begin
      WantSoftwareRenderingMsg := false;
      ScreenPopupError.ShowPopup(Language.Translate('ERROR_SOFTWARE_RENDERING'));
    end
    // e.g. the configured audio input did not start and another one is used
    else if (AudioInputMessage <> '') then
    begin
      ScreenPopupError.ShowPopup(AudioInputMessage);
      AudioInputMessage := '';
    end;
  end;
end;

procedure TScreenMain.SetInteraction(Num: integer);
begin
  inherited SetInteraction(Num);
  Text[TextDescription].Text     := Theme.Main.Description[Interaction];
  Text[TextDescriptionLong].Text := Theme.Main.DescriptionLong[Interaction];
end;

end.
