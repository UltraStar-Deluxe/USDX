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
 * $URL: https://ultrastardx.svn.sourceforge.net/svnroot/ultrastardx/trunk/src/screens/UScreenPartyTournmentPlayer.pas $
 * $Id: $
 *}

unit UScreenPartyTournamentPlayer;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UDisplay,
  UFiles,
  UMenu,
  UMusic,
  UPartyTournament,
  UThemes,
  sdl2,
  SysUtils;

type
  TScreenPartyTournamentPlayer = class(TMenu)
    private
      SelectPlayers: cardinal;
      LastEditedButton: integer;
      FRestoreNames: boolean;

      procedure UpdateInterface;
      procedure UpdatePartyTournament;
    public
      PlayersName: array of UTF8String;
      CountPlayer:   integer;

      Player1Name: cardinal;
      Player2Name: cardinal;
      Player3Name: cardinal;
      Player4Name: cardinal;
      Player5Name: cardinal;
      Player6Name: cardinal;
      Player7Name: cardinal;
      Player8Name: cardinal;
      Player9Name: cardinal;
      Player10Name: cardinal;
      Player11Name: cardinal;
      Player12Name: cardinal;
      Player13Name: cardinal;
      Player14Name: cardinal;
      Player15Name: cardinal;
      Player16Name: cardinal;

      constructor Create; override;
      function ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; out SuppressKey: boolean): boolean; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
      procedure OnShow; override;
      procedure OnHide; override;
  end;

const
  ID='ID_036';   //for help system
  ITournamentPlayers: array[0..14] of UTF8String = ('2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12', '13', '14', '15', '16');

implementation

uses
  UGraphic,
  UHelp,
  ULog,
  UMain,
  UIni,
  UUnicodeUtils,
  UScreenPartyOptions,
  ULanguage, Math;

procedure TScreenPartyTournamentPlayer.UpdateInterface;
var
    I: integer;
begin

  for I := 0 to CountPlayer do
    Button[I + 1].Visible := true;

  for I := CountPlayer + 1 to 14 do
    Button[I + 1].Visible := false;

end;

procedure TScreenPartyTournamentPlayer.UpdatePartyTournament;
var
  I, J, R: integer;
  TMP_PlayersName: array of UTF8String;
  TMP2_PlayersName: array of UTF8String;
begin
  SetLength(PlayersName, CountPlayer + 2);
  SetLength(TMP_PlayersName, CountPlayer + 2);

  for I := 0 to CountPlayer + 1 do
    TMP_PlayersName[I] := Button[I].Text[0].Text;

  // random
  for I:= 0 to CountPlayer + 1 do
  begin
    Randomize;
    R := Random(Length(TMP_PlayersName));

    PlayersName[I] := TMP_PlayersName[R];

    // remove
    SetLength(TMP2_PlayersName, 0);
    for J := 0 to High(TMP_PlayersName) do
    begin
      if (R <> J) then
      begin
        SetLength(TMP2_PlayersName, Length(TMP2_PlayersName) + 1);
        TMP2_PlayersName[High(TMP2_PlayersName)] := TMP_PlayersName[J];
      end;
    end;

    // refresh tmp
    SetLength(TMP_PlayersName, Length(TMP2_PlayersName));
    for J := 0 to High(TMP2_PlayersName) do
      TMP_PlayersName[J] := TMP2_PlayersName[J];
  end;

  PartyTournament.PlayersCount := CountPlayer + 2;

end;

function TScreenPartyTournamentPlayer.ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; out SuppressKey: boolean): boolean;
begin
  Result := inherited;
  // only suppress special keys for now
  case PressedKey of
    // Templates for Names Mod
    SDLK_F1, SDLK_F2, SDLK_F3, SDLK_F4, SDLK_F5, SDLK_F6, SDLK_F7, SDLK_F8, SDLK_F9, SDLK_F10, SDLK_F11, SDLK_F12:
     if (Button[Interactions[Interaction].Num].Selected) then
     begin
       SuppressKey := true;
     end
     else
     begin
       Result := false;
     end;
  end;
end;

function TScreenPartyTournamentPlayer.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
var
  SDL_ModState:  word;
  isAlternate: boolean;
  procedure IntNext;
  begin
    repeat
      InteractNext;
    until ((Interactions[Interaction].Typ = iSelectS) and
      SelectsS[Interactions[Interaction].Num].Visible) or
      (Button[Interactions[Interaction].Num].Visible);
    SetTextInput(Interactions[Interaction].Typ = iButton);
  end;
  procedure IntPrev;
  begin
    repeat
      InteractPrev;
    until ((Interactions[Interaction].Typ = iSelectS) and
      SelectsS[Interactions[Interaction].Num].Visible) or
      (Button[Interactions[Interaction].Num].Visible);
    SetTextInput(Interactions[Interaction].Typ = iButton);
  end;
begin
  Result := true;

  if (PressedDown) then
    SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
        + LCTRL_MODIFIER + RCTRL_MODIFIER + KMOD_LALT  + KMOD_RALT)
  else
    SDL_ModState := 0;

  // Key Down
  // check normal keys
  if (Interactions[Interaction].Typ = iButton) then
  begin

    // check normal keys
    if (IsPrintableChar(CharCode)) then
    begin
      if LastEditedButton <> Interactions[Interaction].Num then
      begin
        // First character: replace the existing name
        Button[Interactions[Interaction].Num].Text[0].Text :=
          UCS4ToUTF8String(CharCode);

        LastEditedButton := Interactions[Interaction].Num;
      end
      else
      begin
        // Following characters: append to the name
        Button[Interactions[Interaction].Num].Text[0].Text :=
          Button[Interactions[Interaction].Num].Text[0].Text +
          UCS4ToUTF8String(CharCode);
      end;

      Exit;
    end;

    // check special keys
    isAlternate := (SDL_ModState = KMOD_LSHIFT) or (SDL_ModState = KMOD_RSHIFT);
    isAlternate := isAlternate or (SDL_ModState = KMOD_LALT); // legacy key combination
    case PressedKey of
      // Templates for Names Mod
      SDLK_F1:
       if isAlternate then
         begin
           Ini.NameTemplate[0] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[0];
         end;
      SDLK_F2:
       if isAlternate then
         begin
           Ini.NameTemplate[1] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[1];
         end;
      SDLK_F3:
       if isAlternate then
         begin
           Ini.NameTemplate[2] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[2];
         end;
      SDLK_F4:
       if isAlternate then
         begin
           Ini.NameTemplate[3] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[3];
         end;
      SDLK_F5:
       if isAlternate then
         begin
           Ini.NameTemplate[4] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[4];
         end;
      SDLK_F6:
       if isAlternate then
         begin
           Ini.NameTemplate[5] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[5];
         end;
      SDLK_F7:
       if isAlternate then
         begin
           Ini.NameTemplate[6] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[6];
         end;
      SDLK_F8:
       if isAlternate then
         begin
           Ini.NameTemplate[7] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[7];
         end;
      SDLK_F9:
       if isAlternate then
         begin
           Ini.NameTemplate[8] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[8];
         end;
      SDLK_F10:
       if isAlternate then
         begin
           Ini.NameTemplate[9] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[9];
         end;
      SDLK_F11:
       if isAlternate then
         begin
           Ini.NameTemplate[10] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[10];
         end;
      SDLK_F12:
       if isAlternate then
         begin
           Ini.NameTemplate[11] := Button[Interactions[Interaction].Num].Text[0].Text;
         end
         else
         begin
           Button[Interactions[Interaction].Num].Text[0].Text := Ini.NameTemplate[11];
         end;

      SDLK_BACKSPACE:
        begin
          Button[Interactions[Interaction].Num].Text[0].DeleteLastLetter;
        end;
    end;

    // backspace and name templates count as editing, so following characters get appended
    if (PressedKey = SDLK_BACKSPACE) or
       ((PressedKey >= SDLK_F1) and (PressedKey <= SDLK_F12) and not isAlternate) then
      begin
        LastEditedButton := Interactions[Interaction].Num;
      end;
  end
  else
  begin
    // check normal keys
    case PressedKey of
      SDLK_Q:
        begin
          Result := false;
          Exit;
        end;
    end;
  end;

  case PressedKey of
    SDLK_ESCAPE:
      begin
        Ini.SaveNames;
        AudioPlayback.PlaySound(SoundLib.Back);
        FadeTo(@ScreenPartyOptions);
      end;

    SDLK_TAB:
      begin
        ScreenPopupHelp.ShowPopup();
      end;

    SDLK_RETURN:
      begin
        UpdatePartyTournament;
        FRestoreNames := true;
        FadeTo(@ScreenPartyTournamentOptions, SoundLib.Start);
      end;
    // Up and Down could be done at the same time,
    // but I don't want to declare variables inside
    // functions like this one, called so many times
    SDLK_DOWN:    IntNext;
    SDLK_UP:      IntPrev;
    SDLK_RIGHT:
      begin
        AudioPlayback.PlaySound(SoundLib.Option);
        InteractInc;

        UpdateInterface;
      end;
    SDLK_LEFT:
      begin
        AudioPlayback.PlaySound(SoundLib.Option);
        InteractDec;

        UpdateInterface;
      end;
  end;
end;

function TScreenPartyTournamentPlayer.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
begin
  Result := true;
  inherited ParseMouse(MouseButton, BtnDown, X, Y);

  SetTextInput(
    (Interaction >= 0) and
    (Interaction <= High(Interactions)) and
    (Interactions[Interaction].Typ = iButton)
  );
end;

procedure TScreenPartyTournamentPlayer.OnHide;
begin
  StopTextInput;
  inherited;
end;

constructor TScreenPartyTournamentPlayer.Create;
begin
  inherited Create;

  FRestoreNames := false;
  LastEditedButton := -1;
  SetTextInput(false);

  LoadFromTheme(Theme.PartyTournamentPlayer);

  Theme.PartyTournamentPlayer.SelectPlayers.oneItemOnly := true;
  Theme.PartyTournamentPlayer.SelectPlayers.showArrows := true;
  SelectPlayers := AddSelectSlide(Theme.PartyTournamentPlayer.SelectPlayers, CountPlayer, ITournamentPlayers);

  Player1Name := AddButton(Theme.PartyTournamentPlayer.Player1Name);
  Button[Player1Name].Text[0].Writable := true;
  Player2Name := AddButton(Theme.PartyTournamentPlayer.Player2Name);
  Button[Player2Name].Text[0].Writable := true;
  Player3Name := AddButton(Theme.PartyTournamentPlayer.Player3Name);
  Button[Player3Name].Text[0].Writable := true;
  Player4Name := AddButton(Theme.PartyTournamentPlayer.Player4Name);
  Button[Player4Name].Text[0].Writable := true;

  Player5Name := AddButton(Theme.PartyTournamentPlayer.Player5Name);
  Button[Player5Name].Text[0].Writable := true;
  Player6Name := AddButton(Theme.PartyTournamentPlayer.Player6Name);
  Button[Player6Name].Text[0].Writable := true;
  Player7Name := AddButton(Theme.PartyTournamentPlayer.Player7Name);
  Button[Player7Name].Text[0].Writable := true;
  Player8Name := AddButton(Theme.PartyTournamentPlayer.Player8Name);
  Button[Player8Name].Text[0].Writable := true;

  Player9Name := AddButton(Theme.PartyTournamentPlayer.Player9Name);
  Button[Player9Name].Text[0].Writable := true;
  Player10Name := AddButton(Theme.PartyTournamentPlayer.Player10Name);
  Button[Player10Name].Text[0].Writable := true;
  Player11Name := AddButton(Theme.PartyTournamentPlayer.Player11Name);
  Button[Player11Name].Text[0].Writable := true;
  Player12Name := AddButton(Theme.PartyTournamentPlayer.Player12Name);
  Button[Player12Name].Text[0].Writable := true;

  Player13Name := AddButton(Theme.PartyTournamentPlayer.Player13Name);
  Button[Player13Name].Text[0].Writable := true;
  Player14Name := AddButton(Theme.PartyTournamentPlayer.Player14Name);
  Button[Player14Name].Text[0].Writable := true;
  Player15Name := AddButton(Theme.PartyTournamentPlayer.Player15Name);
  Button[Player15Name].Text[0].Writable := true;
  Player16Name := AddButton(Theme.PartyTournamentPlayer.Player16Name);
  Button[Player16Name].Text[0].Writable := true;

  Interaction := 0;

end;

procedure TScreenPartyTournamentPlayer.OnShow;
var
  I: integer;
begin
  inherited;

  LastEditedButton := -1;
  SetTextInput(
    (Interaction >= 0) and
    (Interaction <= High(Interactions)) and
    (Interactions[Interaction].Typ = iButton)
  );

  if not Help.SetHelpID(ID) then
    Log.LogError('No Entry for Help-ID ' + ID + ' (ScreenPartyPlayer)');

  PartyTournament.Clear;

  if not FRestoreNames then
  begin
    // Localized default player names
    for I := 0 to High(Ini.Name) do
    begin
      if (Ini.Name[I] = 'Player' + IntToStr(I + 1)) or
         (Ini.Name[I] = 'Player ' + IntToStr(I + 1)) or
         ((I < IMaxPlayerCount) and (Ini.Name[I] = IPlayerTranslated[I])) or
         (Ini.Name[I] = ULanguage.Language.Translate('OPTION_VALUE_PLAYER') + IntToStr(I + 1)) then
      begin
        if I < IMaxPlayerCount then
          Button[I].Text[0].Text := IPlayerTranslated[I]
        else
          Button[I].Text[0].Text := ULanguage.Language.Translate('OPTION_VALUE_PLAYER') + ' ' + IntToStr(I + 1);
      end
      else
        Button[I].Text[0].Text := Ini.Name[I];
    end;
  end;

  FRestoreNames := false;

  UpdateInterface;
end;

end.
