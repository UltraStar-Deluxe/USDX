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
 *}

unit UScreenFileEncodingFields;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  sdl2,
  SysUtils,
  UMenu,
  UMusic,
  UThemes;

type
  { Selection of the header fields that are removed by the file encoding tool. }
  TScreenFileEncodingFields = class(TMenu)
    private
      procedure ToggleAll;
      procedure Leave;
    public
      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      procedure OnShow; override;
  end;

const
  ID='ID_084';   //for help system

implementation

uses
  UFileEncoding,
  UGraphic,
  UHelp,
  UIni,
  ULanguage,
  ULog;

const
  FIELD_COUNT    = Ord(High(TUselessField)) + 1;
  FIELD_DISTANCE = 37;

  // interactions, the fields are the first ones
  INT_ALL  = FIELD_COUNT;
  INT_EXIT = INT_ALL + 1;

constructor TScreenFileEncodingFields.Create;
var
  I: integer;
  Slide: TThemeSelectSlide;
begin
  inherited Create;

  LoadFromTheme(Theme.FileEncodingFields);
  for I := 0 to FIELD_COUNT - 1 do
  begin
    Slide := Theme.FileEncodingFields.SelectField;
    Slide.Y := Slide.Y + I * FIELD_DISTANCE;
    if (USELESS_FIELD_NAMES[TUselessField(I)] = '') then
      Slide.Text := Language.Translate('FILE_ENCODING_FIELD_EMPTY')
    else
      Slide.Text := '#' + USELESS_FIELD_NAMES[TUselessField(I)];
    AddSelectSlide(Slide, Ini.FileEncodingFields[I],
      [Language.Translate('FILE_ENCODING_FIELD_KEEP'), Language.Translate('FILE_ENCODING_FIELD_REMOVE')]);
  end;
  AddButton(Theme.FileEncodingFields.ButtonAll);
  AddButton(Theme.FileEncodingFields.ButtonExit);

  Interaction := 0;
end;

function TScreenFileEncodingFields.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
begin
  Result := true;
  if not PressedDown then
    Exit;

  case PressedKey of
    SDLK_Q:
      Result := false;

    SDLK_ESCAPE,
    SDLK_BACKSPACE:
      Leave;

    SDLK_TAB:
      ScreenPopupHelp.ShowPopup();

    SDLK_RETURN:
      begin
        if (Interaction = INT_ALL) then
          ToggleAll
        else if (Interaction = INT_EXIT) then
          Leave;
      end;

    SDLK_A: ToggleAll;

    SDLK_DOWN: InteractNext;
    SDLK_UP:   InteractPrev;

    SDLK_RIGHT,
    SDLK_LEFT:
      begin
        if (Interaction < FIELD_COUNT) then
          AudioPlayback.PlaySound(SoundLib.Option);
        if (PressedKey = SDLK_RIGHT) then
          InteractInc
        else
          InteractDec;
      end;
  end;
end;

procedure TScreenFileEncodingFields.OnShow;
begin
  inherited;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenFileEncodingFields');
end;

procedure TScreenFileEncodingFields.ToggleAll;
var
  I, Value: integer;
begin
  Value := 1;
  for I := 0 to FIELD_COUNT - 1 do
    if (Ini.FileEncodingFields[I] = 1) then
      Value := 0;
  for I := 0 to FIELD_COUNT - 1 do
    SelectsS[I].SelectedOption := Value;
  AudioPlayback.PlaySound(SoundLib.Option);
end;

procedure TScreenFileEncodingFields.Leave;
begin
  Ini.SaveFileEncodingOptions;
  AudioPlayback.PlaySound(SoundLib.Back);
  FadeTo(@ScreenFileEncoding);
end;

end.
