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

unit UScreenFileEncodingList;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  sdl2,
  SysUtils,
  UFileEncoding,
  UMenu,
  UMusic,
  UPath,
  UThemes;

type
  TFileEncodingListMode = (lmConvert, lmBackups, lmRestore);

  { Shows the files found by the file encoding tool, its backups or the files
    of a backup. }
  TScreenFileEncodingList = class(TMenu)
    private
      Backups:      TEncodingBackupArray;
      Mode:         TFileEncodingListMode;
      ReturnScreen: PMenu;
      ShownFiles:   array of integer; // indices of the files that match the filter
      Filter:       integer;          // 0: only found files, 1: all files
      Selected:     integer;          // selected entry of the list
      Offset:       integer;          // entry shown in the first row
      TextTitle:    integer;
      TextPosition: integer;
      TextDetails:  integer;

      function  GetCount: integer;
      function  GetFile(Index: integer): TEncodingFile;
      function  OnRow: boolean;
      procedure SetMode(AMode: TFileEncodingListMode; const Title: UTF8String);
      procedure GetFileRow(Item: TEncodingFile; out Mark, Caption, Info: UTF8String);
      procedure GetRestoreRow(Item: TRestoreFile; out Mark, Caption, Info: UTF8String);
      function  GetDetails: UTF8String;
      procedure UpdateFilter;
      procedure SelectEntry(Index: integer);
      procedure UpdateRows;
      procedure Navigate(Down: boolean);
      procedure Choose;
      procedure ToggleAll;
      procedure ChangeEncoding(Step: integer);
      procedure Continue;
      procedure Leave;
    public
      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
      procedure SetInteraction(Num: integer); override;
      procedure OnShow; override;

      // the parameter is the screen that is shown after "cancel"
      procedure ShowFiles(AReturnScreen: PMenu);
      // false if there is no backup
      function  ShowBackups(const BaseDir: IPath): boolean;

      procedure ShowRestoreFiles;

      procedure Convert;
      procedure Restore;
  end;

const
  ID='ID_083';   //for help system

implementation

uses
  UCommon,
  UGraphic,
  UHelp,
  UIni,
  ULanguage,
  ULog,
  UScreenFileEncoding;

const
  ROW_COUNT          = 7;
  ROW_DISTANCE       = 44;
  MAX_CAPTION_LENGTH = 40;
  MAX_DETAIL_LENGTH  = 80;

  // interactions
  INT_FILTER   = 0;
  INT_ROW      = 1; // first row
  INT_ALL      = INT_ROW + ROW_COUNT;
  INT_CONTINUE = INT_ALL + 1;
  INT_CANCEL   = INT_CONTINUE + 1;

  // buttons
  BUTTON_ALL      = ROW_COUNT;
  BUTTON_CONTINUE = BUTTON_ALL + 1;
  BUTTON_CANCEL   = BUTTON_CONTINUE + 1;

procedure OnRestorePopup(Value: boolean; Data: Pointer);
begin
  if Value then
    ScreenFileEncodingList.Restore;
end;

procedure OnConvertPopup(Value: boolean; Data: Pointer);
begin
  if Value then
    ScreenFileEncodingList.Convert;
end;

constructor TScreenFileEncodingList.Create;
var
  I, Row: integer;
begin
  inherited Create;

  Offset := 0;
  Selected := 0;
  Filter := 0;
  Mode := lmConvert;
  ReturnScreen := @ScreenFileEncoding;

  LoadFromTheme(Theme.FileEncodingList);
  TextTitle    := AddText(Theme.FileEncodingList.TextTitle);
  TextPosition := AddText(Theme.FileEncodingList.TextPosition);
  TextDetails  := AddText(Theme.FileEncodingList.TextDetails);

  // the order has to match the constants above
  AddSelectSlide(Theme.FileEncodingList.SelectFilter, Filter,
    [Language.Translate('FILE_ENCODING_FILTER_FOUND'), Language.Translate('FILE_ENCODING_FILTER_ALL')]);
  for I := 0 to ROW_COUNT - 1 do
  begin
    Row := AddButton(Theme.FileEncodingList.ButtonRow);
    Button[Row].Y := Theme.FileEncodingList.ButtonRow.Y + I * ROW_DISTANCE;
  end;
  AddButton(Theme.FileEncodingList.ButtonAll);
  AddButton(Theme.FileEncodingList.ButtonContinue);
  AddButton(Theme.FileEncodingList.ButtonCancel);

  Interaction := INT_ROW;
end;

function TScreenFileEncodingList.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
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
        if OnRow then
          Choose
        else if (Interaction = INT_ALL) then
          ToggleAll
        else if (Interaction = INT_CONTINUE) then
          Continue
        else if (Interaction = INT_CANCEL) then
          Leave;
      end;

    SDLK_SPACE:
      if OnRow then
        Choose;

    SDLK_A:
      ToggleAll;

    SDLK_DOWN: Navigate(true);
    SDLK_UP:   Navigate(false);

    SDLK_RIGHT,
    SDLK_LEFT:
      begin
        if (Interaction = INT_FILTER) then
        begin
          AudioPlayback.PlaySound(SoundLib.Option);
          if (PressedKey = SDLK_RIGHT) then
            InteractInc
          else
            InteractDec;
          UpdateFilter;
        end
        else if OnRow then
        begin
          if (PressedKey = SDLK_RIGHT) then
            ChangeEncoding(1)
          else
            ChangeEncoding(-1);
        end
        else if (Mode <> lmBackups) then
        begin
          // the buttons are next to each other
          if (PressedKey = SDLK_RIGHT) and (Interaction < INT_CANCEL) then
            Interaction := Interaction + 1
          else if (PressedKey = SDLK_LEFT) and (Interaction > INT_ALL) then
            Interaction := Interaction - 1;
        end;
      end;

    SDLK_PAGEDOWN:
      if OnRow and (Selected = GetCount - 1) then
        Navigate(true)
      else
        SelectEntry(Selected + ROW_COUNT);
    SDLK_PAGEUP: SelectEntry(Selected - ROW_COUNT);
    SDLK_HOME:   SelectEntry(0);
    SDLK_END:    SelectEntry(GetCount - 1);
  end;
end;

// The list can be longer than the screen, so the default navigation is not
// possible.
procedure TScreenFileEncodingList.Navigate(Down: boolean);
begin
  if OnRow then
  begin
    if Down and (Selected < GetCount - 1) then
      SelectEntry(Selected + 1)
    else if not Down and (Selected > 0) then
      SelectEntry(Selected - 1)
    else if Down and Button[BUTTON_CONTINUE].Visible then
      Interaction := INT_CONTINUE
    else if not Down and SelectsS[0].Visible then
      Interaction := INT_FILTER
    else
      Interaction := INT_CANCEL;
  end
  else if (Interaction = INT_FILTER) then
  begin
    if Down and (GetCount > 0) then
      SelectEntry(0)
    else if Button[BUTTON_CONTINUE].Visible then
      Interaction := INT_CONTINUE
    else
      Interaction := INT_CANCEL;
  end
  else // continue and cancel are next to each other
  begin
    if not Down and (GetCount > 0) then
      SelectEntry(GetCount - 1)
    else if SelectsS[0].Visible then
      Interaction := INT_FILTER
    else
      SelectEntry(0);
  end;
end;

function TScreenFileEncodingList.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
begin
  if BtnDown and (MouseButton = SDL_BUTTON_WHEELDOWN) then
  begin
    Result := true;
    SelectEntry(Selected + 1);
  end
  else if BtnDown and (MouseButton = SDL_BUTTON_WHEELUP) then
  begin
    Result := true;
    SelectEntry(Selected - 1);
  end
  else
    Result := inherited ParseMouse(MouseButton, BtnDown, X, Y);
end;

function TScreenFileEncodingList.OnRow: boolean;
begin
  Result := (Interaction >= INT_ROW) and (Interaction < INT_ROW + ROW_COUNT);
end;

// also called if the mouse moves to another row
procedure TScreenFileEncodingList.SetInteraction(Num: integer);
begin
  inherited SetInteraction(Num);
  // not while the screen is created
  if (Length(Button) > BUTTON_CANCEL) and OnRow and (Selected <> Offset + Num - INT_ROW) and
     (Offset + Num - INT_ROW < GetCount) then
  begin
    Selected := Offset + Num - INT_ROW;
    UpdateRows;
  end;
end;

procedure TScreenFileEncodingList.OnShow;
begin
  inherited;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenFileEncodingList');
end;

procedure TScreenFileEncodingList.SetMode(AMode: TFileEncodingListMode; const Title: UTF8String);
begin
  Mode := AMode;
  Text[TextTitle].Text := Language.Translate(Title);
  SelectsS[0].Visible := (Mode = lmConvert);
  Button[BUTTON_ALL].Visible := (Mode <> lmBackups);
  Button[BUTTON_CONTINUE].Visible := (Mode <> lmBackups);
  ReturnScreen := @ScreenFileEncoding;
end;

procedure TScreenFileEncodingList.ShowFiles(AReturnScreen: PMenu);
begin
  SetMode(lmConvert, 'FILE_ENCODING_LIST_FILES');
  ReturnScreen := AReturnScreen;
  SelectsS[0].SelectedOption := 0;
  Filter := 0;
  UpdateFilter;
  SelectEntry(0);
end;

function TScreenFileEncodingList.ShowBackups(const BaseDir: IPath): boolean;
begin
  Backups := FindBackups(BaseDir);
  Result := (Length(Backups) > 0);
  if Result then
  begin
    SetMode(lmBackups, 'FILE_ENCODING_LIST_BACKUPS');
    SelectEntry(0);
  end;
end;

procedure TScreenFileEncodingList.ShowRestoreFiles;
begin
  SetMode(lmRestore, 'FILE_ENCODING_LIST_RESTORE');
  SelectEntry(0);
end;

procedure TScreenFileEncodingList.UpdateFilter;
var
  I, Count: integer;
begin
  SetLength(ShownFiles, ScreenFileEncoding.Tool.FileCount);
  Count := 0;
  for I := 0 to High(ShownFiles) do
  begin
    if (Filter = 1) or (ScreenFileEncoding.Tool.Files[I].Info.Status in [fsConvert, fsUncertain]) then
    begin
      ShownFiles[Count] := I;
      Inc(Count);
    end;
  end;
  SetLength(ShownFiles, Count);
  Selected := 0;
  Offset := 0;
  UpdateRows;
end;

function TScreenFileEncodingList.GetCount: integer;
begin
  case Mode of
    lmBackups: Result := Length(Backups);
    lmRestore: Result := ScreenFileEncoding.Tool.RestoreCount;
    else       Result := Length(ShownFiles);
  end;
end;

function TScreenFileEncodingList.GetFile(Index: integer): TEncodingFile;
begin
  Result := ScreenFileEncoding.Tool.Files[ShownFiles[Index]];
end;

procedure TScreenFileEncodingList.SelectEntry(Index: integer);
begin
  if (Index > GetCount - 1) then
    Index := GetCount - 1;
  if (Index < 0) then
    Index := 0;

  // scroll as little as possible
  if (Index < Offset) then
    Offset := Index
  else if (Index >= Offset + ROW_COUNT) then
    Offset := Index - ROW_COUNT + 1;

  Selected := Index;
  Interaction := INT_ROW + Index - Offset;
  UpdateRows;
end;

procedure AddItem(var List: UTF8String; const Item: UTF8String);
begin
  if (List <> '') then
    List := List + ', ';
  List := List + Item;
end;

function GetCaption(const Artist, Title: UTF8String): UTF8String;
begin
  Result := Title;
  if (Artist <> '') then
    Result := Artist + ' - ' + Title;
  Result := ShortenText(Result, MAX_CAPTION_LENGTH);
end;

procedure TScreenFileEncodingList.GetFileRow(Item: TEncodingFile; out Mark, Caption, Info: UTF8String);
begin
  Mark := '[  ] ';
  Info := FileEncodingName(Item.Encoding);
  case Item.Info.Status of
    fsOK:
      begin
        Mark := '';
        Info := 'OK';
      end;
    fsUnreadable:
      begin
        Mark := '';
        Info := Language.Translate('FILE_ENCODING_ROW_UNREADABLE');
      end;
    fsUncertain:
      Info := Info + ' ?';
    else
      if (Item.Encoding = feUTF8) then
      begin
        // only a detail is wrong
        if (Item.Info.WrongTag <> '') then
          Info := '#ENCODING:' + ShortenText(Item.Info.WrongTag, 12)
        else if Item.Info.HasBOM then
          Info := 'UTF-8 BOM'
        else
          Info := '';
      end;
      if (Item.Info.Fields <> '') then
        AddItem(Info, Language.Translate('FILE_ENCODING_ROW_FIELDS'));
  end;
  if Item.Selected then
    Mark := '[x] ';
  Caption := GetCaption(Item.Text.Artist, Item.Text.Title);
end;

procedure TScreenFileEncodingList.GetRestoreRow(Item: TRestoreFile; out Mark, Caption, Info: UTF8String);
begin
  Mark := '';
  if Item.CanRestore then
  begin
    if Item.Selected then
      Mark := '[x] '
    else
      Mark := '[  ] ';
  end;
  Caption := GetCaption(Item.Artist, Item.Title);

  // the reason is more important if the file cannot be restored
  Info := '';
  case Item.State of
    rsOriginal: Info := Language.Translate('FILE_ENCODING_STATE_ORIGINAL');
    rsNoFolder: Info := Language.Translate('FILE_ENCODING_STATE_NO_FOLDER');
    rsDamaged:  Info := Language.Translate('FILE_ENCODING_STATE_DAMAGED');
    else
      if Item.EncodingChanged then
        AddItem(Info, Language.Translate('FILE_ENCODING_ROW_ENCODING'));
      if Item.FieldsChanged then
        AddItem(Info, Language.Translate('FILE_ENCODING_ROW_FIELDS'));
      if Item.TextChanged then
        AddItem(Info, Language.Translate('FILE_ENCODING_ROW_TEXT'));
      if (Item.State = rsChanged) then
        Info := Info + ' (!)';
  end;
end;

// text below the list
function TScreenFileEncodingList.GetDetails: UTF8String;
var
  Item: TEncodingFile;
  RestoreItem: TRestoreFile;
  Changes: UTF8String;
begin
  Result := '';
  if (GetCount = 0) then
    Exit;

  case Mode of
    lmBackups:
      begin
        Result := ShortenPath(Backups[Selected].Dir, MAX_DETAIL_LENGTH) + '\n' +
          Language.Translate('FILE_ENCODING_HINT_RESTORE');
        if Backups[Selected].Full then
          Result := Result + '\n' + Language.Translate('FILE_ENCODING_ONLY_TXT');
      end;

    lmRestore:
      begin
        RestoreItem := ScreenFileEncoding.Tool.RestoreFiles[Selected];
        Changes := '';
        if RestoreItem.EncodingChanged then
          Changes := Language.Translate('FILE_ENCODING_ROW_ENCODING') + ': ' + RestoreItem.OldEncoding + ' -> UTF-8';
        if RestoreItem.FieldsChanged and (RestoreItem.Fields <> '') then
        begin
          if (Changes <> '') then
            Changes := Changes + '   ';
          Changes := Changes + Language.Translate('FILE_ENCODING_ROW_FIELDS') + ': ' + ShortenText(RestoreItem.Fields, 40);
        end;
        if (Changes <> '') then
          Result := Changes + '\n';
        Result := Result + ShortenPath(RestoreItem.Filename, MAX_DETAIL_LENGTH);
        case RestoreItem.State of
          rsChanged:       Result := Result + '\n' + Language.Translate('FILE_ENCODING_STATE_CHANGED');
          rsChangedByTool: Result := Result + '\n' + Language.Translate('FILE_ENCODING_STATE_TOOL');
          rsMissing:       Result := Result + '\n' + Language.Translate('FILE_ENCODING_STATE_MISSING');
          rsReady:         Result := Result + '\n' + Language.Translate('FILE_ENCODING_HINT_SELECT');
        end;
      end;

    else
      begin
        Item := GetFile(Selected);
        Result := ShortenPath(Item.Filename, MAX_DETAIL_LENGTH);
        if (Item.Info.Fields <> '') then
          Result := Format(Language.Translate('FILE_ENCODING_USELESS'), [ShortenText(Item.Info.Fields, 60)]) + '\n' + Result
        else if (Item.Text.Sample <> '') then
          Result := StringReplace(Item.Text.Sample, '\n', '', [rfReplaceAll]) + '\n' + Result;
        if (Item.Info.Status in [fsConvert, fsUncertain]) then
        begin
          if (Item.Encoding in [feCP1250..feCP1251]) then
            Result := Result + '\n' + Language.Translate('FILE_ENCODING_HINT_CHOOSE')
          else
            Result := Result + '\n' + Language.Translate('FILE_ENCODING_HINT_SELECT');
        end;
      end;
  end;
end;

procedure TScreenFileEncodingList.UpdateRows;
var
  I, Index, SelectedCount: integer;
  Mark, Caption, Info: UTF8String;
begin
  for I := 0 to ROW_COUNT - 1 do
  begin
    Index := Offset + I;
    Button[I].Visible := (Index < GetCount);
    if not Button[I].Visible or (Length(Button[I].Text) < 2) then
      System.Continue;

    case Mode of
      lmBackups:
        begin
          Mark := '';
          Caption := Backups[Index].Dir.GetName().ToUTF8();
          if Backups[Index].Full then
            Caption := StringReplace(Caption, FULL_BACKUP_SUFFIX, '', []) + '   ' +
              Language.Translate('FILE_ENCODING_FULL_COPY');
          Caption := StringReplace(Caption, '_', '   ', []);
          Info := Format(Language.Translate('FILE_ENCODING_FILE_COUNT'), [Backups[Index].Count]);
        end;
      lmRestore: GetRestoreRow(ScreenFileEncoding.Tool.RestoreFiles[Index], Mark, Caption, Info);
      else       GetFileRow(GetFile(Index), Mark, Caption, Info);
    end;
    Button[I].Text[0].Text := Mark + Caption;
    Button[I].Text[1].Text := Info;
  end;

  if (Mode = lmBackups) then
    Text[TextPosition].Text := Format('%d/%d', [Selected + 1, GetCount])
  else
  begin
    if (Mode = lmRestore) then
      SelectedCount := ScreenFileEncoding.Tool.RestoreSelectedCount
    else
      SelectedCount := ScreenFileEncoding.Tool.SelectedCount;
    Text[TextPosition].Text := Format(Language.Translate('FILE_ENCODING_POSITION'),
      [Selected + 1, GetCount, SelectedCount]);
  end;
  Text[TextDetails].Text := GetDetails;
end;

procedure TScreenFileEncodingList.Choose;
var
  Item: TEncodingFile;
  RestoreItem: TRestoreFile;
begin
  if (GetCount = 0) then
    Exit;

  case Mode of
    lmBackups:
      begin
        FadeTo(@ScreenFileEncoding, SoundLib.Start);
        ScreenFileEncoding.OpenBackup(Backups[Selected].Dir);
        Exit;
      end;

    lmRestore:
      begin
        RestoreItem := ScreenFileEncoding.Tool.RestoreFiles[Selected];
        if not RestoreItem.CanRestore then
          Exit;
        RestoreItem.Selected := not RestoreItem.Selected;
      end;

    else
      begin
        Item := GetFile(Selected);
        if not (Item.Info.Status in [fsConvert, fsUncertain]) then
          Exit;
        if Item.Selected then
          Item.Selected := false
        else if (Item.Info.Status = fsUncertain) then
          // the user agrees with the guess
          ScreenFileEncoding.Tool.SetEncoding(ShownFiles[Selected], Item.Encoding)
        else
          Item.Selected := true;
      end;
  end;
  AudioPlayback.PlaySound(SoundLib.Option);
  UpdateRows;
end;

procedure TScreenFileEncodingList.ToggleAll;
var
  I: integer;
  Tool: TFileEncodingTool;
  Select: boolean;
begin
  Tool := ScreenFileEncoding.Tool;
  case Mode of
    lmBackups:
      Exit;

    lmRestore:
      begin
        Select := (Tool.RestoreSelectedCount = 0);
        for I := 0 to Tool.RestoreCount - 1 do
          // changes of the user are only replaced if he selects the file itself
          Tool.RestoreFiles[I].Selected := Select and Tool.RestoreFiles[I].CanRestore and
            (Tool.RestoreFiles[I].State <> rsChanged);
      end;

    else
      if (Tool.SelectedCount > 0) then
      begin
        for I := 0 to Tool.FileCount - 1 do
          Tool.Files[I].Selected := false;
      end
      else
        Tool.SelectDefault;
  end;
  AudioPlayback.PlaySound(SoundLib.Option);
  UpdateRows;
end;

procedure TScreenFileEncodingList.ChangeEncoding(Step: integer);
var
  Item: TEncodingFile;
  Encoding: integer;
begin
  if (Mode <> lmConvert) or (GetCount = 0) then
    Exit;
  Item := GetFile(Selected);
  // there is nothing to choose for Unicode files
  if not (Item.Info.Status in [fsConvert, fsUncertain]) or not (Item.Encoding in [feCP1250..feCP1251]) then
    Exit;

  AudioPlayback.PlaySound(SoundLib.Option);
  Encoding := Ord(Item.Encoding) + Step;
  if (Encoding > Ord(feCP1251)) then
    Encoding := Ord(feCP1250)
  else if (Encoding < Ord(feCP1250)) then
    Encoding := Ord(feCP1251);
  ScreenFileEncoding.Tool.SetEncoding(ShownFiles[Selected], TFileEncoding(Encoding));
  UpdateRows;
end;

procedure TScreenFileEncodingList.Continue;
var
  Count: integer;
begin
  if (Mode = lmRestore) then
    Count := ScreenFileEncoding.Tool.RestoreSelectedCount
  else
    Count := ScreenFileEncoding.Tool.SelectedCount;
  if (Count = 0) then
  begin
    ScreenPopupInfo.ShowPopup(Language.Translate('FILE_ENCODING_NOTHING'));
    Exit;
  end;

  if (Mode = lmRestore) then
  begin
    Count := ScreenFileEncoding.Tool.RestoreSelectedCount(true);
    if (Count > 0) then
      ScreenPopupCheck.ShowPopup(Format(Language.Translate('FILE_ENCODING_RESTORE_CHANGED'), [Count]),
        OnRestorePopup, nil, false)
    else
      Restore;
  end
  else if (Ini.FileEncodingBackup = 0) then
    ScreenPopupCheck.ShowPopup(Format(Language.Translate('FILE_ENCODING_ASK_NO_BACKUP'), [Count]),
      OnConvertPopup, nil, false)
  else
    Convert;
end;

procedure TScreenFileEncodingList.Convert;
begin
  FadeTo(@ScreenFileEncoding, SoundLib.Start);
  ScreenFileEncoding.StartConvert;
end;

procedure TScreenFileEncodingList.Restore;
begin
  FadeTo(@ScreenFileEncoding, SoundLib.Start);
  ScreenFileEncoding.StartRestore;
end;

procedure TScreenFileEncodingList.Leave;
begin
  AudioPlayback.PlaySound(SoundLib.Back);
  FadeTo(ReturnScreen);
end;

end.
