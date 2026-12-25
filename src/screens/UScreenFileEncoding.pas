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

unit UScreenFileEncoding;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  Classes,
  sdl2,
  SysUtils,
  UFileEncoding,
  UMenu,
  UMusic,
  UPath,
  UThemes;

type
  TFileEncodingTask = (etNone, etCheck, etConvert, etBackup, etReadBackup, etRestore);

  { Tool that converts the song files to UTF-8, see UFileEncoding. }
  TScreenFileEncoding = class(TMenu)
    private
      TextFolders: integer;
      TextBackup:  integer;
      TextStatus:  integer;

      Task:         TFileEncodingTask;
      SongsChanged: boolean; // songs have to be loaded again
      SongNames:    TStringList; // files and TSong objects, see ReadSongNames

      procedure SetStatus(const Status: UTF8String);
      procedure UpdateBackupText;
      procedure ShowCheckResult;
      procedure AskShowFiles;
      function  RunSteps(MaxTime: cardinal): boolean;
      procedure RunTask;
      procedure FinishTask;
      procedure CancelTask;
      procedure ShowBackups;
      procedure StartCheck;
      procedure UpdateFieldsButton;
      procedure ReadSongNames;
      procedure GetSongNames(const Filename: IPath; out Artist, Title: UTF8String);
      function  CopyScores(const Dir: IPath): boolean;
      procedure RenameSong(var Rename: TSongRename);
      procedure Leave;
    public
      Tool: TFileEncodingTool;

      constructor Create; override;
      destructor Destroy; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      function Draw: boolean; override;
      procedure OnShow; override;

      // directory that contains the backups, PATH_NONE if there is no suitable one
      function  GetBackupBase: IPath;
      procedure StartConvert;
      procedure StartBackup;
      // reads the list of files, it is shown afterwards
      procedure OpenBackup(const Dir: IPath);
      procedure StartRestore;

      // Checks the files in the background if this is enabled in the options.
      // Called by the main menu in each frame.
      procedure RunStartupCheck;
  end;

const
  ID='ID_082';   //for help system

// removes a part in the middle of long texts
function ShortenText(const Text: UTF8String; MaxLength: integer): UTF8String;
// path as text for the screen
function ShortenPath(const APath: IPath; MaxLength: integer): UTF8String;

implementation

uses
  UDataBase,
  UDisplay,
  UGraphic,
  UHelp,
  UIni,
  ULanguage,
  ULog,
  UPathUtils,
  UPlatform,
  UPlaylist,
  UScreenFileEncodingFields,
  UScreenFileEncodingList,
  USong,
  USongs,
  UUnicodeUtils;

type
  // order of the widgets in Create
  TInteractionID = (iBackup, iScores, iAtStart, iCopy, iFields, iCheck, iRestore, iExit);

  TStartupCheck = (scWaiting, scRunning, scDone);

const
  MAX_FOLDERS       = 3;
  MAX_PATH_LENGTH   = 75;
  // ms of work per frame
  STEP_TIME         = 25;
  STARTUP_STEP_TIME = 6;

var
  // not part of the class, because the screens are created again if the
  // language or theme is changed
  StartupCheck: TStartupCheck = scWaiting;

function ShortenText(const Text: UTF8String; MaxLength: integer): UTF8String;
var
  Len, Start: integer;
begin
  Result := Text;
  Len := LengthUTF8(Text);
  if (Len > MaxLength) then
  begin
    Start := MaxLength div 3;
    Result := UTF8Copy(Text, 1, Start) + '...' +
      UTF8Copy(Text, Len - (MaxLength - Start - 3) + 1, MaxLength - Start - 3);
  end;
end;

function ShortenPath(const APath: IPath; MaxLength: integer): UTF8String;
begin
  Result := APath.ToUTF8();
  // TText starts a new line at '\n', e.g. in 'D:\new songs'
  if (Pos('\n', Result) > 0) then
    Result := APath.ToUTF8(false);
  Result := ShortenText(Result, MaxLength);
end;

procedure OnShowFilesPopup(Value: boolean; Data: Pointer);
begin
  if Value then
  begin
    ScreenFileEncodingList.ShowFiles(Display.CurrentScreen);
    Display.CurrentScreen.FadeTo(@ScreenFileEncodingList, SoundLib.Start);
  end;
end;

procedure OnBackupPopup(Value: boolean; Data: Pointer);
begin
  if Value then
    ScreenFileEncoding.StartBackup;
end;

constructor TScreenFileEncoding.Create;
begin
  inherited Create;

  Tool := TFileEncodingTool.Create;
  Task := etNone;
  SongsChanged := false;
  SongNames := TStringList.Create;
  Tool.OnGetNames := GetSongNames;
  if (StartupCheck = scRunning) then
    StartupCheck := scWaiting;

  LoadFromTheme(Theme.FileEncoding);
  TextFolders := AddText(Theme.FileEncoding.TextFolders);
  TextBackup  := AddText(Theme.FileEncoding.TextBackup);
  TextStatus  := AddText(Theme.FileEncoding.TextStatus);

  // when editing this, also update TInteractionID
  AddSelectSlide(Theme.FileEncoding.SelectBackup, Ini.FileEncodingBackup,
    [Language.Translate('OPTION_VALUE_OFF'), Language.Translate('OPTION_VALUE_ON')]);
  AddSelectSlide(Theme.FileEncoding.SelectScores, Ini.FileEncodingScores,
    [Language.Translate('OPTION_VALUE_OFF'), Language.Translate('OPTION_VALUE_ON')]);
  AddSelectSlide(Theme.FileEncoding.SelectAtStart, Ini.FileEncodingAtStart,
    [Language.Translate('OPTION_VALUE_OFF'), Language.Translate('OPTION_VALUE_ON')]);
  AddButton(Theme.FileEncoding.ButtonCopy);
  AddButton(Theme.FileEncoding.ButtonFields);
  AddButton(Theme.FileEncoding.ButtonCheck);
  AddButton(Theme.FileEncoding.ButtonRestore);
  AddButton(Theme.FileEncoding.ButtonExit);

  Interaction := Ord(iCheck);
end;

destructor TScreenFileEncoding.Destroy;
begin
  Tool.Free;
  SongNames.Free;
  inherited;
end;

function TScreenFileEncoding.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
begin
  Result := true;
  if not PressedDown then
    Exit;

  // only cancel is possible while something is done
  if (Task <> etNone) then
  begin
    if (PressedKey = SDLK_ESCAPE) or (PressedKey = SDLK_BACKSPACE) then
      CancelTask;
    Exit;
  end;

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
        case TInteractionID(Interaction) of
          iCheck:
            begin
              AudioPlayback.PlaySound(SoundLib.Start);
              StartCheck;
              Task := etCheck;
            end;
          iRestore: ShowBackups;
          iCopy:
            begin
              if GetBackupBase.IsUnset() then
                ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_BACKUP_ERROR'))
              else
                ScreenPopupCheck.ShowPopup('FILE_ENCODING_ASK_COPY', OnBackupPopup, nil, true);
            end;
          iFields: FadeTo(@ScreenFileEncodingFields, SoundLib.Start);
          iExit:    Leave;
        end;
      end;

    SDLK_DOWN: InteractNext;
    SDLK_UP:   InteractPrev;

    SDLK_RIGHT,
    SDLK_LEFT:
      begin
        if (Interaction <= Ord(iAtStart)) then
        begin
          AudioPlayback.PlaySound(SoundLib.Option);
          if (PressedKey = SDLK_RIGHT) then
            InteractInc
          else
            InteractDec;
          Ini.SaveFileEncodingOptions;
          UpdateBackupText;
        end
        else if (PressedKey = SDLK_RIGHT) then
          InteractNext
        else
          InteractPrev;
      end;
  end;
end;

procedure TScreenFileEncoding.OnShow;
var
  I: integer;
  Folders: UTF8String;
begin
  inherited;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenFileEncoding');

  // the user does it now
  if (StartupCheck = scRunning) then
    Tool.Cancel;
  StartupCheck := scDone;

  Folders := Language.Translate('FILE_ENCODING_FOLDERS');
  for I := 0 to SongPaths.Count - 1 do
  begin
    if (I = MAX_FOLDERS) then
    begin
      Folders := Folders + Format(' (+%d)', [SongPaths.Count - MAX_FOLDERS]);
      Break;
    end;
    Folders := Folders + '\n' + ShortenPath(SongPaths[I] as IPath, MAX_PATH_LENGTH);
  end;
  Text[TextFolders].Text := Folders;

  UpdateBackupText;
  UpdateFieldsButton;
  if (Task = etNone) then
    SetStatus(Language.Translate('FILE_ENCODING_START'));
end;

procedure TScreenFileEncoding.StartCheck;
var
  I: integer;
  Fields: TUselessFields;
begin
  Fields := [];
  for I := 0 to High(Ini.FileEncodingFields) do
    if (Ini.FileEncodingFields[I] = 1) then
      Include(Fields, TUselessField(I));
  Tool.UselessFields := Fields;
  Tool.StartCheck(SongPaths);
end;

procedure TScreenFileEncoding.UpdateFieldsButton;
var
  I, Count: integer;
begin
  Count := 0;
  for I := 0 to High(Ini.FileEncodingFields) do
    Inc(Count, Ini.FileEncodingFields[I]);
  if (Length(Button[Ord(iFields) - Ord(iCopy)].Text) > 0) then
    Button[Ord(iFields) - Ord(iCopy)].Text[0].Text :=
      Format(Language.Translate('FILE_ENCODING_FIELDS'), [Count]);
end;

function TScreenFileEncoding.GetBackupBase: IPath;
begin
  Result := FindBackupBase(Platform.GetGameUserPath, SongPaths);
  if Result.IsSet() then
    Result := Result.Append(BACKUP_DIR);
end;

procedure TScreenFileEncoding.UpdateBackupText;
var
  Base: IPath;
begin
  Base := GetBackupBase;
  if (Ini.FileEncodingBackup = 0) then
    Text[TextBackup].Text := Language.Translate('FILE_ENCODING_NO_BACKUP')
  else if Base.IsUnset() then
    Text[TextBackup].Text := Language.Translate('FILE_ENCODING_BACKUP_ERROR')
  else
    Text[TextBackup].Text := Language.Translate('FILE_ENCODING_BACKUP_INFO') + '\n' +
      ShortenPath(Base.Append(Path(Language.Translate('FILE_ENCODING_DATE_TIME'))), MAX_PATH_LENGTH);
end;

procedure TScreenFileEncoding.SetStatus(const Status: UTF8String);
begin
  if (Text[TextStatus].Text <> Status) then
    Text[TextStatus].Text := Status;
end;

procedure TScreenFileEncoding.ShowCheckResult;
var
  Status: UTF8String;
begin
  if (Tool.FoundCount = 0) then
    Status := Format(Language.Translate('FILE_ENCODING_RESULT_OK'), [Tool.Checked])
  else
    Status := Format(Language.Translate('FILE_ENCODING_RESULT'),
      [Tool.Checked, Tool.FoundCount, Tool.UncertainCount]);
  if (Tool.Unreadable > 0) then
    Status := Status + '\n' + Format(Language.Translate('FILE_ENCODING_UNREADABLE'), [Tool.Unreadable]);
  SetStatus(Status);
end;

procedure TScreenFileEncoding.AskShowFiles;
begin
  ScreenPopupCheck.ShowPopup(Format(Language.Translate('FILE_ENCODING_ASK_SHOW'), [Tool.FoundCount]),
    OnShowFilesPopup, nil, true);
end;

function TScreenFileEncoding.Draw: boolean;
begin
  if (Task <> etNone) and (ScreenAct = 1) then
    RunTask;
  Result := inherited Draw;
end;

// returns true as long as there is something left to do
function TScreenFileEncoding.RunSteps(MaxTime: cardinal): boolean;
var
  StartTime: cardinal;
begin
  StartTime := SDL_GetTicks();
  repeat
    case Task of
      etConvert:    Result := Tool.ConvertStep;
      etReadBackup: Result := Tool.ReadBackupStep;
      etRestore:    Result := Tool.RestoreStep;
      else          Result := Tool.CheckStep; // also used by the full backup
    end;
  until not Result or (SDL_GetTicks() - StartTime >= MaxTime);
end;

// works for a short time in each frame, so the progress is shown
procedure TScreenFileEncoding.RunTask;
begin
  if not RunSteps(STEP_TIME) then
    FinishTask
  else
    case Task of
      etCheck:
        SetStatus(Format(Language.Translate('FILE_ENCODING_CHECKING'), [Tool.Checked]));
      etConvert:
        SetStatus(Format(Language.Translate('FILE_ENCODING_CONVERTING'), [Tool.Done]));
      etBackup:
        SetStatus(Format(Language.Translate('FILE_ENCODING_COPYING'), [Tool.Done]));
      etReadBackup:
        SetStatus(Format(Language.Translate('FILE_ENCODING_READING'), [Tool.Done]));
      else
        SetStatus(Format(Language.Translate('FILE_ENCODING_RESTORING'), [Tool.Done]));
    end;
end;

procedure TScreenFileEncoding.FinishTask;
var
  Finished: TFileEncodingTask;
begin
  Finished := Task;
  Task := etNone;
  if (Finished in [etConvert, etRestore]) and (Tool.Done > 0) then
    SongsChanged := true;

  case Finished of
    etCheck:
      begin
        ShowCheckResult;
        if (Tool.FoundCount > 0) then
          AskShowFiles;
      end;

    etConvert:
      begin
        SetStatus(Format(Language.Translate('FILE_ENCODING_CONVERTED'), [Tool.Done, Tool.Changed + Tool.Failed]) +
          '\n' + ShortenPath(Tool.LogFilename, MAX_PATH_LENGTH));
        if (Tool.Changed + Tool.Failed > 0) then
          ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_SEE_LOG'));
      end;

    etRestore:
      begin
        SetStatus(Format(Language.Translate('FILE_ENCODING_RESTORED'),
          [Tool.Done, Tool.Skipped, Tool.Failed + Tool.Changed]) +
          '\n' + ShortenPath(Tool.LogFilename, MAX_PATH_LENGTH));
        if (Tool.Changed + Tool.Failed > 0) then
          ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_SEE_LOG'));
      end;

    etBackup:
      begin
        SetStatus(Format(Language.Translate('FILE_ENCODING_COPIED'), [Tool.Done, Tool.Failed]) +
          '\n' + ShortenPath(Tool.LogFilename, MAX_PATH_LENGTH));
        if (Tool.Failed > 0) then
          ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_SEE_LOG'));
      end;

    etReadBackup:
      begin
        SetStatus('');
        ScreenFileEncodingList.ShowRestoreFiles;
        FadeTo(@ScreenFileEncodingList);
      end;
  end;
end;

procedure TScreenFileEncoding.CancelTask;
begin
  Tool.Cancel;
  AudioPlayback.PlaySound(SoundLib.Back);
  if (Task in [etConvert, etRestore]) and (Tool.Done > 0) then
    SongsChanged := true;
  Task := etNone;
  SetStatus(Language.Translate('FILE_ENCODING_CANCELLED'));
end;

{*
 * The scores and playlists contain the names as they are shown by the game at
 * the moment, so take them from the loaded songs.
 *}
procedure TScreenFileEncoding.ReadSongNames;
var
  I: integer;
  Song: TSong;
begin
  SongNames.Sorted := false;
  SongNames.Clear;
  SongNames.CaseSensitive := true;
  for I := 0 to Songs.SongList.Count - 1 do
  begin
    Song := TSong(Songs.SongList[I]);
    SongNames.AddObject(Song.Path.Append(Song.FileName).ToUTF8(), Song);
  end;
  SongNames.Sorted := true;
end;

procedure TScreenFileEncoding.GetSongNames(const Filename: IPath; out Artist, Title: UTF8String);
var
  Index: integer;
begin
  Artist := '';
  Title := '';
  if SongNames.Find(Filename.ToUTF8(), Index) then
  begin
    Artist := TSong(SongNames.Objects[Index]).Artist;
    Title := TSong(SongNames.Objects[Index]).Title;
  end;
end;

// additional copies, they are not needed by the restore function
function TScreenFileEncoding.CopyScores(const Dir: IPath): boolean;
var
  I: integer;
  PlaylistDir: IPath;
begin
  Result := true;
  if (DataBase <> nil) and (DataBase.Filename <> nil) and DataBase.Filename.IsFile() then
    Result := CopyOpenFile(DataBase.Filename, Dir.Append(DataBase.Filename.GetName()));

  if (PlaylistMan <> nil) and (Length(PlaylistMan.Playlists) > 0) then
  begin
    PlaylistDir := Dir.Append('playlists');
    if not PlaylistDir.CreateDirectory(true) then
      Result := false;
    for I := 0 to High(PlaylistMan.Playlists) do
      if not CopyOpenFile(PlaylistPath.Append(PlaylistMan.Playlists[I].Filename),
         PlaylistDir.Append(PlaylistMan.Playlists[I].Filename)) then
        Result := false;
  end;
end;

// also used by the restore function with the names in reverse order
procedure TScreenFileEncoding.RenameSong(var Rename: TSongRename);
begin
  if (DataBase <> nil) then
    DataBase.RenameSong(Rename.OldArtist, Rename.OldTitle, Rename.NewArtist, Rename.NewTitle, Rename.MovedScores);
  if (PlaylistMan <> nil) then
    PlaylistMan.RenameSong(Rename.OldArtist, Rename.OldTitle, Rename.NewArtist, Rename.NewTitle);
end;

procedure TScreenFileEncoding.StartConvert;
var
  Dir, LogFile: IPath;
  Name: UTF8String;
  I: integer;
begin
  Name := NewBackupName;
  if (Ini.FileEncodingBackup = 1) then
  begin
    Dir := GetBackupBase;
    if Dir.IsUnset() then
    begin
      ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_BACKUP_ERROR'));
      Exit;
    end;
    Dir := Dir.Append(Path(Name));
    LogFile := PATH_NONE;
  end
  else
  begin
    Dir := PATH_NONE;
    LogFile := LogPath.Append(Path('file_encoding_' + Name + '.txt'));
  end;

  Tool.OnRename := nil;
  if (Ini.FileEncodingScores = 1) then
  begin
    ReadSongNames;
    for I := 0 to Tool.FileCount - 1 do
      if Tool.Files[I].Selected then
        GetSongNames(Tool.Files[I].Filename, Tool.Files[I].OldArtist, Tool.Files[I].OldTitle);
    Tool.OnRename := RenameSong;
  end;

  if not Tool.StartConvert(Dir, LogFile) then
    ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_BACKUP_ERROR'))
  else if Dir.IsSet() and (Ini.FileEncodingScores = 1) and not CopyScores(Dir) then
  begin
    Tool.Cancel;
    ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_SCORES_ERROR'));
  end
  else
    Task := etConvert;
end;

procedure TScreenFileEncoding.ShowBackups;
begin
  if ScreenFileEncodingList.ShowBackups(GetBackupBase) then
    FadeTo(@ScreenFileEncodingList, SoundLib.Start)
  else
    ScreenPopupInfo.ShowPopup(Language.Translate('FILE_ENCODING_NO_BACKUPS'));
end;

procedure TScreenFileEncoding.StartBackup;
begin
  ReadSongNames;
  if Tool.StartBackup(SongPaths, GetBackupBase.Append(Path(NewBackupName + FULL_BACKUP_SUFFIX))) then
    Task := etBackup
  else
    ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_BACKUP_ERROR'));
end;

procedure TScreenFileEncoding.OpenBackup(const Dir: IPath);
begin
  if Tool.StartReadBackup(Dir) then
    Task := etReadBackup
  else
    ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_RESTORE_ERROR'));
end;

procedure TScreenFileEncoding.StartRestore;
begin
  // everything that is part of the backup is restored
  ReadSongNames;
  Tool.OnRename := RenameSong;
  if Tool.StartRestore then
    Task := etRestore
  else
    ScreenPopupError.ShowPopup(Language.Translate('FILE_ENCODING_RESTORE_ERROR'));
end;

procedure TScreenFileEncoding.RunStartupCheck;
begin
  if (StartupCheck = scDone) or (Ini.FileEncodingAtStart = 0) or (ScreenAct <> 1) or
     Assigned(Display.NextScreen) or ScreenPopupError.Visible or ScreenPopupCheck.Visible then
    Exit;

  if (StartupCheck = scWaiting) then
  begin
    StartCheck;
    StartupCheck := scRunning;
  end;

  if not RunSteps(STARTUP_STEP_TIME) then
  begin
    StartupCheck := scDone;
    if (Tool.FoundCount > 0) then
      AskShowFiles;
  end;
end;

procedure TScreenFileEncoding.Leave;
begin
  AudioPlayback.PlaySound(SoundLib.Back);
  FadeTo(@ScreenMain);
  if SongsChanged then
  begin
    SongsChanged := false;
    RequestSongReload;
  end;
end;

end.
