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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/base/UPlatformLinux.pas $
 * $Id: UPlatformLinux.pas 1939 2009-11-09 00:27:55Z s_alexander $
 *}

unit UPlatformLinux;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  Classes,
  UPlatform,
  UConfig,
  UPath;

type
  TPlatformLinux = class(TPlatform)
    private
      UseLocalDirs: boolean;

      procedure DetectLocalExecution();
      function GetHomeDir(): IPath;
    public
      procedure Init; override;
      
      function GetLogPath        : IPath; override;
      function GetGameSharedPath : IPath; override;
      function GetGameUserPath   : IPath; override;
      function GetModifiableAssetPaths: IInterfaceList; override;
      function CaptureHardwareBusy(): boolean; override;
      function GetWebsitePaths: IInterfaceList; override;
  end;

implementation

uses
  UCommandLine,
  BaseUnix,
  pwd,
  SysUtils,
  ULog;

const
  {$I paths.inc}

// first line of a text file, '' if it cannot be read
function ReadFirstLine(const FileName: string): string;
var
  F: TextFile;
begin
  Result := '';
  AssignFile(F, FileName);
  {$I-}
  Reset(F);
  {$I+}
  if (IOResult <> 0) then
    Exit;
  try
    try
      if not Eof(F) then
        ReadLn(F, Result);
    except
      Result := '';
    end;
  finally
    CloseFile(F);
  end;
end;

{**
 * The kernel lists every ALSA PCM in /proc/asound/pcm, e.g.
 *   "02-00: ALC287 Analog : ALC287 Analog : playback 1 : capture 1"
 * and the status of each capture substream in
 * /proc/asound/cardC/pcmDc/subS/status, which is "closed" when nobody has it
 * open. Readable by every user, nothing is opened.
 * Anything that cannot be read (no ALSA, no /proc, no permission, read
 * errors) counts as free, so a switch never waits because of the probe.
 *}
function TPlatformLinux.CaptureHardwareBusy(): boolean;
var
  F:     TextFile;
  Line:  string;
  Status: string;
  Card, Device, SubCount, Sub, P: integer;
begin
  Result := false;
  AssignFile(F, '/proc/asound/pcm');
  {$I-}
  Reset(F);
  {$I+}
  if (IOResult <> 0) then
    Exit;
  try
    try
      while not Eof(F) do
      begin
        ReadLn(F, Line);
        P := Pos(': capture ', Line);
        if (P = 0) or (Length(Line) < 5) then
          continue;
        Card := StrToIntDef(Copy(Line, 1, 2), -1);
        Device := StrToIntDef(Copy(Line, 4, 2), -1);
        SubCount := StrToIntDef(Trim(Copy(Line, P + Length(': capture '), MaxInt)), 0);
        if (Card < 0) or (Device < 0) then
          continue;
        for Sub := 0 to SubCount-1 do
        begin
          Status := ReadFirstLine(Format('/proc/asound/card%d/pcm%dc/sub%d/status', [Card, Device, Sub]));
          if (Status <> '') and (Status <> 'closed') then
          begin
            Result := true;
            Exit;
          end;
        end;
      end;
    except
      Result := false;
    end;
  finally
    CloseFile(F);
  end;
end;

procedure TPlatformLinux.Init;
begin
  inherited Init();
  DetectLocalExecution();
end;

{**
 * Detects whether the game was executed locally or globally.
 * - It is local if it was not installed and directly executed from
 *   within the game folder. In this case resources (themes, language-files)
 *   reside in the directory of the executable.
 * - It is global if the game was installed (e.g. to /usr/bin) and
 *   the resources are in a separate folder (e.g. /usr/share/ultrastardx)
 *   which name is stored in the INSTALL_DATADIR constant in paths.inc.
 *
 * Sets UseLocalDirs to true if the game is executed locally, false otherwise.
 *}
procedure TPlatformLinux.DetectLocalExecution();
var
  LocalDir, LanguageDir: IPath;
begin
  // we just check if the 'languages' folder exists in the
  // directory of the executable. If so -> local execution.
  LocalDir := GetExecutionDir();
  LanguageDir := LocalDir.Append('languages');
  UseLocalDirs := LanguageDir.IsDirectory and not LocalDir.IsReadonly;

  if not UseLocalDirs then begin
    try
      // try to cd to the ExecutionDir -- this makes the stacktraces work when started from PATH
      {$IFDEF FLATPAK}
      chdir('/app/lib/debug/for-freepascal');
      {$ELSE}
      chdir(LocalDir.ToNative());
      {$ENDIF}
    except
      // this log statement is too early to be logged to the Error.log file, it'll only show up in stdout
      // Log.LogWarn('Cannot chdir to '+LocalDir.ToNative()+', stacktraces might be broken', 'TPlatformLinux.DetectLocalExecution');
    end;
  end;
end;

function TPlatformLinux.GetLogPath: IPath;
begin
  if UseLocalDirs then
    Result := GetExecutionDir()
  else
    Result := GetGameUserPath().Append('logs', pdAppend);

  // create non-existing directories
  Result.CreateDirectory(true);
end;

function TPlatformLinux.GetGameSharedPath: IPath;
begin
  if UseLocalDirs then
    Result := GetExecutionDir()
  else
  begin
    Result := Path(INSTALL_DATADIR, pdAppend);
    if not Result.IsAbsolute then
      Result := GetExecutionDir.Append(Result);
  end;
end;

function TPlatformLinux.GetGameUserPath: IPath;
begin
  if UseLocalDirs then
    Result := GetExecutionDir()
  else
    Result := GetHomeDir().Append('.ultrastardx', pdAppend);
end;

{**
 * Returns the user's home directory terminated by a path delimiter
 *}
function TPlatformLinux.GetHomeDir(): IPath;
var
  PasswdEntry: PPasswd;
begin
  Result := PATH_NONE;

  // try to retrieve the info from passwd
  PasswdEntry := FpGetpwuid(FpGetuid());
  if (PasswdEntry <> nil) then
    Result := Path(PasswdEntry.pw_dir);
  // fallback if passwd does not contain the path
  if (Result.IsUnset) then
    Result := Path(GetEnvironmentVariable('HOME'));
  // add trailing path delimiter (normally '/')
  if (Result.IsSet) then
    Result := Result.AppendPathDelim();

  // GetUserDir() is another function that returns a user path.
  // It uses env-var HOME or a fallback to a temp-dir.
  //Result := GetUserDir();
end;

function TPlatformLinux.GetModifiableAssetPaths: IInterfaceList;
begin
  Result := TInterfaceList.Create;
  if UseLocalDirs then
    Result.Add(GetExecutionDir())
  else
  begin
    Result.Add(GetHomeDir().Append('.ultrastardx'));
    Result.Add(Path(INSTALL_DATADIR));
  end;
end;

function TPlatformLinux.GetWebsitePaths: IInterfaceList;
begin
  Result := TInterfaceList.Create;
  if UseLocalDirs then
    Result.Add(GetExecutionDir())
  else
    Result.Add(GetHomeDir().Append('.ultrastardx'));
end;

end.
