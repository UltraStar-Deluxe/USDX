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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/base/USong.pas $
 * $Id: USong.pas 3135 2015-09-12 00:48:54Z basisbit $
 *}

unit USong;

interface
{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UVoiceParts,
  {$IFDEF MSWINDOWS}
    Windows,
  {$ELSE}
    {$IFNDEF DARWIN}
      syscall,
    {$ENDIF}
    baseunix,
    UnixType,
  {$ENDIF}
  MD5,
  SysUtils,
  Math,
  types,
  fgl,
  Classes,
  {$IFDEF DARWIN}
    cthreads,
  {$ENDIF}
  {$IFDEF USE_PSEUDO_THREAD}
    PseudoThread,
  {$ENDIF}
  UCatCovers,
  UFilesystem,
  ULog,
  UPath,
  UPlatform,
  URenderer,
  UTextEncoding,
  UUnicodeStringHelper,
  UUnicodeUtils,
  UMusic; // for TLines

const
  DEFAULT_RESOLUTION = 4; // default beat grid resolution
  MIN_BPM = 1.0; // minimum allowed BPM to avoid divide-by-zero
type

  // Keep the deprecated slot for compatibility with persisted mode values.
  TSingMode = ( smNormal, smPartyClassic, smPartyFree, smPartyTournament, smLegacyLoopMode, smPlaylistRandom, smMedley );
  TSongMode = ( smAll, smCategory, smPlaylist);

  TMedleySource = ( msNone, msCalculated, msTag );

  TMedley = record
    Source:       TMedleySource;  //source of the information
    StartBeat:    integer;        //start beat of medley
    EndBeat:      integer;        //end beat of medley
    FadeIn_time:  real;           //FadeIn-Time in seconds
    FadeOut_time: real;           //FadeOut-Time in seconds
  end;

  TScore = record
    Name:       UTF8String;
    TrackCount: integer;
    TrackMask:  integer;
    Score:      integer;
    Date:       UTF8String;
  end;

  TAgeComparator = (acEqual, acLess, acLessOrEqual, acGreater, acGreaterOrEqual);

  TAgeCondition = record
    Comparator: TAgeComparator;
    Value: integer;
  end;

  { used to hold header tags that are not supported by this version of
    usdx (e.g. some tags from ultrastar 0.7.0) when songs are loaded in
    songeditor. They will be written the end of the song header }
  TCustomHeaderTag = record
    Tag: UTF8String;
    Content: UTF8String;
  end;

  TVersion = class
  private
    Major, Minor, Patch: integer;
  public
    constructor Create(); overload;
    constructor Create(const VersionString: string); overload;
    function MinVersion(Major, Minor, Patch: integer; Inclusive: boolean = true): boolean;
    function MaxVersion(Major, Minor, Patch: integer; Inclusive: boolean = false): boolean;
    function VersionString: string;
  end;

  TSong = class
  private
    FileLineNo  : integer;  // line, which is read last, for error reporting
    FMD5        : string;
    FMD5Cached  : boolean;
    fFolderPath: UTF8String;

    function DecodeFilename(Filename: RawByteString): IPath;
    procedure ParseNote(Track: integer; TypeP: char; StartP, DurationP, NoteP: integer; LyricS: UTF8String; Excluded: boolean = false);
    procedure NormalizeUnpitchedNoteTones;
    procedure UpdateCompletion;
    procedure NewSentence(LineNumberP: integer; Param1, Param2: integer);
    procedure FindRefrain(); // tries to find a refrain for the medley mode and preview start

    function ParseLyricStringParam(const Line: RawByteString; var LinePos: integer): RawByteString;
    function ParseLyricIntParam(const Line: RawByteString; var LinePos: integer): integer;
    function ParseLyricCharParam(const Line: RawByteString; var LinePos: integer): AnsiChar;
    function ParseLyricText(const Line: RawByteString; var LinePos: integer): RawByteString;

    function ReadTXTHeader(SongFile: TTextFileStream; ReadCustomTags: Boolean;
      DefaultEncoding: UTextEncoding.TEncoding; const AgeCountry: UTF8String): boolean;
    procedure ClearWithEncoding(DefaultEncoding: UTextEncoding.TEncoding);

    function GetFolderCategory(const aFileName: IPath): UTF8String;
    function GetFolderPath: UTF8String;
    function LoadOpenedSong(SongFile: TTextFileStream; FileNamePath: IPath; DuetChange: boolean; OutOfBoundsToFreestyle: boolean; AudioLength: real): boolean;
    function GetMD5: string;
    procedure SetMD5(const Value: string);
  public
    Tracks: array of TLines; // Per-song track storage
  public
    Path:         IPath; // kust path component of file (only set if file was found)
    Folder:       UTF8String; // for sorting by folder (only set if file was found)
    FileName:     IPath; // just name component of file (only set if file was found)

    FormatVersion: TVersion;

    // filenames
    Cover:      IPath;
    Audio:      IPath;
    Background: IPath;
    Video:      IPath;
    Karaoke:    IPath;
    Vocals:     IPath;

    // sorting methods
    Genre:      UTF8String;
    Edition:    UTF8String;
    Language:   UTF8String;
    Tags:       UTF8String;
    Year:       Integer;

    Title:      UTF8String;
    Artist:     UTF8String;

    // use in search
    TitleASCII:    UTF8String;
    ArtistASCII:   UTF8String;
    LanguageASCII: UTF8String;
    EditionASCII:  UTF8String;
    GenreASCII:    UTF8String;
    TagsASCII:     UTF8String;
    CreatorASCII:  UTF8String;

    Creator:    UTF8String;
    Age:        Integer;
    AgeRaw:     UTF8String;

    CoverTex:   TTexture;

    VideoGAP:   real;
    NotesGAP:   integer;
    Start:      real; // in seconds
    Finish:     integer; // in milliseconds
    Relative:   boolean;
    BPM:        real;
    GAP:        real; // in milliseconds
    
    Encoding:   TEncoding;
    PreviewStart: real;   // in seconds
    HasPreview: boolean;  // set if a valid PreviewStart was read
    Medley:     TMedley;  // medley params

    isDuet: boolean;
    VoiceCount: integer;
    DuetNames:  array of UTF8String; // duet singers name

    hasRap: boolean;

    CustomTags: array of TCustomHeaderTag;

    Score:      array[0..2] of array of TScore;

    // these are used when sorting is enabled
    Visible:    boolean; // false if hidden, true if visible
    Main:       boolean; // false for songs, true for category buttons
    OrderNum:   integer; // has a number of category for category buttons and songs
    OrderTyp:   integer; // type of sorting for this button (0=name)
    CatNumber:  integer; // Count of Songs in Category for Cats and Number of Song in Category for Songs
    VisibleIndex: integer;

    Base:       array[0..1] of integer;
    Rel:        array of integer;
    Mult:       integer;

    LastError:  AnsiString;
    function ReadRefreshHeader(Stream: TTextFileStream; DefaultEncoding: UTextEncoding.TEncoding;
      const AgeCountry: UTF8String): boolean;
    function    GetErrorLineNo: integer;
    property    FolderPath: UTF8String read GetFolderPath write fFolderPath;
    property    ErrorLineNo: integer read GetErrorLineNo;
    property    MD5: string read GetMD5 write SetMD5; //MD5 Hash of Current Song


    constructor Create(); overload;
    constructor Create(const aFileName : IPath); overload;
    destructor  Destroy; override;
    function    LoadSong(DuetChange: boolean): boolean;
    function    Analyse(const ReadCustomTags: Boolean = false; DuetChange: boolean = false; OutOfBoundsToFreestyle: boolean = false; AudioLength: real = 0; ForceLoadNotes: boolean = false): boolean;
    procedure   GetPreviewRange(AudioLength: real; out PreviewStartPos, PreviewEndPos: real);
    procedure   SetMedleyMode();
    procedure   Clear();
    function    MD5SongFile(SongFileR: TTextFileStream): string;
  end;

  TSongOptions = class
    public
      VideoRatioAspect:        integer;
      VideoWidth :             integer;
      VideoHeight:             integer;
      LyricPosition:           integer;
      LyricAlpha:              integer;
      LyricSingFillColor:      string;
      LyricActualFillColor:    string;
      LyricNextFillColor:      string;
      LyricSingOutlineColor:   string;
      LyricActualOutlineColor: string;
      LyricNextOutlineColor:   string;

      constructor Create(RatioAspect, Width, Height, Position, Alpha: integer;
                SingFillColor, ActualFillColor, NextFillColor, SingOutlineColor, ActualOutlineColor, NextOutlineColor: string);
  end;

function ParseAgeCondition(const Input: UTF8String; out Condition: TAgeCondition): boolean;



implementation

uses
  UAge,
  StrUtils,
  UText,
  UIni,
  UFolderFilter, UPathUtils,
  USongs,
  UNote;   //needed for Player

const
  DEFAULT_FADE_IN_TIME = 8;   // for medley fade-in
  DEFAULT_FADE_OUT_TIME = 2;  // for medley fade-out

constructor TSongOptions.Create(RatioAspect, Width, Height, Position, Alpha: integer;
                SingFillColor, ActualFillColor, NextFillColor, SingOutlineColor, ActualOutlineColor, NextOutlineColor: string);
begin
  inherited Create();

  VideoRatioAspect := RatioAspect;
  VideoWidth := Width;
  VideoHeight := Height;
  LyricPosition := Position;
  LyricAlpha := Alpha;
  LyricSingFillColor := SingFillColor;
  LyricActualFillColor := ActualFillColor;
  LyricNextFillColor := NextFillColor;
  LyricSingOutlineColor := SingOutlineColor;
  LyricActualOutlineColor := ActualOutlineColor;
  LyricNextOutlineColor := NextOutlineColor;

end;

constructor TVersion.Create();
begin
  inherited;

  Self.Major := 0;
  Self.Minor := 3;
  Self.Patch := 0;
end;

constructor TVersion.Create(const VersionString: string);
var
  SepPos: integer;
  SubVersion: string;
begin
  inherited Create();

  SepPos := Pos('.', VersionString);
  // If Version does not contain periods it is invalid
  if (SepPos = 0) then
    raise Exception.Create('Invalid VERSION "' + VersionString +'"');
  // Read the major version as section in front of (first) period
  try
    Self.Major := StrToInt(Trim(Copy(VersionString, 1, SepPos - 1)));
  except
    on E : EConvertError do
      raise Exception.Create('Invalid VERSION Header "' + VersionString + '"');
  end;
  // The minor and patch version number "x.x" is the SubVersion
  SubVersion := Trim(Copy(VersionString, SepPos + 1, Length(VersionString) - SepPos));
  SepPos := Pos('.', SubVersion);
  // The Version must contain a second period or otherwise it is invalid
  if (SepPos = 0) then
  begin
    raise Exception.Create('Invalid VERSION "' + VersionString +'"');
  end;
  // Read the minor version as section in between first and second period
  // and the patch version as section after the second period
  try
    Self.Minor := StrToInt(Trim(Copy(SubVersion, 1, SepPos - 1)));
    Self.Patch := StrToInt(Trim(Copy(SubVersion, SepPos + 1, Length(VersionString) - SepPos)));
  except
    on E : EConvertError do
      raise Exception.Create('Invalid VERSION "' + VersionString +'"');
  end;
end;

function TVersion.MinVersion(Major, Minor, Patch: integer; Inclusive: boolean = true): boolean;
begin
  if (Self.Major > Major) then
    Result := true
  else if (Self.Major = Major) then
  begin
    if (Self.Minor > Minor) then
      Result := true
    else if (Self.Minor = Minor) then
    begin
      if (Self.Patch > Patch) then
        Result := true
      else if (Inclusive and (Self.Patch = Patch)) then
        Result := true
      else
        Result := false;
    end
    else
      Result := false;
  end
  else
    Result := false;
end;

function TVersion.MaxVersion(Major, Minor, Patch: integer; Inclusive: boolean = false): boolean;
begin
  if (Self.Major < Major) then
    Result := true
  else if (Self.Major = Major) then
  begin
    if (Self.Minor < Minor) then
      Result := true
    else if (Self.Minor = Minor) then
    begin
      if (Self.Patch < Patch) then
        Result := true
      else if (Inclusive and (Self.Patch = Patch)) then
        Result := true
      else
        Result := false;
    end
    else
      Result := false;
  end
  else
    Result := false;
end;

function TVersion.VersionString: string;
begin
  Result := IntToStr(Self.Major) + '.' + IntToStr(Self.Minor) + '.' + IntToStr(Self.Patch);
end;

constructor TSong.Create();
begin
  inherited;

  FMD5 := '';
  FMD5Cached := false;

  // to-do : special create for category "songs"
  //dirty fix to fix folders=on
  Self.Path     := PATH_NONE();
  Self.FileName := PATH_NONE();
  Self.Cover    := PATH_NONE();
  Self.Audio    := PATH_NONE();
  Self.Karaoke  := PATH_NONE();
  Self.Vocals   := PATH_NONE();
  Self.Background:= PATH_NONE();
  Self.Video    := PATH_NONE();

  // create default version
  Self.FormatVersion := TVersion.Create();
end;

// This may be changed, when we rewrite song select code.
// it is some kind of dirty, but imho the best possible
// solution as we do atm not support nested categorys.
// it works like the folder sorting in 1.0.1a
// folder is set to the first folder under the songdir
// so songs ~/.ultrastardx/songs/punk is in the same
// category as songs in shared/ultrastardx/songs are.
// note: folder is just the name of a category it has
//       nothing to do with the path used for file loading
function TSong.GetFolderPath: UTF8String;
var I: integer; Root: IPath;
begin
  if Main or (fFolderPath <> '') then Exit(fFolderPath);
  Result := '/';
  for I := 0 to SongPaths.Count - 1 do
  begin
    Root := (SongPaths[I] as IPath).GetAbsolutePath.AppendPathDelim;
    if Path.GetAbsolutePath.Equals(Root.RemovePathDelim) or
       Path.GetAbsolutePath.IsChildOf(Root, false) then
    begin
      Result := NormalizeFolderPath(Path.GetAbsolutePath.GetRelativePath(Root).ToUTF8);
      Break;
    end;
  end;
  fFolderPath := Result;
end;

function TSong.GetFolderCategory(const aFileName: IPath): UTF8String;
var
  I: Integer;
  CurSongPath: IPath;
  CurSongPathRel: IPath;
begin
  Result := 'Unknown'; //default folder category, if we can't locate the song dir

  for I := 0 to SongPaths.Count-1 do
  begin
    CurSongPath := SongPaths[I] as IPath;
    if (aFileName.IsChildOf(CurSongPath, false)) then
    begin
      if (aFileName.IsChildOf(CurSongPath, true)) then
      begin
        // songs are in the "root" of the songdir => use songdir for the categorys name
        Result := CurSongPath.RemovePathDelim.ToUTF8;
      end
      else
      begin
        // use the first subdirectory below CurSongPath as the category name
        CurSongPathRel := aFileName.GetRelativePath(CurSongPath.AppendPathDelim);
        Result := CurSongPathRel.SplitDirs[0].RemovePathDelim.ToUTF8;
      end;
      Exit;
    end;
  end;
end;

constructor TSong.Create(const aFileName: IPath);
begin
  inherited Create();

  FMD5 := '';
  FMD5Cached := false;

  Mult    := 1;

  LastError := '';

  Self.Path     := aFileName.GetPath;
  Self.FileName := aFileName.GetName;
  Self.Folder   := GetFolderCategory(aFileName);
  Self.FolderPath := GetFolderPath;
  Self.FormatVersion := TVersion.Create();

  (*
  if (aFileName.IsFile) then
  begin
    if ReadTXTHeader(aFileName) then
    begin
      LoadSong();
    end
    else
    begin
      Log.LogSongError('Error Loading SongHeader, abort Song Loading');
      Exit;
    end;
  end;
  *)
end;

destructor TSong.Destroy;
begin
  FreeAndNil(Self.FormatVersion);
  CoverTex.Free;
  inherited;
end;

function TSong.DecodeFilename(Filename: RawByteString): IPath;
begin
  Result := UPath.Path(DecodeStringUTF8(Filename, Encoding));
end;

type
  EUSDXParseException = class(Exception);

{**
 * Parses the Line string starting from LinePos for a parameter.
 * Leading whitespace is trimmed, same applies to the first trailing whitespace.
 * After the call LinePos will point to the position after the first trailing
 * whitespace.
 *
 * Raises an EUSDXParseException if no string was found.
 *
 * Example:
 *   ParseLyricParam(Line:'Param0  Param1 Param2', LinePos:8, ...)
 *   -> Param:'Param1', LinePos:16 (= start of 'Param2')
 *}
function TSong.ParseLyricStringParam(const Line: RawByteString; var LinePos: integer): RawByteString;
var
  Start: integer;
  OldLinePos: integer;
const
  Whitespace = [#9, ' '];
begin
  OldLinePos := LinePos;

  Start := 0;
  while (LinePos <= Length(Line)) do
  begin
    if (Line[LinePos] in Whitespace) then
    begin
      // check for end of param
      if (Start > 0) then
        Break;
    end
    // check for beginning of param
    else if (Start = 0) then
    begin
      Start := LinePos;
    end;
    Inc(LinePos);
  end;

  // check if param was found
  if (Start = 0) then
  begin
    LinePos := OldLinePos;
    raise EUSDXParseException.Create('String expected');
  end
  else
  begin
    // copy param without trailing whitespace
    Result := Copy(Line, Start, LinePos-Start);
    // skip first trailing whitespace (if not at EOL)
    if (LinePos <= Length(Line)) then
      Inc(LinePos);
  end;
end;

function TSong.ParseLyricIntParam(const Line: RawByteString; var LinePos: integer): integer;
var
  Str: RawByteString;
  OldLinePos: integer;
begin
  OldLinePos := LinePos;
  Str := ParseLyricStringParam(Line, LinePos);

  if not TryStrToInt(Str, Result) then
  begin // on convert error
    Result := 0;
    LinePos := OldLinePos;
    raise EUSDXParseException.Create('Integer expected');
  end;
end;

function TSong.ParseLyricCharParam(const Line: RawByteString; var LinePos: integer): AnsiChar;
var
  Str: RawByteString;
  OldLinePos: integer;
begin
  OldLinePos := LinePos;
  Str := ParseLyricStringParam(Line, LinePos);

  if (Length(Str) < 1) then
  begin
    LinePos := OldLinePos;
    raise EUSDXParseException.Create('Character expected');
  end
  else if (Length(Str) > 1) and (Str[1] <> 'P') then
  begin
    Log.LogSongError(Format('"%s" in line %d: %s',
        [Path.Append(FileName).ToNative, FileLineNo, 'character expected but found "' + Str + '"']),
        'TSong.ParseLyricCharParam');
  end;

  LinePos := OldLinePos + 1;
  Result := Str[1];
end;

{**
 * Returns the rest of the line from LinePos as lyric text.
 * Leading and trailing whitespace is not trimmed.
 *}
function TSong.ParseLyricText(const Line: RawByteString; var LinePos: integer): RawByteString;
begin
  if (LinePos > Length(Line)) then
    Result := ''
  else
  begin
    Result := Copy(Line, LinePos, Length(Line)-LinePos+1);
    LinePos := Length(Line)+1;
  end;
end;

//Load TXT Song
function TSong.LoadSong(DuetChange: boolean): boolean;
var
  SongFile:     TTextFileStream;
  FileNamePath: IPath;
begin
  FileNamePath := Path.Append(FileName);
  try
    // Open song file for reading.....
    SongFile := TMemTextFileStream.Create(FileNamePath, fmOpenRead);
  except
    LastError := 'ERROR_CORRUPT_SONG_FILE_NOT_FOUND';
    Log.LogSongError('File not found: "' + FileNamePath.ToNative + '"', 'TSong.LoadSong()');
    Exit;
  end;

  CurrentSong := self;
  Result := LoadOpenedSong(SongFile, FileNamePath, DuetChange, false, 0);
  SongFile.Free;
end;

function TSong.LoadOpenedSong(SongFile: TTextFileStream; FileNamePath: IPath; DuetChange: boolean; OutOfBoundsToFreestyle: boolean; AudioLength: real): boolean;
var
  CurLine:      RawByteString;
  LinePos:      integer;
  TrackIndex:   integer;
  CurrentTrack: integer; // P1: 0, P2: 1

  Param0:       AnsiChar;
  Param1:       integer;
  Param2:       integer;
  Param3:       integer;
  ParamLyric:   UTF8String;

  NotesFound:   boolean;
  NoteStart, NoteEnd: real;
  NoteExcluded: boolean;

  procedure RemoveEmptyLinesFromTrack(const TrackIdx: integer);
  var
    LinePos, WritePos: integer;
  begin
    WritePos := 0;
    for LinePos := 0 to High(Tracks[TrackIdx].Lines) do
    begin
      if Tracks[TrackIdx].Lines[LinePos].HighNote >= 0 then
      begin
        if WritePos <> LinePos then
          Tracks[TrackIdx].Lines[WritePos] := Tracks[TrackIdx].Lines[LinePos];
        Inc(WritePos);
      end;
    end;

    SetLength(Tracks[TrackIdx].Lines, WritePos);
    Tracks[TrackIdx].Number := WritePos;
    Tracks[TrackIdx].High := WritePos - 1;

    if (Tracks[TrackIdx].High >= 0) and (Tracks[TrackIdx].CurrentLine > Tracks[TrackIdx].High) then
      Tracks[TrackIdx].CurrentLine := Tracks[TrackIdx].High;
  end;
begin
  Result := false;
  LastError := '';
  CurrentTrack := 0;

  Mult              := 1; // accuracy of measurement of note
  SetLength(Rel, VoiceCount);
  for TrackIndex := 0 to High(Rel) do Rel[TrackIndex] := 0;

  try
    SongFile.Position := 0;

      //Search for Note Beginning
      FileLineNo := 0;
      NotesFound := false;
      while (SongFile.ReadLine(CurLine)) do
      begin
        Inc(FileLineNo);
        if (Length(CurLine) > 0) and (CurLine[1] in [':', 'F', '*', 'R', 'G', 'P']) then
        begin
          NotesFound := true;
          Break;
        end;
      end;

      if (not NotesFound) then
      begin //Song File Corrupted - No Notes
        Log.LogSongError('Could not load txt File, no notes found: ' + FileNamePath.ToNative);
        LastError := 'ERROR_CORRUPT_SONG_NO_NOTES';
        Exit;
      end;

      SetLength(Tracks, 0);
      if (CurLine[1] = 'P') then
      begin
        Self.isDuet := true;
        SetLength(Tracks, VoiceCount);
        CurrentTrack := -1;
      end
      else
        SetLength(Tracks, 1);

      for TrackIndex := 0 to High(Tracks) do
      begin
        Tracks[TrackIndex].High := 0;
        Tracks[TrackIndex].Number := 1;
        Tracks[TrackIndex].CurrentLine := 0;
        Tracks[TrackIndex].NotesGAP   := self.NotesGAP;
        Tracks[TrackIndex].ScoreValue := 0;
        Tracks[TrackIndex].HighestScoredBeat := 0;

        //Add first line and set some standard values to fields
        //see procedure NewSentence for further explantation
        //concerning most of these values
        SetLength(Tracks[TrackIndex].Lines, 1);

        Tracks[TrackIndex].Lines[0].HighNote := -1;
        Tracks[TrackIndex].Lines[0].LastLine := false;
        Tracks[TrackIndex].Lines[0].BaseNote := High(Integer);
        Tracks[TrackIndex].Lines[0].ScoreValue := 0;
      end;

      while true do
      begin
        LinePos := 1;

        Param0 := ParseLyricCharParam(CurLine, LinePos);

        if (Param0 = 'P') then
        begin
          if (not Self.isDuet) then
          begin
            Log.LogSongError(
              'Invalid track marker in solo song: "' + CurLine + '" in file "' + FileNamePath.ToNative +
              '" at line ' + IntToStr(FileLineNo) + '. Track markers (P1/P2) are only allowed if the first note-section line after headers is a P-line.',
              'TSong.LoadSong'
            );
            Result := false;
            Exit;
          end;

          if not TryParseVoiceMarker(Trim(CurLine), Param1) or
            (Param1 > VoiceCount) then
          begin
            LastError := 'ERROR_CORRUPT_SONG_VOICE';
            Exit;
          end;
          CurrentTrack := Param1 - 1;

        end;

        if (Param0 = 'E') then
        begin
          Break
        end
        else if (Param0 in [':', '*', 'F', 'R', 'G']) then
        begin
          // sets the rap icon if the song has rap notes
          if(Param0 in ['R', 'G']) then
          begin
            Self.hasRap := true;
          end;
          // read notes
          Param1 := ParseLyricIntParam(CurLine, LinePos);
          Param2 := ParseLyricIntParam(CurLine, LinePos);
          Param3 := ParseLyricIntParam(CurLine, LinePos);
          ParamLyric := ParseLyricText(CurLine, LinePos);

          //Check for ZeroNote
          if Param2 = 0 then
          begin
            Log.LogSongError(Format('"%s" in line %d: %s',
              [FileNamePath.ToNative, FileLineNo,
              'found note with length zero -> converted to FreeStyle']),
              'TSong.LoadSong');
            //Log.LogSongError('Found zero-length note at "'+Param0+' '+IntToStr(Param1)+' '+IntToStr(Param2)+' '+IntToStr(Param3)+ParamLyric+'" -> Note ignored!')
            Param0 := 'F';
          end;

          NoteStart := GetTimeFromBeat((Param1 + Rel[CurrentTrack]) * Mult, Self);
          NoteEnd := GetTimeFromBeat((Param1 + Rel[CurrentTrack] + Param2) * Mult, Self);
          NoteExcluded := OutOfBoundsToFreestyle and
            (((Self.Start > 0) and (NoteStart < Self.Start)) or
             ((AudioLength > 0) and (NoteEnd >= AudioLength)));
          if NoteExcluded then
          begin
            // convert to freestyle note
            Param0 := 'F';
            Log.LogSongError(
              Format('Note at "%s %d %d %d %s" is before audio start (%.2f < %.2f) or after audio end (%.2f >= %.2f) -> converted to freestyle note',
              [Param0, Param1, Param2, Param3, ParamLyric, NoteStart, Self.Start, NoteEnd, AudioLength]),
              'TSong.LoadSong'
            );
          end;

          // add notes
          if (Tracks[CurrentTrack].High < 0) or (Tracks[CurrentTrack].High > 5000) then
          begin
            Log.LogSongError('Found faulty song. Did you forget a P1 or P2 tag? "'+Param0+' '+IntToStr(Param1)+
            ' '+IntToStr(Param2)+' '+IntToStr(Param3)+ParamLyric+'" -> '+
            FileNamePath.ToNative+' Line:'+IntToStr(FileLineNo));
            Break;
          end;
          ParseNote(CurrentTrack, Param0, (Param1+Rel[CurrentTrack]) * Mult, Param2 * Mult, Param3, ParamLyric,
            NoteExcluded);
        end // if

        else
        if Param0 = '-' then
        begin
          // reads sentence
          Param1 := ParseLyricIntParam(CurLine, LinePos);
          if self.Relative then
            Param2 := ParseLyricIntParam(CurLine, LinePos); // read one more data for relative system
          NewSentence(CurrentTrack, (Param1 + Rel[CurrentTrack]) * Mult, Param2);
        end // if
        else if Param0 = 'B' then
        begin
          Log.LogWarn(Format('Ignoring variable BPM line in "%s" (line %d)',
            [FileNamePath.ToNative, FileLineNo]), 'TSong.LoadSong');
        end;

        // Read next line in File
        if (not SongFile.ReadLine(CurLine)) then
          Break;

        Inc(FileLineNo);
      end; // while
  except
    on E: Exception do
    begin
      Log.LogSongError(Format('Error loading file: "%s" in line %d,%d: %s',
                  [FileNamePath.ToNative, FileLineNo, LinePos, E.Message]));
      Exit;
    end;
  end;

  for TrackIndex := 0 to High(Tracks) do
  begin
    if (Length(Tracks[TrackIndex].Lines) < 1) then
    begin
      LastError := 'ERROR_CORRUPT_SONG_NO_BREAKS';
      Log.LogSongError('Error loading file: Can''t find any linebreaks in "' + FileNamePath.ToNative + '"');
      exit;
    end;

    RemoveEmptyLinesFromTrack(TrackIndex);

    if (Length(Tracks[TrackIndex].Lines) < 1) then
    begin
      LastError := 'ERROR_CORRUPT_SONG_NO_NOTES';
      Log.LogSongError('Error loading file: No notes found after removing empty sentences in "' + FileNamePath.ToNative + '"');
      exit;
    end;
  end;

  NormalizeUnpitchedNoteTones;

  UpdateCompletion;

  Result := true;
end;

{**
 * "International" StrToFloat variant. Uses either ',' or '.' as decimal
 * separator.
 *}
function StrToFloatI18n(const Value: string): extended;
var
  TempValue : string;
begin
  TempValue := Value;
  if (Pos(',', TempValue) <> 0) then
    TempValue[Pos(',', TempValue)] := '.';
  Result := StrToFloatDef(TempValue, 0);
end;

function ParseAgeCondition(const Input: UTF8String; out Condition: TAgeCondition): boolean;
var
  Normalized: UTF8String;
  OperatorPart: UTF8String;
  ValuePart: UTF8String;
  Value: integer;
begin
  Result := false;

  Normalized := Trim(Input);
  if Normalized = '' then
    Exit;

  OperatorPart := '';
  if (Length(Normalized) > 0) and (Normalized[1] in ['<', '>']) then
  begin
    OperatorPart := Normalized[1];
    Delete(Normalized, 1, 1);
    if (Length(Normalized) > 0) and (Normalized[1] = '=') then
    begin
      OperatorPart := OperatorPart + '=';
      Delete(Normalized, 1, 1);
    end;
  end;

  if OperatorPart = '' then
    OperatorPart := '=';

  ValuePart := Trim(Normalized);
  if (ValuePart = '') or (not TryStrToInt(string(ValuePart), Value)) then
    Exit;

  if Value < 0 then
    Exit;

  if OperatorPart = '=' then
    Condition.Comparator := acEqual
  else if OperatorPart = '<' then
    Condition.Comparator := acLess
  else if OperatorPart = '<=' then
    Condition.Comparator := acLessOrEqual
  else if OperatorPart = '>' then
    Condition.Comparator := acGreater
  else if OperatorPart = '>=' then
    Condition.Comparator := acGreaterOrEqual
  else
    Exit;

  Condition.Value := Value;
  Result := true;
end;

function TSong.ReadTXTHeader(SongFile: TTextFileStream; ReadCustomTags: Boolean;
  DefaultEncoding: UTextEncoding.TEncoding; const AgeCountry: UTF8String): boolean;
var
  Line, Identifier: string;
  Value: string;
  SepPos: integer; // separator position
  Done: byte;      // bit-vector of mandatory fields
  MedleyFlags: byte; //bit-vector for medley/preview tags
  EncFile: IPath; // encoded filename
  FullFileName: string;
  I: integer;
  TagMap: TFPGMap<string, string>;

  { this is just the native TagMap.TryGetData, but causes less compiler notes about (not) inlining }
  function TagMapTryGetData(const Key: string; out Data: string): boolean;
  begin
    Result := TagMap.TryGetData(Key, Data);
  end;

  function GetFirstNonWhitespaceChar(const S: string): AnsiChar;
  var
    P: integer;
  begin
    Result := #0;
    for P := 1 to Length(S) do
    begin
      if not (S[P] in [#9, ' ']) then
      begin
        Result := UpCase(S[P]);
        Exit;
      end;
    end;
  end;

  { adds a custom header tag to the song
    if there is no ':' in the read line, Tag should be empty
    and the whole line should be in Content }
  procedure AddCustomTag(const Tag, Content: String);
    var Len: Integer;
  begin
    if ReadCustomTags then
    begin
      Len := Length(CustomTags);
      SetLength(CustomTags, Len + 1);
      CustomTags[Len].Tag := DecodeStringUTF8(Tag, Encoding);
      CustomTags[Len].Content := DecodeStringUTF8(Content, Encoding);
    end;
  end;

  { Removes all entries for a given header-tag from the TagMap
    If TagMap contains multiple entries for the given tag,
    a informative message about the duplicate tags is logged }
  procedure RemoveTagsFromTagMap(const tag: string; logDuplicateMsg: boolean = true);
  var
    count: Integer;
  begin
    count := 0;
    while TagMap.IndexOf(tag) <> -1 do
    begin
      TagMap.Remove(tag);
      count := count + 1;
    end;
    if logDuplicateMsg and (count > 1) then
    begin
      Log.LogSongError('Duplicate Tag "'+ tag +'" found in file ' + FullFileName + '. Only the last value will be used.',
                  'TSong.ReadTXTHeader.RemoveTagsFromTagMap');
    end;
  end;

  {**
   * Updates the Audio file of the song to a file with given filename.
   * Updates the Done flags to identify that the audio resource is set.
   * If no file with the given name exists, an error is logged.
   *}
  procedure CheckAndSetAudioFile(const filename: string);
  var
    filePath: IPath;
  begin
    filePath := DecodeFilename(filename);
    if (Self.Path.Append(filePath).IsFile) then
    begin
      self.Audio := filePath;
      //Add Audio Flag to Done
      Done := Done or 4;
    end
    else
    begin
      Log.LogSongError('Can''t find audio file in song: ' + DecodeStringUTF8(FullFileName, Encoding));
    end;
  end;

  {**
   * Reads all instances of a specified header and
   * sets the variables for song filtering accordingly.
   *}
  procedure ParseMultivaluedFilterHeaders(const header: string; var field, asciiField: UTF8String);
  var
    value: string;
    tempUtf8String: UTF8String;
  begin
    if (TagMapTryGetData(header, value)) then
    begin
      TagMap.Remove(header);
      DecodeStringUTF8(value, field, Encoding);
      while TagMapTryGetData(header, value) do
      begin
        TagMap.Remove(header);
        DecodeStringUTF8(value, tempUtf8String, Encoding);
        field := tempUtf8String + ',' + field;
      end;
      asciiField := LowerCase(TransliterateToASCII(field));
    end;
  end;

begin
  Result := true;
  Done   := 0;
  MedleyFlags := 0;
  self.BPM := 0;

  //SetLength(tmpEdition, 0);

  FullFileName := Path.Append(Filename).ToWide;

  //Read first Line
  SongFile.ReadLine(Line);
  if (Length(Line) <= 0) then
  begin
    Log.LogSongError('File starts with empty line: ' + FullFileName,
                 'TSong.ReadTXTHeader');
    Result := false;
    Exit;
  end;

  // check if file begins with a UTF-8 BOM, if so set encoding to UTF-8
  if (CheckReplaceUTF8BOM(Line)) then
    Encoding := encUTF8
  else
    Encoding := encAuto;

  TagMap := TFPGMap<string, string>.Create;
  try //Try - Finally to make sure TagMap is freed in the end
    TagMap.OnKeyCompare := CompareStr;
    TagMap.Sorted := TRUE;
    TagMap.Duplicates := TDuplicates.dupAccept;

    //Read Lines while Line starts with # or its empty
    //Store all read tags into the TagMap for later use
    //Log.LogSongError(Line,'TSong.ReadTXTHeader');
    while (Length(Line) > 0) and (Line[1] = '#') do
    begin
      //Increase Line Number
      Inc (FileLineNo);
      SepPos := Pos(':', Line);

      //Line has no Seperator, ignore non header field
      if (SepPos = 0) then
      begin
        AddCustomTag('', Copy(Line, 2, Length(Line) - 1));
        // read next line
        if (not SongFile.ReadLine(Line)) then
        begin
          Result := false;
          Log.LogSongError('File incomplete or not Ultrastar txt (A): ' + FullFileName);
          Break;
        end;
        Continue;
      end;

      //Read Identifier and Value
      Identifier  := UpperCase(Trim(Copy(Line, 2, SepPos - 2))); //Uppercase is for Case Insensitive Checks
      Value       := Trim(Copy(Line, SepPos + 1, Length(Line) - SepPos));

      //Check the Identifier (If Value is given)
      if (Length(Value) = 0) then
      begin
        Log.LogSongError('Empty field "'+Identifier+'" in file ' + FullFileName,
                     'TSong.ReadTXTHeader');
        AddCustomTag(Identifier, '');
      end
      else
      begin
        TagMap.Add(Identifier, Value);
      end; // End check for non-empty Value

      // read next line
      if not SongFile.ReadLine(Line) then
      begin
        Result := false;
        Log.LogSongError('File incomplete or not Ultrastar txt (A): ' + FullFileName);
        Break;
      end;
    end; // while

    // Match the note loader: a blank separator before P1 is not a solo song.
    while Trim(Line) = '' do
    begin
      if not SongFile.ReadLine(Line) then Break;
      Inc(FileLineNo);
    end;

    // Lightweight duet detection for song list: if the first non-header
    // note-section line starts with a P-track marker, this is a duet.
    VoiceCount := 1;
    if GetFirstNonWhitespaceChar(Line) = 'P' then
    begin
      Self.isDuet := true;
      VoiceCount := 2;
      repeat
        if (GetFirstNonWhitespaceChar(Line) = 'P') then
        begin
          if not TryParseVoiceMarker(Trim(Line), I) then
          begin
            LastError := 'ERROR_CORRUPT_SONG_VOICE';
            Result := false;
            Exit;
          end;
          if I > SupportedSongVoices then
          begin
            LastError := 'ERROR_SONG_VOICE_LIMIT';
            Result := false;
            Exit;
          end;
          VoiceCount := Max(VoiceCount, I);
        end;
      until not SongFile.ReadLine(Line);
    end;
    SetLength(DuetNames, Max(2, VoiceCount));
    for I := 0 to High(DuetNames) do DuetNames[I] := 'P' + IntToStr(I + 1);

    //Read the songs attributes stored in the TagMap

    //First: Read the format version
    if (TagMapTryGetData('VERSION', Value)) then
    begin
      RemoveTagsFromTagMap('VERSION');
      try
	    FreeAndNil(self.FormatVersion); // free default version before assigning version from file
        self.FormatVersion := TVersion.Create(Value);
      except
        on E: Exception do
        begin
          Result := false;
          Log.LogSongError(E.Message + ' in Song File: ' + FullFileName);
          Exit;
        end
      end;
      if not self.FormatVersion.MaxVersion(2,0,0,false) then
      begin
        Result := false;
        Log.LogSongError('Unsupported format version ' + self.FormatVersion.VersionString + '; Maximum supported version is 1.X.X: ' + FullFileName);
        Exit;
      end;
    end;

    // For Version >=1.0.0 Encoding is always UTF-8
    // For Version <1.0.0 read Encoding from ENCODING header
    if Self.FormatVersion.MinVersion(1,0,0,true) then
    begin
      self.Encoding := encUTF8;
      if TagMap.IndexOf('ENCODING') > -1 then
      begin
        Log.LogSongError('Ignoring ENCODING header in file "' + FullFileName + '" (deprecated in Format 1.0.0)', 'TSong.ReadTXTHeader');
        RemoveTagsFromTagMap('ENCODING', false);
      end;
    end
    else
    begin
      if TagMapTryGetData('ENCODING', Value) then
      begin
        RemoveTagsFromTagMap('ENCODING');
        self.Encoding := ParseEncoding(Value, DefaultEncoding);
      end;
    end;

    //-----------
    //Required Attributes
    //-----------

    if (TagMapTryGetData('TITLE', Value)) then
    begin
      RemoveTagsFromTagMap('TITLE');
      self.Title := DecodeStringUTF8(Value, Encoding);
      self.TitleASCII := LowerCase(TransliterateToASCII(self.Title));
      //Add Title Flag to Done
      Done := Done or 1;
    end;

    if (TagMapTryGetData('ARTIST', Value)) then
    begin
      RemoveTagsFromTagMap('ARTIST');
      self.Artist := DecodeStringUTF8(Value, Encoding);
      self.ArtistASCII := LowerCase(TransliterateToASCII(self.Artist));
      //Add Artist Flag to Done
      Done := Done or 2;
    end;

    // Audio File
    // The optional AUDIO header was introduced in format 1.0.0 and takes precendence over MP3 if it exists
    // For older format versions the audio file is found in the MP3 header
    if self.FormatVersion.MinVersion(1,0,0) then
    begin
      if TagMapTryGetData('AUDIO', Value) then
      begin
        RemoveTagsFromTagMap('AUDIO');
        CheckAndSetAudioFile(Value);
        // If AUDIO is present MP3 should be ignored
        if TagMapTryGetData('MP3', Value) then
        begin
          // If MP3 has a different value than AUDIO add an info message to logs
          if not self.Audio.Equals(Value) then
          begin
             Log.LogSongError('The AUDIO header overwrites the MP3 header in file ' + FullFileName, 'TSong.ReadTXTHeader');
          end;
          RemoveTagsFromTagMap('MP3', false);
        end;
      end;
    end;

    if TagMapTryGetData('MP3', Value) then
    begin
      RemoveTagsFromTagMap('MP3');
      CheckAndSetAudioFile(Value);
    end;

    //Beats per Minute
    if (TagMapTryGetData('BPM', Value)) then
    begin
      RemoveTagsFromTagMap('BPM');
      self.BPM := 0;
      StringReplace(Value, ',', '.', [rfReplaceAll]);
      self.BPM := StrToFloatI18n(Value) * Mult * 4;

      if self.BPM < MIN_BPM then
      begin
        Log.LogError('Invalid BPM value "' + Value + '" in ' + FullFileName + '"',
          'TSong.ReadTXTHeader');
        self.BPM := 0;
      end
      else
      begin
        //Add BPM Flag to Done
        Done := Done or 8;
      end;
    end;

    //---------
    //Additional Header Information
    //---------

    // Gap
    if (TagMapTryGetData('GAP', Value)) then
    begin
      RemoveTagsFromTagMap('GAP');
      self.GAP := StrToFloatI18n(Value);
    end;

    //Cover Picture
    if (TagMapTryGetData('COVER', Value)) then
    begin
      RemoveTagsFromTagMap('COVER');
      self.Cover := DecodeFilename(Value);
    end;

    //Background Picture
    if (TagMapTryGetData('BACKGROUND', Value)) then
    begin
      RemoveTagsFromTagMap('BACKGROUND');
      self.Background := DecodeFilename(Value);
    end;

    // Video File
    if (TagMapTryGetData('VIDEO', Value)) then
    begin
      RemoveTagsFromTagMap('VIDEO');
      EncFile := DecodeFilename(Value);
      if (self.Path.Append(EncFile).IsFile) then
        self.Video := EncFile
      else
        Log.LogSongError('Can''t find video file in song: ' + FullFileName);
    end;

    // Instrumental Audio
    if (TagMapTryGetData('INSTRUMENTAL', Value)) then
    begin
      RemoveTagsFromTagMap('INSTRUMENTAL');
      EncFile := DecodeFilename(Value);
      if (self.Path.Append(EncFile).IsFile) then
        self.Karaoke := EncFile;
    end;

    // Editor-only direct vocals preview source
    if (TagMapTryGetData('VOCALS', Value)) then
    begin
      RemoveTagsFromTagMap('VOCALS');
      EncFile := DecodeFilename(Value);
      if (self.Path.Append(EncFile).IsFile) then
        self.Vocals := EncFile;
    end;

    // Video Gap
    if (TagMapTryGetData('VIDEOGAP', Value)) then
    begin
      RemoveTagsFromTagMap('VIDEOGAP');
      self.VideoGAP := StrToFloatI18n( Value )
    end;

    //Genre Sorting
    ParseMultivaluedFilterHeaders('GENRE', self.Genre, self.GenreASCII);

    //Edition Sorting
    ParseMultivaluedFilterHeaders('EDITION', self.Edition, self.EditionASCII);

    //Creator Tag
    ParseMultivaluedFilterHeaders('CREATOR', self.Creator, self.CreatorASCII);

    //Language Sorting
    ParseMultivaluedFilterHeaders('LANGUAGE', self.Language, self.LanguageASCII);

    //Age metadata
    AgeRaw := '';
    if TagMap.TryGetData('AGE', Value) then
    begin
      AgeRaw := Value;
      RemoveTagsFromTagMap('AGE');
    end;
    Age := AgeForRegion(AgeRaw, AgeCountry);

    //Tags Sorting
    if FormatVersion.MinVersion(1,0,0) then
    begin
      ParseMultivaluedFilterHeaders('TAGS', self.Tags, self.TagsASCII);
    end;

    //Year Sorting
    if (TagMapTryGetData('YEAR', Value)) then
    begin
      RemoveTagsFromTagMap('YEAR');
      TryStrtoInt(Value, self.Year)
    end;

    // Song Start
    if (TagMapTryGetData('START', Value)) then
    begin
      RemoveTagsFromTagMap('START');
      self.Start := StrToFloatI18n( Value )
    end;

    // Song Ending
    if (TagMapTryGetData('END', Value)) then
    begin
      RemoveTagsFromTagMap('END');
      TryStrtoInt(Value, self.Finish)
    end;

    // Resolution (deprecated and unused)
    if TagMap.IndexOf('RESOLUTION') > -1 then
    begin
      Log.LogSongError('Ignoring RESOLUTION header in file "' + FullFileName + '" (unsupported)', 'TSong.ReadTXTHeader');
      RemoveTagsFromTagMap('RESOLUTION', false);
    end;

    // Notes Gap
    if (TagMapTryGetData('NOTESGAP', Value)) then
    begin
      if FormatVersion.MaxVersion(1,0,0,false) then
      begin
        RemoveTagsFromTagMap('NOTESGAP');
        TryStrtoInt(Value, self.NotesGAP)
      end
      else
      begin
        Log.LogSongError('Ignoring NOTESGAP header in file "' + FullFileName + '" (deprecated in Format 1.0.0)', 'TSong.ReadTXTHeader');
        RemoveTagsFromTagMap('NOTESGAP', false);
      end;
    end;

    // Relative Notes
    if (TagMapTryGetData('RELATIVE', Value)) then
    begin
      if FormatVersion.MaxVersion(1,0,0,false) then
      begin
        RemoveTagsFromTagMap('RELATIVE');
        if (UpperCase(Value) = 'YES') then
          self.Relative := true;
      end
      else
      begin
        Result := false;
        Log.LogSongError('Relative Mode was removed for format >=1.0.0. The song will not be loaded. ' + FullFileName);
        Exit;
      end;
    end;

    // PreviewStart
    if (TagMapTryGetData('PREVIEWSTART', Value)) then
    begin
      RemoveTagsFromTagMap('PREVIEWSTART');
      self.PreviewStart := StrToFloatI18n( Value );
      if (self.PreviewStart>0) then
      begin
        MedleyFlags := MedleyFlags or 1;
        HasPreview := true;
      end;
    end;

    // MedleyStartBeat
    if TagMapTryGetData('MEDLEYSTARTBEAT', Value) then
    begin
      RemoveTagsFromTagMap('MEDLEYSTARTBEAT');
      if TryStrtoInt(Value, self.Medley.StartBeat) then
        MedleyFlags := MedleyFlags or 2;
    end;

    // MedleyEndBeat
    if TagMapTryGetData('MEDLEYENDBEAT', Value) then
    begin
      RemoveTagsFromTagMap('MEDLEYENDBEAT');
      if TryStrtoInt(Value, self.Medley.EndBeat) then
        MedleyFlags := MedleyFlags or 4;
    end;

    if TagMapTryGetData('CALCMEDLEY', Value) then
      RemoveTagsFromTagMap('CALCMEDLEY', false);

    for I := 0 to High(DuetNames) do
    begin
      Identifier := 'DUETSINGERP' + IntToStr(I + 1);
      if TagMapTryGetData(Identifier, Value) then
      begin
        RemoveTagsFromTagMap(Identifier);
        if FormatVersion.MaxVersion(1,0,0,false) then
          DecodeStringUTF8(Value, DuetNames[I], Encoding);
      end;
      Identifier := 'P' + IntToStr(I + 1);
      if TagMapTryGetData(Identifier, Value) then
      begin
        RemoveTagsFromTagMap(Identifier);
        DecodeStringUTF8(Value, DuetNames[I], Encoding);
      end;
    end;

    // Unsupported Tags
    // Use downto loop to keep the order of identical (multi-value) custom tags
    for I := TagMap.Count - 1 downto 0 do
    begin
      AddCustomTag(TagMap.Keys[I], TagMap.Data[I]);
    end;

  finally
    TagMap.Free;
  end;

  //Check if all Required Values are given
  if (Done <> 15) then
  begin
    Result := false;
    if (Done and 8) = 0 then      //No BPM Flag
      Log.LogSongError('File contains empty lines or BPM tag missing: ' + FullFileName)
    else if (Done and 4) = 0 then //No Audio Flag
      Log.LogSongError('Audio/MP3 tag/file missing: ' + FullFileName)
    else if (Done and 2) = 0 then //No Artist Flag
      Log.LogSongError('Artist tag missing: ' + FullFileName)
    else if (Done and 1) = 0 then //No Title Flag
      Log.LogSongError('Title tag missing: ' + FullFileName)
    else //unknown Error
      Log.LogSongError('File incomplete or not Ultrastar txt (B - '+ inttostr(Done) +'): ' + FullFileName);
  end
  else
  begin //check medley tags
    if (MedleyFlags and 6) = 6 then //MedleyStartBeat and MedleyEndBeat are both set
    begin
      if self.Medley.StartBeat >= self.Medley.EndBeat then
        MedleyFlags := MedleyFlags - 6;
    end;

    if ((MedleyFlags and 1) = 0) or (self.PreviewStart <= 0) then //PreviewStart is not set or <=0
    begin
      if (MedleyFlags and 2) = 2 then
        self.PreviewStart := GetTimeFromBeat(self.Medley.StartBeat, self)  //fallback to MedleyStart
      else
        self.PreviewStart := 0; //else set it to 0, it will be set in FindRefrainStart
    end;

    if (MedleyFlags and 6) = 6 then
    begin
      self.Medley.Source := msTag;

      //calculate fade time
      self.Medley.FadeIn_time := DEFAULT_FADE_IN_TIME;

      self.Medley.FadeOut_time := DEFAULT_FADE_OUT_TIME;
    end else
      self.Medley.Source := msNone;
  end;

end;

function  TSong.GetErrorLineNo: integer;
begin
  if (LastError = 'ERROR_CORRUPT_SONG_ERROR_IN_LINE') then
    Result := FileLineNo
  else
    Result := -1;
end;

procedure TSong.GetPreviewRange(AudioLength: real; out PreviewStartPos, PreviewEndPos: real);
var
  EffectiveAudioStart:  real;
  EffectiveAudioEnd:    real;
  EffectiveAudioLength: real;
  PreviewOffset:        real;
begin
  if (AudioLength <= 0.0) then
  begin
    PreviewStartPos := 0.0;
    PreviewEndPos := 0.0;
    Exit;
  end;

  EffectiveAudioStart := EnsureRange(Start, 0.0, AudioLength);
  if (Finish > 0) then
    EffectiveAudioEnd := EnsureRange(Finish / 1000.0, 0.0, AudioLength)
  else
    EffectiveAudioEnd := AudioLength;

  if (EffectiveAudioEnd <= EffectiveAudioStart) then
  begin
    EffectiveAudioStart := 0.0;
    EffectiveAudioEnd := AudioLength;
  end;

  PreviewEndPos := EffectiveAudioEnd;

  // PreviewStart is an absolute position in the audio file, but it still
  // needs to fall inside the part selected by START and END.
  if ((PreviewStart > 0.0) or HasPreview) and
     (PreviewStart >= EffectiveAudioStart) and
     (PreviewStart < EffectiveAudioEnd) then
  begin
    PreviewStartPos := PreviewStart;
    Exit;
  end;

  EffectiveAudioLength := EffectiveAudioEnd - EffectiveAudioStart;
  PreviewOffset := EffectiveAudioLength / 4.0;
  if (PreviewOffset > 120.0) then
    PreviewOffset := 60.0;

  PreviewStartPos := EffectiveAudioStart + PreviewOffset;
end;

function TSong.GetMD5: string;
var
  SongFile: TMemTextFileStream;
  FileNamePath: IPath;
begin
  if not FMD5Cached then
  begin
    FMD5Cached := true;
    FMD5 := '';

    if Assigned(Path) and Assigned(FileName) and not Path.IsUnset and not FileName.IsUnset then
    begin
      FileNamePath := Path.Append(FileName);
      try
        SongFile := TMemTextFileStream.Create(FileNamePath, fmOpenRead);
        try
          FMD5 := MD5SongFile(SongFile);
        finally
          SongFile.Free;
        end;
      except
        on E: Exception do
          Log.LogWarn('Failed to compute MD5 for ' + FileNamePath.ToUTF8(true) + ': ' + E.Message, 'TSong.GetMD5');
      end;
    end;
  end;

  Result := FMD5;
end;

procedure TSong.SetMD5(const Value: string);
begin
  FMD5 := Value;
  FMD5Cached := Value <> '';
end;

procedure TSong.ParseNote(Track: integer; TypeP: char; StartP, DurationP, NoteP: integer; LyricS: UTF8String; Excluded: boolean = false);
begin

  with Tracks[Track].Lines[Tracks[Track].High] do
  begin
    SetLength(Notes, Length(Notes) + 1);
    HighNote := High(Notes);

    Notes[HighNote].StartBeat := StartP;
    if HighNote = 0 then
    begin
      if Tracks[Track].Number = 1 then
        StartBeat := -100;
        //StartBeat := Notes[HighNote].StartBeat;
    end;

    Notes[HighNote].Duration := DurationP;
    Notes[HighNote].ScoreExcluded := Excluded;

    // back to the normal system with normal, golden and now freestyle notes
    case TypeP of
      'F':  Notes[HighNote].NoteType := ntFreestyle;
      ':':  Notes[HighNote].NoteType := ntNormal;
      '*':  Notes[HighNote].NoteType := ntGolden;
      'R':  Notes[HighNote].NoteType := ntRap;
      'G':  Notes[HighNote].NoteType := ntRapGolden;
    end;

    //add this notes value ("notes length" * "notes scorefactor") to the current songs entire value
    if not Excluded then
      Inc(Tracks[Track].ScoreValue, Notes[HighNote].Duration * ScoreFactor[Notes[HighNote].NoteType]);

    //and to the current lines entire value
    if not Excluded then
      Inc(ScoreValue, Notes[HighNote].Duration * ScoreFactor[Notes[HighNote].NoteType]);

    Notes[HighNote].Tone := NoteP;
    Notes[HighNote].DisplayTone := NoteP;

    //if a note w/ a lower pitch then the current basenote is found
    //we replace the basenote w/ the current notes pitch
    if Notes[HighNote].Tone < BaseNote then
      BaseNote := Notes[HighNote].Tone;

    Notes[HighNote].Color := 1; // default color to 1 for editor

    DecodeStringUTF8(LyricS, Notes[HighNote].Text, Encoding);
    Lyric := Lyric + Notes[HighNote].Text;

    EndBeat := Notes[HighNote].StartBeat + Notes[HighNote].Duration;
  end; // with
end;

// Lyric fading follows the actual final line; completion follows scored notes.
procedure TSong.UpdateCompletion;
var
  TrackIndex, LineIndex, NoteIndex: integer;
begin
  for TrackIndex := 0 to High(Tracks) do
  begin
    Tracks[TrackIndex].HighestScoredBeat := Low(Integer);
    for LineIndex := 0 to High(Tracks[TrackIndex].Lines) do
      with Tracks[TrackIndex].Lines[LineIndex] do
      begin
        LastLine := LineIndex = High(Tracks[TrackIndex].Lines);
        for NoteIndex := 0 to High(Notes) do
          with Notes[NoteIndex] do
            if not ScoreExcluded and (Duration > 0) and (ScoreFactor[NoteType] > 0) then
              Tracks[TrackIndex].HighestScoredBeat := Max(
                Tracks[TrackIndex].HighestScoredBeat, StartBeat + Duration);
      end;
  end;
end;

procedure TSong.NormalizeUnpitchedNoteTones;
var
  TrackIndex, LineIndex, NoteIndex, SearchIndex: integer;
  PreviousPitched, NextPitched: integer;
  NoteCenter, PreviousCenter, NextCenter: double;
  Line: PLine;
begin
  for TrackIndex := 0 to High(Tracks) do
    for LineIndex := 0 to High(Tracks[TrackIndex].Lines) do
    begin
      Line := @Tracks[TrackIndex].Lines[LineIndex];
      PreviousPitched := -1;
      Line.BaseNote := High(Integer);

      for NoteIndex := 0 to Line.HighNote do
        with Line.Notes[NoteIndex] do
        begin
          if IsUnpitchedNote(NoteType) then
          begin
            NextPitched := -1;
            for SearchIndex := NoteIndex + 1 to Line.HighNote do
              if not IsUnpitchedNote(Line.Notes[SearchIndex].NoteType) then
              begin
                NextPitched := SearchIndex;
                Break;
              end;

            if (PreviousPitched >= 0) and (NextPitched >= 0) then
            begin
              PreviousCenter := Line.Notes[PreviousPitched].StartBeat +
                Line.Notes[PreviousPitched].Duration / 2;
              NextCenter := Line.Notes[NextPitched].StartBeat +
                Line.Notes[NextPitched].Duration / 2;
              NoteCenter := StartBeat + Duration / 2;
              if NextCenter > PreviousCenter then
                DisplayTone := Round(Line.Notes[PreviousPitched].Tone +
                  (Line.Notes[NextPitched].Tone - Line.Notes[PreviousPitched].Tone) *
                  (NoteCenter - PreviousCenter) / (NextCenter - PreviousCenter))
              else
                DisplayTone := Round((Line.Notes[PreviousPitched].Tone +
                  Line.Notes[NextPitched].Tone) / 2);
            end
            else if PreviousPitched >= 0 then
              DisplayTone := Line.Notes[PreviousPitched].Tone
            else if NextPitched >= 0 then
              DisplayTone := Line.Notes[NextPitched].Tone
            else
              DisplayTone := 0;
          end
          else
            PreviousPitched := NoteIndex;

          if DisplayTone < Line.BaseNote then
            Line.BaseNote := DisplayTone;
        end;
    end;
end;

procedure TSong.NewSentence(LineNumberP: integer; Param1, Param2: integer);
begin

  if (Tracks[LineNumberP].Lines[Tracks[LineNumberP].High].HighNote  <> -1) then
  begin //create a new line
    SetLength(Tracks[LineNumberP].Lines, Tracks[LineNumberP].Number + 1);
    Inc(Tracks[LineNumberP].High);
    Inc(Tracks[LineNumberP].Number);
  end
  else
  begin //use old line if it there were no notes added since last call of NewSentence
    // HACK DUET ERROR
    if not Self.isDuet then
      Log.LogSongError('Error loading Song, sentence w/o note found in line ' +
                 InttoStr(FileLineNo) + ': ' + Filename.ToNative);
  end;

  Tracks[LineNumberP].Lines[Tracks[LineNumberP].High].HighNote := -1;

  //set the current lines value to zero
  //it will be incremented w/ the value of every added note
  Tracks[LineNumberP].Lines[Tracks[LineNumberP].High].ScoreValue := 0;

  //basenote is the pitch of the deepest note, it is used for note drawing.
  //if a note with a less value than the current sentences basenote is found,
  //basenote will be set to this notes pitch. Therefore the initial value of
  //this field has to be very high.
  Tracks[LineNumberP].Lines[Tracks[LineNumberP].High].BaseNote := High(Integer);


  if self.Relative then
  begin
    Tracks[LineNumberP].Lines[Tracks[LineNumberP].High].StartBeat := Param1;
    Rel[LineNumberP] := Rel[LineNumberP] + Param2;
  end
  else
    Tracks[LineNumberP].Lines[Tracks[LineNumberP].High].StartBeat := Param1;

  Tracks[LineNumberP].Lines[Tracks[LineNumberP].High].LastLine := false;
end;

{* new procedure for preview
   tries find out the beginning of a refrain
   and the end... *}
procedure TSong.FindRefrain();
Const
  MEDLEY_MIN_DURATION = 40;   //minimum duration of a medley-song in seconds

Type
  TSeries = record
    start:    integer; //Start sentence of series
    end_:     integer; //End sentence of series
    len:      integer; //Length of sentence series
  end;

var
  TrackIndex:           integer;
  BestStartBeat:        integer;
  BestEndBeat:          integer;
  BestSeriesLength:     integer;
  CandidateStartBeat:   integer;
  CandidateEndBeat:     integer;
  CandidateSeriesLength: integer;
  FoundMedley:          boolean;

  procedure SetMedleyRange(StartBeat, EndBeat: integer; Source: TMedleySource);
  begin
    self.Medley.StartBeat := StartBeat;
    self.Medley.EndBeat := EndBeat;
    self.Medley.Source := Source;
    self.Medley.FadeIn_time := DEFAULT_FADE_IN_TIME;
    self.Medley.FadeOut_time := DEFAULT_FADE_OUT_TIME;
  end;

  function FindFirstNoteStart(TrackIndex: integer; out StartBeat: integer): boolean;
  var
    LineIndex, NoteIndex: integer;
    NoteStart: integer;
  begin
    Result := false;
    StartBeat := 0;

    if (TrackIndex < 0) or (TrackIndex > High(Tracks)) then
      Exit;

    for LineIndex := 0 to High(Tracks[TrackIndex].Lines) do
    begin
      for NoteIndex := 0 to High(Tracks[TrackIndex].Lines[LineIndex].Notes) do
      begin
        NoteStart := Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat;
        if (not Result) or (NoteStart < StartBeat) then
        begin
          StartBeat := NoteStart;
          Result := true;
        end;
      end;
    end;
  end;

  function ExtendMedleyRange(TrackIndex, StartBeat, CandidateEndBeat: integer; out EndBeat: integer): boolean;
  var
    LineIndex, NoteIndex: integer;
    NoteEnd: integer;
    TargetTime: real;
  begin
    EndBeat := CandidateEndBeat;
    Result := false;

    if (TrackIndex < 0) or (TrackIndex > High(Tracks)) then
      Exit;

    if self.BPM < MIN_BPM then
    begin
      Result := EndBeat > StartBeat;
      Exit;
    end;

    TargetTime := GetTimeFromBeat(StartBeat, self) + MEDLEY_MIN_DURATION;
    for LineIndex := 0 to High(Tracks[TrackIndex].Lines) do
    begin
      for NoteIndex := 0 to High(Tracks[TrackIndex].Lines[LineIndex].Notes) do
      begin
        if Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat < StartBeat then
          Continue;

        NoteEnd := Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat +
          Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;
        if NoteEnd > EndBeat then
          EndBeat := NoteEnd;

        if GetTimeFromBeat(EndBeat, self) >= TargetTime then
        begin
          Result := true;
          Exit;
        end;
      end;
    end;

    if EndBeat > StartBeat then
    begin
      Result := true;
      Exit;
    end;

    EndBeat := StartBeat + Max(1, Round(self.BPM * MEDLEY_MIN_DURATION / 60));
    Result := true;
  end;

  function UseFallbackMedley(TrackIndex: integer; out StartBeat, EndBeat: integer): boolean;
  begin
    Result := false;

    if not FindFirstNoteStart(TrackIndex, StartBeat) then
      Exit;

    Result := ExtendMedleyRange(TrackIndex, StartBeat, StartBeat, EndBeat);
  end;

  function TryCalculatedMedley(TrackIndex: integer; out StartBeat, EndBeat, SeriesLength: integer): boolean;
  var
    I, J, K, NumLines: integer;
    Sentences: array of UTF8String;
    Series: array of TSeries;
    TempSeries: TSeries;
    MaxSeries: integer;
    MaxOffset: integer;
    LenNotes: integer;
    CandidateStart: integer;
    CandidateEnd: integer;
  begin
    Result := false;
    StartBeat := 0;
    EndBeat := 0;
    SeriesLength := 0;

    if (TrackIndex < 0) or (TrackIndex > High(Tracks)) then
      Exit;

    NumLines := Length(Tracks[TrackIndex].Lines);
    if NumLines = 0 then
      Exit;

    SetLength(Sentences, NumLines);

    //build sentences array
    for I := 0 to NumLines - 1 do
    begin
      Sentences[I] := '';
      for J := 0 to High(Tracks[TrackIndex].Lines[I].Notes) do
      begin
        if (Tracks[TrackIndex].Lines[I].Notes[J].NoteType <> ntFreestyle) then
          Sentences[I] := Sentences[I] + Tracks[TrackIndex].Lines[I].Notes[J].Text;
      end;
    end;

    //find equal sentences series
    SetLength(Series, 0);

    for I := 0 to NumLines - 2 do
    begin
      for J := I + 1 to NumLines - 1 do
      begin
        if (Sentences[I] <> '') and (Sentences[I] = Sentences[J]) then
        begin
          TempSeries.start := I;
          TempSeries.end_  := I;

          if (J + J - I - 1 > NumLines - 1) then
            MaxOffset := NumLines - 1 - J
          else
            MaxOffset := J - I - 1;

          for K := 1 to MaxOffset do
          begin
            if Sentences[I+K] = Sentences[J+K] then
              TempSeries.end_ := I+K
            else
              break;
          end;
          TempSeries.len := TempSeries.end_ - TempSeries.start + 1;
          SetLength(Series, Length(Series)+1);
          Series[Length(Series)-1] := TempSeries;
        end;
      end;
    end;

    //search for longest sequence
    MaxSeries := 0;
    if Length(Series) > 0 then
    begin
      for I := 0 to High(Series) do
      begin
        if Series[I].len > Series[MaxSeries].len then
          MaxSeries := I;
      end;
    end;

    if (Length(Series) > 0) and (Series[MaxSeries].len > 3) then
    begin
      LenNotes := length(Tracks[TrackIndex].Lines[Series[MaxSeries].end_].Notes);
      if (length(Tracks[TrackIndex].Lines[Series[MaxSeries].start].Notes) > 0) and (LenNotes > 0) then
      begin
        CandidateStart := Tracks[TrackIndex].Lines[Series[MaxSeries].start].Notes[0].StartBeat;
        CandidateEnd := Tracks[TrackIndex].Lines[Series[MaxSeries].end_].Notes[LenNotes - 1].StartBeat +
          Tracks[TrackIndex].Lines[Series[MaxSeries].end_].Notes[LenNotes - 1].Duration;

        if ExtendMedleyRange(TrackIndex, CandidateStart, CandidateEnd, CandidateEnd) then
        begin
          StartBeat := CandidateStart;
          EndBeat := CandidateEnd;
          SeriesLength := Series[MaxSeries].len;
          Result := true;
        end;
      end;
    end;
  end;
begin
  if self.Medley.Source = msTag then
    Exit;

  if Length(Tracks) = 0 then
    Exit;

  FoundMedley := false;
  BestSeriesLength := 0;

  for TrackIndex := 0 to High(Tracks) do
  begin
    if TryCalculatedMedley(TrackIndex, CandidateStartBeat, CandidateEndBeat, CandidateSeriesLength) then
    begin
      if (not FoundMedley) or (CandidateSeriesLength > BestSeriesLength) then
      begin
        BestStartBeat := CandidateStartBeat;
        BestEndBeat := CandidateEndBeat;
        BestSeriesLength := CandidateSeriesLength;
        FoundMedley := true;
      end;
    end;
  end;

  if not FoundMedley then
  begin
    for TrackIndex := 0 to High(Tracks) do
    begin
      if UseFallbackMedley(TrackIndex, BestStartBeat, BestEndBeat) then
      begin
        FoundMedley := true;
        Break;
      end;
    end;
  end;

  if FoundMedley then
    SetMedleyRange(BestStartBeat, BestEndBeat, msCalculated)
  else
    Exit;

  //set PreviewStart if not set
  if self.PreviewStart = 0 then
  begin
    if self.Medley.Source = msCalculated then
      self.PreviewStart := GetTimeFromBeat(self.Medley.StartBeat, self);
  end;
end;

//sets a song to medley-mode:
//converts all unneeded notes into freestyle
//updates score values
procedure TSong.SetMedleyMode();
var
  TrackIndex: integer;
  LineIndex:  integer;
  NoteIndex:  integer;
  cut_line:   array of integer;
  foundcut:   array of boolean;
  start:      integer;
  end_:       integer;

begin
  start := self.Medley.StartBeat;
  end_  := self.Medley.EndBeat;
  SetLength(cut_line, Length(Tracks));
  SetLength(foundcut, Length(Tracks));

  for TrackIndex := 0 to High(Tracks) do
  begin
    foundcut[TrackIndex] := false;
    cut_line[TrackIndex] := high(Integer);
    Tracks[TrackIndex].ScoreValue := 0;
    for LineIndex := 0 to High(Tracks[TrackIndex].Lines) do
    begin
      Tracks[TrackIndex].Lines[LineIndex].ScoreValue := 0;
      for NoteIndex := 0 to High(Tracks[TrackIndex].Lines[LineIndex].Notes) do
      begin
        if Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat < start then      //check start
        begin
          Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].ScoreExcluded := true;
          Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType := ntFreeStyle;
        end else if Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat >= end_ then  //check end
        begin
          Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].ScoreExcluded := true;
          Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType := ntFreeStyle;
          if not foundcut[TrackIndex] then
          begin
            if (NoteIndex = 0) then
              cut_line[TrackIndex] := LineIndex
            else
              cut_line[TrackIndex] := LineIndex + 1;
          end;
          foundcut[TrackIndex] := true;
        end
        else if not Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].ScoreExcluded then
        begin
          //add this notes value ("notes length" * "notes scorefactor") to the current songs entire value
          Inc(Tracks[TrackIndex].ScoreValue, Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration * ScoreFactor[Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType]);
          //and to the current lines entire value
          Inc(Tracks[TrackIndex].Lines[LineIndex].ScoreValue, Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration * ScoreFactor[Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType]);
        end;
      end;
    end;
  end;

  for LineIndex := 0 to High(Tracks) do
  begin
    if (foundcut[LineIndex]) and (Length(Tracks[LineIndex].Lines) > cut_line[LineIndex]) then
    begin
      SetLength(Tracks[LineIndex].Lines, cut_line[LineIndex]);
      Tracks[LineIndex].High := cut_line[LineIndex]-1;
      Tracks[LineIndex].Number := Tracks[LineIndex].High+1;
    end;
  end;
  UpdateCompletion;
end;

procedure TSong.Clear;
begin
  ClearWithEncoding(Ini.DefaultEncoding);
end;

procedure TSong.ClearWithEncoding(DefaultEncoding: UTextEncoding.TEncoding);
begin
  FMD5 := '';
  FMD5Cached := false;

  //Main Information
  Title  := '';
  Artist := '';

  //Sortings:
  Genre    := 'Unknown';
  Edition  := 'Unknown';
  Language := 'Unknown';
  Year := 0;
  Tags := '';
  Age := -1;
  AgeRaw := '';

  // set to default encoding
  Encoding := DefaultEncoding;

  // clear custom header tags
  SetLength(CustomTags, 0);

  //Required Information
  Audio    := PATH_NONE;
  Vocals   := PATH_NONE;
  BPM := 0;

  GAP    := 0;
  Start  := 0;
  Finish := 0;

  //Additional Information
  Background := PATH_NONE;
  Cover      := PATH_NONE;
  Video      := PATH_NONE;
  VideoGAP   := 0;
  NotesGAP   := 0;
  Creator    := '';
  PreviewStart := 0;
  Medley.Source := msNone;

  isDuet := false;
  VoiceCount := 1;

  SetLength(DuetNames, 2);
  DuetNames[0] := 'P1';
  DuetNames[1] := 'P2';

  Relative := false;
end;

function TSong.ReadRefreshHeader(Stream: TTextFileStream; DefaultEncoding: UTextEncoding.TEncoding;
  const AgeCountry: UTF8String): boolean;
begin
  // Header-only parsing does not assign CurrentSong or load playback tracks.
  FileLineNo := 0;
  ClearWithEncoding(DefaultEncoding);
  Result := ReadTXTHeader(Stream, false, DefaultEncoding, AgeCountry);
end;

function TSong.Analyse(const ReadCustomTags: Boolean; DuetChange: boolean; OutOfBoundsToFreestyle: boolean; AudioLength: real; ForceLoadNotes: boolean): boolean;
var
  SongFile: TTextFileStream;
  FileNamePath: IPath;
  NotesLoaded: boolean;
begin
  Result := false;
  NotesLoaded := false;

  //Reset LineNo
  FileLineNo := 0;

  FileNamePath := Path.Append(FileName);
  try
    //Open File and set File Pointer to the beginning
    SongFile := TMemTextFileStream.Create(FileNamePath, fmOpenRead);
  except
    Log.LogSongError('Failed to open ' + FileNamePath.ToUTF8(true));
    Exit;
  end;

  try

    //Clear old Song Header
    Self.clear;

    //Read Header
    Result := Self.ReadTxTHeader(SongFile, ReadCustomTags, Ini.DefaultEncoding, Ini.AgeCountry);

    if Result and ForceLoadNotes then
    begin
      //Load Song for Medley Tags
      CurrentSong := Self;
      NotesLoaded := LoadOpenedSong(SongFile, FileNamePath, DuetChange, OutOfBoundsToFreestyle, AudioLength);
      Result := Result and NotesLoaded;
    end;

    if Result and NotesLoaded then
      Self.FindRefrain();
  except
    Log.LogSongError('Reading headers from file failed. File incomplete or not Ultrastar txt?: ' + FileNamePath.ToUTF8(true));
  end;
  SongFile.Free;
end;

function TSong.MD5SongFile(SongFileR: TTextFileStream): string;
var
  TextFile: string;
  Line: string;
  FileLineNo2: integer;
begin

  TextFile := '';
  SongFileR.Position := 0;

  //Search for Note Beginning
  FileLineNo2 := 0;
  while (SongFileR.ReadLine(Line)) do
  begin
    Inc(FileLineNo2);

    if (Length(Line) > 0) and (Line[1] <> '#') then
    begin
      TextFile := TextFile + Line;
    end;
  end;
  {$IFDEF MSWINDOWS}
    Result := MD5Print(MD5String(TextFile)); //basisbit TODO
  {$ELSE}
    Result := 'unknown';
  {$ENDIF}
end;

end.
