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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/screens/UScreenEditSub.pas $
 * $Id: UScreenEditSub.pas 3103 2014-11-22 23:21:19Z k-m_schindler $
 *}

unit UScreenEditSub;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}
{$I switches.inc}

uses
  UCommon,
  UEditorLyrics,
  UVoiceParts,
  UFiles,
  UFilesystem,
  UGraphicClasses,
  UIni,
  UMain,
  UMenu,
  UMenuText,
  UMusic,
  UPath,
  URecord,
  URenderer,
  USong,
  USongs,
  UThemes,
  UTime,
  Math,
  MidiOut,
  UMidiInput,
  sdl2,
  strutils,
  SysUtils;

type

  TMedleyNotes = record
    start:        TPos;
    end_:         TPos;
    Preview:      TPos;
    isStart:      boolean;   //start beat is declared
    isEnd:        boolean;   //end beat is declared
    isCustom:     boolean;
  end;

  TVisibleHeaders = record
    Title:        UTF8String;
    Artist:       UTF8String;
    Language:     UTF8String;
    Edition:      UTF8String;
    Genre:        UTF8String;
    Year:         Integer;
    Creator:      UTF8String;
    Mp3:          IPath;
    Mp3Id:        Integer;
    Cover:        IPath;
    CoverId:      Integer;
    Background:   IPath;
    BackgroundId: Integer;
    Video:        IPath;
    VideoId:      Integer;
    VideoGAP:     Real;
    BPM:          Real;
    GAP:          Real;
    StartTag:     Real;
    EndTag:       longint;
    MedleyNotes:  TMedleyNotes;
    PreviewStart: Real;
    Relative:     boolean;
    VoiceNames: array of UTF8String;
    VoiceCount: integer;
  end;

  TScreenEditSub = class(TMenu)
    private

      CurrentBeat:             Integer;
      //Variable is True if no Song is loaded
      Error:                   boolean;

      TextNote:                Integer;
      TextSentence:            Integer;
      TextInfo:                Integer;

      CurrentNote:             array of Integer;
      PlaySentence:            boolean;
      PlayOne:                 boolean;
      PlayOneMidi:             boolean;
      ManualPreviewNavigation: boolean;
      PlaySentenceMidi:        boolean;
      PlayVideo:               boolean;
      PlayStopTime:            real;
      CopySrc:                 TPos;
      MidiOut:                 TMidiOutput;
      MidiStart:               real;
      MidiStop:                real;
      MidiTime:                real;
      MidiPos:                 real;
      MidiSyncToAudio:         boolean;
      CuePlaybackActive:       boolean;
      CueStartLine, CueStopLine, CueNoteIndex: Integer;
      CueIncludeMidi, CueIncludeClicks: boolean;
      EditorMidiPitchOffset:   Integer;

      //for mouse move
      LastPressedMouseType:    Integer;
      PressedNoteId:           Integer;
      MouseDownX:              Integer;
      MouseDownY:              Integer;
      MouseDownModState:       word;
      DragStartTone:           Integer;
      DragAppliedToneDelta:    Integer;
      DragHasMoved:            boolean;
      DragUndoCopied:          boolean;
      PendingNoteClick:        boolean;
      PendingNoteClickTime:    Integer;
      PendingNoteClickCooldownUntil: Integer;
      PendingNoteClickTrack:   Integer;
      PendingNoteClickLine:    Integer;
      PendingNoteClickIndex:   Integer;
      PendingNoteClickModState: word;

      RepeatCounter:           Integer;

      TextPosition:            Integer;
      TextEditMode:            boolean;
      TitleEditMode:           boolean;
      ArtistEditMode:          boolean;
      LanguageEditMode:        boolean;
      EditionEditMode:         boolean;
      GenreEditMode:           boolean;
      YearEditMode:            boolean;
      CreatorEditMode:         boolean;
      VoiceNameEditMode:              boolean;
      VoiceCountEditMode:              boolean;
      BPMEditMode:             boolean;
      PianoEditMode:           boolean;

      PianoKeysLow: TPianoKeyArray;
      PianoKeysHigh: TPianoKeyArray;

      // to interactive divide note
      LastClickTime:           Integer;

      BackupEditText:          UTF8String; //backup of current text in text-edit-mode
      CurrentEditText:         UTF8String; // current edit text
      editLengthText:          Integer;
      CurrentSlideId:          Integer;
      //title header
      TitleSlideId:            Integer;
      TitleData:               Integer;
      TitleVal:                array of UTF8String;
      SlideTitleIndex:         Integer;
      // artist header
      ArtistSlideId:           Integer;
      ArtistData:              Integer;
      ArtistVal:               array of UTF8String;
      SlideArtistIndex:        Integer;
      // language header
      LanguageSlideId:         Integer;
      LanguageData:            Integer;
      LanguageVal:             array of UTF8String;
      SlideLanguageIndex:      Integer;
      // edition header
      EditionSlideId:          Integer;
      EditionData:             Integer;
      EditionVal:              array of UTF8String;
      SlideEditionIndex:       Integer;
      // genre header
      GenreSlideId:            Integer;
      GenreData:               Integer;
      GenreVal:                array of UTF8String;
      SlideGenreIndex:         Integer;
      // year header
      YearSlideId:             Integer;
      YearData:                Integer;
      YearVal:                 array of UTF8String;
      SlideYearIndex:          Integer;
      // creator header
      CreatorSlideId:          Integer;
      CreatorData:             Integer;
      CreatorVal:              array of UTF8String;
      SlideCreatorIndex:       Integer;
      // mp3 header
      MP3SlideId:              Integer;
      MP3Data:                 Integer;
      MP3Val:                  array of UTF8String;
      SlideMP3Index:           Integer;
      // Cover header
      CoverSlideId:            Integer;
      CoverData:               Integer;
      CoverVal:                array of UTF8String;
      SlideCoverIndex:         Integer;
      // Background header
      BackgroundSlideId:       Integer;
      BackgroundData:          Integer;
      BackgroundVal:           array of UTF8String;
      SlideBackgroundIndex:    Integer;
      // Video header
      VideoSlideId:            Integer;
      VideoData:               Integer;
      VideoVal:                array of UTF8String;
      SlideVideoIndex:         Integer;
      // VideoGap header
      VideoGapSlideId:         Integer;
      VideoGapData:            Integer;
      VideoGapVal:             array of UTF8String;
      SlideVideoGapIndex:      Integer;
      // BPM header
      BPMSlideId:              Integer;
      BPMData:                 Integer;
      BPMVal:                  array of UTF8String;
      SlideBPMIndex:           Integer;
      // GAP header
      GAPSlideId:              Integer;
      GAPData:                 Integer;
      GAPVal:                  array of UTF8String;
      SlideGAPIndex:           Integer;
      // StartTag header
      StartTagSlideId:         Integer;
      StartTagData:            Integer;
      StartTagVal:             array of UTF8String;
      SlideStartTagIndex:      Integer;
      // EndTag header
      EndTagSlideId:           Integer;
      EndTagData:              Integer;
      EndTagVal:               array of UTF8String;
      SlideEndTagIndex:        Integer;
      // MedleyStart header
      MedleyStartSlideId:      Integer;
      MedleyStartData:         Integer;
      MedleyStartVal:          array of UTF8String;
      SlideMedleyStartIndex:   Integer;
      // MedleyEnd header
      MedleyEndSlideId:        Integer;
      MedleyEndData:           Integer;
      MedleyEndVal:            array of UTF8String;
      SlideMedleyEndIndex:     Integer;
      // PreviewStart header
      PreviewStartSlideId:     Integer;
      PreviewStartData:        Integer;
      PreviewStartVal:         array of UTF8String;
      SlidePreviewStartIndex:  Integer;
      // Relative header
      RelativeSlideId:         Integer;
      RelativeData:            Integer;
      RelativeVal:             array of UTF8String;
      SlideRelativeIndex:      Integer;
      // Start header
      StartSlideId:            Integer;
      StartData:               Integer;
      StartVal:                array of UTF8String;
      SlideStartIndex:         Integer;
      // Duration header
      DurationSlideId:         Integer;
      DurationData:            Integer;
      DurationVal:             array of UTF8String;
      SlideDurationIndex:      Integer;
      // Tone header
      ToneSlideId:             Integer;
      ToneData:                Integer;
      ToneVal:                 array of UTF8String;
      SlideToneIndex:          Integer;
      // Text header
      LyricSlideId:            Integer;
      LyricData:               Integer;
      LyricVal:                array of UTF8String;
      SlideLyricIndex:         Integer;
      // Volume Slide
      VolumeAudioSlideId:      Integer;
      VolumeMidiSlideId:       Integer;
      VolumeClickSlideId:      Integer;
      VolumeAudioIndex:        Integer;
      VolumeMidiIndex:         Integer;
      VolumeClickIndex:        Integer; //for update slide
      VolumeDragSlideId:       Integer;

      VolumeAudio:             array of UTF8String;
      VolumeMidi:              array of UTF8String;
      VolumeClick:             array of UTF8String;
      // control buttons
      MicrophoneButtonId: Integer;
      MicrophoneEnabled, OwnsMicrophoneCapture: boolean;
      UndoButtonId:            Integer;
      PreviousSeqButtonID:     Integer;
      NextSeqButtonID:         Integer;
      FreestyleButtonID:       Integer;
      GoldButtonID:            Integer;
      PlayOnlyButtonID:        Integer;
      PlayWithNoteButtonID:    Integer;
      PlayNoteButtonID:        Integer;
      // background image & video preview
      BackgroundImageId:       Integer;
      //NotesBackgroundId:       Integer;
      // player static picture
      EditorVoiceCount: integer;
      //  currentX, CurrentY
      CurrentX:                Integer;
      CurrentY:                Integer;
      LastX:                   Integer;
      LastY:                   Integer;
      Xmouse:                  Integer;
      ResizeNoteLeft:          boolean;
      ResizeNoteRight:         boolean;
      MoveNote:                boolean;

      CurrentTrack:            Integer; // selected song voice
      EditorLyrics:            array of TEditorLyrics;

      //undo declaration
      UndoLines:               array of array of TLines;
      UndoStateNote:           array of array of Integer; //UNDO: note's position
      CurrentUndoLines:        Integer;
      UndoHeader:              array of TVisibleHeaders;

      //video view
      fCurrentVideo: IVideo;

      //singtrack
      CurrentSound:            TCaptureBuffer;
      // Interactive note
      InteractiveNoteId:       array of Integer;
      TransparentNoteButtonId: array of Integer;
      // Interactive Line bar
      InteractiveLineId:       array of Integer;
      TransparentLineButtonId: array of Integer;

      // medley
      MedleyNotes:             TMedleyNotes;
      PendingSaveRelative:     boolean;
      TimingErrorTrack:        Integer;
      TimingErrorLine:         Integer;
      TimingErrorBeat:         Integer;
      TimingErrorValid:        boolean;

      procedure SetMicrophoneEnabled(Enabled: boolean);
      procedure ChangeBPM(newBPM: real);
      procedure HandleSaveSong(SDL_ModState: word);
      procedure SetPreviewStart(SDL_ModState: word);
      procedure SetMedleyTags(SDL_ModState: word);
      procedure Jump(SDL_ModState: word);
      procedure ReloadSong(SDL_ModState: word);
      procedure HandleDivideBPM(SDL_ModState: word);
      procedure HandleMultiplyBPM(SDL_ModState: word);
      procedure HandleVideo(SDL_ModState: word);
      procedure HandlePaste(SDL_ModState: word);
      procedure HandleFixTimings(SDL_ModState: word);
      procedure HandleBPMIncrease(SDL_ModState: word);
      procedure HandleBPMDecrease(SDL_ModState: word);
      procedure HandleExtendedCopyPaste(SDL_ModState: word; PressedKey: Integer);
      procedure HandleMoveTextRight(SDL_ModState: word);
      procedure HandleMoveRight(SDL_ModState: word);
      procedure HandleMoveLeft(SDL_ModState: word);
      procedure HandleDownKey(SDL_ModState: word);
      procedure HandleUpKey(SDL_ModState: word);
      procedure EnterTextEditMode(SDL_ModState: word);
      procedure EnterBPMEditMode(SDL_ModState: word);
      procedure EnterPianoEditMode(SDL_ModState: word);
      procedure ToggleTextEditMode(SDL_ModState: word);
      procedure HandlePlaySentence(SDL_ModState: word);
      procedure PlayNote(SDL_ModState: word);
      procedure IncreaseNoteLength(SDL_ModState: word);
      procedure CapitalizeLyrics(SDL_ModState: word);
      procedure Undo(SDL_ModState: word);
      procedure LeaveScope(SDL_ModState: word);
      procedure IncreaseAllNoteTones(SDL_ModState: word);
      procedure DecreaseAllNoteTones(SDL_ModState: word);
      procedure DivideOrJoinNotes(SDL_ModState: word);
      procedure DeleteNotes(SDL_ModState: word);
      procedure IncreaseGAP(SDL_ModState: word);
      procedure DecreaseGAP(SDL_ModState: word);
      procedure DecreaseVideoGap(SDL_ModState: word);
      procedure IncreaseVideoGap(SDL_ModState: word);
      procedure SetFreestyleNote(SDL_ModState: word);
      procedure SetGoldenNote(SDL_ModState: word);
      procedure SetNoteType(NoteType: TNoteType; SDL_ModState: word);
      procedure ShowPopupHelp(SDL_ModState: word);
      procedure ToggleDuet(SDL_ModState: word);
      procedure DivideBPM;
      procedure MultiplyBPM;
      procedure LyricsCapitalize;
      procedure LyricsCorrectSpaces(TrackFilter: Integer = -1; LineFilter: Integer = -1);
      procedure FixTimings;
      procedure DivideSentence;
      procedure JoinSentence;
      procedure NextSentence;
      procedure PreviousSentence;
      procedure DivideNote(doubleclick: boolean);
      procedure DeleteNote;
      procedure SelectVoice(Voice: integer);
      procedure SetVoiceCount(Count: integer);
      procedure ResizeEditorVoices;
      procedure OnMidiNote(Note: Byte);
      procedure DeleteSentence;
      procedure TransposeNote(Transpose: Integer);
      procedure UpdateLineBaseNote(const TrackIndex, LineIndex: Integer);
      procedure ChangeWholeTone(Tone: Integer);
      procedure MoveAllToEnd(Move: Integer);
      procedure MoveTextToRight;
      procedure MarkCopySrc;
      procedure CopySentence(SrcTrack, SrcLine, DstTrack, DstLine: Integer; CopyText: boolean = true; CopyNotes: boolean = true; EnforceSrcLength: boolean = false);
      procedure CopySentences(SrcTrack, SrcLine, DstTrack, DstLine, Num: Integer);
      procedure MakeSolo;
      procedure MakeDuet;
      function  DuetCopyLine(Direction: integer = 1): boolean;
      function  DuetMoveLine(Direction: integer = 1): boolean;
      procedure CopyLine(SrcTrack, SrcLine, DstTrack, DstLine: Integer);
      function  CheckTimingSyntaxErrors(out ErrorMessages: UTF8String): boolean;
      procedure GoToLineAndBeat(const TrackIndex, LineIndex, Beat: Integer);
      procedure GoToFirstTimingError;
      function  SaveSongToFile(const SaveRelative: boolean): boolean;
      procedure Refresh;
      procedure CopyToUndo(PreservePlayback: boolean = false); //copy current lines, mouse position and headers
      procedure CopyFromUndo; //undo last lines, mouse position and headers
      procedure DrawPlayerTrack(CurrentTone: Integer; Count: Integer; CurrentNote: Integer; DetectedToneAbs: Integer);
      procedure DrawInfoBar(X, Y, W, H: Integer; ColR, ColG, ColB, Alpha: real; Track: Integer);
      procedure DrawMaxScoreInfo(X, Y, W, H: Integer; Track: Integer);
      procedure DrawText(X, Y, W, H: real; Track: Integer; NumLines: Integer = 10);
      //video view
      procedure StartVideoPreview();
      procedure StopVideoPreview();
      procedure UpdateVideoPosition(NewPosition: real);
      //Note Name Mod
      function GetNoteName(Note: Integer): string;
      // show transparent background note for interactions
      procedure ShowInteractiveBackground;
      function  GetMedleyLength: real; //if available returns the length of the medley in seconds, otherwise 0
      procedure SyncVolumeSlidersFromIni;
      function  GetPreviewPosition: real;
      function  VolumeToVelocity(Volume: Integer): Byte;
      procedure ScheduleCueNote(LineIndex, NoteIndex: Integer; StartTime, StopTime: real; IncludeMidi, IncludeClick: boolean);
      procedure ScheduleCueRange(StartLine, StopLine: Integer; StartTime, StopTime: real; IncludeMidi, IncludeClicks: boolean);
      procedure ScheduleCuePlayback(StartTime, StopTime: real; StartLine, StopLine: Integer; IncludeMidi, IncludeClicks, SyncToAudio: boolean);
      procedure ScheduleCueNotePlayback(StartTime, StopTime: real; IncludeMidi, IncludeClick, SyncToAudio: boolean);
      procedure PlayScheduledCue;
      procedure RescheduleCuePlayback(TimingChanged: boolean = false);
      procedure LoadCurrentLyricForTextEdit(CursorPosition: Integer);
      function  GetInteractiveNoteIndex(InteractionIndex: Integer): Integer;
      procedure CancelPendingNoteClick;
      procedure QueuePendingNoteClick(NoteIndex: Integer);
      procedure PlayPendingNoteClick;
      procedure SelectNote(NoteIndex: Integer);
      procedure StopMidiPlayback;
      procedure StopPreviewPlayback;
      procedure UpdateMidiPitchOffset;
      function  GetMidiPitch(NoteTone: Integer): Byte;

    public
      Tex_PrevBackground:      TTexture;
      FadeOut:                 boolean;

      constructor Create; override;
      destructor Destroy; override;
      procedure OnShow; override;
      procedure OnShowFinish; override;
      function  ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      function  ParseInputEditText(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
      function  ParseInputEditBPM(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
      function  ParseInputEditPiano(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
      procedure ApplyTone(NewTone: Integer);
      function  ParseMouse(MouseButton: Integer; BtnDown: boolean; X, Y: Integer): boolean; override;
      function  Draw: boolean; override;
      procedure OnHide; override;
  end;

const
  ID='ID_064';   //for help system

implementation

uses
  UDisplay,
  UDraw,
  UGraphic,
  UHelp,
  ULanguage,
  ULog,
  UMenuInteract,
  UNote,
  USkins,
  UTextEncoding,
  UUnicodeUtils,
  UText;

const
  DEFAULT_FADE_IN_TIME  = 8;    //TODO in INI
  DEFAULT_FADE_OUT_TIME = 2;
  NOT_SET = '-';
  NotesSkipX:  Integer = 20;
  LineSpacing: Integer = 15;
  EditorMidiToneOffset = 60;
  EditorMidiMinPitch = 0;
  EditorMidiMaxPitch = 127;
  EditorMidiVocalLow = 36;
  EditorMidiVocalHigh = 96;

procedure OnSaveEncodingError(Value: boolean; Data: Pointer);
var
  SResult: TSaveSongResult;
  FilePath: IPath;
  Success: boolean;
begin
  Success := false;
  if (Value) then
  begin
    CurrentSong.Encoding := encUTF8;
    FilePath := CurrentSong.Path.Append(CurrentSong.FileName);
    // create backup file
    FilePath.CopyFile(Path(FilePath.ToUTF8 + '.ansi.bak'), false);
    // store in UTF-8 encoding
    SResult := SaveSong(CurrentSong, CurrentSong.Tracks, FilePath, boolean(Data));
    Success := (SResult = ssrOK);
  end;

  if (Success) then
    ScreenPopupInfo.ShowPopup(Language.Translate('INFO_FILE_SAVED'))
  else
    ScreenPopupError.ShowPopup(Language.Translate('ERROR_SAVE_FILE_FAILED'));
end;

procedure OnSaveTimingErrorChoice(Value: integer; Data: Pointer);
var
  EditScreen: TScreenEditSub;
begin
  if Data = nil then
    Exit;

  EditScreen := TScreenEditSub(Data);
  case Value of
    0: EditScreen.SaveSongToFile(EditScreen.PendingSaveRelative);
    1: EditScreen.GoToFirstTimingError;
  end;
end;

procedure OnExit(Value: boolean; Data: Pointer);
begin
  Display.CheckOK := Value;
  if (Value) then
  begin
    Display.CheckOK := false;
    ScreenEditSub.StopPreviewPlayback;
    Display.FadeTo(@ScreenSong);
  end;
end;

// Method for input parsing. If false is returned, GetNextWindow
// should be checked to know the next window to load;
function TScreenEditSub.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  SDL_ModState: word;
begin
  Result := true;

  if not Repeated then
    RepeatCounter := 1
  else
    Inc(RepeatCounter);

  SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT + KMOD_RALT {+ KMOD_CAPS});

  // Alt+Tab belongs to the system task switch, not the editor help popup.
  if (PressedKey = SDLK_TAB) and ((SDL_ModState and KMOD_ALT) <> 0) then Exit;

  if PianoEditMode then
  begin
    Result := ParseInputEditPiano(PressedKey, CharCode, PressedDown);
    if (Result = true) then
    begin
      Exit;
    end;
    if (PressedKey = SDLK_RETURN) then
    begin
      PressedKey := SDLK_P;
    end;
      Result := true;
  end;

  if TextEditMode or
     TitleEditMode or
     ArtistEditMode or
     LanguageEditMode or
     EditionEditMode or
     GenreEditMode or
     YearEditMode or
     CreatorEditMode or
     VoiceNameEditMode or
     VoiceCountEditMode then
  begin
    Result := ParseInputEditText(PressedKey, CharCode, PressedDown);
  end
  else if BPMEditMode then
  begin
    Result := ParseInputEditBPM(PressedKey, CharCode, PressedDown)
  end
  else
  begin

  if (PressedDown) then  // Key Down
  begin
    // check normal keys
    case PressedKey of
      SDLK_Q: Result := false;
      SDLK_S: HandleSaveSong(SDL_ModState);
      SDLK_I: SetPreviewStart(SDL_ModState);
      SDLK_A: SetMedleyTags(SDL_ModState);
      SDLK_J: Jump(SDL_ModState);
      SDLK_R: ReloadSong(SDL_ModState);
      SDLK_D:
        begin
          if (SDL_ModState = KMOD_LSHIFT) then HandleDivideBPM(SDL_ModState);
          if (SDL_ModState = KMOD_LCTRL or KMOD_LSHIFT) then ToggleDuet(SDL_ModState);
        end;
      SDLK_M: HandleMultiplyBPM(SDL_ModState);
      SDLK_C: CapitalizeLyrics(SDL_ModState);
      SDLK_V:
        if (SDL_ModState = 0) or (SDL_ModState = KMOD_LALT) then HandleVideo(SDL_ModState)
        else HandlePaste(SDL_ModState);
      SDLK_T: HandleFixTimings(SDL_ModState);
      SDLK_P: HandlePlaySentence(SDL_ModState);
      SDLK_G: SetGoldenNote(SDL_ModState);
      SDLK_F: SetFreestyleNote(SDL_ModState);
      SDLK_Z: Undo(SDL_ModState);
      SDLK_ESCAPE: LeaveScope(SDL_ModState);
      SDLK_TAB: ShowPopupHelp(SDL_ModState);
      SDLK_BACKQUOTE: IncreaseNoteLength(SDL_ModState);
      SDLK_EQUALS, // for keyboards which produce the EQUALS symbol without SHIFT modifier
        SDLK_PLUS: HandleBPMIncrease(SDL_ModState); // for keyboards which produce the PLUS symbol without SHIFT modifier
      SDLK_MINUS: HandleBPMDecrease(SDL_ModState);
      SDLK_2, SDLK_3, SDLK_4, SDLK_5, SDLK_6: HandleExtendedCopyPaste(SDL_ModState, PressedKey);
      SDLK_7: DecreaseVideoGap(SDL_ModState);
      SDLK_8: IncreaseVideoGap(SDL_ModState);
      SDLK_9: DecreaseGAP(SDL_ModState);
      SDLK_0: IncreaseGAP(SDL_ModState);
      SDLK_KP_PLUS: IncreaseAllNoteTones(SDL_ModState);
      SDLK_KP_MINUS: DecreaseAllNoteTones(SDL_ModState);
      SDLK_SLASH, SDLK_HASH, SDLK_KP_DIVIDE: DivideOrJoinNotes(SDL_ModState);
      SDLK_F4: EnterTextEditMode(SDL_ModState);
      SDLK_F5: EnterBPMEditMode(SDL_ModState);
      SDLK_F6: EnterPianoEditMode(SDL_ModState);
      SDLK_F7: if (SDL_ModState = 0) and not Repeated then
        SetMicrophoneEnabled(not MicrophoneEnabled);
      SDLK_SPACE: PlayNote(SDL_ModState);
      SDLK_RETURN: ToggleTextEditMode(SDL_ModState);
      SDLK_DELETE: DeleteNotes(SDL_ModState);
      SDLK_PERIOD: HandleMoveTextRight(SDL_ModState);
      SDLK_RIGHT: HandleMoveRight(SDL_ModState);
      SDLK_LEFT: HandleMoveLeft(SDL_ModState);
      SDLK_DOWN: HandleDownKey(SDL_ModState);
      SDLK_UP: HandleUpKey(SDL_ModState);
      end; // case
    end;
  end; // if
end;

      // SDLK_S: HandleSaveSong
procedure TScreenEditSub.HandleSaveSong(SDL_ModState: word);
var
  TimingErrors: UTF8String;
  SaveRelative: boolean;
begin
  SaveRelative := (SDL_ModState = KMOD_LSHIFT);
  PendingSaveRelative := SaveRelative;

  if CheckTimingSyntaxErrors(TimingErrors) then
  begin
    if TimingErrors <> '' then
      ScreenPopupError.ShowPopup(
        TimingErrors,
        [Language.Translate('EDIT_INFO_TIMING_SAVE_ANYWAY'),
         Language.Translate('EDIT_INFO_TIMING_GO_TO_ERROR'),
         Language.Translate('SONG_MENU_CANCEL')],
        OnSaveTimingErrorChoice,
        Self,
        1,
        2);
    Exit;
  end;

  SaveSongToFile(SaveRelative);
end;


      // SDLK_I: SetPreviewStart
procedure TScreenEditSub.SetPreviewStart(SDL_ModState: word);
// set PreviewStart tag
var
  LineIndex: Integer;
begin
  CopyToUndo;
  if SDL_ModState and KMOD_SHIFT <> 0 then
  begin
    if (CurrentSong.HasPreview) and
        (CurrentTrack = MedleyNotes.Preview.track) and
        (CurrentSong.Tracks[CurrentTrack].CurrentLine = MedleyNotes.Preview.line) and
        (CurrentNote[CurrentTrack] = MedleyNotes.Preview.note) and
        (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsStartPreview) then
    begin
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsStartPreview := false;
      CurrentSong.PreviewStart := 0;
      CurrentSong.HasPreview := false;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_PREVIEW_CLEARED');
    end
    else
    begin
      // clear old IsStartPreview flag
      CurrentSong.Tracks[MedleyNotes.Preview.track].Lines[MedleyNotes.Preview.line].Notes[MedleyNotes.Preview.note].IsStartPreview := false;

      // set preview start
      CurrentSong.PreviewStart := Round(GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat) * 100) / 100;
      CurrentSong.HasPreview := CurrentSong.PreviewStart >= 0.0;
      if (CurrentSong.HasPreview) then
      begin
        MedleyNotes.Preview.track := CurrentTrack;
        MedleyNotes.Preview.line := CurrentSong.Tracks[CurrentTrack].CurrentLine;
        MedleyNotes.Preview.note := CurrentNote[CurrentTrack];
        CurrentSong.Tracks[MedleyNotes.Preview.track].Lines[MedleyNotes.Preview.line].Notes[MedleyNotes.Preview.note].IsStartPreview := true;
        Text[TextInfo].Text := Format(Language.Translate('EDIT_INFO_PREVIEW_SET'), [CurrentSong.PreviewStart]);
      end
      else
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsStartPreview := false;

      end;
    end;
  end
  else if InRange(CurrentSong.PreviewStart, 0.0, AudioPlayback.Length) then
  begin
    if SDL_ModState = KMOD_LALT then
    begin // jump and play
      // simulate sentence switch to clear props
      PreviousSentence;

      CurrentSong.Tracks[CurrentTrack].CurrentLine := 0; // update lyric

      Text[TextInfo].Text := Language.Translate('EDIT_INFO_JUMPTO_PREVIEW_AND_PLAY') + ' (' + FloatToStr(CurrentSong.PreviewStart) + ' s)';
      PlayStopTime := AudioPlayback.Length;
      PlaySentence := true;
      AudioPlayback.Position := CurrentSong.PreviewStart;
      AudioPlayback.Play;

      // play video in sync if visible
      if (fCurrentVideo <> nil) then UpdateVideoPosition(AudioPlayback.Position);
    end
    else if SDL_ModState = 0 then
    begin // jump to preview start
      // simulate sentence switch to clear props
      PreviousSentence;

      CurrentBeat := Round(GetMidBeat(CurrentSong.PreviewStart - (CurrentSong.GAP) / 1000));
      LineIndex := 0;
      while (LineIndex <= CurrentSong.Tracks[CurrentTrack].High) and (CurrentBeat > CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].EndBeat) do
        Inc(LineIndex);

      if LineIndex <= High(CurrentSong.Tracks[CurrentTrack].Lines) then
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
        CurrentSong.Tracks[CurrentTrack].CurrentLine := LineIndex;

        // finding the right note
        CurrentNote[CurrentTrack] := 0;
        while (CurrentNote[CurrentTrack] <= CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote) and (CurrentBeat > CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[CurrentNote[CurrentTrack]].EndBeat) do
          Inc(CurrentNote[CurrentTrack]);

        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
        EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
        EditorLyrics[CurrentTrack].Selected := 0;

        Text[TextInfo].Text := Language.Translate('EDIT_INFO_JUMPTO_PREVIEW') + ' (' + FloatToStr(CurrentSong.PreviewStart) + ' s)';
      end;
    end;
  end
  else Text[TextInfo].Text := Language.Translate('EDIT_INFO_NO_PREVIEW');
  Exit;
end;

      // SDLK_A: SetMedleyTags
procedure TScreenEditSub.SetMedleyTags(SDL_ModState: word);
// set Medley tags
begin
  CopyToUndo;
  if CurrentSong.Relative then
  begin
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_RELATIVE_UNSUPPORTED');
    Exit;
  end;

  if CurrentSong.isDuet then
  begin
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_DUET_UNSUPPORTED');
    Exit;
  end;

  MedleyNotes.isCustom := true;
  CurrentSong.Medley.Source := msTag;
  if SDL_ModState = KMOD_LSHIFT then // medley end note
  begin
    if MedleyNotes.isEnd then // if end is already set
    begin
      if (CurrentSong.Tracks[CurrentTrack].CurrentLine = MedleyNotes.end_.line) and (CurrentNote[CurrentTrack] = MedleyNotes.end_.note) then
      begin // current note is medley end, so clear it
        MedleyNotes.isEnd := false;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsMedley := false;
        Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_END_CLEARED');
      end else // otherwise, clear old medley end flag and set medley end flag to current note
      begin
        if (MedleyNotes.isStart) and
           (MedleyNotes.start.line < CurrentSong.Tracks[CurrentTrack].CurrentLine) then // ensure that medley start is set and is earlier than medley end
        begin
          CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsMedley := true;
          if (Length(CurrentSong.Tracks[CurrentTrack].Lines) > MedleyNotes.end_.line) and
            (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes) > MedleyNotes.end_.note) then
            CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes[MedleyNotes.end_.note].IsMedley := false;
          MedleyNotes.end_.line := CurrentSong.Tracks[CurrentTrack].CurrentLine;
          MedleyNotes.end_.note := CurrentNote[CurrentTrack];
          Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_END_SET') + ' (' + FloatToStr(GetMedleyLength) + ' s)';
        end
        else
        begin
          if (MedleyNotes.isStart) then
            Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_END_AFTER_MEDLEY_START')
          else
            Text[TextInfo].Text := Language.Translate('EDIT_INFO_SET_MEDLEY_START_FIRST');
        end;
      end;
    end else // end is not set yet
    begin
    if (MedleyNotes.isStart) and
      (MedleyNotes.start.line < CurrentSong.Tracks[CurrentTrack].CurrentLine) then // ensure that medley start is set and is earlier than medley end
      begin
        MedleyNotes.isEnd := true;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsMedley := true;
        MedleyNotes.end_.line := CurrentSong.Tracks[CurrentTrack].CurrentLine;
        MedleyNotes.end_.note := CurrentNote[CurrentTrack];
        Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_END_SET') + ' (' + FloatToStr(GetMedleyLength) + ' s)';
      end
      else
      begin
        if (MedleyNotes.isStart) then
          Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_END_AFTER_MEDLEY_START')
        else
          Text[TextInfo].Text := Language.Translate('EDIT_INFO_SET_MEDLEY_START_FIRST');
      end;
    end;
  end else
  begin // medley start note
    if MedleyNotes.isStart then
    begin
      if (CurrentSong.Tracks[CurrentTrack].CurrentLine = MedleyNotes.start.line) and (CurrentNote[CurrentTrack] = MedleyNotes.start.note) then
      begin
        MedleyNotes.isStart := false;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsMedley := false;
        Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_START_CLEARED');
      end else
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsMedley := true;
        if (Length(CurrentSong.Tracks[CurrentTrack].Lines) > MedleyNotes.start.line) and
          (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes) > MedleyNotes.start.note) then
          CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes[MedleyNotes.start.note].IsMedley := false;
        MedleyNotes.start.line := CurrentSong.Tracks[CurrentTrack].CurrentLine;
        MedleyNotes.start.note := CurrentNote[CurrentTrack];
        Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_START_SET') + ifthen(MedleyNotes.isEnd, '(' + FloatToStr(GetMedleyLength) + ' s)', '');
      end;
    end else
    begin
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].IsMedley := true;
      MedleyNotes.isStart := true;
      MedleyNotes.start.line := CurrentSong.Tracks[CurrentTrack].CurrentLine;
      MedleyNotes.start.note := CurrentNote[CurrentTrack];
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_START_SET');
    end;
  end;

  Exit;
end;

      // SDLK_J: Jump
procedure TScreenEditSub.Jump(SDL_ModState: word);
// jump to Medley tags
var
  R: real;
begin
  if CurrentSong.Relative then
  begin
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_RELATIVE_UNSUPPORTED');
    Exit;
  end;

  if CurrentSong.isDuet then
  begin
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_MEDLEY_DUET_UNSUPPORTED');
    Exit;
  end;

  //Medley End Note
  if (SDL_ModState = KMOD_LSHIFT) then
  begin
    if (MedleyNotes.IsEnd) then
    begin
      // simulate sentence switch to clear props
      PreviousSentence;

      if (Length(CurrentSong.Tracks[CurrentTrack].Lines) > MedleyNotes.end_.line) and
            (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes) > MedleyNotes.end_.note) then
      begin
        CurrentSong.Tracks[CurrentTrack].CurrentLine := MedleyNotes.end_.line;
        CurrentNote[CurrentTrack] := MedleyNotes.end_.note;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;

        EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
        EditorLyrics[CurrentTrack].Selected := 0;
        Text[TextInfo].Text := Language.Translate('EDIT_INFO_JUMPTO_MEDLEY_END') + ' (' + Language.Translate('EDIT_DURATION') + ' ' + FloatToStr(GetMedleyLength) + ' s)';
      end;
    end
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_NO_MEDLEY_END');
  end;

  if (SDL_ModState = 0) then
  begin
    if (MedleyNotes.IsStart) then
    begin
      // simulate sentence switch to clear props
      PreviousSentence;

      if (Length(CurrentSong.Tracks[CurrentTrack].Lines)> MedleyNotes.start.line) and
          (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes) > MedleyNotes.start.note) then
      begin
        CurrentSong.Tracks[CurrentTrack].CurrentLine := MedleyNotes.start.line;
        CurrentNote[CurrentTrack] := MedleyNotes.start.note;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;

        EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
        EditorLyrics[CurrentTrack].Selected := 0;
        Text[TextInfo].Text := Language.Translate('EDIT_INFO_JUMPTO_MEDLEY_START') + ' (' + Language.Translate('EDIT_DURATION') + ' ' + FloatToStr(GetMedleyLength) + ' s)';
      end;
    end
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_NO_MEDLEY_START');
  end;

  if (SDL_ModState = KMOD_LALT) then
  begin
    // simulate sentence switch to clear props
    PreviousSentence;

    if (MedleyNotes.isStart and MedleyNotes.isEnd) and
      (MedleyNotes.start.line < MedleyNotes.end_.line) and
      (Length(CurrentSong.Tracks[CurrentTrack].Lines) > MedleyNotes.end_.line) and
      (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes) > MedleyNotes.end_.note) and
      (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes) > MedleyNotes.start.note) then
    begin
      R := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes[MedleyNotes.start.note].StartBeat);
      if InRange(R, 0.0, AudioPlayback.Length) then
      begin
        AudioPlayback.Position:= R;
        PlayStopTime := GetTimeFromBeat(
          CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes[MedleyNotes.end_.note].StartBeat +
          CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes[MedleyNotes.end_.note].Duration);
        PlaySentence := true;
        AudioPlayback.Play;

        // play video in sync if visible
        if (fCurrentVideo <> nil) then UpdateVideoPosition(AudioPlayback.Position);
        Text[TextInfo].Text := Language.Translate('EDIT_INFO_JUMPTO_MEDLEY_AND_PLAY');
      end;
    end
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_NO_MEDLEY_SECTION');
  end;

  Exit;
end;

function TScreenEditSub.GetPreviewPosition: real;
begin
  if MidiSyncToAudio then
    Result := AudioPlayback.Position
  else
    Result := USTime.GetTime - MidiTime + MidiStart;
end;

function TScreenEditSub.VolumeToVelocity(Volume: Integer): Byte;
begin
  Result := Round(EnsureRange(Volume, 0, 100) * 127 / 100);
end;

procedure TScreenEditSub.ScheduleCueNote(LineIndex, NoteIndex: Integer; StartTime, StopTime: real; IncludeMidi, IncludeClick: boolean);
var
  NoteStart: real;
  NoteStop:  real;
  MidiPitch: Byte;
begin
  if not Assigned(MidiOut) or
     (LineIndex < 0) or (LineIndex > CurrentSong.Tracks[CurrentTrack].High) or
     (NoteIndex < 0) or (NoteIndex > CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote) then
    Exit;

  with CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex] do
  begin
    NoteStart := GetTimeFromBeat(StartBeat);
    NoteStop := GetTimeFromBeat(StartBeat + Duration);
    MidiPitch := GetMidiPitch(Tone);
  end;

  if (NoteStop <= StartTime) or (NoteStart >= StopTime) then
    Exit;

  if IncludeClick and (NoteStart >= StartTime) and (NoteStart < StopTime) then
    MidiOut.QueueClick(VolumeToVelocity(SelectsS[VolumeClickSlideId].SelectedOption), NoteStart);

  if IncludeMidi then
  begin
    if NoteStart < StartTime then
      NoteStart := StartTime;
    if NoteStop > StopTime then
      NoteStop := StopTime;
    if NoteStop > NoteStart then
    begin
      MidiOut.QueueNoteOn(MidiPitch, VolumeToVelocity(SelectsS[VolumeMidiSlideId].SelectedOption), NoteStart);
      MidiOut.QueueNoteOff(MidiPitch, NoteStop);
    end;
  end;
end;

procedure TScreenEditSub.ScheduleCueRange(StartLine, StopLine: Integer; StartTime, StopTime: real; IncludeMidi, IncludeClicks: boolean);
var
  LineIndex: Integer;
  NoteIndex: Integer;
begin
  if StartLine < 0 then
    StartLine := 0;
  if StopLine > CurrentSong.Tracks[CurrentTrack].High then
    StopLine := CurrentSong.Tracks[CurrentTrack].High;
  if StopLine < StartLine then
    StopLine := StartLine;

  for LineIndex := StartLine to StopLine do
    for NoteIndex := 0 to CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote do
      ScheduleCueNote(LineIndex, NoteIndex, StartTime, StopTime, IncludeMidi, IncludeClicks);
end;

procedure TScreenEditSub.ScheduleCuePlayback(StartTime, StopTime: real; StartLine, StopLine: Integer; IncludeMidi, IncludeClicks, SyncToAudio: boolean);
begin
  MidiTime := USTime.GetTime;
  MidiStart := StartTime;
  MidiStop := StopTime;
  MidiSyncToAudio := SyncToAudio;
  CueStartLine := StartLine;
  CueStopLine := StopLine;
  CueNoteIndex := -1;
  CueIncludeMidi := IncludeMidi;
  CueIncludeClicks := IncludeClicks;

  if Assigned(MidiOut) then
  begin
    MidiOut.Stop;
    MidiOut.SetPosition(StartTime);
    MidiOut.SetVolume(1.0);
  end;
  ScheduleCueRange(StartLine, StopLine, StartTime, StopTime, IncludeMidi, IncludeClicks);
end;

procedure TScreenEditSub.ScheduleCueNotePlayback(StartTime, StopTime: real; IncludeMidi, IncludeClick, SyncToAudio: boolean);
begin
  ScheduleCuePlayback(StartTime, StopTime,
    CurrentSong.Tracks[CurrentTrack].CurrentLine,
    CurrentSong.Tracks[CurrentTrack].CurrentLine,
    false, false, SyncToAudio);
  CueNoteIndex := CurrentNote[CurrentTrack];
  CueIncludeMidi := IncludeMidi;
  CueIncludeClicks := IncludeClick;
  ScheduleCueNote(CurrentSong.Tracks[CurrentTrack].CurrentLine, CurrentNote[CurrentTrack],
    StartTime, StopTime, IncludeMidi, IncludeClick);
end;

procedure TScreenEditSub.PlayScheduledCue;
begin
  if (CueIncludeMidi or CueIncludeClicks) and Assigned(MidiOut) then
    MidiOut.Play;
  CuePlaybackActive := true;
end;

procedure TScreenEditSub.RescheduleCuePlayback(TimingChanged: boolean);
var
  Position: real;
  OldLine, LineIndex, NoteIndex: integer;
begin
  if not CuePlaybackActive then
    Exit;

  if (CueStartLine < 0) or (CueStopLine < CueStartLine) or
     (CueStopLine > CurrentSong.Tracks[CurrentTrack].High) or
     ((CueNoteIndex >= 0) and
      (CueNoteIndex > CurrentSong.Tracks[CurrentTrack].Lines[CueStartLine].HighNote)) then
  begin
    StopPreviewPlayback;
    Exit;
  end;

  // Keep the music clock running and retime the remaining part of the same
  // preview from its saved song scope after GAP, BPM or volume changes.
  Position := GetPreviewPosition;
  if CueNoteIndex >= 0 then
    MidiStop := GetTimeFromBeat(
      CurrentSong.Tracks[CurrentTrack].Lines[CueStartLine].Notes[CueNoteIndex].EndBeat)
  else
    MidiStop := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CueStopLine].EndBeat);
  if MidiSyncToAudio then
    PlayStopTime := MidiStop;

  if TimingChanged then
  begin
    CurrentBeat := Floor(GetMidBeat(Position - CurrentSong.GAP / 1000));
    LineIndex := CueStartLine;
    while (LineIndex < CueStopLine) and
          (CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].EndBeat < CurrentBeat) do
      Inc(LineIndex);
    NoteIndex := Max(0, CueNoteIndex);
    if CueNoteIndex < 0 then
      while (NoteIndex < CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote) and
            (CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex + 1].StartBeat < CurrentBeat) do
        Inc(NoteIndex);
    OldLine := CurrentSong.Tracks[CurrentTrack].CurrentLine;
    CurrentSong.Tracks[CurrentTrack].Lines[OldLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
    CurrentSong.Tracks[CurrentTrack].CurrentLine := LineIndex;
    CurrentNote[CurrentTrack] := NoteIndex;
    CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex].Color := P1_INVERTED;
    if OldLine <> LineIndex then
    begin
      EditorLyrics[CurrentTrack].AddLine(CurrentTrack, LineIndex);
      ShowInteractiveBackground;
      GoldenRec.KillAll;
    end;
    EditorLyrics[CurrentTrack].Selected := NoteIndex;
  end;

  if Position >= MidiStop then
  begin
    StopPreviewPlayback;
    Exit;
  end;

  if Assigned(MidiOut) then
  begin
    MidiOut.Stop;
    MidiOut.SetPosition(Position); // clears queued events and sounding notes
  end;
  MidiStart := Position;
  MidiTime := USTime.GetTime;
  if CueNoteIndex >= 0 then
    ScheduleCueNote(CueStartLine, CueNoteIndex, Position, MidiStop,
      CueIncludeMidi, CueIncludeClicks)
  else
    ScheduleCueRange(CueStartLine, CueStopLine, Position, MidiStop,
      CueIncludeMidi, CueIncludeClicks);
  PlayScheduledCue;
end;

procedure TScreenEditSub.UpdateMidiPitchOffset;
var
  TrackIndex: Integer;
  LineIndex: Integer;
  NoteIndex: Integer;
  MinTone: Integer;
  MaxTone: Integer;
  FoundTone: Boolean;
begin
  FoundTone := false;
  MinTone := High(Integer);
  MaxTone := Low(Integer);

  for TrackIndex := 0 to High(CurrentSong.Tracks) do
    for LineIndex := 0 to High(CurrentSong.Tracks[TrackIndex].Lines) do
      for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
        with CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex] do
        begin
          FoundTone := true;
          if Tone < MinTone then
            MinTone := Tone;
          if Tone > MaxTone then
            MaxTone := Tone;
        end;

  EditorMidiPitchOffset := EditorMidiToneOffset;
  if FoundTone and (MinTone >= EditorMidiMinPitch) and (MaxTone <= EditorMidiMaxPitch) and
     ((MaxTone + EditorMidiToneOffset > EditorMidiMaxPitch) or
      ((MinTone >= EditorMidiVocalLow) and (MaxTone <= EditorMidiVocalHigh) and
       (MaxTone + EditorMidiToneOffset > EditorMidiVocalHigh))) then
    EditorMidiPitchOffset := 0;
end;

function TScreenEditSub.GetMidiPitch(NoteTone: Integer): Byte;
var
  Pitch: Integer;
begin
  Pitch := NoteTone + EditorMidiPitchOffset;
  if Pitch < EditorMidiMinPitch then
    Pitch := EditorMidiMinPitch
  else if Pitch > EditorMidiMaxPitch then
    Pitch := EditorMidiMaxPitch;

  Result := Pitch;
end;

procedure TScreenEditSub.StopMidiPlayback;
begin
  PlaySentenceMidi := false;
  PlayOneMidi := false;
  MidiSyncToAudio := false;
  CuePlaybackActive := false;

  if Assigned(MidiOut) then
  begin
    MidiOut.StopAll;
    MidiOut.Stop;
  end;
end;

procedure TScreenEditSub.StopPreviewPlayback;
begin
  ManualPreviewNavigation := false;
  AudioPlayback.Stop;
  StopMidiPlayback;
  PlaySentence := false;
  PlayOne := false;
  PlayVideo := false;
  StopVideoPreview;
end;

procedure TScreenEditSub.ReloadSong(SDL_ModState: word);
//reload
begin
  AudioPlayback.Stop;
  StopMidiPlayback;
  FreeAndNil(MidiOut);

  OnShow;
  Text[TextInfo].Text := Language.Translate('EDIT_INFO_SONG_RELOADED');
end;

      // SDLK_D: HandleDivideBPM; or ToggleDuet;
procedure TScreenEditSub.HandleDivideBPM(SDL_ModState: word);
begin
  // Divide lengths by 2
  if (SDL_ModState = KMOD_LSHIFT) then
  begin
    CopyToUndo(true);
    DivideBPM;
    ShowInteractiveBackground;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_DIVIDED_BPM');
    Exit;
  end;
end;

procedure TScreenEditSub.ToggleDuet(SDL_ModState: word);
begin
  // create duet or convert duet to normal song
  if (SDL_ModState = KMOD_LCTRL or KMOD_LSHIFT) then
  begin
    StopPreviewPlayback;
    if (CurrentSong.isDuet) then
    begin
      MakeSolo;
      FixTimings;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_CONVERTED_TO_SOLO');
    end
    else
    begin
      MakeDuet;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_CONVERTED_TO_DUET');
    end;
  end;
end;

      // SDLK_M: HandleMultiplyBPM;
procedure TScreenEditSub.HandleMultiplyBPM(SDL_ModState: word);
begin
  // Multiply lengths by 2
  if (SDL_ModState = KMOD_LSHIFT) then
  begin
    CopyToUndo(true);
    MultiplyBPM;
    ShowInteractiveBackground;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_MULTIPLIED_BPM');
    Exit;
  end;
end;

      // SDLK_C: CapitalizeLyrics;
procedure TScreenEditSub.CapitalizeLyrics(SDL_ModState: word);
begin
  // Capitalize letter at the beginning of line
  if SDL_ModState = 0 then
    begin
    CopyToUndo;
    LyricsCapitalize;
    EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
    EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_CAPITALIZATION_CORRECTED');
    end;

  // Correct spaces
  if SDL_ModState = KMOD_LSHIFT then
    begin
      CopyToUndo;
      LyricsCorrectSpaces;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_SPACES_CORRECTED');
    end;

  // Copy sentence
  if SDL_ModState = KMOD_LCTRL then
  begin
    MarkCopySrc;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_MARKED_FOR_COPY');
  end;

  Exit;
end;

      // SDLK_V: HandleVideo; HandlePaste;
procedure TScreenEditSub.HandleVideo(SDL_ModState: word);
begin
  if (SDL_ModState = 0) or (SDL_ModState = KMOD_LALT) then // play current line/remainder of song with video
  begin
    StopPreviewPlayback;
    Statics[BackgroundImageId].Visible := false;
    StopVideoPreview;
    AudioPlayback.Stop;
    PlayVideo := true;
    PlaySentenceMidi := false;
    StopVideoPreview();
    with CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine] do
    begin
      Notes[CurrentNote[CurrentTrack]].Color := 1;
      CurrentNote[CurrentTrack] := 0;
      AudioPlayback.Position := GetTimeFromBeat(Notes[0].StartBeat);
      PlayStopTime := ifthen(SDL_ModState = KMOD_LALT,
                            GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].High].EndBeat),
                            GetTimeFromBeat(Notes[High(Notes)].EndBeat));
    end;
    ScheduleCuePlayback(AudioPlayback.Position, PlayStopTime,
      CurrentSong.Tracks[CurrentTrack].CurrentLine,
      ifthen(SDL_ModState = KMOD_LALT,
        CurrentSong.Tracks[CurrentTrack].High,
        CurrentSong.Tracks[CurrentTrack].CurrentLine),
      false, true, true);
    PlaySentence := true;
    AudioPlayback.Play;
    PlayScheduledCue;
    StartVideoPreview();
    Statics[BackgroundImageId].Visible :=
      (not Assigned(fCurrentVideo)) and
      (not Statics[BackgroundImageId].Texture.IsEmpty);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SONG');
  end;
end;

procedure TScreenEditSub.HandlePaste(SDL_ModState: word);
begin
  // paste notes + text (enforce length of src line)
  if SDL_ModState = KMOD_LCTRL then
  begin
    CopyToUndo;
    CopySentence(CopySrc.track, CopySrc.line, CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine, true, true, true);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PASTE_SENTENCE');
  end;

  // paste text only (use minimum of src and dst length)
  if SDL_ModState = KMOD_LCTRL + KMOD_LSHIFT then
  begin
    CopyToUndo;
    CopySentence(CopySrc.track, CopySrc.line, CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine, true, false, false);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PASTE_TEXT');
  end;

  // paste notes only (use minimum of src and dst length)
  if SDL_ModState = KMOD_LCTRL + KMOD_LALT then
  begin
    CopyToUndo;
    CopySentence(CopySrc.track, CopySrc.line, CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine, false, true, false);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PASTE_NOTES');
  end;

  // paste notes + text (use minimum of src and dst length)
  if SDL_ModState = KMOD_LCTRL + KMOD_LSHIFT + KMOD_LALT then
  begin
    CopyToUndo;
    CopySentence(CopySrc.track, CopySrc.line, CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine, true, true, false);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PASTE_TEXT_NOTES');
  end;

  GoldenRec.KillAll;
  ShowInteractiveBackground;
end;

      // SDLK_T: HandleFixTimings;
procedure TScreenEditSub.HandleFixTimings(SDL_ModState: word);
begin
  // Fixes timings between sentences
  CopyToUndo;
  FixTimings;
  Text[TextInfo].Text := Language.Translate('EDIT_INFO_FIX_TIMINGS');
  Exit;
end;

      // SDLK_P: PlaySentence;
procedure TScreenEditSub.HandlePlaySentence(SDL_ModState: word);
var
  R: real;
  IncludeSynth, IncludeAudio: boolean;
begin
  case SDL_ModState of
    0, KMOD_LSHIFT, KMOD_LSHIFT or KMOD_LCTRL, KMOD_LALT,
    KMOD_LSHIFT or KMOD_LALT, KMOD_LSHIFT or KMOD_LCTRL or KMOD_LALT: ;
    else Exit;
  end;
  StopPreviewPlayback;
  if SDL_ModState = 0 then
  begin
    // Play Sentence
    AudioPlayback.Stop;
    PlayVideo := false;
    StopVideoPreview;
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
    CurrentNote[CurrentTrack] := 0;
    R := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat);
    if R <= AudioPlayback.Length then
    begin
      AudioPlayback.Position := R;
      PlayStopTime := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat);
      PlaySentence := true;
      ScheduleCuePlayback(R, PlayStopTime,
        CurrentSong.Tracks[CurrentTrack].CurrentLine,
        CurrentSong.Tracks[CurrentTrack].CurrentLine,
        false, true, true);
      AudioPlayback.Play;
      PlayScheduledCue;
    end;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE_AUDIO');
  end
  else if SDL_ModState = KMOD_LSHIFT then
  begin
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
    CurrentNote[CurrentTrack] := 0;
    PlaySentenceMidi := true;
    PlayVideo := false;
    StopVideoPreview;
    ScheduleCuePlayback(
      GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat),
      GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat),
      CurrentSong.Tracks[CurrentTrack].CurrentLine,
      CurrentSong.Tracks[CurrentTrack].CurrentLine,
      true, false, false);
    PlayScheduledCue;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE_MIDI');
  end
  else if SDL_ModState = KMOD_LSHIFT or KMOD_LCTRL then
  begin
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
    CurrentNote[CurrentTrack] := 0;
    PlaySentenceMidi := true;
    PlayVideo := false;
    StopVideoPreview;
    ScheduleCuePlayback(
      GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat),
      GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat),
      CurrentSong.Tracks[CurrentTrack].CurrentLine,
      CurrentSong.Tracks[CurrentTrack].CurrentLine,
      true, true, true);
    PlaySentence := true;
    AudioPlayback.Stop;
    AudioPlayback.Position := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat)+0{-0.10};
    PlayStopTime := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat)+0;
    AudioPlayback.Play;
    PlayScheduledCue;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE_AUDIO_AND_MIDI');
  end
  else if (SDL_ModState = KMOD_LALT) or
          (SDL_ModState = (KMOD_LSHIFT or KMOD_LALT)) or
          (SDL_ModState = (KMOD_LSHIFT or KMOD_LCTRL or KMOD_LALT)) then
  begin
    IncludeSynth := (SDL_ModState and KMOD_LSHIFT) <> 0;
    IncludeAudio := not IncludeSynth or ((SDL_ModState and KMOD_LCTRL) <> 0);
    AudioPlayback.Stop;
    StopMidiPlayback;
    PlayOne := false;
    PlaySentence := false;
    PlayVideo := false;
    StopVideoPreview;
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
    CurrentNote[CurrentTrack] := 0;
    R := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat);
    PlayStopTime := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].High].EndBeat);
    if not IncludeAudio or (R <= AudioPlayback.Length) then
    begin
      ScheduleCuePlayback(R, PlayStopTime,
        CurrentSong.Tracks[CurrentTrack].CurrentLine,
        CurrentSong.Tracks[CurrentTrack].High,
        IncludeSynth, IncludeAudio, IncludeAudio);
      PlaySentenceMidi := IncludeSynth and Assigned(MidiOut);
      PlaySentence := IncludeAudio;
      if IncludeAudio then
      begin
        AudioPlayback.Position := R;
        AudioPlayback.Play;
      end;
      PlayScheduledCue;
    end;
    if IncludeSynth and IncludeAudio then
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE_AUDIO_AND_MIDI_ONWARDS')
    else if IncludeSynth then
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE_MIDI_ONWARDS')
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE_AUDIO_ONWARDS');
  end;
  Exit;
end;

      // SDLK_G: SetGoldenNote;
procedure TScreenEditSub.SetGoldenNote(SDL_ModState: word);
// Golden Note: normal -> golden -> rap golden -> normal
begin
  case CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType of
    ntGolden:    SetNoteType(ntRapGolden, SDL_ModState);
    ntRapGolden: SetNoteType(ntNormal, SDL_ModState);
    else         SetNoteType(ntGolden, SDL_ModState);
  end;
end;

      // SDLK_F: SetFreestyleNote;
procedure TScreenEditSub.SetFreestyleNote(SDL_ModState: word);
// Freestyle Note: normal -> freestyle -> rap -> normal
begin
  case CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType of
    ntFreestyle: SetNoteType(ntRap, SDL_ModState);
    ntRap:       SetNoteType(ntNormal, SDL_ModState);
    else         SetNoteType(ntFreestyle, SDL_ModState);
  end;
end;

// sets the current note to NoteType, or with Shift every note of the current line
procedure TScreenEditSub.SetNoteType(NoteType: TNoteType; SDL_ModState: word);
const
  Names: array[TNoteType] of string = ('FREESTYLE', 'NORMAL', 'GOLDEN', 'RAP', 'RAPGOLDEN');
var
  N: integer;
begin
  CopyToUndo;
  with CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine] do
    if (SDL_ModState and (KMOD_LSHIFT or KMOD_RSHIFT)) <> 0 then
    begin
      for N := 0 to HighNote do
        Notes[N].NoteType := NoteType;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_SET_TO_' + Names[NoteType]);
    end
    else
    begin
      Notes[CurrentNote[CurrentTrack]].NoteType := NoteType;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_SET_TO_' + Names[NoteType]);
    end;
  UpdateLineBaseNote(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  ShowInteractiveBackground;
  GoldenRec.KillAll;

  // update lyrics
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
end;

      // SDLK_Z: Undo;
procedure TScreenEditSub.Undo(SDL_ModState: word);
// undo
begin
  if SDL_ModState = KMOD_LCTRL then
  begin
      CopyFromUndo;
      GoldenRec.KillAll;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_UNDO');
  end;
  ShowInteractiveBackground;
end;

    // SDLK_ESCAPE: LeaveScope
procedure TScreenEditSub.LeaveScope(SDL_ModState: word);
begin
  if length(UndoLines) > 0 then
    ScreenPopupcheck.ShowPopup(Language.Translate('EDIT_INFO_EXIT'), OnExit, nil, false)
  else
  begin
    StopPreviewPlayback;
    FadeTo(@ScreenSong);
  end;
end;

      // SDLK_TAB: ShowPopupHelp;
procedure TScreenEditSub.ShowPopupHelp(SDL_ModState: word);
begin
  ScreenPopupHelp.ShowPopup();
end;

      // SDLK_BACKQUOTE: IncreaseNoteLength;
procedure TScreenEditSub.IncreaseNoteLength(SDL_ModState: word);
begin
  // Increase Note Length (same as Alt + Right)
  CopyToUndo;
  Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration);
  if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
  begin
    Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_LENGTH_INCREASED');
  end;
  GoldenRec.KillAll;
  ShowInteractiveBackground;
end;

      // SDLK_EQUALS, HandleBPMIncrease; // for keyboards which produce the EQUALS symbol without SHIFT modifier
      // SDLK_PLUS: HandleBPMIncrease; // for keyboards which produce the PLUS symbol without SHIFT modifier
procedure TScreenEditSub.HandleBPMIncrease(SDL_ModState: word);
begin
  // Increase BPM
  CopyToUndo(true);
  if SDL_ModState = 0 then
  begin
    CurrentSong.BPM := Round((CurrentSong.BPM * 5) + 1) / 5; // (1/20)
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_BPM_INCREASED_BY') + ' 0.05';
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CurrentSong.BPM := CurrentSong.BPM + 4; // (1/1)
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_BPM_INCREASED_BY') + ' 1.0';
  end;
  if SDL_ModState = KMOD_LCTRL then
  begin
    CurrentSong.BPM := Round((CurrentSong.BPM * 25) + 1) / 25; // (1/100)
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_BPM_INCREASED_BY') + ' 0.01';
  end;
  RescheduleCuePlayback(true);
end;

      // SDLK_MINUS: HandleBPMDecrease;
procedure TScreenEditSub.HandleBPMDecrease(SDL_ModState: word);
begin
  // Decrease BPM
  CopyToUndo(true);
  if SDL_ModState = 0 then
  begin
    CurrentSong.BPM := Round((CurrentSong.BPM * 5) - 1) / 5;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_BPM_DECREASED_BY') + ' 0.05';
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CurrentSong.BPM := CurrentSong.BPM - 4;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_BPM_DECREASED_BY') + ' 1.0';
  end;
  if SDL_ModState = KMOD_LCTRL then
  begin
    CurrentSong.BPM := Round((CurrentSong.BPM * 25) - 1) / 25;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_BPM_DECREASED_BY') + ' 0.01';
  end;

  if CurrentSong.BPM < MIN_BPM then
    CurrentSong.BPM := MIN_BPM;
  RescheduleCuePlayback(true);
end;

      // SDLK_2, SDLK_3, SDLK_4, SDLK_5, SDLK_6: HandleExtendedCopyPaste;
procedure TScreenEditSub.HandleExtendedCopyPaste(SDL_ModState: word; PressedKey: Integer);
var
  DstTrack:     Integer;
  DstLine:      Integer;
  NumLines:     Integer;
  LineCount:    Integer;
begin
  DstTrack := CurrentTrack;
  DstLine := CurrentSong.Tracks[CurrentTrack].CurrentLine;
  NumLines := PressedKey - SDLK_0;
  // copy less lines if there are not enough src lines available
  NumLines := Min(NumLines, High(CurrentSong.Tracks[CopySrc.track].Lines) - CopySrc.line + 1);
  // copy less lines if there are not enough dst lines available
  NumLines := Min(NumLines, High(CurrentSong.Tracks[CurrentTrack].Lines) - DstLine + 1);

  for LineCount := 0 to NumLines - 1 do
  begin
    if (SDL_ModState = KMOD_LCTRL) then
    begin
      CopyToUndo;
      // paste notes + text (use src length, ignore dst length)
      CopySentence(CopySrc.track, CopySrc.line + LineCount, DstTrack, DstLine + LineCount, true, true, true);
      Text[TextInfo].Text := Format(Language.Translate('EDIT_INFO_PASTE_SENTENCE_N'), [NumLines]);
    end;
    if SDL_ModState = KMOD_LCTRL + KMOD_LSHIFT then
    begin
      CopyToUndo;
      // paste text only (use minimum of src and dst length)
      CopySentence(CopySrc.track, CopySrc.line + LineCount, DstTrack, DstLine + LineCount, true, false, false);
      Text[TextInfo].Text := Format(Language.Translate('EDIT_INFO_PASTE_TEXT_N'), [NumLines]);
    end;
    if SDL_ModState = KMOD_LCTRL + KMOD_LALT then
    begin
      CopyToUndo;
      // paste notes only (use minimum of src and dst length)
      CopySentence(CopySrc.track, CopySrc.line + LineCount, DstTrack, DstLine + LineCount, false, true, false);
      Text[TextInfo].Text := Format(Language.Translate('EDIT_INFO_PASTE_NOTES_N'), [NumLines]);
    end;
    if SDL_ModState = KMOD_LCTRL + KMOD_LSHIFT + KMOD_LALT then
    begin
      CopyToUndo;
      // paste notes + text (use minimum of src and dst length)
      CopySentence(CopySrc.track, CopySrc.line + LineCount, DstTrack, DstLine + LineCount, true, true, false);
      Text[TextInfo].Text := Format(Language.Translate('EDIT_INFO_PASTE_TEXT_NOTES_N'), [NumLines]);
    end;
  end;
  GoldenRec.KillAll;
  ShowInteractiveBackground;

  // does this insert additional 4 lines before the current line?
  {if SDL_ModState = KMOD_LCTRL + KMOD_LSHIFT + KMOD_LALT then
  begin
    CopyToUndo;
    CopySentences(CopySrc.track, CopySrc.line, CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine, 4);
    GoldenRec.KillAll;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_COPY_4_SENTENCES');
  end;}
end;

      // SDLK_7: DecreaseVideoGap
procedure TScreenEditSub.DecreaseVideoGap(SDL_ModState: word);
begin
  // Decrease VideoGap
  CopyToUndo;
  if SDL_ModState = 0 then
  begin
    CurrentSong.VideoGAP := (round(CurrentSong.VideoGAP*100) - 1) / 100;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_VIDEOGAP_DECREASED_BY') + ' 0.01';
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CurrentSong.VideoGAP := (round(CurrentSong.VideoGAP*100) - 10) / 100;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_VIDEOGAP_DECREASED_BY') + ' 0.1';
  end;
  if SDL_ModState = KMOD_LCTRL then
  begin
    CurrentSong.VideoGAP := (round(CurrentSong.VideoGAP*100) - 100) / 100;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_VIDEOGAP_DECREASED_BY') + ' 1.0';
  end;
end;

      // SDLK_8: IncreaseVideoGap;
procedure TScreenEditSub.IncreaseVideoGap(SDL_ModState: word);
begin
  // Increase VideoGap
  CopyToUndo;
  if SDL_ModState = 0 then
  begin
    CurrentSong.VideoGAP := (round(CurrentSong.VideoGAP*100) + 1) / 100;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_VIDEOGAP_INCREASED_BY') + ' 0.01 s';
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CurrentSong.VideoGAP := (round(CurrentSong.VideoGAP*100) + 10) / 100;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_VIDEOGAP_INCREASED_BY') + ' 0.1 s';
  end;
  if SDL_ModState = KMOD_LCTRL then
  begin
    CurrentSong.VideoGAP := (round(CurrentSong.VideoGAP*100) + 100) / 100;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_VIDEOGAP_INCREASED_BY') + ' 1.0 s';
  end;
end;

      // SDLK_9: DecreaseGAP
procedure TScreenEditSub.DecreaseGAP(SDL_ModState: word);
begin
  // Decrease GAP
  CopyToUndo(true);
  if SDL_ModState = 0 then
  begin
    CurrentSong.GAP := CurrentSong.GAP - 10;
    RescheduleCuePlayback(true);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_GAP_DECREASED_BY') + ' 10 ms';
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CurrentSong.GAP := CurrentSong.GAP - 1000;
    RescheduleCuePlayback(true);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_GAP_DECREASED_BY') + ' 1000 ms';
  end;
end;

      // SDLK_0: IncreaseGAP
procedure TScreenEditSub.IncreaseGAP(SDL_ModState: word);
begin
  // Increase GAP
  CopyToUndo(true);
  if SDL_ModState = 0 then
  begin
    CurrentSong.GAP := CurrentSong.GAP + 10;
    RescheduleCuePlayback(true);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_GAP_INCREASED_BY') + ' 10 ms';
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CurrentSong.GAP := CurrentSong.GAP + 1000;
    RescheduleCuePlayback(true);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_GAP_INCREASED_BY') + ' 1000 ms';
  end;
end;

      // SDLK_KP_PLUS: IncreaseAllNoteTones
procedure TScreenEditSub.IncreaseAllNoteTones(SDL_ModState: word);
begin
  // Increase tone of all notes
  CopyToUndo;
  if SDL_ModState = 0 then
  begin
    ChangeWholeTone(1);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_ALL_TONES_INCREASED_BY_SEMITONE');
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    ChangeWholeTone(12);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_ALL_TONES_INCREASED_BY_OCTAVE');
  end;
  GoldenRec.KillAll;
  ShowInteractiveBackground;
end;

      // SDLK_KP_MINUS: DecreaseAllNoteTones
procedure TScreenEditSub.DecreaseAllNoteTones(SDL_ModState: word);
begin
  // Decrease tone of all notes
  CopyToUndo;
  if SDL_ModState = 0 then
  begin
    ChangeWholeTone(-1);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_ALL_TONES_DECREASED_BY_SEMITONE');
  end;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    ChangeWholeTone(-12);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_ALL_TONES_DECREASED_BY_OCTAVE');
  end;
  GoldenRec.KillAll;
  ShowInteractiveBackground;
end;

      // SDLK_KP_DIVIDE is a temporary workaround for German keyboards
      //SDLK_SLASH, SDLK_HASH, SDLK_KP_DIVIDE: DivideOrJoinNotes;
procedure TScreenEditSub.DivideOrJoinNotes(SDL_ModState: word);
begin
  CopyToUndo;
  if SDL_ModState = 0 then
  begin
    // Start a new sentence with currently selected note
    if CurrentNote[CurrentTrack] > 0 then
    begin
      DivideSentence;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_DIVIDED');
    end;
    GoldenRec.KillAll;
  end;

  if SDL_ModState = KMOD_LSHIFT then
  begin
    // Join current with subsequent sentence
    if CurrentSong.Tracks[CurrentTrack].CurrentLine < CurrentSong.Tracks[CurrentTrack].High then
    begin
      JoinSentence;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINES_JOINED');
    end;
    GoldenRec.KillAll;
  end;

  if SDL_ModState = KMOD_LCTRL then
  begin
    // divide note
    DivideNote(false);
    EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
    EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_DIVIDED');
    GoldenRec.KillAll;
  end;
ShowInteractiveBackground;
end;

      // SDLK_F4: EnterTextEditMode
procedure TScreenEditSub.EnterTextEditMode(SDL_ModState: word);
begin
  StopPreviewPlayback;
  // Enter Text Edit Mode
  LoadCurrentLyricForTextEdit(-1);
  TextEditMode := true;
  StartTextInput;
end;

      // SDLK_F5: EnterBPMEditMode
procedure TScreenEditSub.EnterBPMEditMode(SDL_ModState: word);
begin
  // Enter BPM Edit Mode
  BackupEditText := FloatToStr(CurrentSong.BPM / 4);
  CurrentEditText := BackupEditText;
  CurrentSlideId := BPMSlideId;
  TextPosition := LengthUTF8(BackupEditText);
  editLengthText := LengthUTF8(BackupEditText);
  BPMEditMode := true;
  StartTextInput;
end;

      // SDLK_F6: EnterPianoEditMode
procedure TScreenEditSub.EnterPianoEditMode(SDL_ModState: word);
begin
  // Enter Piano Edit Mode
  StopPreviewPlayback;
  PianoEditMode := true;
end;

      // SDLK_SPACE: PlayNote
procedure TScreenEditSub.PlayNote(SDL_ModState: word);
var
  IncludeAudio, IncludeMidi: boolean;
  NoteStart, NoteStop: real;
begin
  // Either Shift key previews the tone; Ctrl adds the song audio.
  if (SDL_ModState and KMOD_ALT) <> 0 then Exit;
  IncludeMidi := (SDL_ModState and KMOD_SHIFT) <> 0;
  IncludeAudio := (SDL_ModState = 0) or
      (IncludeMidi and ((SDL_ModState and KMOD_CTRL) <> 0));
  if not (IncludeAudio or IncludeMidi) then
    Exit;

  StopPreviewPlayback;
  // Only audio-backed previews may be stopped by the audio clock in Draw.
  PlayOne := IncludeAudio;
  PlayOneMidi := IncludeMidi and Assigned(MidiOut);

  with CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]] do
  begin
    NoteStart := GetTimeFromBeat(StartBeat);
    NoteStop := GetTimeFromBeat(StartBeat + Duration);
  end;
  PlayStopTime := NoteStop;

  if IncludeAudio then
  begin
    AudioPlayback.Position := NoteStart;
    AudioPlayback.Play;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_NOTE_AUDIO');
  end;

  ScheduleCueNotePlayback(NoteStart, NoteStop, IncludeMidi, false, IncludeAudio);
  PlayScheduledCue;
  if PlayOneMidi then
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_NOTE_MIDI');
end;

procedure TScreenEditSub.LoadCurrentLyricForTextEdit(CursorPosition: Integer);
begin
  BackupEditText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
  CurrentEditText := BackupEditText;
  editLengthText := LengthUTF8(CurrentEditText);
  CurrentSlideId := LyricSlideId;
  if CursorPosition < 0 then
    TextPosition := editLengthText
  else
    TextPosition := EnsureRange(CursorPosition, 0, editLengthText);
end;

function TScreenEditSub.GetInteractiveNoteIndex(InteractionIndex: Integer): Integer;
var
  NoteIndex: Integer;
begin
  Result := -1;
  for NoteIndex := 0 to High(InteractiveNoteId) do
  begin
    if InteractiveNoteId[NoteIndex] = InteractionIndex then
    begin
      Result := NoteIndex;
      Exit;
    end;
  end;
end;

procedure TScreenEditSub.CancelPendingNoteClick;
begin
  PendingNoteClick := false;
  PendingNoteClickIndex := -1;
end;

procedure TScreenEditSub.QueuePendingNoteClick(NoteIndex: Integer);
begin
  if SDL_GetTicks() < PendingNoteClickCooldownUntil then
    Exit;

  PendingNoteClick := true;
  PendingNoteClickTime := SDL_GetTicks() + 250;
  PendingNoteClickTrack := CurrentTrack;
  PendingNoteClickLine := CurrentSong.Tracks[CurrentTrack].CurrentLine;
  PendingNoteClickIndex := NoteIndex;
  PendingNoteClickModState := MouseDownModState;
end;

procedure TScreenEditSub.SelectNote(NoteIndex: Integer);
begin
  if (NoteIndex < 0) or
     (NoteIndex > CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote) then
    Exit;

  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
  CurrentNote[CurrentTrack] := NoteIndex;
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
  if TextEditMode then
    LoadCurrentLyricForTextEdit(-1);
end;

procedure TScreenEditSub.PlayPendingNoteClick;
begin
  if not PendingNoteClick then
    Exit;

  if SDL_GetTicks() < PendingNoteClickTime then
    Exit;

  if (PendingNoteClickTrack = CurrentTrack) and
     (PendingNoteClickLine = CurrentSong.Tracks[CurrentTrack].CurrentLine) and
     (PendingNoteClickIndex >= 0) and
     (PendingNoteClickIndex <= CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote) then
  begin
    SelectNote(PendingNoteClickIndex);
    PlayNote(PendingNoteClickModState);
  end;

  CancelPendingNoteClick;
end;

      // SDLK_RETURN: ToggleTextEditMode
procedure TScreenEditSub.ToggleTextEditMode(SDL_ModState: word);
var
  R: real;
  LineIndex:    Integer;
  NoteIndex:    Integer;
begin
    if Interaction =  TitleSlideId then
    begin
      BackupEditText := CurrentSong.Title;
      CurrentEditText := BackupEditText;
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := TitleSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      TitleEditMode := true;
      StartTextInput;
    end;

    if Interaction = ArtistSlideId then
    begin
      BackupEditText := CurrentSong.Artist;
      CurrentEditText := BackupEditText;
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := ArtistSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      ArtistEditMode := true;
      StartTextInput;
    end;

    if Interaction = LanguageSlideId then
    begin
      BackupEditText := ifthen(CurrentSong.Language <> 'Unknown', CurrentSong.Language, NOT_SET);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := LanguageSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      LanguageEditMode := true;
      StartTextInput;
    end;

    if Interaction = EditionSlideId then
    begin
      BackupEditText := ifthen(CurrentSong.Edition <> 'Unknown', CurrentSong.Edition, NOT_SET);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := EditionSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      EditionEditMode := true;
      StartTextInput;
    end;

    if Interaction = GenreSlideId then
    begin
      BackupEditText := ifthen(CurrentSong.Genre <> 'Unknown', CurrentSong.Genre, NOT_SET);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := GenreSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      GenreEditMode := true;
      StartTextInput;
    end;

    if Interaction = YearSlideId then
    begin
      BackupEditText := ifthen(CurrentSong.Year <> 0, IntToStr(CurrentSong.Year), NOT_SET);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := YearSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      YearEditMode := true;
      StartTextInput;
    end;

    if Interaction = CreatorSlideId then
    begin
      BackupEditText := ifthen(CurrentSong.Creator <> '', CurrentSong.Creator, NOT_SET);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := CreatorSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      CreatorEditMode := true;
      StartTextInput;
    end;

    // Interaction = 7 // Mp3SlideId
    // Interaction = 8 // CoverSlideId
    // Interaction = 9 // BackgroundSlideId
    // Interaction = 10 // VideoSlideId
    // Interaction = 11 // VideoGapSlideId

    if Interaction = BPMSlideId then
    begin
      BackupEditText := FloatToStr(CurrentSong.BPM / 4);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := BPMSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      BPMEditMode := true;
      StartTextInput;
    end;

    // Interaction = 13 // GAPSlideId
    // Interaction = 14 // StartTagSlideId
    // Interaction = 15 // EndTagSlideId
    // Interaction = 16 // PreviewSlideId
    // Interaction = 17 // RelativeSlideId

    if Interaction = MedleyStartSlideId then
    begin
      BackupEditText := ifthen(CurrentSong.DuetNames[CurrentTrack] <> '', CurrentSong.DuetNames[CurrentTrack], NOT_SET);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := MedleyStartSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      VoiceNameEditMode := true;
      StartTextInput;
    end;

    if Interaction = MedleyEndSlideId then
    begin
      BackupEditText := IntToStr(EditorVoiceCount);
      CurrentEditText := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := MedleyEndSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      VoiceCountEditMode := true;
      StartTextInput;
    end;

    // Interaction = 20 // StartSlideId
    // Interaction = 21 // DurationSlideId
    // Interaction = 22 // ToneSlideId

    if Interaction = LyricSlideId then
    begin
      StopPreviewPlayback;
      BackupEditText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
      CurrentEditText := BackupEditText;
      editLengthText := LengthUTF8(BackupEditText);
      CurrentSlideId := LyricSlideId;
      TextPosition := LengthUTF8(BackupEditText);
      TextEditMode := true;
      StartTextInput;
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = UndoButtonId) then
    begin
      CopyFromUndo;
      GoldenRec.KillAll;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_UNDO');
      ShowInteractiveBackground;
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = PreviousSeqButtonID) then
    begin
      PreviousSentence;
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = NextSeqButtonID) then
    begin
      NextSentence;
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = FreestyleButtonID) then
    begin
      CopyToUndo;
      if (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType = ntFreestyle) then
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType := ntRap;
      end
      else if (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType = ntRap) then
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType := ntNormal;
      end
      else
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType := ntFreestyle;
      end;
      UpdateLineBaseNote(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
      ShowInteractiveBackground;
      GoldenRec.KillAll;

      // update lyrics
      EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
      EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
      Exit;
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = GoldButtonID) then
    begin
      CopyToUndo;
      if (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType = ntGolden) then
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType := ntRapGolden;
      end
      else if (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType = ntRapGolden) then
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType := ntNormal;
      end
      else
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].NoteType := ntGolden;
      end;
      UpdateLineBaseNote(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
      ShowInteractiveBackground;
      GoldenRec.KillAll;
      Exit;
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = PlayOnlyButtonID) then
    begin
      StopPreviewPlayback;
      // Play Sentence
      AudioPlayback.Stop;
      PlayVideo := false;
      StopVideoPreview;
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
      CurrentNote[CurrentTrack] := 0;
      R := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat);
      if R <= AudioPlayback.Length then
      begin
        AudioPlayback.Position := R;
        PlayStopTime := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat);
        PlaySentence := true;
        ScheduleCuePlayback(R, PlayStopTime,
          CurrentSong.Tracks[CurrentTrack].CurrentLine,
          CurrentSong.Tracks[CurrentTrack].CurrentLine,
          false, true, true);
        AudioPlayback.Play;
        PlayScheduledCue;
      end;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE');
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = PlayWithNoteButtonID) then
    begin
      StopPreviewPlayback;
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
      CurrentNote[CurrentTrack] := 0;
      PlaySentenceMidi := true;
      PlayVideo := false;
      StopVideoPreview;
      ScheduleCuePlayback(
        GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat),
        GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat),
        CurrentSong.Tracks[CurrentTrack].CurrentLine,
        CurrentSong.Tracks[CurrentTrack].CurrentLine,
        true, true, true);
      PlaySentence := true;
      AudioPlayback.Stop;
      AudioPlayback.Position := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat)+0{-0.10};
      PlayStopTime := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat)+0;
      AudioPlayback.Play;
      PlayScheduledCue;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE');
    end;

    if (Interactions[Interaction].Typ = iButton) and (Interactions[Interaction].Num = PlayNoteButtonID) then
    begin
      StopPreviewPlayback;
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
      CurrentNote[CurrentTrack] := 0;
      PlaySentenceMidi := true;
      PlayVideo := false;
      StopVideoPreview;
      ScheduleCuePlayback(
        GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat),
        GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat),
        CurrentSong.Tracks[CurrentTrack].CurrentLine,
        CurrentSong.Tracks[CurrentTrack].CurrentLine,
        true, false, false);
      PlayScheduledCue;

      Text[TextInfo].Text := Language.Translate('EDIT_INFO_PLAY_SENTENCE');
    end;

    for LineIndex := 0 to CurrentSong.Tracks[CurrentTrack].High do
    begin
      if Interaction = InteractiveLineId[LineIndex] then
      begin
        if LineIndex <> CurrentSong.Tracks[CurrentTrack].CurrentLine then
          StopPreviewPlayback;
        GoldenRec.KillAll;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
        CurrentSong.Tracks[CurrentTrack].CurrentLine := LineIndex;
        ShowInteractiveBackground;
        CurrentNote[CurrentTrack] := 0;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
        EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
        EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
      end;
    end;

    if high(InteractiveNoteId) >= CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
    for NoteIndex := 0 to CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote do
    begin
      if Interaction = InteractiveNoteId[NoteIndex] then
      begin
        if (SDL_GetTicks() - LastClickTime < 350) and (SDL_ModState = 0) then
        begin
            CopyToUndo;
            GoldenRec.KillAll;
            DivideNote(true);
            ShowInteractiveBackground;
        end;

        // to check last click for divide note
        LastClickTime := SDL_GetTicks();

        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
        CurrentNote[CurrentTrack] := NoteIndex;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
        EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
        //play current note
        StopPreviewPlayback;
        PlaySentenceMidi := false;
        PlayOne := true;
        // TODO: temporary fix: don't force-play Midi when clicking a note
        PlayOneMidi := false;

        // playone
        PlayVideo := false;
        StopVideoPreview;
        AudioPlayback.Stop;
        AudioPlayback.Position := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat);
        PlayStopTime := (GetTimeFromBeat(
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat +
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration));
        AudioPlayback.Play;
      end;
    end;
end;

      // SDLK_DELETE: DeleteNotes
procedure TScreenEditSub.DeleteNotes(SDL_ModState: word);
begin
  if SDL_ModState = KMOD_LCTRL then
  begin
    // deletes current note
    CopyToUndo;
    DeleteNote;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_DELETE_NOTE');
    GoldenRec.KillAll;
    ShowInteractiveBackground;
  end;

  if (SDL_ModState = KMOD_LCTRL or KMOD_LSHIFT) then
  begin
    // deletes current sentence
    CopyToUndo;
    DeleteSentence;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_DELETE_SENTENCE');
    GoldenRec.KillAll;
    ShowInteractiveBackground;
  end;
end;

      // SDLK_PERIOD: HandleMoveTextRight
procedure TScreenEditSub.HandleMoveTextRight(SDL_ModState: word);
begin
  // moves text to right in current sentence
  if CurrentNote[CurrentTrack] >= CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
    Exit;

  CopyToUndo;
  MoveTextToRight;
  Text[TextInfo].Text := Language.Translate('EDIT_INFO_MOVE_TEXT_RIGHT');
end;

      // SDLK_RIGHT: HandleMoveRight
procedure TScreenEditSub.HandleMoveRight(SDL_ModState: word);
begin
  // right
  if SDL_ModState = 0 then
  begin
    ManualPreviewNavigation := true;
    // clear debug text
    Text[TextInfo].Text := '';
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
    Inc(CurrentNote[CurrentTrack]);
    if CurrentNote[CurrentTrack] > CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
      CurrentNote[CurrentTrack] := 0;
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
    EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
  end;

  // ctrl + right
  if SDL_ModState = KMOD_LCTRL then
  begin
    CopyToUndo;
    if CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration > 1 then
    begin
      Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration);
      Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat);
      if CurrentNote[CurrentTrack] = 0 then
      begin
        Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat);
      end;
    end;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_SHORTENED_AT_START');
    GoldenRec.KillAll;
  end;

  // shift + right
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CopyToUndo;
    Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat);
    if CurrentNote[CurrentTrack] = 0 then
    begin
      Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat);
    end;
    if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
      Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_SHIFTED_RIGHT');
    GoldenRec.KillAll;
  end;

  // alt + right
  if SDL_ModState = KMOD_LALT then
  begin
    CopyToUndo;
    Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration);
    if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
    begin
      Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat);
    end;
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_LENGTHENED_AT_END');
    GoldenRec.KillAll;
  end;

  // alt + ctrl + shift + right = move all from cursor to right
  if SDL_ModState = KMOD_LALT + KMOD_LCTRL + KMOD_LSHIFT then
  begin
    CopyToUndo;
    MoveAllToEnd(Floor(1+(RepeatCounter/20)));
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTES_SHIFTED_RIGHT');
    GoldenRec.KillAll;
  end;
  ShowInteractiveBackground;
end;

      // SDLK_LEFT: HandleMoveLeft
procedure TScreenEditSub.HandleMoveLeft(SDL_ModState: word);
begin
  // left
  if SDL_ModState = 0 then
  begin
    ManualPreviewNavigation := true;
    // clear debug text
    Text[TextInfo].Text := '';

    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
    Dec(CurrentNote[CurrentTrack]);
    if CurrentNote[CurrentTrack] = -1 then
      CurrentNote[CurrentTrack] := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote;
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
    EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
  end;

  // ctrl + left
  if SDL_ModState = KMOD_LCTRL then
  begin
    CopyToUndo;
    Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat);
    Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration);
    if CurrentNote[CurrentTrack] = 0 then
      Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_LENGTHENED_AT_START');
    GoldenRec.KillAll;
  end;

  // shift + left
  if SDL_ModState = KMOD_LSHIFT then
  begin
    CopyToUndo;
    Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat);

    // resizing sentences
    if CurrentNote[CurrentTrack] = 0 then
    begin
      Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat);
    end;

    if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
      Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_SHIFTED_LEFT');
    GoldenRec.KillAll;
  end;

  // alt + left
  if SDL_ModState = KMOD_LALT then
  begin
    CopyToUndo;
    if CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration > 1 then
    begin
      Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration);
      if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
      begin
        Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat);
      end;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_SHORTENED_AT_END');
    end;
    GoldenRec.KillAll;
  end;

  // alt + ctrl + shift + right = move all from cursor to left
  if SDL_ModState = KMOD_LALT + KMOD_LCTRL + KMOD_LSHIFT then
  begin
    CopyToUndo;
    MoveAllToEnd(-Floor(1+(RepeatCounter/20)));
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTES_SHIFTED_LEFT');
    GoldenRec.KillAll;
  end;
  ShowInteractiveBackground;
end;

      // SDLK_DOWN: HandleDownKey
procedure TScreenEditSub.HandleDownKey(SDL_ModState: word);
begin
  // skip to next sentence
  if SDL_ModState = 0 then
  begin
    // clear debug text
    Text[TextInfo].Text := '';
    NextSentence;
  end;

  // decrease tone
  if (SDL_ModState = KMOD_LSHIFT) or
     (not CurrentSong.isDuet and
      ((SDL_ModState = KMOD_LCTRL) or (SDL_ModState = KMOD_LCTRL + KMOD_LSHIFT))) then
  begin
    CopyToUndo;
    TransposeNote(-1);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_PITCH_DECREASED');
    GoldenRec.KillAll;
  end;

  if ((SDL_ModState = KMOD_LCTRL) or (SDL_ModState = KMOD_LALT)) and (EditorVoiceCount > 1) then
    SelectVoice(CurrentTrack + (1));

  // copy line from first to second track
  if (CurrentSong.isDuet) and (SDL_ModState = KMOD_LSHIFT or KMOD_LCTRL) then
  begin
    CopyToUndo;
    if (DuetCopyLine) then
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_COPIED_TO_TRACK') + ' ' + IntToStr((CurrentTrack + 1) mod EditorVoiceCount + 1)
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_NOT_COPIED');
  end;

  // move line from first to second track
  if (CurrentSong.isDuet) and (SDL_ModState = KMOD_LSHIFT or KMOD_LCTRL or KMOD_LALT) then
  begin
    CopyToUndo;
    if (DuetMoveLine) then
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_MOVED_TO_TRACK') + ' ' + IntToStr((CurrentTrack + 1) mod EditorVoiceCount + 1)
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_NOT_MOVED');
  end;

  ShowInteractiveBackground;
end;

      // SDLK_UP: HandleUpKey
procedure TScreenEditSub.HandleUpKey(SDL_ModState: word);
begin
  // skip to previous sentence
  if SDL_ModState = 0 then
  begin
    // clear debug text
    Text[TextInfo].Text := '';
    PreviousSentence;
  end;

  // increase tone
  if (SDL_ModState = KMOD_LSHIFT) or
     (not CurrentSong.isDuet and
      ((SDL_ModState = KMOD_LCTRL) or (SDL_ModState = KMOD_LCTRL + KMOD_LSHIFT))) then
  begin
    CopyToUndo;
    TransposeNote(1);
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_NOTE_PITCH_INCREASED');
    GoldenRec.KillAll;
  end;

  if ((SDL_ModState = KMOD_LCTRL) or (SDL_ModState = KMOD_LALT)) and (EditorVoiceCount > 1) then
    SelectVoice(CurrentTrack + (-1));

  // copy line from second to first track
  if (CurrentSong.isDuet) and (SDL_ModState = KMOD_LSHIFT or KMOD_LCTRL) then
  begin
    CopyToUndo;
    if (DuetCopyLine(-1)) then
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_COPIED_TO_TRACK') + ' ' + IntToStr((CurrentTrack + EditorVoiceCount - 1) mod EditorVoiceCount + 1)
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_NOT_COPIED');
  end;

  // move line from second to first track
  if (CurrentSong.isDuet) and (SDL_ModState = KMOD_LSHIFT or KMOD_LCTRL or KMOD_LALT) then
  begin
    CopyToUndo;
    if (DuetMoveLine(-1)) then
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_MOVED_TO_TRACK') + ' ' + IntToStr((CurrentTrack + EditorVoiceCount - 1) mod EditorVoiceCount + 1)
    else
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_LINE_NOT_MOVED');
  end;

  ShowInteractiveBackground;
end;

function TScreenEditSub.ParseInputEditText(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  SDL_ModState:  word;
begin
  // used when in Text Edit Mode
  Result := true;

  SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT {+ KMOD_CAPS});

  if (PressedDown) then
  begin
    // check normal keys
    if (IsPrintableChar(CharCode)) then
    begin
      CurrentEditText :=
      UTF8Copy(CurrentEditText, 1,TextPosition) + UCS4ToUTF8String(CharCode) +
      UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText));
      Inc(editLengthText);
      Inc(TextPosition);

      if TextEditMode then
        begin
        StopPreviewPlayback;
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text := CurrentEditText;
        EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
        EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
        end;
      Exit;
    end;

    // check special keys
    case PressedKey of
      SDLK_ESCAPE:
        begin
          if TextEditMode then CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text := BackupEditText;
          if TitleEditMode then
          begin
            CurrentSong.Title := BackupEditText;
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if ArtistEditMode then
          begin
            CurrentSong.Artist := BackupEditText;
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if LanguageEditMode then
          begin
            CurrentSong.Language := ifthen(BackupEditText <> NOT_SET, BackupEditText, 'Unknown');
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if EditionEditMode then
          begin
            CurrentSong.Edition := ifthen(BackupEditText <> NOT_SET, BackupEditText, 'Unknown');
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if GenreEditMode then
          begin
            CurrentSong.Genre := ifthen(BackupEditText <> NOT_SET, BackupEditText, 'Unknown');
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if YearEditMode then
          begin
            if (TryStrToInt(BackupEditText, CurrentSong.Year)) then
              SelectsS[CurrentSlideId].TextOpt[0].Text := IntToStr(CurrentSong.Year)
            else
              SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if CreatorEditMode then
          begin
            CurrentSong.Creator := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if VoiceNameEditMode then
          begin
            CurrentSong.DuetNames[CurrentTrack] := ifthen(BackupEditText <> NOT_SET, BackupEditText, '');
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          if VoiceCountEditMode then
          begin
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;
          EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
          EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
          TextEditMode := false;
          TitleEditMode := false;
          ArtistEditMode := false;
          LanguageEditMode := false;
          EditionEditMode := false;
          GenreEditMode := false;
          YearEditMode := false;
          CreatorEditMode := false;
          VoiceNameEditMode := false;
          VoiceCountEditMode := false;
          StopTextInput;
          editLengthText := 0;
          TextPosition := -1;
        end;
      SDLK_F4, SDLK_RETURN:
        begin
          // Exit Text Edit Mode
          CopyToUndo;
          if TitleEditMode then
          begin
            CurrentSong.Title := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            TitleVal[0] := CurrentSong.Title;
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(TitleSlideId,TitleVal,SlideTitleIndex);
            SelectsS[TitleSlideId].TextOpt[0].Align := 0;
            SelectsS[TitleSlideId].TextOpt[0].X := SelectsS[TitleSlideId].TextureSBG.X + 5;
          end;
          if ArtistEditMode then
          begin
            CurrentSong.Artist := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            ArtistVal[0] := CurrentSong.Artist;
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(ArtistSlideId,ArtistVal,SlideArtistIndex);
            SelectsS[ArtistSlideId].TextOpt[0].Align := 0;
            SelectsS[ArtistSlideId].TextOpt[0].X := SelectsS[ArtistSlideId].TextureSBG.X + 5;
          end;
          if LanguageEditMode then
          begin
            CurrentSong.Language := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            CurrentSong.Language := ifthen(CurrentSong.Language <> '', CurrentSong.Language, 'Unknown');
            LanguageVal[0] := ifthen(CurrentSong.Language <> 'Unknown', CurrentSong.Language, NOT_SET);
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(LanguageSlideId,LanguageVal,SlideLanguageIndex);
            SelectsS[LanguageSlideId].TextOpt[0].Align := 0;
            SelectsS[LanguageSlideId].TextOpt[0].X := SelectsS[LanguageSlideId].TextureSBG.X + 5;
          end;
          if EditionEditMode then
          begin
            CurrentSong.Edition := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            CurrentSong.Edition := ifthen(CurrentSong.Edition <> '', CurrentSong.Edition, 'Unknown');
            EditionVal[0] := ifthen(CurrentSong.Edition <> 'Unknown', CurrentSong.Edition, NOT_SET);
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(EditionSlideId,EditionVal,SlideEditionIndex);
            SelectsS[EditionSlideId].TextOpt[0].Align := 0;
            SelectsS[EditionSlideId].TextOpt[0].X := SelectsS[EditionSlideId].TextureSBG.X + 5;
          end;
          if GenreEditMode then
          begin
            CurrentSong.Genre := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            CurrentSong.Genre := ifthen(CurrentSong.Genre <> '', CurrentSong.Genre, 'Unknown');
            GenreVal[0] := ifthen(CurrentSong.Genre <> 'Unknown', CurrentSong.Genre, NOT_SET);
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(GenreSlideId,GenreVal,SlideGenreIndex);
            SelectsS[GenreSlideId].TextOpt[0].Align := 0;
            SelectsS[GenreSlideId].TextOpt[0].X := SelectsS[GenreSlideId].TextureSBG.X + 5;
          end;
          if YearEditMode then
          begin
            if (TryStrToInt(UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition), CurrentSong.Year)) and (CurrentSong.Year <= 2100) and (CurrentSong.Year >= 1900) then
            begin
              YearVal[0] := IntToStr(CurrentSong.Year);
              SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
              UpdateSelectSlideOptions(YearSlideId,YearVal,SlideYearIndex);
              SelectsS[YearSlideId].TextOpt[0].Align := 0;
              SelectsS[YearSlideId].TextOpt[0].X := SelectsS[YearSlideId].TextureSBG.X + 5;
            end
            else
            begin
              CurrentSong.Year := 0;
              SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
            end;
          end;
          if CreatorEditMode then
          begin
            CurrentSong.Creator := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            CreatorVal[0] := ifthen(CurrentSong.Creator <> '', CurrentSong.Creator, NOT_SET);
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(CreatorSlideId,CreatorVal,SlideCreatorIndex);
            SelectsS[CreatorSlideId].TextOpt[0].Align := 0;
            SelectsS[CreatorSlideId].TextOpt[0].X := SelectsS[CreatorSlideId].TextureSBG.X + 5;
          end;
          if VoiceNameEditMode then
          begin
            CurrentSong.DuetNames[CurrentTrack] := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            MedleyStartVal[0] := ifthen(CurrentSong.DuetNames[CurrentTrack] <> '', CurrentSong.DuetNames[CurrentTrack], NOT_SET);
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(MedleyStartSlideId,MedleyStartVal,SlideMedleyStartIndex);
            SelectsS[MedleyStartSlideId].TextOpt[0].Align := 0;
            SelectsS[MedleyStartSlideId].TextOpt[0].X := SelectsS[MedleyStartSlideId].TextureSBG.X + 5;
          end;
          if VoiceCountEditMode then
            SetVoiceCount(StrToIntDef(CurrentEditText, EditorVoiceCount));
          if TextEditMode then
          begin
            CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
            LyricVal[0] := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
            SelectsS[CurrentSlideId].TextOpt[0].Text := CurrentEditText;
            UpdateSelectSlideOptions(LyricSlideId,LyricVal,SlideLyricIndex);
            SelectsS[LyricSlideId].TextOpt[0].Align := 0;
            SelectsS[LyricSlideId].TextOpt[0].X := SelectsS[LyricSlideId].TextureSBG.X + 5;
            EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
          end;
          EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
          TitleEditMode := false;
          ArtistEditMode := false;
          LanguageEditMode := false;
          EditionEditMode := false;
          GenreEditMode := false;
          YearEditMode := false;
          CreatorEditMode := false;
          VoiceNameEditMode := false;
          VoiceCountEditMode := false;
          TextEditMode := false;
          StopTextInput;
          editLengthText := 0;
          TextPosition := -1;
          CurrentSlideId := -1;
        end;
      SDLK_BACKSPACE:
        begin
          if (TextPosition > 0) then
          begin
            UTF8Delete(CurrentEditText, TextPosition, 1);
            dec(TextPosition);
            dec(editLengthText);
            if TextEditMode then
            begin
              StopPreviewPlayback;
              CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
              EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
              EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
            end;
          end;
        end;
      SDLK_DELETE:
        begin
          if (TextPosition >= 0) and (TextPosition < editLengthText) then
          begin
            UTF8Delete(CurrentEditText, TextPosition+1, 1);
            dec(editLengthText);
            if TextEditMode then
            begin
              StopPreviewPlayback;
              CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text := UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
              EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
              EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
            end;
          end;
        end;

      SDLK_RIGHT:
        begin
          // right
          if SDL_ModState = 0 then
          begin
            if (TextPosition >= 0) and (TextPosition < editLengthText-1) then
                TextPosition := TextPosition + 1
            else
            begin
              if TextEditMode then
              begin
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
                Inc(CurrentNote[CurrentTrack]);
                if CurrentNote[CurrentTrack] > CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
                  CurrentNote[CurrentTrack] := 0;
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
                CurrentEditText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
                BackupEditText := CurrentEditText;
                editLengthText := LengthUTF8(CurrentEditText);
                TextPosition := 0;
                EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
                EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
                ShowInteractiveBackground;
              end
              else
                TextPosition := 0;
            end;
          end;
        end;
      SDLK_LEFT:
        begin
          // left
          if SDL_ModState = 0 then
          begin
            if TextPosition > 0 then
                TextPosition := TextPosition - 1
            else
            begin
              if TextEditMode then
              begin
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
                Dec(CurrentNote[CurrentTrack]);
                if CurrentNote[CurrentTrack] < 0 then
                  CurrentNote[CurrentTrack] := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote;
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
                CurrentEditText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
                BackupEditText := CurrentEditText;
                editLengthText := LengthUTF8(CurrentEditText);
                TextPosition := editLengthText;
                EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
                EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
                ShowInteractiveBackground;
              end
              else
                TextPosition := editLengthText-1;
            end;
          end;
        end;
      // SDLK_KP_DIVIDE is a temporary workaround for German keyboards
      SDLK_SLASH, SDLK_KP_DIVIDE:
        begin
          CopyToUndo;
          if SDL_ModState = KMOD_LCTRL then
          begin
            // divide note
            DivideNote(false);
            TextEditMode := false;
            StopTextInput;
            EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
            EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
            GoldenRec.KillAll;
          end;
          ShowInteractiveBackground;
        end;

    end; //case
  end; //if (PressedDown)
end;

function TScreenEditSub.ParseInputEditBPM(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  SDL_ModState:  word;
  qBPM:          real;
  NewBPM:        real;
begin
  // used when in Text Edit Mode
  Result := true;

  SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT {+ KMOD_CAPS});

  if (PressedDown) then
  begin
    // only allow digits and decimal separators
    if (CharCode in [48..57, 46]) then    // 48..57 = 0-9, 44 = decimal comma, 46 = decimal point
    begin
      CurrentEditText := UTF8Copy(CurrentEditText, 1,TextPosition) + UCS4ToUTF8String(CharCode) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText));
      Inc(editLengthText);
      Inc(TextPosition);

      Exit;
    end;

    // check special keys
    case PressedKey of
      SDLK_ESCAPE:
        begin
          // exit BPM edit mode, restore previous BPM value
          SelectsS[CurrentSlideId].TextOpt[0].Text := FloatToStr(CurrentSong.BPM / 4);
          BPMEditMode := false;
          StopTextInput;
          editLengthText := 0;
          TextPosition := -1;
        end;
      SDLK_F5, SDLK_RETURN:
        begin
          // Exit BPM Edit Mode
          if (TryStrToFloat(UTF8Copy(CurrentEditText, 1, TextPosition) + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition), qBPM)) then
          begin
            NewBPM := qBPM * 4;
            if NewBPM < MIN_BPM then
              NewBPM := MIN_BPM;

            CopyToUndo(true);
            BPMVal[0] := FloatToStr(NewBPM / 4);
            ChangeBPM(NewBPM);
            SelectsS[CurrentSlideId].TextOpt[0].Text := BPMVal[0];
            UpdateSelectSlideOptions(BPMSlideId,BPMVal,SlideBPMIndex);
            SelectsS[BPMSlideId].TextOpt[0].Align := 0;
            SelectsS[BPMSlideId].TextOpt[0].X := SelectsS[BPMSlideId].TextureSBG.X + 5;
          end
          else
          begin
            SelectsS[CurrentSlideId].TextOpt[0].Text := BackupEditText;
          end;

          BPMEditMode := false;
          StopTextInput;
          editLengthText := 0;
          TextPosition := -1;
          CurrentSlideId := -1;
        end;

      SDLK_BACKSPACE:
        begin
          if (TextPosition > 0) then
          begin
            UTF8Delete(CurrentEditText, TextPosition, 1);
            dec(TextPosition);
          end;
        end;

      SDLK_DELETE:
        begin
            UTF8Delete(CurrentEditText, TextPosition+1, 1);
        end;

      SDLK_RIGHT:
        begin
          // right
          if SDL_ModState = 0 then
          begin
            if (TextPosition >= 0) and (TextPosition < editLengthText-1) then
                TextPosition := TextPosition + 1
            else
              begin
              // todo change to next note
              TextPosition := 0;
              end;
          end;
        end;

      SDLK_LEFT:
        begin
          // left
          if SDL_ModState = 0 then
          begin
            if TextPosition > 0 then
                TextPosition := TextPosition - 1
            else
              begin
                TextPosition := editLengthText-1;
              end;
          end;
        end;

    end; //case
  end; //if (PressedDown)
end;

procedure TScreenEditSub.ApplyTone(NewTone: Integer);
begin
  if not Assigned(CurrentSong) then Exit;
  if (CurrentTrack < 0) or (CurrentTrack >= Length(CurrentSong.Tracks)) then Exit;
  if (CurrentSong.Tracks[CurrentTrack].CurrentLine < 0) or
    (CurrentSong.Tracks[CurrentTrack].CurrentLine >= Length(CurrentSong.Tracks[CurrentTrack].Lines)) then Exit;
  if (CurrentNote[CurrentTrack] < 0) or
    (CurrentNote[CurrentTrack] >= Length(CurrentSong.Tracks[CurrentTrack].Lines[
      CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes)) then Exit;

  StopPreviewPlayback;

  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Tone := NewTone;

  PlaySentenceMidi := False;
  PlayVideo        := False;
  PlayOne          := True;
  PlayOneMidi      := True;
  AudioPlayback.Stop;
  StopVideoPreview;
  // Play Midi
  ScheduleCueNotePlayback(
    GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat),
    GetTimeFromBeat(
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat +
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration),
    true, false, true);
  AudioPlayback.Position := GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat);
  PlayStopTime := (GetTimeFromBeat(
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat +
    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration));
  AudioPlayback.Play;
  PlayScheduledCue;
end;

procedure TScreenEditSub.SelectVoice(Voice: integer);
var Beat, Line, TargetLine: integer;
begin
  Voice := (Voice + EditorVoiceCount) mod EditorVoiceCount;
  if Voice = CurrentTrack then Exit;
  Beat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat;
  TargetLine := 0;
  for Line := 0 to High(CurrentSong.Tracks[Voice].Lines) do
    if CurrentSong.Tracks[Voice].Lines[Line].StartBeat <= Beat then TargetLine := Line;
  GoToLineAndBeat(Voice, TargetLine, Beat);
  Text[TextInfo].Text := Language.Translate('EDIT_INFO_SWITCHED_TO_TRACK') + ' P' + IntToStr(CurrentTrack + 1);
end;

procedure TScreenEditSub.SetVoiceCount(Count: integer);
var I, OldCount: integer;
begin
  Count := EnsureRange(Count, 1, SupportedSongVoices);
  if Count = EditorVoiceCount then Exit;
  StopPreviewPlayback;
  OldCount := Length(CurrentSong.Tracks);
  if Count > OldCount then
  begin
    SetLength(CurrentSong.Tracks, Count);
    SetLength(CurrentSong.DuetNames, Max(2, Count));
    SetLength(CurrentSong.Rel, Count);
    for I := OldCount to Count - 1 do
    begin
      CurrentSong.DuetNames[I] := 'P' + IntToStr(I + 1);
      with CurrentSong.Tracks[I] do
      begin
        CurrentLine := 0;
        High := 0;
        Number := 1;
        NotesGAP := CurrentSong.NotesGAP;
        ScoreValue := 0;
        SetLength(Lines, 1);
        // A silent editable placeholder keeps the normal note controls usable.
        Lines[0] := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine];
        Lines[0].Notes := Copy(Lines[0].Notes, 0, 1);
        Lines[0].HighNote := 0;
        Lines[0].Notes[0].Text := ' ';
        Lines[0].Notes[0].NoteType := ntFreestyle;
        Lines[0].Notes[0].Color := 0;
        Lines[0].ScoreValue := 0;
        Lines[0].Lyric := ' ';
        Lines[0].LastLine := true;
      end;
    end;
    ResizeEditorVoices;
  end;
  EditorVoiceCount := Count;
  CurrentSong.VoiceCount := Count;
  CurrentSong.isDuet := Count > 1;
  if CurrentTrack >= Count then SelectVoice(Count - 1);
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
  ShowInteractiveBackground;
end;

procedure TScreenEditSub.ResizeEditorVoices;
var I, OldCount, Count: integer;
begin
  Count := Length(CurrentSong.Tracks);
  OldCount := Length(EditorLyrics);
  for I := Count to OldCount - 1 do EditorLyrics[I].Free;
  SetLength(EditorLyrics, Count);
  SetLength(CurrentNote, Count);
  for I := OldCount to Count - 1 do
  begin
    EditorLyrics[I] := TEditorLyrics.Create;
    if I > 0 then
    begin
      EditorLyrics[I].X := Theme.EditSub.TextSentence.X;
      EditorLyrics[I].Y := Theme.EditSub.TextSentence.Y;
      EditorLyrics[I].Align := Theme.EditSub.TextSentence.Align;
      EditorLyrics[I].Size := EditorLyrics[0].Size;
      EditorLyrics[I].ColR := EditorLyrics[0].ColR;
      EditorLyrics[I].ColG := EditorLyrics[0].ColG;
      EditorLyrics[I].ColB := EditorLyrics[0].ColB;
      EditorLyrics[I].DColR := EditorLyrics[0].DColR;
      EditorLyrics[I].DColG := EditorLyrics[0].DColG;
      EditorLyrics[I].DColB := EditorLyrics[0].DColB;
    end;
  end;
end;

procedure TScreenEditSub.OnMidiNote(Note: Byte);
begin
  if not Assigned(Display) then Exit;
  if Display.CurrentScreen = nil then Exit;
  if Display.CurrentScreen^ <> Self then Exit;
  if (Display.NextScreen <> nil) or (Display.NextScreenWithCheck <> nil) then Exit;
  ApplyTone(Note - 48);
  // Play current note
end;

function TScreenEditSub.ParseInputEditPiano(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  SDL_ModState:  word;
  Shift: Integer;
  NewNote: Integer;
  i: Integer;
begin
  // used when in Piano Edit Mode
  Result := true;
  NewNote := -1000;
  SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT {+ KMOD_CAPS});

  Shift := 0;
  if SDL_ModState = KMOD_LSHIFT then
  begin
    Shift := 12;
  end;


  if PressedDown then
  begin
    // check special keys
    case PressedKey of
      SDLK_ESCAPE, SDLK_F6:
        begin
          PianoEditMode := false;
        end;
    end;
    if PianoEditMode = true then
    begin
      for i := Low(PianoKeysLow) to High(PianoKeysLow) do
      begin
        if PressedKey = PianoKeysLow[i] then
        begin
          NewNote := i - 7 + Shift;
          Break;
        end;
      end;
      if NewNote = -1000 then // If not found in PianoKeysLow, check PianoKeysHigh
      begin
        for i := Low(PianoKeysHigh) to High(PianoKeysHigh) do
        begin
          if PressedKey = PianoKeysHigh[i] then
          begin
            NewNote := i + 6 + Shift;
            Break;
          end;
        end;
      end;

      if NewNote <> -1000 then
        ApplyTone(NewNote)
      else
        Result := False;
    end; //if (PianoEditMode)
  end; //if (PressedDown)
end;

function TScreenEditSub.ParseMouse(MouseButton: Integer; BtnDown: boolean; X, Y: Integer): boolean;
var
  nBut:   Integer;
  Action: TMouseClickAction;
  TempR:  real;
  PrevAudioIndex: Integer;
  PrevMidiIndex: Integer;
  PrevClickIndex: Integer;
  CursorWordIndex: Integer;
  CursorCharIndex: Integer;
  NoteIndex: Integer;
  BeatDelta: Integer;
  NoteXBefore: real;
  NoteXAfter: real;
  ToneDelta: Integer;
  SDL_ModState: word;
begin
  // transfer mousecords to the 800x600 raster we use to draw
  X := Round((X / ScreenW) * RenderW);
  Y := Round((Y / ScreenH) * RenderH);

  CurrentX := X;
  CurrentY := Y;

  PrevAudioIndex := VolumeAudioIndex;
  PrevMidiIndex := VolumeMidiIndex;
  PrevClickIndex := VolumeClickIndex;

  Result := true;
  Action := maNone;

  if BtnDown and (MouseButton = SDL_BUTTON_LEFT) then
  begin
    if EditorLyrics[CurrentTrack].GetCursorFromPoint(CurrentX, CurrentY,
      Theme.EditSub.SentenceBackground.Y,
      Theme.EditSub.SentenceBackground.Y + Theme.EditSub.SentenceBackground.H,
      CursorWordIndex, CursorCharIndex) then
    begin
      CancelPendingNoteClick;
      StopPreviewPlayback;
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
      CurrentNote[CurrentTrack] := CursorWordIndex;
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
      EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];

      TitleEditMode := false;
      ArtistEditMode := false;
      LanguageEditMode := false;
      EditionEditMode := false;
      GenreEditMode := false;
      YearEditMode := false;
      CreatorEditMode := false;
      VoiceNameEditMode := false;
      VoiceCountEditMode := false;
      BPMEditMode := false;

      BackupEditText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
      CurrentEditText := BackupEditText;
      editLengthText := LengthUTF8(CurrentEditText);
      TextPosition := EnsureRange(CursorCharIndex, 0, editLengthText);
      CurrentSlideId := LyricSlideId;
      TextEditMode := true;
      StartTextInput;
      ShowInteractiveBackground;
      Exit;
    end;
  end;

  nBut := InteractAt(X, Y);
  NoteIndex := GetInteractiveNoteIndex(nBut);

  if nBut >= 0 then
  begin
    //select on mouse-over
    if nBut <> Interaction then
      SetInteraction(nBut);
  end;

  if BtnDown and (MouseButton = SDL_BUTTON_LEFT) and
     (nBut >= 0) and (Interactions[nBut].Typ = iButton) and (NoteIndex < 0) then
  begin
    if Interactions[nBut].Num = MicrophoneButtonId then
    begin
      SetMicrophoneEnabled(not MicrophoneEnabled);
      Exit;
    end;
    if Interactions[nBut].Num = UndoButtonId then
    begin
      CopyFromUndo;
      GoldenRec.KillAll;
      Text[TextInfo].Text := Language.Translate('EDIT_INFO_UNDO');
      ShowInteractiveBackground;
      Exit;
    end;

    if Interactions[nBut].Num = PreviousSeqButtonID then
    begin
      PreviousSentence;
      Exit;
    end;

    if Interactions[nBut].Num = NextSeqButtonID then
    begin
      NextSentence;
      Exit;
    end;

    if Interactions[nBut].Num = FreestyleButtonID then
    begin
      SetFreestyleNote(0);
      Exit;
    end;

    if Interactions[nBut].Num = GoldButtonID then
    begin
      SetGoldenNote(0);
      Exit;
    end;

    if Interactions[nBut].Num = PlayOnlyButtonID then
    begin
      HandlePlaySentence(0);
      Exit;
    end;

    if Interactions[nBut].Num = PlayWithNoteButtonID then
    begin
      HandlePlaySentence(KMOD_LSHIFT or KMOD_LCTRL);
      Exit;
    end;

    if Interactions[nBut].Num = PlayNoteButtonID then
    begin
      HandlePlaySentence(KMOD_LSHIFT);
      Exit;
    end;
  end;

  if not BtnDown then
  begin
    if (MouseButton = SDL_BUTTON_LEFT) and (PressedNoteId >= 0) and (not DragHasMoved) then
      QueuePendingNoteClick(PressedNoteId);

    PressedNoteId := -1;
    Xmouse := 0;
    DragHasMoved := false;
    DragUndoCopied := false;
  end;

  if (nBut > -1) or ((MouseButton = 0) and BtnDown and (PressedNoteId >= 0)) then
  begin
  if (BtnDown) then
  begin
    if ((MouseButton = SDL_BUTTON_RIGHT) or (MouseButton = SDL_BUTTON_LEFT)) and (NoteIndex >= 0) then
    begin
      StopPreviewPlayback;
      LastPressedMouseType := MouseButton;
      LastX := CurrentX;
      LastY := CurrentY;
      MouseDownX := CurrentX;
      MouseDownY := CurrentY;
      MouseDownModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
        + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT {+ KMOD_CAPS});
      PressedNoteId := NoteIndex;
      DragStartTone := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[NoteIndex].Tone;
      DragAppliedToneDelta := 0;
      DragHasMoved := false;
      DragUndoCopied := false;

      MoveNote := true;
      ResizeNoteLeft := false;
      ResizeNoteRight := false;
      if (Interactions[nBut].Typ = iButton) then
      begin
        if CurrentX < Button[Interactions[nBut].Num].X + Button[Interactions[nBut].Num].W * 0.2 then
        begin
          ResizeNoteLeft := true;
          MoveNote := false;
        end
        else if CurrentX > Button[Interactions[nBut].Num].X + Button[Interactions[nBut].Num].W - Button[Interactions[nBut].Num].W * 0.2 then
        begin
          ResizeNoteRight := true;
          MoveNote := false;
        end;
      end;

      SelectNote(NoteIndex);

      SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
        + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT {+ KMOD_CAPS});
      if (MouseButton = SDL_BUTTON_LEFT) and PendingNoteClick and
         (PendingNoteClickTrack = CurrentTrack) and
         (PendingNoteClickLine = CurrentSong.Tracks[CurrentTrack].CurrentLine) and
         (PendingNoteClickIndex = NoteIndex) and
         (SDL_GetTicks() < PendingNoteClickTime) and
         (SDL_ModState = 0) then
      begin
        CancelPendingNoteClick;
        PendingNoteClickCooldownUntil := SDL_GetTicks() + 350;
        CopyToUndo;
        GoldenRec.KillAll;
        DivideNote(true);
        ShowInteractiveBackground;
        PressedNoteId := -1;
        Exit;
      end;

      if (MouseButton = SDL_BUTTON_LEFT) or (MouseButton = SDL_BUTTON_RIGHT) then
        CancelPendingNoteClick;

      Exit;
    end;

    if (MouseButton = 0) and (PressedNoteId >= 0) then
    begin
      if (Abs(CurrentX - MouseDownX) > 3) or (Abs(CurrentY - MouseDownY) > 3) then
      begin
        DragHasMoved := true;
        CancelPendingNoteClick;
      end;

      if DragHasMoved then
      begin
        TempR := 720 / (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat - CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat);
        BeatDelta := Round((CurrentX - LastX) / TempR);
        if MoveNote and (LastPressedMouseType <> SDL_BUTTON_RIGHT) then
          ToneDelta := -Round((CurrentY - MouseDownY) / (LineSpacing / 2)) - DragAppliedToneDelta
        else
          ToneDelta := 0;

        if (BeatDelta <> 0) or (ToneDelta <> 0) then
        begin
          if not DragUndoCopied then
          begin
            CopyToUndo;
            DragUndoCopied := true;
          end;

          if BeatDelta <> 0 then
          begin
            NoteXBefore := Theme.EditSub.NotesBackground.X + NotesSkipX +
              (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat -
              CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat) * TempR + 0.5;
            if ResizeNoteRight then
              NoteXBefore := NoteXBefore + CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration * TempR - 0.5;

            if LastPressedMouseType = SDL_BUTTON_RIGHT then
            begin
              if MoveNote then
                MoveAllToEnd(BeatDelta);
              if (ResizeNoteRight) and (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration + BeatDelta > 0) then
              begin
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration + BeatDelta;
                if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
                  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat + BeatDelta;
              end;
              if (ResizeNoteLeft) and (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration - BeatDelta > 0) then
              begin
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat + BeatDelta;
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration - BeatDelta;
                if CurrentNote[CurrentTrack] = 0 then
                  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat + BeatDelta;
              end;
            end
            else
            begin
              if MoveNote then
              begin
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat + BeatDelta;
                if CurrentNote[CurrentTrack] = 0 then
                  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat - BeatDelta;
                if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
                  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat + BeatDelta;
              end;
              if (ResizeNoteRight) and (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration + BeatDelta > 0) then
              begin
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration + BeatDelta;
                if CurrentNote[CurrentTrack] = CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote then
                  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat + BeatDelta;
              end;
              if (ResizeNoteLeft) and (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration - BeatDelta > 0) then
              begin
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat + BeatDelta;
                CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration - BeatDelta;
                if CurrentNote[CurrentTrack] = 0 then
                  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].StartBeat + BeatDelta;
              end;
            end;

            TempR := 720 / (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat - CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat);
            NoteXAfter := Theme.EditSub.NotesBackground.X + NotesSkipX +
              (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat -
              CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat) * TempR + 0.5;
            if ResizeNoteRight then
              NoteXAfter := NoteXAfter + CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration * TempR - 0.5;
            LastX := LastX + Round(NoteXAfter - NoteXBefore);
          end;

          if ToneDelta <> 0 then
          begin
            CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Tone := DragStartTone + DragAppliedToneDelta + ToneDelta;
            Inc(DragAppliedToneDelta, ToneDelta);
          end;

          GoldenRec.KillAll;
          ShowInteractiveBackground;
        end;
      end;
      Exit;
    end;

    if (MouseButton = SDL_BUTTON_RIGHT) or (MouseButton = SDL_BUTTON_LEFT) then
    begin
      CancelPendingNoteClick;
      LastPressedMouseType := MouseButton;
      LastX := CurrentX;
      LastY := CurrentY;

      MoveNote := true;
      ResizeNoteLeft := false;
      ResizeNoteRight := false;
    end;

    if (MouseButton = SDL_BUTTON_LEFT) then
    begin
      //click button or SelectS
      if (Interactions[nBut].Typ = iSelectS) then
      begin
        Action := SelectsS[Interactions[nBut].Num].OnClick(X, Y);
      end
      else
        Action := maReturn;
    end;

    // change to next sequence
    if (MouseButton = 0) and (LastPressedMouseType = SDL_BUTTON_LEFT) and (Interactions[nBut].Typ <> iButton) and (Interactions[nBut].Typ <> iText) and (Interactions[nBut].Typ <>  iSelectS) and (Interactions[nBut].Typ <> iBCollectionChild) and (PressedNoteId = -1) then
    begin
      if CurrentX - LastX > 120 then
      begin
        PreviousSentence;
        LastX := CurrentX;
        showInteractiveBackground;
      end;
      if CurrentX - LastX < -120 then
      begin
        NextSentence;
        LastX := CurrentX;
        showInteractiveBackground;
      end;
      if (CurrentX - LastX < 120) and (CurrentX - LastX > -120) then
        Xmouse := CurrentX - LastX;
    end;
  end;

  // changed cover
  if ((CoverSlideId = Interactions[nBut].Num) and (Action = maLeft) and (SelectsS[Interactions[nBut].Num].SelectedOption > 0)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption -1;
    CurrentSong.Cover := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
  end;

  if ((CoverSlideId = Interactions[nBut].Num) and (Action = maRight) and (SelectsS[Interactions[nBut].Num].SelectedOption < Length(SelectsS[Interactions[nBut].Num].TextOptT)-1)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption +1;
    CurrentSong.Cover := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
  end;

  // changed background picture
  if ((BackgroundSlideId = Interactions[nBut].Num) and (Action = maLeft) and (SelectsS[Interactions[nBut].Num].SelectedOption > 0)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption -1;
    CurrentSong.Background := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
    Tex_PrevBackground.Free;
    Tex_PrevBackground := Renderer.LoadTexture(CurrentSong.Path.Append(CurrentSong.Background));
    Statics[BackgroundImageId].Texture.Free;
    Statics[BackgroundImageId].Texture := Tex_PrevBackground.Clone;
    Statics[BackgroundImageId].Texture.X := theme.EditSub.BackgroundImage.X;
    Statics[BackgroundImageId].Texture.Y := theme.EditSub.BackgroundImage.Y;
    Statics[BackgroundImageId].Texture.W := theme.EditSub.BackgroundImage.W;
    Statics[BackgroundImageId].Texture.H := theme.EditSub.BackgroundImage.H;
    Statics[BackgroundImageId].Visible := false;
  end;

  if ((BackgroundSlideId = Interactions[nBut].Num) and (Action = maRight) and (SelectsS[Interactions[nBut].Num].SelectedOption < Length(SelectsS[Interactions[nBut].Num].TextOptT)-1)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption +1;
    CurrentSong.Background := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
    Tex_PrevBackground.Free;
    Tex_PrevBackground := Renderer.LoadTexture(CurrentSong.Path.Append(CurrentSong.Background));
    Statics[BackgroundImageId].Texture.Free;
    Statics[BackgroundImageId].Texture := Tex_PrevBackground.Clone;
    Statics[BackgroundImageId].Texture.X := theme.EditSub.BackgroundImage.X;
    Statics[BackgroundImageId].Texture.Y := theme.EditSub.BackgroundImage.Y;
    Statics[BackgroundImageId].Texture.W := theme.EditSub.BackgroundImage.W;
    Statics[BackgroundImageId].Texture.H := theme.EditSub.BackgroundImage.H;
    Statics[BackgroundImageId].Visible := false;
  end;

  // changed video
  if ((VideoSlideId = Interactions[nBut].Num) and (Action = maLeft) and (SelectsS[Interactions[nBut].Num].SelectedOption > 0)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption -1;
    CurrentSong.Video := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
  end;

  if ((VideoSlideId = Interactions[nBut].Num) and (Action = maRight) and (SelectsS[Interactions[nBut].Num].SelectedOption < Length(SelectsS[Interactions[nBut].Num].TextOptT)-1)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption +1;
    CurrentSong.Video := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
  end;

  if ((Mp3SlideId = Interactions[nBut].Num) and (Action = maLeft) and (SelectsS[Interactions[nBut].Num].SelectedOption > 0)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption -1;
    CurrentSong.Audio := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
    AudioPlayback.Close;
    AudioPlayback.Open(CurrentSong.Path.Append(CurrentSong.Audio),nil);
  end;

  if ((Mp3SlideId = Interactions[nBut].Num) and (Action = maRight) and (SelectsS[Interactions[nBut].Num].SelectedOption < Length(SelectsS[Interactions[nBut].Num].TextOptT)-1)) then
  begin
    CopyToUndo;
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption +1;
    CurrentSong.Audio := Path(SelectsS[Interactions[nBut].Num].TextOptT[SelectsS[Interactions[nBut].Num].SelectedOption]);
    AudioPlayback.Close();
    AudioPlayback.Open(CurrentSong.Path.Append(CurrentSong.Audio),nil);
  end;

  if (((VolumeAudioSlideId = Interactions[nBut].Num) or (VolumeMidiSlideId = Interactions[nBut].Num) or (VolumeClickSlideId = Interactions[nBut].Num))
    and (Action = maLeft) and (SelectsS[Interactions[nBut].Num].SelectedOption > 0)) then
  begin
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption -1;
  end;

  if (((VolumeAudioSlideId = Interactions[nBut].Num) or (VolumeMidiSlideId = Interactions[nBut].Num) or (VolumeClickSlideId = Interactions[nBut].Num))
    and (Action = maRight) and (SelectsS[Interactions[nBut].Num].SelectedOption < Length(SelectsS[Interactions[nBut].Num].TextOptT)-1)) then
  begin
    SelectsS[Interactions[nBut].Num].SelectedOption := SelectsS[Interactions[nBut].Num].SelectedOption +1;
  end;

  if (VolumeAudioSlideId = Interactions[nBut].Num) and (VolumeAudioIndex <> PrevAudioIndex) then
    SetAudioVolumePercent(EnsureRange(VolumeAudioIndex, 0, 100));

  if (VolumeClickSlideId = Interactions[nBut].Num) and (VolumeClickIndex <> PrevClickIndex) then
    SetSfxVolumePercent(EnsureRange(VolumeClickIndex, 0, 100));

  if (VolumeMidiIndex <> PrevMidiIndex) or (VolumeClickIndex <> PrevClickIndex) then
    RescheduleCuePlayback;
  end
  else if BtnDown and (MouseButton = SDL_BUTTON_RIGHT) then
  begin
    if length(UndoLines) > 0 then
    begin
      ScreenPopupcheck.ShowPopup(Language.Translate('EDIT_INFO_EXIT'), OnExit, nil, false);
    end
    else
    begin
      StopPreviewPlayback;
      FadeTo(@ScreenSong);
    end;
  end;

  if (nBut >= 0) and (Interactions[nBut].Typ = iSelectS) and
     ((Action = maLeft) or (Action = maRight)) then
  begin
    if Interactions[nBut].Num = MedleyStartSlideId then
    begin
      if Action = maLeft then SelectVoice(CurrentTrack - 1)
      else SelectVoice(CurrentTrack + 1);
      Exit;
    end;
    if Interactions[nBut].Num = MedleyEndSlideId then
    begin
      CopyToUndo;
      if Action = maLeft then SetVoiceCount(EditorVoiceCount - 1)
      else SetVoiceCount(EditorVoiceCount + 1);
      Exit;
    end;
  end;

  case Action of
    maReturn: Result := ParseInput(SDLK_RETURN, 0, true);
    //maLeft:   Result := ParseInput(SDLK_LEFT, 0, true);
    //maRight:  Result := ParseInput(SDLK_RIGHT, 0, true);
  end;
end;

procedure TScreenEditSub.ChangeBPM(newBPM: real);
var
  TrackIndex: Integer;
  LineIndex:  Integer;
  NoteIndex:  Integer;
  factor:     real;

begin
  if CurrentSong.BPM < MIN_BPM then
    CurrentSong.BPM := MIN_BPM;

  if newBPM < MIN_BPM then
    newBPM := MIN_BPM;

  factor := newBPM / CurrentSong.BPM;    // e.g. new/old => 1/2 = 0.5 => * 0.5
  CurrentSong.BPM := newBPM;

  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
    begin
      CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat := ceil(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat * factor);
      //CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat   := ceil(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat * factor);
      if (Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes) > 0) then
      begin
        for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
        begin
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat := ceil(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat * factor);
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration  := floor(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration * factor);
          if (CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration = 0) then
            CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration := 1;
        end; // NoteIndex
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote].StartBeat + CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote].Duration;
      end else
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat := round(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat * factor)
    end; // LineIndex
  end; // TrackIndex
  RescheduleCuePlayback(true);
end;

procedure TScreenEditSub.DivideBPM;
begin
  ChangeBPM(CurrentSong.BPM / 2);
end;

procedure TScreenEditSub.MultiplyBPM;
begin
  ChangeBPM(CurrentSong.BPM * 2);
end;

procedure TScreenEditSub.LyricsCapitalize;
var
  TrackIndex:   Integer;
  LineIndex:    Integer;
  Str:          UTF8String;
begin
  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
    begin
      Str := UTF8UpperCase(UTF8Copy(TrimLeft(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].Text), 1, 1));
      Str := Str + UTF8Copy(TrimLeft(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].Text), 2, Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].Text)-1);
      CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].Text := Str;
    end; // LineIndex
  end; // TrackIndex
end;

procedure TScreenEditSub.LyricsCorrectSpaces(TrackFilter: Integer; LineFilter: Integer);
var
  TrackIndex:   Integer;
  LineIndex:    Integer;
  NoteIndex:    Integer;
begin
  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    if (TrackFilter >= 0) and (TrackIndex <> TrackFilter) then
      Continue;

    for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
    begin
      if (LineFilter >= 0) and (LineIndex <> LineFilter) then
        Continue;

      if (Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes) = 0) then
        Continue;

      CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote := High(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes);

      // correct starting spaces in the first word
      while Copy(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].Text, 1, 1) = ' ' do
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].Text := Copy(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].Text, 2, 100);

      // move spaces on the start to the end of the previous note
      for NoteIndex := 1 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
      begin
        while (Copy(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text, 1, 1) = ' ') do
        begin
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text := Copy(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text, 2, 100);
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex-1].Text := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex-1].Text + ' ';
        end;
      end; // NoteIndex

      // correct '-'  to '- '
      for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
      begin
        if CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text = '-' then
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text := '- ';
      end; // NoteIndex

      // add space to the previous note when the current word is '- '
      for NoteIndex := 1 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
      begin
        if CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text  = '- ' then
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex-1].Text := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex-1].Text + ' ';
      end; // NoteIndex

      // correct too many spaces at the end of note
      for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
      begin
        while Copy(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text, Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text)-1, 2) = '  ' do
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text := Copy(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text, 1, Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text)-1);
      end; // NoteIndex

      // and correct if there is no space at the end of sentence
      NoteIndex := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote;
      if Copy(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text, Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text), 1) <> ' ' then
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text + ' ';
    end; // LineIndex
  end; // TrackIndex
end;

procedure TScreenEditSub.FixTimings;
var
  TrackIndex:   Integer;
  LineIndex:    Integer;
  NoteIndex:    Integer;
  LineStart:    Integer;
  FirstBeat:    Integer;
  LastLineIndex:Integer;
  EndBeat:      Integer;
  GapBeats:     Integer;
  GapSeconds:   Double;
begin
  FirstBeat := High(Integer);

  for TrackIndex := 0 to High(CurrentSong.Tracks) do
    if (CurrentSong.Tracks[TrackIndex].Lines[0].Notes[0].StartBeat < FirstBeat) then
    FirstBeat := CurrentSong.Tracks[TrackIndex].Lines[0].Notes[0].StartBeat;

  // set first note to start at beat 0 (common practice)
  if (FirstBeat <> 0) then
  begin
    for TrackIndex := 0 to High(CurrentSong.Tracks) do
      for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
        for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat - FirstBeat;

    for TrackIndex := 0 to High(CurrentSong.Tracks) do
      for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
      begin
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat - FirstBeat;
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat   := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat   - FirstBeat;
      end;

    // adjust GAP accordingly, round to nearest integer value (fractional GAPs make no sense)
    CurrentSong.GAP := round((CurrentSong.GAP + (FirstBeat * 15000) / (CurrentSong.BPM / 4)));

    // adjust medley tags accordingly
    if (MedleyNotes.isStart) then
      CurrentSong.Medley.StartBeat := CurrentSong.Medley.StartBeat - FirstBeat;
    if (MedleyNotes.isEnd) then
      CurrentSong.Medley.EndBeat := CurrentSong.Medley.EndBeat - FirstBeat;
  end;

  // adjust line break timings
  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    LastLineIndex := -1;
    for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
    begin
      if (LastLineIndex <> -1) then
      begin
        EndBeat := CurrentSong.Tracks[TrackIndex].Lines[LastLineIndex].Notes[CurrentSong.Tracks[TrackIndex].Lines[LastLineIndex].HighNote].StartBeat +
                   CurrentSong.Tracks[TrackIndex].Lines[LastLineIndex].Notes[CurrentSong.Tracks[TrackIndex].Lines[LastLineIndex].HighNote].Duration;
        FirstBeat := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].StartBeat;
        GapBeats := FirstBeat - EndBeat;
        GapSeconds := GetTimeFromBeat(FirstBeat) - GetTimeFromBeat(EndBeat);

        if GapSeconds >= 4.0 then
          LineStart := EndBeat + Trunc(2.0 * CurrentSong.BPM / 60.0)
        else if GapSeconds >= 2.0 then
          LineStart := EndBeat + Trunc(1.0 * CurrentSong.BPM / 60.0)
        else if (GapBeats >= 0) and (GapBeats <= 1) then
          LineStart := EndBeat
        else if (GapBeats >= 2) and (GapBeats <= 8) then
          LineStart := FirstBeat - 2
        else if (GapBeats >= 9) and (GapBeats <= 12) then
          LineStart := FirstBeat - 3
        else if (GapBeats >= 13) and (GapBeats <= 16) then
          LineStart := FirstBeat - 4
        else if (GapBeats > 16) then
          LineStart := EndBeat + 10
        else
          LineStart := FirstBeat;

        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat := LineStart;
      end;

      LastLineIndex := LineIndex;
    end;
  end;
end;

procedure TScreenEditSub.DivideSentence;
var
  LineIndex:  Integer;
  LineStart:  Integer;
  LineNew:    Integer;
  LineLength: Integer;
  NoteIndex:  Integer;
  NoteStart:  Integer;
  NoteHigh:   Integer;
begin
  // increase sentence length by 1
  LineLength := Length(CurrentSong.Tracks[CurrentTrack].Lines);
  SetLength(CurrentSong.Tracks[CurrentTrack].Lines, LineLength + 1);
  Inc(CurrentSong.Tracks[CurrentTrack].Number);
  Inc(CurrentSong.Tracks[CurrentTrack].High);

  // move needed sentences to one forward. newly has the copy of divided sentence
  LineStart := CurrentSong.Tracks[CurrentTrack].CurrentLine;
  for LineIndex := LineLength-1 downto LineStart do
    CopyLine(CurrentTrack, LineIndex, CurrentTrack, LineIndex+1);
    //CurrentSong.Tracks[CurrentTrack].Lines[LineIndex+1] := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex];

  // clear and set new sentence
  LineNew := LineStart + 1;
  NoteStart := CurrentNote[CurrentTrack];
  CurrentSong.Tracks[CurrentTrack].Lines[LineNew].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[LineStart].Notes[NoteStart].StartBeat;
  CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Lyric := '';
  CurrentSong.Tracks[CurrentTrack].Lines[LineNew].EndBeat := 0;
  CurrentSong.Tracks[CurrentTrack].Lines[LineNew].BaseNote := 0;//High(Integer); // TODO: High (Integer) will causes a memory exception later in this procedure. Weird!
  CurrentSong.Tracks[CurrentTrack].Lines[LineNew].HighNote := -1;
  SetLength(CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Notes, 0);

  // move right notes to new sentences
  NoteHigh := CurrentSong.Tracks[CurrentTrack].Lines[LineStart].HighNote;
  for NoteIndex := NoteStart to NoteHigh do
  begin
    // increase sentence counters
    with CurrentSong.Tracks[CurrentTrack].Lines[LineNew] do
    begin
      Inc(HighNote);
      SetLength(Notes, HighNote + 1);
      Notes[HighNote] := CurrentSong.Tracks[CurrentTrack].Lines[LineStart].Notes[NoteIndex];
      EndBeat := Notes[HighNote].StartBeat + Notes[HighNote].Duration;
      
      if Notes[HighNote].Tone < BaseNote then
        BaseNote := Notes[HighNote].Tone;
    end;
  end;

  // clear old notes and set sentence counters
  CurrentSong.Tracks[CurrentTrack].Lines[LineStart].HighNote := NoteStart - 1;
  CurrentSong.Tracks[CurrentTrack].Lines[LineStart].EndBeat := CurrentSong.Tracks[CurrentTrack].Lines[LineStart].Notes[NoteStart-1].StartBeat +
    CurrentSong.Tracks[CurrentTrack].Lines[LineStart].Notes[NoteStart-1].Duration;
  SetLength(CurrentSong.Tracks[CurrentTrack].Lines[LineStart].Notes, CurrentSong.Tracks[CurrentTrack].Lines[LineStart].HighNote + 1);

  //cleanup of first note of new sentence: trim leading white space and capitalize
  CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Notes[0].Text := TrimLeft(CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Notes[0].Text);
  CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Notes[0].Text := UTF8UpperCase(UTF8Copy(CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Notes[0].Text, 1, 1)) + UTF8Copy(CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Notes[0].Text, 2, Length(CurrentSong.Tracks[CurrentTrack].Lines[LineNew].Notes[0].Text) - 1);
  LyricsCorrectSpaces(CurrentTrack, LineStart);
  LyricsCorrectSpaces(CurrentTrack, LineNew);

  CurrentSong.Tracks[CurrentTrack].CurrentLine := CurrentSong.Tracks[CurrentTrack].CurrentLine + 1;
  CurrentNote[CurrentTrack] := 0;

  // adjust medley tags
  if (MedleyNotes.isStart) then
  begin
    if (MedleyNotes.start.line = LineStart) then
    begin
      if (MedleyNotes.start.note >= NoteStart) then
      begin
        Inc(MedleyNotes.start.line);
        MedleyNotes.start.note := MedleyNotes.start.note - NoteStart;
      end;
    end
    else if (MedleyNotes.start.line > LineStart) then
    begin
      Inc(MedleyNotes.start.line);
    end;
  end;

  if (MedleyNotes.isEnd) then
  begin
    if (MedleyNotes.end_.line = LineStart) then
    begin
      if (MedleyNotes.end_.note >= NoteStart) then
      begin
        Inc(MedleyNotes.end_.line);
        MedleyNotes.end_.note := MedleyNotes.end_.note - NoteStart;
      end;
    end
    else if (MedleyNotes.end_.line > LineStart) then
    begin
      Inc(MedleyNotes.end_.line);
    end;
  end;

  Refresh;
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
end;

procedure TScreenEditSub.JoinSentence;
var
  LineIndex: Integer;
  NoteIndex: Integer;
  StartNote: Integer;
  DstNote:   Integer;
begin
  LineIndex := CurrentSong.Tracks[CurrentTrack].CurrentLine;

  // add space to last note's syllable
  CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote].Text := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote].Text + ' ';

  // increase TotalNotes, HighNote and number of Notes in current sentence
  StartNote := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote + 1;
  CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote + Length(CurrentSong.Tracks[CurrentTrack].Lines[LineIndex+1].Notes);
  SetLength(CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes, CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote + 1);

  // copy notes of subsequent sentence to the end of the current sentence
  for NoteIndex := 0 to CurrentSong.Tracks[CurrentTrack].Lines[LineIndex+1].HighNote do
  begin
    DstNote := StartNote + NoteIndex;
    CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[DstNote] := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex+1].Notes[NoteIndex];
  end;

  // adjust end beat of
  DstNote := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote;
  CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].EndBeat := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[DstNote].StartBeat +
    CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[DstNote].Duration;

  // move needed sentences to one backward.
  for LineIndex := CurrentSong.Tracks[CurrentTrack].CurrentLine + 1 to CurrentSong.Tracks[CurrentTrack].High - 1 do
    CopyLine(CurrentTrack, LineIndex+1, CurrentTrack, LineIndex);
    //CurrentSong.Tracks[CurrentTrack].Lines[LineIndex] := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex+1];

  // decrease sentence length by 1
  SetLength(CurrentSong.Tracks[CurrentTrack].Lines, Length(CurrentSong.Tracks[CurrentTrack].Lines) - 1);
  Dec(CurrentSong.Tracks[CurrentTrack].Number);
  Dec(CurrentSong.Tracks[CurrentTrack].High);
  LyricsCorrectSpaces(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);

  // adjust medley tags
  if (MedleyNotes.isStart) then
  begin
    if (MedleyNotes.start.line = CurrentSong.Tracks[CurrentTrack].CurrentLine + 1) then
    begin
      Dec(MedleyNotes.start.line);
      MedleyNotes.start.note := StartNote + MedleyNotes.start.note;
    end
    else if (MedleyNotes.start.line > CurrentSong.Tracks[CurrentTrack].CurrentLine + 1) then
    begin
      Dec(MedleyNotes.start.line);
    end;
  end;

  if (MedleyNotes.isEnd) then
  begin
    if (MedleyNotes.end_.line = CurrentSong.Tracks[CurrentTrack].CurrentLine + 1) then
    begin
      Dec(MedleyNotes.end_.line);
      MedleyNotes.end_.note := StartNote + MedleyNotes.end_.note;
    end
    else if (MedleyNotes.end_.line > CurrentSong.Tracks[CurrentTrack].CurrentLine + 1) then
    begin
      Dec(MedleyNotes.end_.line);
    end;
  end;

  Refresh;
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
end;

procedure TScreenEditSub.NextSentence;
begin
  if CurrentSong.Tracks[CurrentTrack].High <= 0 then Exit;
  PlayOne := false;
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
  Inc(CurrentSong.Tracks[CurrentTrack].CurrentLine);
  CurrentNote[CurrentTrack] := 0;
  if CurrentSong.Tracks[CurrentTrack].CurrentLine > CurrentSong.Tracks[CurrentTrack].High then
    CurrentSong.Tracks[CurrentTrack].CurrentLine := 0;
  UpdateLineBaseNote(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;

  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := 0;
  StopPreviewPlayback;
  GoldenRec.KillAll;
end;

procedure TScreenEditSub.PreviousSentence;
begin
  if CurrentSong.Tracks[CurrentTrack].High <= 0 then Exit;
  StopPreviewPlayback;

  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
  Dec(CurrentSong.Tracks[CurrentTrack].CurrentLine);
  CurrentNote[CurrentTrack] := 0;
  if CurrentSong.Tracks[CurrentTrack].CurrentLine = -1 then
    CurrentSong.Tracks[CurrentTrack].CurrentLine := CurrentSong.Tracks[CurrentTrack].High;
  UpdateLineBaseNote(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;

  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := 0;
  GoldenRec.KillAll;
end;

procedure TScreenEditSub.DivideNote(doubleclick: boolean);
var
  LineIndex:     Integer;
  NoteIndex:     Integer;
  CutPosition:   Integer;
  SpacePosition: Integer;
  FirstSpacePos: Integer;
  LeftWordCount: Integer;
  TotalWordCount: Integer;
  TempR:         real;
  NoteDuration:  Integer;
  SourceText:    UTF8String;
  SourceTextLen: Integer;
  SourceNoteText: UTF8String;
  ShouldInsertContinuation: Boolean;
  LeftPart:      UTF8String;
  RightPart:     UTF8String;

  function CountWords(const S: UTF8String): Integer;
  var
    i: Integer;
    InWord: Boolean;
  begin
    Result := 0;
    InWord := false;
    for i := 1 to Length(S) do
    begin
      if S[i] <> ' ' then
      begin
        if not InWord then
        begin
          Inc(Result);
          InWord := true;
        end;
      end
      else
        InWord := false;
    end;
  end;

  function IsVowel(const Ch: UTF8String): Boolean;
  begin
    Result :=
      (Ch = 'a') or (Ch = 'e') or (Ch = 'i') or (Ch = 'o') or (Ch = 'u') or (Ch = 'y') or
      (Ch = 'A') or (Ch = 'E') or (Ch = 'I') or (Ch = 'O') or (Ch = 'U') or (Ch = 'Y');
  end;

  function HasVowel(const S: UTF8String): Boolean;
  var
    Chars: UCS4String;
    i: Integer;
  begin
    Result := false;
    if S = '' then
      Exit;

    Chars := UTF8ToUCS4String(S);
    for i := 0 to High(Chars) do
    begin
      if IsVowel(UCS4ToUTF8String(Chars[i])) then
      begin
        Result := true;
        Exit;
      end;
    end;
  end;

  function FindFirstSplitSpacePos(const S: UTF8String): Integer;
  var
    Chars: UCS4String;
    i, j: Integer;
  begin
    Result := -1;
    if S = '' then
      Exit;

    Chars := UTF8ToUCS4String(S);
    for i := 0 to High(Chars) do
    begin
      if (UCS4ToUTF8String(Chars[i]) = ' ') and
         (i > 0) and
         (UCS4ToUTF8String(Chars[i - 1]) <> ' ') then
      begin
        for j := i + 1 to High(Chars) do
        begin
          if UCS4ToUTF8String(Chars[j]) <> ' ' then
          begin
            Result := i;
            Exit;
          end;
        end;
      end;
    end;
  end;
begin
  LineIndex := CurrentSong.Tracks[CurrentTrack].CurrentLine;
  NoteDuration := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[CurrentNote[CurrentTrack]].Duration;
  if NoteDuration <= 1 then
    Exit;

  TempR := 720 / (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat - CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat);

  if (doubleclick) and
     (CurrentNote[CurrentTrack] >= 0) and
     (CurrentNote[CurrentTrack] <= High(TransparentNoteButtonId)) then
      CutPosition := Round((CurrentX - Button[TransparentNoteButtonId[CurrentNote[CurrentTrack]]].X) / TempR)
  else
      CutPosition := NoteDuration div 2;

  if CutPosition < 1 then
    CutPosition := 1;
  if CutPosition >= NoteDuration then
    CutPosition := NoteDuration - 1;

  if (not doubleclick) and (TextPosition < 0) then
  begin
    SourceNoteText := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[CurrentNote[CurrentTrack]].Text;
    FirstSpacePos := FindFirstSplitSpacePos(SourceNoteText);
    if (FirstSpacePos >= 0) then
    begin
      LeftWordCount := CountWords(UTF8Copy(SourceNoteText, 1, FirstSpacePos));
      TotalWordCount := CountWords(SourceNoteText);
      if (LeftWordCount > 0) and (TotalWordCount > LeftWordCount) then
        CutPosition := EnsureRange(Round(NoteDuration * LeftWordCount / TotalWordCount), 1, NoteDuration - 1);
    end;
  end;

  with CurrentSong.Tracks[CurrentTrack].Lines[LineIndex] do
  begin
    if not doubleclick then
      CutPosition := Round(Notes[CurrentNote[CurrentTrack]].Duration / 2);

    if (CutPosition <= 0) or (CutPosition >= Notes[CurrentNote[CurrentTrack]].Duration) then
      Exit;

    Inc(HighNote);
    SetLength(Notes, HighNote + 1);

    // we copy all notes including selected one
    for NoteIndex := HighNote downto CurrentNote[CurrentTrack]+1 do
    begin
      Notes[NoteIndex] := Notes[NoteIndex-1];
    end;

    // Notes[CurrentNote[CurrentTrack]] and Notes[CurrentNote[CurrentTrack] + 1] is identical at this point
    // modify first note
    Notes[CurrentNote[CurrentTrack]].Duration := CutPosition;

    // 2nd note
    Notes[CurrentNote[CurrentTrack]+1].StartBeat := Notes[CurrentNote[CurrentTrack]].StartBeat + Notes[CurrentNote[CurrentTrack]].Duration;
    Notes[CurrentNote[CurrentTrack]+1].Duration := Notes[CurrentNote[CurrentTrack]+1].Duration - Notes[CurrentNote[CurrentTrack]].Duration;

    SpacePosition := FindFirstSplitSpacePos(Notes[CurrentNote[CurrentTrack]].Text);
    if (TextPosition < 0) and (SpacePosition >= 0) then
    begin
      LeftPart := UTF8Copy(Notes[CurrentNote[CurrentTrack]].Text, 1, SpacePosition);
      RightPart := ' ' + UTF8Copy(Notes[CurrentNote[CurrentTrack]].Text, SpacePosition + 2, LengthUTF8(Notes[CurrentNote[CurrentTrack]].Text));
      ShouldInsertContinuation := not (HasVowel(LeftPart) and HasVowel(RightPart));
      Notes[CurrentNote[CurrentTrack]].Text := LeftPart;
      if ShouldInsertContinuation then
        Notes[CurrentNote[CurrentTrack]+1].Text := '~' + RightPart
      else
        Notes[CurrentNote[CurrentTrack]+1].Text := RightPart;
    end
    else
    if (TextPosition >= 0) and (TextPosition <= LengthUTF8(Notes[CurrentNote[CurrentTrack]].Text)) then
    begin
      SourceText := SelectsS[LyricSlideId].TextOpt[0].Text;
      SourceTextLen := LengthUTF8(SourceText);
      Notes[CurrentNote[CurrentTrack]+1].Text := UTF8Copy(SourceText, TextPosition + 2, SourceTextLen);
      Notes[CurrentNote[CurrentTrack]].Text := UTF8Copy(SourceText, 1, TextPosition);
      ShouldInsertContinuation := not (HasVowel(Notes[CurrentNote[CurrentTrack]].Text) and HasVowel(Notes[CurrentNote[CurrentTrack]+1].Text));

      if (TextPosition < SourceTextLen) and
         (UTF8Copy(SourceText, TextPosition + 1, 1) = ' ') then
      begin
        if ShouldInsertContinuation then
          Notes[CurrentNote[CurrentTrack]+1].Text := '~ ' + Notes[CurrentNote[CurrentTrack]+1].Text
        else
          Notes[CurrentNote[CurrentTrack]+1].Text := ' ' + Notes[CurrentNote[CurrentTrack]+1].Text;
      end
      else if (TextPosition > 0) and
              (UTF8Copy(SourceText, TextPosition, 1) = ' ') then
      begin
        if (LengthUTF8(Notes[CurrentNote[CurrentTrack]].Text) > 0) then
          UTF8Delete(Notes[CurrentNote[CurrentTrack]].Text, LengthUTF8(Notes[CurrentNote[CurrentTrack]].Text), 1);
        if ShouldInsertContinuation then
          Notes[CurrentNote[CurrentTrack]+1].Text := '~ ' + UTF8Copy(SourceText, TextPosition + 1, SourceTextLen)
        else
          Notes[CurrentNote[CurrentTrack]+1].Text := ' ' + UTF8Copy(SourceText, TextPosition + 1, SourceTextLen);
      end
      else
      begin
        if ShouldInsertContinuation then
          Notes[CurrentNote[CurrentTrack]+1].Text := '~' + Notes[CurrentNote[CurrentTrack]+1].Text;
      end;

      SelectsS[LyricSlideId].TextOpt[0].Text := Notes[CurrentNote[CurrentTrack]].Text;
      TextPosition := -1;
    end
    else
    begin
      if (Length(Notes[CurrentNote[CurrentTrack]].Text) > 0) and (Notes[CurrentNote[CurrentTrack]].Text[Length(Notes[CurrentNote[CurrentTrack]].Text)] = ' ') then
        Notes[CurrentNote[CurrentTrack] + 1].Text := '~ '
      else
        Notes[CurrentNote[CurrentTrack] + 1].Text := '~';
      Notes[CurrentNote[CurrentTrack]].Text := TrimRight(Notes[CurrentNote[CurrentTrack]].Text);
    end;
    Notes[CurrentNote[CurrentTrack]+1].Color := 1;
  end;

  // update lyric display
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
end;

procedure TScreenEditSub.DeleteNote;
var
  CurrentLine: Integer;
  LineIndex:   Integer;
  NoteIndex:   Integer;
  DeletedText: UTF8String;
  PrevText:    UTF8String;
  NextText:    UTF8String;
begin
  CurrentLine := CurrentSong.Tracks[CurrentTrack].CurrentLine;

  //Do Not delete Last Note
  if (CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].HighNote > 0) then
  begin
    if (CurrentNote[CurrentTrack] > 0) and (CurrentNote[CurrentTrack] < CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].HighNote) then
    begin
      DeletedText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
      if Pos(' ', DeletedText) > 0 then
      begin
        PrevText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes[CurrentNote[CurrentTrack]-1].Text;
        NextText := CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes[CurrentNote[CurrentTrack]+1].Text;
        if not ((Length(PrevText) > 0) and (PrevText[Length(PrevText)] = ' ') or (Length(NextText) > 0) and (NextText[1] = ' ')) then
          CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes[CurrentNote[CurrentTrack]-1].Text := PrevText + ' ';
      end;
    end;

    // we copy all notes from the next to the selected one
    for NoteIndex := CurrentNote[CurrentTrack]+1 to CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].HighNote do
    begin
      CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes[NoteIndex-1] := CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes[NoteIndex];
    end;
    
    Dec(CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].HighNote);

    SetLength(CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes, CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].HighNote + 1);

    // last note was deleted
    if (CurrentNote[CurrentTrack] > CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].HighNote) then
    begin
      // select new last note
      CurrentNote[CurrentTrack] := CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].HighNote;

      // correct Line ending
      with CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine] do
        EndBeat := Notes[HighNote].StartBeat + Notes[HighNote].Duration;
    end;

    CurrentSong.Tracks[CurrentTrack].Lines[CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
  end
  // Last Note of current Sentence Deleted - > Delete Sentence
  // if there are more than two left
  else if (CurrentSong.Tracks[CurrentTrack].High > 1) then
  begin
    //Move all Sentences after the current to the Left
    for LineIndex := CurrentLine+1 to CurrentSong.Tracks[CurrentTrack].High do
      CopyLine(CurrentTrack, LineIndex, CurrentTrack, LineIndex-1);
      //CurrentSong.Tracks[CurrentTrack].Lines[LineIndex-1] := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex];

    //Delete Last Sentence
    SetLength(CurrentSong.Tracks[CurrentTrack].Lines, CurrentSong.Tracks[CurrentTrack].High);
    CurrentSong.Tracks[CurrentTrack].High := High(CurrentSong.Tracks[CurrentTrack].Lines);
    CurrentSong.Tracks[CurrentTrack].Number := Length(CurrentSong.Tracks[CurrentTrack].Lines);

    CurrentNote[CurrentTrack] := 0;
    if (CurrentLine > 0) then
      CurrentSong.Tracks[CurrentTrack].CurrentLine := CurrentLine - 1
    else
      CurrentSong.Tracks[CurrentTrack].CurrentLine := 0;

    CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
  end;

  // update lyric display
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
end;

procedure TScreenEditSub.DeleteSentence;
var
  CurrentLine: Integer;
  LineIndex:   Integer;

begin
  CurrentLine := CurrentSong.Tracks[CurrentTrack].CurrentLine;

  // move all sentences after the current to the Left
  for LineIndex := CurrentLine+1 to CurrentSong.Tracks[CurrentTrack].High do
    CopyLine(CurrentTrack, LineIndex, CurrentTrack, LineIndex-1);

  // delete last sentence
  SetLength(CurrentSong.Tracks[CurrentTrack].Lines, CurrentSong.Tracks[CurrentTrack].High);
  CurrentSong.Tracks[CurrentTrack].High := High(CurrentSong.Tracks[CurrentTrack].Lines);
  CurrentSong.Tracks[CurrentTrack].Number := Length(CurrentSong.Tracks[CurrentTrack].Lines);

  CurrentNote[CurrentTrack] := 0;
  if (CurrentLine > 0) then
    CurrentSong.Tracks[CurrentTrack].CurrentLine := CurrentLine - 1
  else
    CurrentSong.Tracks[CurrentTrack].CurrentLine := 0;

  Refresh;
  //SelectPrevNote();
  //SelectNextNote();
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
end;

procedure TScreenEditSub.TransposeNote(Transpose: Integer);
begin
  Inc(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Tone, Transpose);
end;

procedure TScreenEditSub.UpdateLineBaseNote(const TrackIndex, LineIndex: Integer);
var
  Line: PLine;
  MinTone: Integer;
  MaxTone: Integer;

  function ReadPitchBounds(IncludeUnpitched: boolean): boolean;
  var
    NoteIndex: Integer;
  begin
    Result := false;
    MinTone := High(Integer);
    MaxTone := Low(Integer);
    for NoteIndex := 0 to Line.HighNote do
      with Line.Notes[NoteIndex] do
        if IncludeUnpitched or not IsUnpitchedNote(NoteType) then
        begin
          MinTone := Min(MinTone, Tone);
          MaxTone := Max(MaxTone, Tone);
          Result := true;
        end;
  end;

begin
  if (TrackIndex < 0) or (TrackIndex > High(CurrentSong.Tracks)) then
    Exit;
  if (LineIndex < 0) or (LineIndex > High(CurrentSong.Tracks[TrackIndex].Lines)) then
    Exit;

  Line := @CurrentSong.Tracks[TrackIndex].Lines[LineIndex];
  if Line.HighNote < 0 then
  begin
    Line.BaseNote := 0;
    Exit;
  end;
  if not ReadPitchBounds(false) then
    ReadPitchBounds(true);
  Line.BaseNote := EnsureRange(Round((Int64(MinTone) + MaxTone) / 2) - 5,
    Low(Integer), High(Integer));
end;

procedure TScreenEditSub.ChangeWholeTone(Tone: Integer);
var
  LineIndex: Integer;
  NoteIndex: Integer;
begin
  for LineIndex := 0 to CurrentSong.Tracks[CurrentTrack].High do
  begin
    CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].BaseNote := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].BaseNote + Tone;
    for NoteIndex := 0 to CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote do
      CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex].Tone := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex].Tone + Tone;
  end;
end;

procedure TScreenEditSub.MoveAllToEnd(Move: Integer);
var
  LineIndex: Integer;
  NoteIndex: Integer;
  NoteStart: Integer;
begin
  for LineIndex := CurrentSong.Tracks[CurrentTrack].CurrentLine to CurrentSong.Tracks[CurrentTrack].High do
  begin
    NoteStart := 0;
    if LineIndex = CurrentSong.Tracks[CurrentTrack].CurrentLine then
      NoteStart := CurrentNote[CurrentTrack];
    for NoteIndex := NoteStart to CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote do
    begin
      Inc(CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex].StartBeat, Move); // move note start

      if NoteIndex = 0 then
      begin // fix beginning
        Inc(CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].StartBeat, Move);
      end;

      if NoteIndex = CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote then // fix ending
        Inc(CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].EndBeat, Move);

    end; // for NoteIndex
  end; // for LineIndex
end;

procedure TScreenEditSub.MoveTextToRight;
var
  LineIndex: Integer;
  NoteIndex: Integer;
  NoteHigh:  Integer;
begin
  LineIndex := CurrentSong.Tracks[CurrentTrack].CurrentLine;
  NoteHigh := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote;

  if CurrentNote[CurrentTrack] >= NoteHigh then
    Exit;

  // last word
  CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteHigh].Text := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteHigh-1].Text + CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteHigh].Text;

  // other words
  for NoteIndex := NoteHigh - 1 downto CurrentNote[CurrentTrack] + 1 do
  begin
    CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex].Text := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex-1].Text;
  end; // for
  CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[CurrentNote[CurrentTrack]].Text := '- ';
end;

procedure TScreenEditSub.MarkCopySrc;
begin
  CopySrc.track := CurrentTrack;
  CopySrc.line  := CurrentSong.Tracks[CurrentTrack].CurrentLine;
  CopySrc.note  := CurrentNote[CurrentTrack];
end;

procedure TScreenEditSub.CopySentence(SrcTrack, SrcLine, DstTrack, DstLine: Integer; CopyText, CopyNotes, EnforceSrcLength: boolean);
var
  SrcStartBeat: Integer;
  DstStartBeat: Integer;
  BeatDiff:     Integer;
  NoteIndex:    Integer;
begin
  SrcStartBeat := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[0].StartBeat;
  DstStartBeat := CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[0].StartBeat;
  BeatDiff := DstStartBeat - SrcStartBeat;

  if (EnforceSrcLength) then
  begin
    // copy src line as is (even if length of src and dst lines don't match)
    SetLength(CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes, Length(CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes));
    CurrentSong.Tracks[DstTrack].Lines[DstLine].HighNote := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].HighNote;
  end;

  // if length(src) and length(dst) differ, only copy as many notes as possible (ignoring the rest)
  for NoteIndex := 0 to Min(CurrentSong.Tracks[SrcTrack].Lines[SrcLine].HighNote, CurrentSong.Tracks[DstTrack].Lines[DstLine].HighNote) do
  begin
    if (CopyText) then // copy text
    begin
      CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].Text      := CurrentSong.Tracks[CopySrc.track].Lines[SrcLine].Notes[NoteIndex].Text;
    end;
    if (CopyNotes) then // copy duration, tone, note type and (shifted) start beat
    begin
      CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].Duration  := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[NoteIndex].Duration;
      CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].Tone      := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[NoteIndex].Tone;
      CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].NoteType  := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[NoteIndex].NoteType;
      CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].StartBeat := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[NoteIndex].StartBeat + BeatDiff;
      CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].Color     := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[NoteIndex].Color;
    end;
  end;

  NoteIndex := CurrentSong.Tracks[DstTrack].Lines[DstLine].HighNote;
  CurrentSong.Tracks[DstTrack].Lines[DstLine].EndBeat := CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].StartBeat + CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[NoteIndex].Duration;

  Refresh;
  CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes[CurrentNote[DstTrack]].Color := P1_INVERTED;
  EditorLyrics[DstTrack].AddLine(DstTrack, CurrentSong.Tracks[DstTrack].CurrentLine);
end;

procedure TScreenEditSub.CopySentences(SrcTrack, SrcLine, DstTrack, DstLine, Num: Integer);
var
  LineIndex: Integer;
begin
  // create place for new sentences
  SetLength(CurrentSong.Tracks[CurrentTrack].Lines, CurrentSong.Tracks[CurrentTrack].Number + Num - 1);

  // moves sentences next to the destination
  for LineIndex := CurrentSong.Tracks[CurrentTrack].High downto DstLine + 1 do
  begin
    CurrentSong.Tracks[CurrentTrack].Lines[LineIndex + Num - 1] := CurrentSong.Tracks[CurrentTrack].Lines[LineIndex];
  end;

  // prepares new sentences: sets sentence start and create first note
  for LineIndex := 1 to Num-1 do
  begin
    CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex - 1].Notes[0].StartBeat +
      (CurrentSong.Tracks[CurrentTrack].Lines[SrcLine + LineIndex].Notes[0].StartBeat - CurrentSong.Tracks[CurrentTrack].Lines[SrcLine + LineIndex - 1].Notes[0].StartBeat);
    SetLength(CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].Notes, 1);
    CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].HighNote := 0;
    CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].Notes[0].StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].StartBeat;
    CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].Notes[0].Duration := 1;
    CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].EndBeat := CurrentSong.Tracks[CurrentTrack].Lines[DstLine + LineIndex].StartBeat + 1;
  end;

  // increase counters
  CurrentSong.Tracks[CurrentTrack].Number := CurrentSong.Tracks[CurrentTrack].Number + Num - 1;
  CurrentSong.Tracks[CurrentTrack].High := CurrentSong.Tracks[CurrentTrack].High + Num - 1;

  for LineIndex := 0 to Num - 1 do
    CopySentence(SrcTrack, SrcLine + LineIndex, DstTrack, DstLine + LineIndex);
end;

procedure TScreenEditSub.MakeSolo;
begin
  if not (CurrentSong.isDuet) then
    Exit;

  // use current track to make solo
  if (CurrentTrack <> 0) then
  begin
    CurrentSong.Tracks[0] := CurrentSong.Tracks[CurrentTrack];
    CurrentSong.DuetNames[0] := CurrentSong.DuetNames[CurrentTrack];
  end;

  SetLength(CurrentSong.Tracks, 1);
  CurrentSong.isDuet := false;
  CurrentSong.VoiceCount := 1;
  EditorVoiceCount := 1;

  CurrentTrack := 0;
  Refresh;
  CurrentNote[CurrentTrack] := 0;
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;

  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
end;

procedure TScreenEditSub.MakeDuet;
var
  LineIndex:  Integer;

begin
  if (CurrentSong.isDuet) then
    Exit;

  SetLength(CurrentSong.Tracks, 2);
  CurrentSong.VoiceCount := 2;
  EditorVoiceCount := 2;
  SetLength(CurrentSong.Rel, 2);
  ResizeEditorVoices;

  CurrentSong.Tracks[CurrentTrack+1].CurrentLine := CurrentSong.Tracks[CurrentTrack].CurrentLine;
  CurrentSong.Tracks[CurrentTrack+1].High := CurrentSong.Tracks[CurrentTrack].High;
  CurrentSong.Tracks[CurrentTrack+1].Number := CurrentSong.Tracks[CurrentTrack].Number;
  CurrentSong.Tracks[CurrentTrack+1].NotesGAP := CurrentSong.Tracks[CurrentTrack].NotesGAP;
  CurrentSong.Tracks[CurrentTrack+1].ScoreValue := 0;
  SetLength(CurrentSong.Tracks[CurrentTrack+1].Lines, Length(CurrentSong.Tracks[CurrentTrack].Lines));

  for LineIndex := 0 to High(CurrentSong.Tracks[CurrentTrack].Lines) do
    CopyLine(0, LineIndex, 1, LineIndex);

  CurrentSong.isDuet := true;

  CurrentNote[CurrentTrack+1] := 0;
  CurrentSong.Tracks[CurrentTrack+1].CurrentLine := 0;



  //delete medley
  MedleyNotes.isStart := false;
  MedleyNotes.isEnd := false;
  CurrentSong.Medley.Source := msNone;
end;

function TScreenEditSub.DuetCopyLine(Direction: integer): boolean;
var
  SrcLine:      Integer;
  DstLine:      Integer;
  SrcTrack:     Integer;
  DstTrack:     Integer;

  SrcStartBeat: Integer;
  SrcEndBeat:   Integer;

  DstStartBeat: Integer;
  DstEndBeat:   Integer;

  SrcNumN:      Integer;
  DstNumN:      Integer;

  LineIndex1:   Integer;
  LineIndex2:   Integer;

  LineLength:   Integer;
begin
  Result := false;

  SrcTrack := CurrentTrack;
  DstTrack := (CurrentTrack + Direction + EditorVoiceCount) mod EditorVoiceCount;
  SrcLine := CurrentSong.Tracks[SrcTrack].CurrentLine;
  if (Length(CurrentSong.Tracks[DstTrack].Lines) = 1) and
    (Length(CurrentSong.Tracks[DstTrack].Lines[0].Notes) = 1) and
    (Trim(CurrentSong.Tracks[DstTrack].Lines[0].Notes[0].Text) = '') then
  begin
    CopyLine(SrcTrack, SrcLine, DstTrack, 0);
    Refresh;
    Result := true;
    Exit;
  end;
  DstLine := -1;

  SrcStartBeat := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[0].StartBeat;
  SrcNumN := Length(CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes);
  SrcEndBeat := CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[SrcNumN-1].StartBeat + CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[SrcNumN-1].Duration;

  for LineIndex1 := 0 to High(CurrentSong.Tracks[DstTrack].Lines) do
  begin
    DstStartBeat := CurrentSong.Tracks[DstTrack].Lines[LineIndex1].Notes[0].StartBeat;
    DstNumN := Length(CurrentSong.Tracks[DstTrack].Lines[LineIndex1].Notes);
    DstEndBeat := CurrentSong.Tracks[DstTrack].Lines[LineIndex1].Notes[DstNumN-1].StartBeat + CurrentSong.Tracks[DstTrack].Lines[LineIndex1].Notes[DstNumN-1].Duration;
    if (DstStartBeat <= SrcStartBeat) and (SrcEndBeat <= DstEndBeat) then // SrcLine fits into existing line DstLine --> replace DstLine by SrcLine
    begin
      DstLine := LineIndex1;
      break;
    end;

    if (DstLine = -1) then // SrcLine does not fit into any of the existing lines --> insert SrcLine
    begin
      if (LineIndex1 < Length(CurrentSong.Tracks[DstTrack].Lines)-1) then // insert somewhere in the middle
      begin
        DstStartBeat := DstEndBeat;
        DstEndBeat := CurrentSong.Tracks[DstTrack].Lines[LineIndex1+1].Notes[0].StartBeat;
        if (DstStartBeat < SrcStartBeat) and (SrcEndBeat < DstEndBeat) then
        begin
          LineLength := Length(CurrentSong.Tracks[DstTrack].Lines);
          SetLength(CurrentSong.Tracks[DstTrack].Lines, LineLength + 1);
          Inc(CurrentSong.Tracks[DstTrack].Number);
          Inc(CurrentSong.Tracks[DstTrack].High);

          // make room for new line
          for LineIndex2 := LineLength-1 downto LineIndex1 do
            CopyLine(DstTrack, LineIndex2, DstTrack, LineIndex2+1);

          DstLine := LineIndex1 + 1;
          SetLength(CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes, 0);
          break;
        end;
      end
      else
      begin
        if (SrcEndBeat <= CurrentSong.Tracks[DstTrack].Lines[0].Notes[0].StartBeat) then // insert at beginning
        begin
          LineLength := Length(CurrentSong.Tracks[DstTrack].Lines);
          SetLength(CurrentSong.Tracks[DstTrack].Lines, LineLength + 1);
          Inc(CurrentSong.Tracks[DstTrack].Number);
          Inc(CurrentSong.Tracks[DstTrack].High);

          // make room for new line
          for LineIndex2 := LineLength-1 downto 0 do
            CopyLine(DstTrack, LineIndex2, DstTrack, LineIndex2+1);

          DstLine := 0;
          SetLength(CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes, 0);
          break;
        end
        else
        if (SrcStartBeat >= CurrentSong.Tracks[DstTrack].Lines[High(CurrentSong.Tracks[DstTrack].Lines)].EndBeat) then // insert at end
        begin
          LineLength := Length(CurrentSong.Tracks[DstTrack].Lines);
          SetLength(CurrentSong.Tracks[DstTrack].Lines, LineLength + 1);
          Inc(CurrentSong.Tracks[DstTrack].Number);
          Inc(CurrentSong.Tracks[DstTrack].High);

          DstLine := High(CurrentSong.Tracks[DstTrack].Lines);
          SetLength(CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes, 0);
          break;
        end;
      end;
    end;
  end;

  if (DstLine = -1) then
    Exit;

  CopyLine(SrcTrack, SrcLine, DstTrack, DstLine);

  Refresh;
  EditorLyrics[DstTrack].AddLine(DstTrack, CurrentSong.Tracks[DstTrack].CurrentLine);
  EditorLyrics[DstTrack].Selected := 0;
  CurrentNote[DstTrack] := 0;
  CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes[CurrentNote[SrcTrack]].Color := P1_INVERTED;
  Result := true;
end;

procedure TScreenEditSub.CopyLine(SrcTrack, SrcLine, DstTrack, DstLine: Integer);
begin
  CurrentSong.Tracks[DstTrack].Lines[DstLine] := CurrentSong.Tracks[SrcTrack].Lines[SrcLine];
  CurrentSong.Tracks[DstTrack].Lines[DstLine].Notes := Copy(CurrentSong.Tracks[SrcTrack].Lines[SrcLine].Notes);
end;

function TScreenEditSub.DuetMoveLine(Direction: integer): boolean;
begin
  Result := DuetCopyLine(Direction);
  if (Result) then
    DeleteSentence;
end;

procedure TScreenEditSub.CopyToUndo(PreservePlayback: boolean);
var
  TrackIndex: Integer;
  LineIndex:  Integer;
  NoteIndex:  Integer;
begin
  if not PreservePlayback then
    StopPreviewPlayback;
  SetLength(UndoLines, Length(UndoLines)+1, Length(CurrentSong.Tracks));
  CurrentUndoLines := high(UndoLines);
  SetLength(UndoStateNote, CurrentUndoLines+1, Length(CurrentSong.Tracks));
  SetLength(UndoHeader, CurrentUndoLines+1);

  UndoHeader[CurrentUndoLines].Title := CurrentSong.Title;
  UndoHeader[CurrentUndoLines].Artist := CurrentSong.Artist;
  UndoHeader[CurrentUndoLines].Language := CurrentSong.Language;
  UndoHeader[CurrentUndoLines].Edition := CurrentSong.Edition;
  UndoHeader[CurrentUndoLines].Genre := CurrentSong.Genre;
  UndoHeader[CurrentUndoLines].Year := CurrentSong.Year;
  UndoHeader[CurrentUndoLines].Creator := CurrentSong.Creator;
  UndoHeader[CurrentUndoLines].Mp3 := CurrentSong.Audio;
  UndoHeader[CurrentUndoLines].Mp3Id := SelectsS[Mp3SlideId].SelectedOption;
  UndoHeader[CurrentUndoLines].Cover := CurrentSong.Cover;
  UndoHeader[CurrentUndoLines].CoverId := SelectsS[CoverSlideId].SelectedOption;
  UndoHeader[CurrentUndoLines].Background := CurrentSong.Background;
  UndoHeader[CurrentUndoLines].BackgroundId := SelectsS[BackgroundSlideId].SelectedOption;
  UndoHeader[CurrentUndoLines].Video := CurrentSong.Video;
  UndoHeader[CurrentUndoLines].VideoId := SelectsS[VideoSlideId].SelectedOption;
  UndoHeader[CurrentUndoLines].VideoGAP := CurrentSong.VideoGAP;
  UndoHeader[CurrentUndoLines].BPM := CurrentSong.BPM;
  UndoHeader[CurrentUndoLines].GAP  := CurrentSong.GAP;
  UndoHeader[CurrentUndoLines].StartTag := CurrentSong.Start;
  UndoHeader[CurrentUndoLines].EndTag := CurrentSong.Finish;
  if not (CurrentSong.isDuet) then
  begin
    UndoHeader[CurrentUndoLines].MedleyNotes := MedleyNotes;
  end;
  UndoHeader[CurrentUndoLines].PreviewStart := CurrentSong.PreviewStart;
  UndoHeader[CurrentUndoLines].Relative := CurrentSong.Relative;
  UndoHeader[CurrentUndoLines].VoiceNames := Copy(CurrentSong.DuetNames);
  UndoHeader[CurrentUndoLines].VoiceCount := EditorVoiceCount;

  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    UndoStateNote[CurrentUndoLines, TrackIndex] := CurrentNote[TrackIndex];

    UndoLines[CurrentUndoLines, TrackIndex].CurrentLine := CurrentSong.Tracks[TrackIndex].CurrentLine;
    UndoLines[CurrentUndoLines, TrackIndex].High := CurrentSong.Tracks[TrackIndex].High;
    UndoLines[CurrentUndoLines, TrackIndex].Number := CurrentSong.Tracks[TrackIndex].Number;
    UndoLines[CurrentUndoLines, TrackIndex].NotesGAP := CurrentSong.Tracks[TrackIndex].NotesGAP;
    UndoLines[CurrentUndoLines, TrackIndex].ScoreValue := CurrentSong.Tracks[TrackIndex].ScoreValue;
    SetLength(UndoLines[CurrentUndoLines, TrackIndex].Lines, Length(CurrentSong.Tracks[TrackIndex].Lines));

    for LineIndex := 0 to High(CurrentSong.Tracks[TrackIndex].Lines) do
    begin
      UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].StartBeat  := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat;
      UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Lyric      := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Lyric;
      UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].EndBeat    := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat;
      UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].BaseNote   := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].BaseNote;
      UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].HighNote   := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote;
      UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].ScoreValue := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].ScoreValue;
      UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].LastLine   := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].LastLine;

      SetLength(UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes, length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes));
      for NoteIndex := 0 to High(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes) do
      begin
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Color          := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Color;
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat      := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat;
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration       := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Tone           := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Tone;
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text           := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text;
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType       := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType;
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsMedley       := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsMedley;
        UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsStartPreview := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsStartPreview;
      end; //for NoteIndex
    end; //for LineIndex
  end; // TrackIndex
end;

procedure TScreenEditSub.Refresh;
var
  TrackIndex: Integer;
  LineIndex:  Integer;
  NoteIndex:  Integer;

begin
  FixTimings;

  if not (CurrentSong.isDuet) then
  begin
    if MedleyNotes.isStart and
      ((High(CurrentSong.Tracks[CurrentTrack].Lines) < MedleyNotes.start.line) or
       (High(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes) < MedleyNotes.start.note)) then
      MedleyNotes.isStart := false;

    if MedleyNotes.isEnd and
      ((High(CurrentSong.Tracks[CurrentTrack].Lines) < MedleyNotes.end_.line) or
       (High(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes) < MedleyNotes.end_.note)) then
      MedleyNotes.isEnd := false;
  end;


  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    CurrentSong.Tracks[TrackIndex].Number := Length(CurrentSong.Tracks[TrackIndex].Lines);
    CurrentSong.Tracks[TrackIndex].High := CurrentSong.Tracks[TrackIndex].Number - 1;
    CurrentSong.Tracks[TrackIndex].ScoreValue := 0;

    for LineIndex := 0 to High(CurrentSong.Tracks[TrackIndex].Lines) do
    begin
      with CurrentSong.Tracks[TrackIndex].Lines[LineIndex] do
      begin
        HighNote := Length(Notes) - 1;
        ScoreValue := 0;

        if (Length(Notes) > 0) then
        begin
          //StartBeat := Notes[0].StartBeat; // FIXME: is this really true? Isn't StartBeat of a Line corresponding to the line break time? See TLine in UMusic
          for NoteIndex := 0 to High(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes) do
          begin
            //Notes[NoteIndex].Color := 0;

            if not (CurrentSong.isDuet) then
            begin
              if (MedleyNotes.isStart and
                 (MedleyNotes.start.track = TrackIndex) and
                 (MedleyNotes.start.line = LineIndex) and
                 (MedleyNotes.start.note = NoteIndex)) or
                 (MedleyNotes.isEnd and (MedleyNotes.end_.track = TrackIndex) and
                 (MedleyNotes.end_.line = LineIndex) and
                 (MedleyNotes.end_.note = NoteIndex)) then
                Notes[NoteIndex].IsMedley := true
              else
                Notes[NoteIndex].IsMedley := false;
            end;

            Notes[NoteIndex].IsStartPreview := false;

            CurrentSong.Tracks[TrackIndex].ScoreValue := CurrentSong.Tracks[TrackIndex].ScoreValue + Notes[NoteIndex].Duration * ScoreFactor[Notes[NoteIndex].NoteType];
            ScoreValue := ScoreValue + Notes[NoteIndex].Duration * ScoreFactor[Notes[NoteIndex].NoteType];
          end;
        end;

        UpdateLineBaseNote(TrackIndex, LineIndex);
      end;
    end;
  end;

  // set Preview Start
  MedleyNotes.Preview := FindNote(round(GetMidBeat(CurrentSong.PreviewStart - CurrentSong.Gap / 1000)));
  CurrentSong.Tracks[MedleyNotes.Preview.track].Lines[MedleyNotes.Preview.line].Notes[MedleyNotes.Preview.note].IsStartPreview := true;
  CurrentSong.PreviewStart := Round(GetTimeFromBeat(CurrentSong.Tracks[MedleyNotes.Preview.track].Lines[MedleyNotes.Preview.line].Notes[MedleyNotes.Preview.note].StartBeat) * 100) / 100;
end;

procedure TScreenEditSub.CopyFromUndo;
var
  TrackIndex: Integer;
  LineIndex:  Integer;
  NoteIndex:  Integer;

begin
  CurrentUndoLines := high(UndoLines);

if CurrentUndoLines >= 0 then
begin
  StopPreviewPlayback;
  CurrentSong.Title        := Undoheader[CurrentUndoLines].Title;
  CurrentSong.Artist       := Undoheader[CurrentUndoLines].Artist;
  CurrentSong.Language     := Undoheader[CurrentUndoLines].Language;
  CurrentSong.Edition      := Undoheader[CurrentUndoLines].Edition;
  CurrentSong.Genre        := Undoheader[CurrentUndoLines].Genre;
  CurrentSong.Year         := Undoheader[CurrentUndoLines].Year;
  CurrentSong.Creator      := Undoheader[CurrentUndoLines].Creator;
  CurrentSong.Audio          := Undoheader[CurrentUndoLines].Mp3;
  SelectsS[Mp3SlideId].SelectedOption := Undoheader[CurrentUndoLines].Mp3Id;
  CurrentSong.Cover        := Undoheader[CurrentUndoLines].Cover;
  SelectsS[CoverSlideId].SelectedOption := Undoheader[CurrentUndoLines].CoverId;
  CurrentSong.Background   := Undoheader[CurrentUndoLines].Background;
  SelectsS[BackgroundSlideId].SelectedOption := Undoheader[CurrentUndoLines].BackgroundId;
  CurrentSong.Video        := Undoheader[CurrentUndoLines].Video;
  SelectsS[VideoSlideId].SelectedOption := Undoheader[CurrentUndoLines].VideoId;
  CurrentSong.VideoGAP     := Undoheader[CurrentUndoLines].VideoGAP;
  CurrentSong.BPM := Undoheader[CurrentUndoLines].BPM;
  CurrentSong.GAP          := Undoheader[CurrentUndoLines].GAP;
  CurrentSong.Start        := Undoheader[CurrentUndoLines].StartTag;
  CurrentSong.Finish       := Undoheader[CurrentUndoLines].EndTag;
  MedleyNotes := Undoheader[CurrentUndoLines].MedleyNotes;
  CurrentSong.PreviewStart := Undoheader[CurrentUndoLines].PreviewStart;
  CurrentSong.Relative     := Undoheader[CurrentUndoLines].Relative;
  SetLength(CurrentSong.Tracks, Length(UndoLines[CurrentUndoLines]));
  EditorVoiceCount := Undoheader[CurrentUndoLines].VoiceCount;
  CurrentSong.VoiceCount := EditorVoiceCount;
  CurrentSong.isDuet := EditorVoiceCount > 1;
  CurrentSong.DuetNames := Copy(Undoheader[CurrentUndoLines].VoiceNames);
  SetLength(CurrentSong.Rel, CurrentSong.VoiceCount);
  CurrentTrack := EnsureRange(CurrentTrack, 0, EditorVoiceCount - 1);
  ResizeEditorVoices;


  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    CurrentNote[TrackIndex] := UndoStateNote[High(UndoStateNote), TrackIndex];

    CurrentSong.Tracks[TrackIndex].CurrentLine := UndoLines[CurrentUndoLines, TrackIndex].CurrentLine;
    CurrentSong.Tracks[TrackIndex].High        := UndoLines[CurrentUndoLines, TrackIndex].High;
    CurrentSong.Tracks[TrackIndex].Number      := UndoLines[CurrentUndoLines, TrackIndex].Number;
    CurrentSong.Tracks[TrackIndex].NotesGAP    := UndoLines[CurrentUndoLines, TrackIndex].NotesGAP;
    CurrentSong.Tracks[TrackIndex].ScoreValue  := UndoLines[CurrentUndoLines, TrackIndex].ScoreValue;
    SetLength(CurrentSong.Tracks[TrackIndex].Lines, Length(UndoLines[CurrentUndoLines, TrackIndex].Lines));
    for LineIndex := 0 to High(UndoLines[CurrentUndoLines, TrackIndex].Lines) do
    begin
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat  := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].StartBeat;
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Lyric      := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Lyric;
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].EndBeat    := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].EndBeat;
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].BaseNote   := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].BaseNote;
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote   := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].HighNote;
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].ScoreValue := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].ScoreValue;
        CurrentSong.Tracks[TrackIndex].Lines[LineIndex].LastLine   := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].LastLine;

        SetLength(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes, Length(UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes));
        for  NoteIndex := 0 to High(UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes) do
        begin
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Color          := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Color;
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat      := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat;
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration       := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Tone           := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Tone;
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text           := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].Text;
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType       := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].NoteType;
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsMedley       := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsMedley;
          CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsStartPreview := UndoLines[CurrentUndoLines, TrackIndex].Lines[LineIndex].Notes[NoteIndex].IsStartPreview;
        end; //for NoteIndex
    end; //for LineIndex
  end; //for TrackIndex
  SetLength(UndoStateNote, high(UndoStateNote));
  SetLength(UndoHeader, high(UndoLines));
  SetLength(UndoLines, high(UndoLines));
  Text[TextInfo].Text := Language.Translate('EDIT_INFO_UNDO');

  // to refresh all headers
  SelectsS[TitleSlideId].TextOpt[0].Text    := CurrentSong.Title;
  SelectsS[ArtistSlideId].TextOpt[0].Text   := CurrentSong.Artist;
  SelectsS[LanguageSlideId].TextOpt[0].Text := CurrentSong.Language;
  SelectsS[EditionSlideId].TextOpt[0].Text  := CurrentSong.Edition;
  SelectsS[GenreSlideId].TextOpt[0].Text    := CurrentSong.Genre;
  SelectsS[YearSlideId].TextOpt[0].Text     := IntToStr(CurrentSong.Year);
  SelectsS[CreatorSlideId].TextOpt[0].Text  := CurrentSong.Creator;
  SelectsS[LyricSlideId].TextOpt[0].Text    := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
end; //if CurrentUndoLines
end;

procedure TScreenEditSub.DrawPlayerTrack(CurrentTone: Integer; Count: Integer; CurrentNote: Integer; DetectedToneAbs: Integer);
var
  Rec:     TRecR;
  scale:   Integer;
  HalfToneHeight: real;
  BarWidth: real;
  BarHeight: real;
begin
  BarWidth := 16;
  BarHeight := 16;
  HalfToneHeight := 7.5;
  Rec.Right := 40 + 0.5 + Count;
  Rec.Left  := Rec.Right - BarWidth;

  scale := Round((CurrentTone - CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote].Tone) / 12);

  Rec.Top := 429 - (CurrentTone - 12*scale - CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].BaseNote) * HalfToneHeight - 0.5 * BarHeight;
  Rec.Bottom := Rec.Top + BarHeight;

  with Tex_Lyric_Help_Bar do
  begin
    X := Rec.Left;
    Y := Rec.Top;
    W := Rec.Right - Rec.Left;
    H := Rec.Bottom - Rec.Top;
    ColR := 1;
    ColG := 1;
    ColB := 1;
    Alpha := 1;
  end;
  Renderer.DrawTexture(Tex_Lyric_Help_Bar);

  // draw currently recorded tone
  SetFontPos(Theme.EditSub.TextCurrentTone.X, Theme.EditSub.TextCurrentTone.Y);
  SetFontSize(Theme.EditSub.TextCurrentTone.Size);
  SetFontColor(Theme.EditSub.TextCurrentTone.ColR, Theme.EditSub.TextCurrentTone.ColG, Theme.EditSub.TextCurrentTone.ColB, 1);
  if (DetectedToneAbs >= 0) then
    PrintText(ToneAbsToString(DetectedToneAbs))
  else
    PrintText('-');
end;

procedure TScreenEditSub.DrawInfoBar(X, Y, W, H: Integer; ColR, ColG, ColB, Alpha: real; Track: Integer);
var
  StartBeat:    Integer;
  EndBeat:      Integer;
  SongStart:    Integer;
  SongEnd:      Integer;
  SongDuration: Integer;
  i:            Integer;
  Color:        TRGB;

  CurrentPos: real;
  Width:      real;

  LineIndex: Integer;
  numLines:  Integer;
  OtherTrack, OtherLine: integer;
  QuadList:  TQuadList;

  function FindStartBeat(): Integer;
  var
    TrackIndex: Integer;
    LineIndex:  Integer;
  begin
    Result := High(Integer);

    for TrackIndex := 0 to High(CurrentSong.Tracks) do
      for LineIndex := 0 to High(CurrentSong.Tracks[TrackIndex].Lines) do
      begin
        if (Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes) > 0) then
        begin
          if(Result > CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].StartBeat) then
            Result := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[0].StartBeat;
        end;
      end;
  end;

  function FindEndBeat(): Integer;
  var
    TrackIndex: Integer;
    LineIndex:  Integer;
    NoteIndex:  Integer;
  begin
    Result := Low(Integer);

    for TrackIndex := 0 to High(CurrentSong.Tracks) do
      for LineIndex := 0 to High(CurrentSong.Tracks[TrackIndex].Lines) do
      begin
        if (Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes)>0) then
        begin
          NoteIndex := Length(CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes) - 1;
          if(Result < CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat + CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration) then
            Result := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat + CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;
        end;
      end;
  end;

begin
  numLines := Length(CurrentSong.Tracks[Track].Lines);

  if (Track = CurrentTrack) then
    EditDrawBorderedBox(X, Y, W, H, ColR, ColG, ColB, Alpha)
  else
    EditDrawBorderedBox(X, Y, W, H, ColR, ColG, ColB, Alpha);

  if(numLines < 1) then
    Exit;

  SongStart := FindStartBeat;
  SongEnd := FindEndBeat;
  SongDuration := SongEnd - SongStart;
  if SongDuration <= 0 then Exit;
  for OtherTrack := 0 to EditorVoiceCount - 1 do
    if OtherTrack <> CurrentTrack then
      for OtherLine := 0 to High(CurrentSong.Tracks[OtherTrack].Lines) do
        with CurrentSong.Tracks[OtherTrack].Lines[OtherLine] do
          if Length(Notes) > 0 then
            Renderer.DrawQuad(X + (Notes[0].StartBeat - SongStart) / SongDuration * W,
              Y, 0, (Notes[HighNote].EndBeat - Notes[0].StartBeat) / SongDuration * W,
              H, Theme.EditSub.InactiveVoiceColor.R, Theme.EditSub.InactiveVoiceColor.G,
              Theme.EditSub.InactiveVoiceColor.B, Theme.EditSub.InactiveVoiceAlpha);




  for i := 0 to High(TransparentLineButtonId) do
  begin
    Button[TransparentLineButtonId[i]].SetX(0);
    Button[TransparentLineButtonId[i]].SetY(0);
    Button[TransparentLineButtonId[i]].SetW(0);
    Button[TransparentLineButtonId[i]].SetH(0);
  end;

  while (Length(TransparentLineButtonId) < numLines) do
  begin
    SetLength(InteractiveLineId, Length(InteractiveLineId) + 1);
    SetLength(TransparentLineButtonId, Length(TransparentLineButtonId) + 1);
    TransparentLineButtonId[Length(TransparentLineButtonId) - 1] := AddButton(0, 0, 0, 0,PATH_NONE);
    //TransparentLineButtonId[Length(TransparentLineButtonId) - 1] := AddButton(0, 0, 0, 0, Skin.GetTextureFileName(Theme.Main.Buttonsolo.Tex));
    InteractiveLineId[Length(InteractiveLineId) - 1] := Length(Interactions) - 1;
  end;

  SetLength(QuadList, numLines + 1);
  I := 0;
  for LineIndex := 0 to numLines - 1 do
  begin
    if (LineIndex = CurrentSong.Tracks[Track].CurrentLine) and not (PlaySentence or PlaySentenceMidi or PlayOne or PlayOneMidi) then
    begin
      // currently selected line in orange
      QuadList[I].ColR := 1;
      QuadList[I].ColG := 0.6;
      QuadList[I].ColB := 0;
      QuadList[I].Alpha := 1;
    end
    else
      if (CurrentSong.Medley.Source <> msNone) and
         (MedleyNotes.isStart) and (MedleyNotes.isEnd) and
         (LineIndex >= MedleyNotes.start.line) and (LineIndex <= MedleyNotes.end_.line) then
         begin
        // medley section in green
          QuadList[I].ColR := 0.15;
          QuadList[I].ColG := 0.75;
          QuadList[I].ColB := 0.15;
          QuadList[I].Alpha := 1;
        end
      else
      begin
        // all other lines in orange (current track) and gray (other track)
        if (Track = CurrentTrack) then
        begin
          Color := GetPlayerColor(Ini.SingColor[CurrentTrack]);
          QuadList[I].ColR := Color.R;
          QuadList[I].ColG := Color.G;
          QuadList[I].ColB := Color.B;
          QuadList[I].Alpha := 1;
        end
        else
        begin
          QuadList[I].ColR := 0.7;
          QuadList[I].ColG := 0.7;
          QuadList[I].ColB := 0.7;
          QuadList[I].Alpha := 1;
        end;
      end;

    StartBeat := CurrentSong.Tracks[Track].Lines[LineIndex].Notes[0].StartBeat;
    EndBeat := CurrentSong.Tracks[Track].Lines[LineIndex].Notes[CurrentSong.Tracks[Track].Lines[LineIndex].HighNote].StartBeat + CurrentSong.Tracks[Track].Lines[LineIndex].Notes[CurrentSong.Tracks[Track].Lines[LineIndex].HighNote].Duration;

    CurrentPos := (StartBeat - SongStart) / SongDuration * W;
    Width := (EndBeat - StartBeat) / SongDuration * W;

    // todo: add transparent active button to change current line
    Button[TransparentLineButtonId[LineIndex]].SetX(X + CurrentPos);
    Button[TransparentLineButtonId[LineIndex]].SetY(Y);
    Button[TransparentLineButtonId[LineIndex]].SetW(Width);
    Button[TransparentLineButtonId[LineIndex]].SetH(H);

    QuadList[I].X := X + CurrentPos;
    QuadList[I].Y := Y;
    QuadList[I].Z := 0;
    QuadList[I].W := Width;
    QuadList[I].H := H;
    QuadList[I].Gradient := gdNone;
    I := I + 1;
  end;

  if(PlaySentence or PlaySentenceMidi or PlayOne or PlayOneMidi) then
  begin
    QuadList[I].ColR := 0;
    QuadList[I].ColG := 0;
    QuadList[I].ColB := 0;
    QuadList[I].Alpha := 0.5;
    CurrentPos := 0;
    Width := (CurrentBeat - SongStart) / SongDuration * W;
    if (Width > W) then
      Width := W;
  end else
  begin
    QuadList[I].ColR := 1;
    QuadList[I].ColG := 0;
    QuadList[I].ColB := 0;
    QuadList[I].Alpha := 1;
    CurrentPos := (CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].Notes[CurrentNote[Track]].StartBeat - SongStart) / SongDuration * W;
    Width := CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].Notes[CurrentNote[Track]].Duration / SongDuration * W;
    if (Width < 1) then
      Width := 1;
  end;
  QuadList[I].X := X + CurrentPos;
  QuadList[I].Y := Y;
  QuadList[I].Z := 0;
  QuadList[I].W := Width;
  QuadList[I].H := H;
  QuadList[I].Gradient := gdNone;
  Renderer.DrawQuads(QuadList);
end;

procedure TScreenEditSub.DrawMaxScoreInfo(X, Y, W, H: Integer; Track: Integer);
var
  LineIndex: Integer;
  NoteIndex: Integer;
  NonEmptyLines: Integer;
  LineWeight: Integer;
  TotalWeight: Integer;
  NormalWeight: Integer;
  GoldenWeight: Integer;
  MaxSongPoints: Integer;
  NormalPoints: Integer;
  GoldenPoints: Integer;
  LineBonusPoints: Integer;
  Lines: array[0..2] of UTF8String;
  OrgFont: TFont;
begin
  if (Track < Low(CurrentSong.Tracks)) or (Track > High(CurrentSong.Tracks)) then
    Exit;

  NonEmptyLines := 0;
  TotalWeight := 0;
  NormalWeight := 0;
  GoldenWeight := 0;

  for LineIndex := 0 to High(CurrentSong.Tracks[Track].Lines) do
  begin
    LineWeight := 0;

    for NoteIndex := 0 to High(CurrentSong.Tracks[Track].Lines[LineIndex].Notes) do
    begin
      Inc(
        LineWeight,
        CurrentSong.Tracks[Track].Lines[LineIndex].Notes[NoteIndex].Duration *
        ScoreFactor[CurrentSong.Tracks[Track].Lines[LineIndex].Notes[NoteIndex].NoteType]);

      case CurrentSong.Tracks[Track].Lines[LineIndex].Notes[NoteIndex].NoteType of
        ntNormal, ntRap:
          Inc(
            NormalWeight,
            CurrentSong.Tracks[Track].Lines[LineIndex].Notes[NoteIndex].Duration *
            ScoreFactor[CurrentSong.Tracks[Track].Lines[LineIndex].Notes[NoteIndex].NoteType]);
        ntGolden, ntRapGolden:
          Inc(
            GoldenWeight,
            CurrentSong.Tracks[Track].Lines[LineIndex].Notes[NoteIndex].Duration *
            ScoreFactor[CurrentSong.Tracks[Track].Lines[LineIndex].Notes[NoteIndex].NoteType]);
      end;
    end;

    if LineWeight > 0 then
      Inc(NonEmptyLines);

    Inc(TotalWeight, LineWeight);
  end;

  if TotalWeight > 0 then
  begin
    MaxSongPoints := MAX_SONG_SCORE - MAX_SONG_LINE_BONUS;
    GoldenPoints := Round(MaxSongPoints * GoldenWeight / TotalWeight);
    NormalPoints := MaxSongPoints - GoldenPoints;
  end
  else
  begin
    NormalPoints := 0;
    GoldenPoints := 0;
  end;

  if NonEmptyLines > 0 then
    LineBonusPoints := MAX_SONG_LINE_BONUS
  else
    LineBonusPoints := 0;

  Lines[0] := Language.Translate('SING_NOTES') + ': ' + IntToStr(NormalPoints);
  Lines[1] := Language.Translate('SING_PHRASE_BONUS') + ': ' + IntToStr(LineBonusPoints);
  Lines[2] := Language.Translate('SING_GOLDEN_NOTES') + ': ' + IntToStr(GoldenPoints);

  OrgFont := CurrentFont;
  SetFontFamily(0);
  SetFontStyle(ftBold);
  SetFontItalic(False);
  SetFontReflection(False, 0);
  SetFontSize(14);
  SetFontColor(0, 0, 0, 1);

  for LineIndex := 0 to High(Lines) do
  begin
    SetFontPos(X + 10, Y + 12 + LineIndex * 18);
    PrintText(Lines[LineIndex]);
  end;

  SetFont(OrgFont);
end;

procedure TScreenEditSub.DrawText(X, Y, W, H: real; Track: Integer; NumLines: Integer);
var
  Rec:   TRecR;
  Count: Integer;
  TempR: real;
  Space: real;
  Str:   UTF8String;

  //PlayerNumber:  Integer;
  OrgFont:  TFont;

begin
  if ((1 shl Track) <> 0) then
  begin
    Space := H / (NumLines - 1);
    //PlayerNumber := Track + 1; // Player 1 is 0

    if not CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].HasLength(TempR) then TempR := 0
    else TempR := W / TempR;

    with CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine] do
    begin

      OrgFont := CurrentFont;
      SetFontFamily(0);
      SetFontStyle(ftBold);
      SetFontItalic(False);
      SetFontSize(14);
      SetFontColor(0, 0, 0, 1);

      for Count := 0 to HighNote do
      begin
        with Notes[Count] do
        begin
          // left part
          Rec.Left  := 0;
          Rec.Right := 0;
          Rec.Top := Y - EditNotePitchOffset(Notes[Count], BaseNote) * Space / 2 - NotesH[0];
          Rec.Bottom := Rec.Top + 2 * NotesH[0];
          // middle part
          Rec.Left := (StartBeat - CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].Notes[0].StartBeat) * TempR + X + 0.5 + NotesW[0];
          Rec.Right := (StartBeat + Duration - CurrentSong.Tracks[Track].Lines[CurrentSong.Tracks[Track].CurrentLine].Notes[0].StartBeat) * TempR + X - NotesW[0] - 0.5;
          SetFontPos(Rec.Left, Rec.Top);
          PrintText(Text);
          // add info if current note is medley start
          if (CurrentSong.Medley.Source <> msNone) and (MedleyNotes.isStart) and (CurrentSong.Tracks[Track].CurrentLine = MedleyNotes.start.line) and (Count = MedleyNotes.start.note) then
          begin
            Str := Language.Translate('EDIT_MEDLEYSTART');
            Str := '| ' + Copy(Str, 1, Length(Str) - 1) + ' (' + Language.Translate('EDIT_DURATION') + ' ' + FloatToStr(GetMedleyLength) + ' s)';
            SetFontPos(Rec.Left - 0.5 - NotesW[0], Rec.Top + Space);
            SetFontColor(0.15, 0.75, 0.15, 1);
            PrintText(Str);
            SetFontColor(0, 0, 0, 1);
          end;
          // add info if current note is medley end
          if (CurrentSong.Medley.Source <> msNone) and (MedleyNotes.isEnd) and (CurrentSong.Tracks[Track].CurrentLine = MedleyNotes.end_.line) and (Count = MedleyNotes.end_.note) then
          begin
            Str := Language.Translate('EDIT_MEDLEYEND');
            Str := '(' + Language.Translate('EDIT_DURATION') + ' ' + FloatToStr(GetMedleyLength) + ' s) ' + Copy(Str, 1, Length(Str) - 1) + ' |';
            SetFontPos(Rec.Right + 0.5 + NotesW[0] - TextWidth(Str), Rec.Top + Space);
            SetFontColor(0.15, 0.75, 0.15, 1);
            PrintText(Str);
            SetfontColor(0, 0, 0, 1);
          end;
          if (CurrentSong.HasPreview) and (IsStartPreview) then
          begin
            Str := Language.Translate('EDIT_PREVIEWSTART');
            Str := '| ' + Copy(Str, 1, Length(Str) - 1 ) + ' (' + FloatToStr(CurrentSong.PreviewStart) + ' s)';
            SetFontPos(Rec.Left - 0.5 - NotesW[0], Rec.Top - Space);
            //glColor4f(0.15, 0.75, 0.15, 1);
            PrintText(Str);
            //glColor4f(0, 0, 0, 1);
          end;
        end; // with
      end; // for
    end; // with

    // revert the font to prevent conflicts within drawing the editor lyric line
    SetFont(OrgFont);

  end;
end;

// show transparent background for interactive note

procedure TScreenEditSub.ShowInteractiveBackground;
var
  TempR:     real;
  NoteIndex: Integer;
  Line: PLine;
begin

  for NoteIndex := 0 to High(TransparentNoteButtonId) do
  begin
    Button[TransparentNoteButtonId[NoteIndex]].SetX(0);
    Button[TransparentNoteButtonId[NoteIndex]].SetY(0);
    Button[TransparentNoteButtonId[NoteIndex]].SetW(0);
    Button[TransparentNoteButtonId[NoteIndex]].SetH(0);
  end;

// adding transparent buttons
  while (Length(TransparentNoteButtonId) - 1 < CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote) do
  begin
    SetLength(InteractiveNoteId, Length(InteractiveNoteId) + 1);
    SetLength(TransparentNoteButtonId, Length(TransparentNoteButtonId) + 1);
    TransparentNoteButtonId[Length(TransparentNoteButtonId) - 1] := AddButton(0, 0, 0, 0, PATH_NONE);
    // for debug purposes: use some button texture instead of a transparent button (comment out line above, uncomment line below)
    //TransparentNoteButtonId[Length(TransparentNoteButtonId)-1] := AddButton(0, 0, 0, 0, Skin.GetTextureFileName(Theme.Main.Buttonsolo.Tex));
    InteractiveNoteId[Length(InteractiveNoteId) - 1] := Length(Interactions) - 1;
  end;
  Line := @CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine];
  TempR := 720 / (Line.EndBeat - Line.Notes[0].StartBeat);
  for NoteIndex := 0 to Line.HighNote do
  begin
    Button[TransparentNoteButtonId[NoteIndex]].SetX(Theme.EditSub.NotesBackground.X + NotesSkipX + (Line.Notes[NoteIndex].StartBeat - Line.Notes[0].StartBeat) * TempR + 0.5);
    Button[TransparentNoteButtonId[NoteIndex]].SetY(Theme.EditSub.NotesBackground.Y + 7 * LineSpacing -
      EditNotePitchOffset(Line.Notes[NoteIndex], Line.BaseNote) * LineSpacing / 2 - NotesH[0]);
    Button[TransparentNoteButtonId[NoteIndex]].SetW(Line.Notes[NoteIndex].Duration * TempR - 0.5);
    Button[TransparentNoteButtonId[NoteIndex]].SetH(2 * NotesH[0]);
  end;
end;

// from revision 2475
procedure TScreenEditSub.StartVideoPreview;
var
  VideoFile: IPath;

begin
  if Assigned(fCurrentVideo) then
  begin
    fCurrentVideo.Stop();
    fCurrentVideo := nil;
  end;

  VideoFile := CurrentSong.Path.Append(CurrentSong.Video);
  if (CurrentSong.Video.IsSet) and VideoFile.IsFile then
  begin
    fCurrentVideo := VideoPlayback.Open(VideoFile);
    if (fCurrentVideo <> nil) then
    begin
      fCurrentVideo.Position := CurrentSong.VideoGAP + AudioPlayback.Position;
      fCurrentVideo.Play;
    end;
  end;
end;

procedure TScreenEditSub.StopVideoPreview;
begin
  // Stop video preview of previous song
  Statics[BackgroundImageId].Visible := false;
  if Assigned(fCurrentVideo) then
  begin
    fCurrentVideo.Stop();
    fCurrentVideo := nil;
  end;
end;

procedure TScreenEditSub.UpdateVideoPosition(NewPosition: real);
begin
  if (fCurrentVideo <> nil) then
  begin
    fCurrentVideo.Position := CurrentSong.VideoGAP + NewPosition;
    fCurrentVideo.Play;
  end;
end;

function TScreenEditSub.CheckTimingSyntaxErrors(out ErrorMessages: UTF8String): boolean;
var
  TrackIndex, LineIndex, NoteIndex: Integer;
  LineEndBeat: Integer;
  NoteStart, NoteEnd: Integer;
  PrevNoteEnd: Integer;
  Messages: UTF8String;
  OtherLine: Integer;


  procedure AppendMsg(const Msg: UTF8String);
  begin
    if Messages <> '' then
      Messages := Messages + '\n' + Msg
    else
      Messages := Msg;
  end;

  procedure RememberFirstError(const TrackIndex, LineIndex, Beat: Integer);
  begin
    if TimingErrorValid then
      Exit;

    TimingErrorValid := true;
    TimingErrorTrack := TrackIndex;
    TimingErrorLine := LineIndex;
    TimingErrorBeat := Beat;
  end;
begin
  Messages := '';
  TimingErrorValid := false;
  TimingErrorTrack := 0;
  TimingErrorLine := 0;
  TimingErrorBeat := 0;

  for TrackIndex := 0 to High(CurrentSong.Tracks) do
  begin
    if Length(CurrentSong.Tracks[TrackIndex].Lines) = 0 then
      Continue;

    // compute linebreak positions and note overlaps for this track
    for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
    begin
      if (CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote < 0) then
        Continue;

      // line end beat based on last note in the line
      NoteIndex := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote;
      LineEndBeat := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat +
                     CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;

      // 1) note vs note overlaps on this track (global, not limited to the line)
      // we still walk line by line but carry PrevNoteEnd across lines
      if LineIndex = 0 then
        PrevNoteEnd := -MaxInt;

      for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
      begin
        NoteStart := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat;
        NoteEnd   := NoteStart + CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;

        // any later note starting before previous note ended is an overlap
        if NoteStart < PrevNoteEnd then
        begin
          RememberFirstError(TrackIndex, LineIndex, NoteStart);
          AppendMsg(Format(Language.Translate('EDIT_INFO_TIMING_NOTE_OVERLAP'),
                           [TrackIndex + 1, LineIndex + 1, NoteIndex + 1,
                            NoteStart, NoteEnd - 1, PrevNoteEnd - 1]));
        end;

        if NoteEnd > PrevNoteEnd then
          PrevNoteEnd := NoteEnd;
      end;

      // 2) linebreak vs note overlaps: no note on this track may cross this linebreak
      for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote do
      begin
        NoteStart := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat;
        NoteEnd   := NoteStart + CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;

        // allowed: linebreak at note start (LineEndBeat = NoteStart)
        // forbidden: NoteStart < LineEndBeat < NoteEnd
        if (NoteStart < LineEndBeat) and (LineEndBeat < NoteEnd) then
        begin
          RememberFirstError(TrackIndex, LineIndex, LineEndBeat);
          AppendMsg(Format(Language.Translate('EDIT_INFO_TIMING_LINEBREAK_OVERLAP'),
                           [TrackIndex + 1, LineIndex + 1, LineEndBeat,
                            NoteIndex + 1, NoteStart, NoteEnd - 1]));
        end;
      end;
    end;

    // additionally check each linebreak against notes in OTHER lines of the same track
    for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
    begin
      if (CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote < 0) then
        Continue;

      NoteIndex := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote;
      LineEndBeat := CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].StartBeat +
                     CurrentSong.Tracks[TrackIndex].Lines[LineIndex].Notes[NoteIndex].Duration;

      // check all notes on this track, all lines
      for OtherLine := 0 to CurrentSong.Tracks[TrackIndex].High do
      begin
        if CurrentSong.Tracks[TrackIndex].Lines[OtherLine].HighNote < 0 then
          Continue;

        for NoteIndex := 0 to CurrentSong.Tracks[TrackIndex].Lines[OtherLine].HighNote do
        begin
          NoteStart := CurrentSong.Tracks[TrackIndex].Lines[OtherLine].Notes[NoteIndex].StartBeat;
          NoteEnd   := NoteStart + CurrentSong.Tracks[TrackIndex].Lines[OtherLine].Notes[NoteIndex].Duration;

          if (NoteStart < LineEndBeat) and (LineEndBeat < NoteEnd) then
          begin
            RememberFirstError(TrackIndex, LineIndex, LineEndBeat);
            AppendMsg(Format(Language.Translate('EDIT_INFO_TIMING_LINEBREAK_OVERLAP'),
                             [TrackIndex + 1, LineIndex + 1, LineEndBeat,
                              NoteIndex + 1, NoteStart, NoteEnd - 1]));
          end;
        end;
      end;
    end;
  end;

  if Messages <> '' then
  begin
    ErrorMessages := Language.Translate('EDIT_INFO_SYNTAX_ERRORS_TIMING_HEADER') + '\n\n' + Messages;
    Result := true;
  end
  else
  begin
    ErrorMessages := '';
    Result := false;
  end;
end;

procedure TScreenEditSub.GoToLineAndBeat(const TrackIndex, LineIndex, Beat: Integer);
var
  NoteIndex: Integer;
begin
  if (TrackIndex < 0) or (TrackIndex > High(CurrentSong.Tracks)) then
    Exit;
  if (LineIndex < 0) or (LineIndex > CurrentSong.Tracks[TrackIndex].High) then
    Exit;
  if CurrentSong.Tracks[TrackIndex].Lines[LineIndex].HighNote < 0 then
    Exit;

  StopPreviewPlayback;

  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
  CurrentTrack := TrackIndex;
  CurrentSong.Tracks[CurrentTrack].CurrentLine := LineIndex;
  CurrentNote[CurrentTrack] := 0;

  for NoteIndex := 0 to CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].HighNote do
  begin
    CurrentNote[CurrentTrack] := NoteIndex;
    if CurrentSong.Tracks[CurrentTrack].Lines[LineIndex].Notes[NoteIndex].EndBeat >= Beat then
      Break;
  end;

  UpdateLineBaseNote(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
  EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
  EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
  ShowInteractiveBackground;
  GoldenRec.KillAll;
  Text[TextInfo].Text := Language.Translate('EDIT_INFO_CURRENT_BEAT') + ' ' + IntToStr(Beat);
end;

procedure TScreenEditSub.GoToFirstTimingError;
begin
  if TimingErrorValid then
    GoToLineAndBeat(TimingErrorTrack, TimingErrorLine, TimingErrorBeat);
end;

function TScreenEditSub.SaveSongToFile(const SaveRelative: boolean): boolean;
var
  SResult: TSaveSongResult;
  SaveTracks: array of TLines;
begin
  if CurrentSong.isDuet then
  begin
    CurrentSong.Medley.Source := msNone;
  end
  else if (MedleyNotes.isStart and MedleyNotes.isEnd and MedleyNotes.isCustom) and
          (MedleyNotes.start.line < MedleyNotes.end_.line) and
          (Length(CurrentSong.Tracks[CurrentTrack].Lines) > MedleyNotes.end_.line) and
          (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes) > MedleyNotes.end_.note) and
          (Length(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes) > MedleyNotes.start.note) then
  begin
    CurrentSong.Medley.Source := msTag;
    CurrentSong.Medley.StartBeat := CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes[MedleyNotes.start.note].StartBeat;
    CurrentSong.Medley.EndBeat := CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes[MedleyNotes.end_.note].StartBeat +
      CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes[MedleyNotes.end_.note].Duration;
    CurrentSong.Medley.FadeIn_time := DEFAULT_FADE_IN_TIME;
    CurrentSong.Medley.FadeOut_time := DEFAULT_FADE_OUT_TIME;
  end
  else if MedleyNotes.isCustom then
  begin
    CurrentSong.Medley.Source := msNone;
    CurrentSong.Medley.StartBeat := 0;
    CurrentSong.Medley.EndBeat := 0;
  end;

  if SaveRelative then
  begin
    if CurrentSong.isDuet then
    begin
      ScreenPopupError.ShowPopup(Language.Translate('EDIT_INFO_DUET_RELATIVE_UNSUPPORTED'));
      Exit(false);
    end;

    if CurrentSong.Medley.Source = msTag then
      ScreenPopupError.ShowPopup(Language.Translate('EDIT_INFO_MEDLEY_RELATIVE_UNSUPPORTED') + ' ' + Language.Translate('EDIT_INFO_MEDLEY_DELETED'));

    CurrentSong.Medley.Source := msNone;
    CurrentSong.Relative := true;
  end
  else
    CurrentSong.Relative := false;

  SaveTracks := Copy(CurrentSong.Tracks, 0, EditorVoiceCount);
  SResult := SaveSong(CurrentSong, SaveTracks, CurrentSong.Path.Append(CurrentSong.FileName), CurrentSong.Relative);
  Result := (SResult = ssrOK);

  if Result then
  begin
    SetLength(CurrentSong.Tracks, EditorVoiceCount);
    SetLength(CurrentSong.DuetNames, Max(2, EditorVoiceCount));
    ResizeEditorVoices;
    Text[TextInfo].Text := Language.Translate('INFO_FILE_SAVED');
    SetLength(UndoLines, 0, High(CurrentSong.Tracks));
    SetLength(UndoStateNote, 0, Length(CurrentSong.Tracks));
    SetLength(Undoheader, 0);
    CurrentUndoLines := 0;
  end;
  if not Result then
    ScreenPopupError.ShowPopup(Language.Translate('ERROR_SAVE_FILE_FAILED'));
end;

constructor TScreenEditSub.Create;
begin
  inherited Create;
  LoadFromTheme(Theme.EditSub);

  //video
  fCurrentVideo := nil;

  EditorMidiPitchOffset := EditorMidiToneOffset;
  PendingSaveRelative := false;
  TimingErrorValid := false;



  SetLength(Player, 1);
  SetLength(TitleVal, 0);
  SetLength(ArtistVal, 0);
  SetLength(LanguageVal, 0);
  SetLength(EditionVal, 0);
  SetLength(GenreVal, 0);
  SetLength(YearVal, 0);
  SetLength(CreatorVal, 0);
  SetLength(MP3Val, 0);
  SetLength(CoverVal, 0);
  SetLength(BackgroundVal, 0);
  SetLength(VideoVal, 0);
  SetLength(VideoGapVal, 0);
  SetLength(BPMVal, 0);
  SetLength(GAPVal, 0);
  SetLength(StartTagVal, 0);
  SetLength(EndTagVal, 0);
  SetLength(MedleyStartVal, 0);
  SetLength(MedleyEndVal, 0);
  SetLength(PreviewStartVal, 0);
  SetLength(RelativeVal, 0);
  SetLength(StartVal, 0);
  SetLength(ToneVal, 0);
  SetLength(DurationVal, 0);
  SetLength(LyricVal, 0);

  //volume
  SetLength(VolumeAudio,0);
  SetLength(VolumeMidi,0);
  SetLength(VolumeClick,0);
  VolumeDragSlideId := -1;

  // interactive
  SetLength(InteractiveNoteId, 0);
  SetLength(TransparentNoteButtonId, 0);
  SetLength(InteractiveLineId, 0);
  SetLength(TransparentLineButtonId, 0);

  // file info
  // title header
  TitleSlideId := AddSelectSlide(Theme.EditSub.SlideTitle, TitleData, TitleVal);
  SelectsS[TitleSlideId].Text.Align := 0;
  SelectsS[TitleSlideId].Text.X := SelectsS[TitleSlideId].Texture.X + 3;

  // artist header
  ArtistSlideId := AddSelectSlide(Theme.EditSub.SlideArtist, ArtistData, ArtistVal);
  SelectsS[ArtistSlideId].Text.Align := 0;
  SelectsS[ArtistSlideId].Text.X := SelectsS[ArtistSlideId].Texture.X + 3;

  // language header
  LanguageSlideId := AddSelectSlide(Theme.EditSub.SlideLanguage, LanguageData, LanguageVal);
  SelectsS[LanguageSlideId].Text.Align := 0;
  SelectsS[LanguageSlideId].Text.X := SelectsS[LanguageSlideId].Texture.X + 3;

  // edition header
  EditionSlideId := AddSelectSlide(Theme.EditSub.SlideEdition, EditionData, EditionVal);
  SelectsS[EditionSlideId].Text.Align := 0;
  SelectsS[EditionSlideId].Text.X := SelectsS[EditionSlideId].Texture.X + 3;

  // genre header
  GenreSlideId := AddSelectSlide(Theme.EditSub.SlideGenre, GenreData, GenreVal);
  SelectsS[GenreSlideId].Text.Align := 0;
  SelectsS[GenreSlideId].Text.X := SelectsS[GenreSlideId].Texture.X + 3;

  // year header
  YearSlideId := AddSelectSlide(Theme.EditSub.SlideYear, YearData, YearVal);
  SelectsS[YearSlideId].Text.Align := 0;
  SelectsS[YearSlideId].Text.X := SelectsS[YearSlideId].Texture.X + 3;

  // creator header
  CreatorSlideId := AddSelectSlide(Theme.EditSub.SlideCreator, CreatorData, CreatorVal);
  SelectsS[CreatorSlideId].Text.Align := 0;
  SelectsS[CreatorSlideId].Text.X := SelectsS[CreatorSlideId].Texture.X + 3;

  // MP3 header
  MP3SlideId := AddSelectSlide(Theme.EditSub.SlideMP3, MP3Data, MP3Val);
  SelectsS[MP3SlideId].Text.Align := 0;
  SelectsS[MP3SlideId].Text.X := SelectsS[MP3SlideId].Texture.X + 3;

  // cover header
  CoverSlideId := AddSelectSlide(Theme.EditSub.SlideCover, CoverData, CoverVal);
  SelectsS[CoverSlideId].Text.Align := 0;
  SelectsS[CoverSlideId].Text.X := SelectsS[CoverSlideId].Texture.X + 3;

  // background header
  BackgroundSlideId := AddSelectSlide(Theme.EditSub.SlideBackground, BackgroundData, BackgroundVal);
  SelectsS[BackgroundSlideId].Text.Align := 0;
  SelectsS[BackgroundSlideId].Text.X := SelectsS[BackgroundSlideId].Texture.X + 3;

  // video header
  VideoSlideId := AddSelectSlide(Theme.EditSub.SlideVideo, VideoData, VideoVal);
  SelectsS[VideoSlideId].Text.Align := 0;
  SelectsS[VideoSlideId].Text.X := SelectsS[VideoSlideId].Texture.X + 3;

  // videogap header
  VideoGapSlideId := AddSelectSlide(Theme.EditSub.SlideVideoGap, VideoGapData, VideoGapVal);
  SelectsS[VideoGapSlideId].Text.Align := 0;
  SelectsS[VideoGapSlideId].Text.X := SelectsS[VideoGapSlideId].Texture.X + 3;

  // BPM header
  BPMSlideId := AddSelectSlide(Theme.EditSub.SlideBPM, BPMData, BPMVal);
  SelectsS[BPMSlideId].Text.Align := 0;
  SelectsS[BPMSlideId].Text.X := SelectsS[BPMSlideId].Texture.X + 3;

  // GAP header
  GAPSlideId := AddSelectSlide(Theme.EditSub.SlideGAP, GAPData, GAPVal);
  SelectsS[GAPSlideId].Text.Align := 0;
  SelectsS[GAPSlideId].Text.X := SelectsS[GAPSlideId].Texture.X + 3;

  // StartTag header
  StartTagSlideId := AddSelectSlide(Theme.EditSub.SlideStartTag, StartTagData, StartTagVal);
  SelectsS[StartTagSlideId].Text.Align := 0;
  SelectsS[StartTagSlideId].Text.X := SelectsS[StartTagSlideId].Texture.X + 3;

  // EndTag header
  EndTagSlideId := AddSelectSlide(Theme.EditSub.SlideEndTag, EndTagData, EndTagVal);
  SelectsS[EndTagSlideId].Text.Align := 0;
  SelectsS[EndTagSlideId].Text.X := SelectsS[EndTagSlideId].Texture.X + 3;

  // MedleyStart header
  MedleyStartSlideId := AddSelectSlide(Theme.EditSub.SlideMedleyStart, MedleyStartData, MedleyStartVal);
  SelectsS[MedleyStartSlideId].Text.Align := 0;
  SelectsS[MedleyStartSlideId].Text.X := SelectsS[MedleyStartSlideId].Texture.X + 3;

  // MedleyEnd header
  MedleyEndSlideId := AddSelectSlide(Theme.EditSub.SlideMedleyEnd, MedleyEndData, MedleyEndVal);
  SelectsS[MedleyEndSlideId].Text.Align := 0;
  SelectsS[MedleyEndSlideId].Text.X := SelectsS[MedleyEndSlideId].Texture.X + 3;

  // PreviewStart header
  PreviewStartSlideId := AddSelectSlide(Theme.EditSub.SlidePreviewStart, PreviewStartData, PreviewStartVal);
  SelectsS[PreviewStartSlideId].Text.Align := 0;
  SelectsS[PreviewStartSlideId].Text.X := SelectsS[PreviewStartSlideId].Texture.X + 3;

  // Relative header
  RelativeSlideId := AddSelectSlide(Theme.EditSub.SlideRelative, RelativeData, RelativeVal);
  SelectsS[RelativeSlideId].Text.Align := 0;
  SelectsS[RelativeSlideId].Text.X := SelectsS[RelativeSlideId].Texture.X + 3;

  // background image & preview
  BackgroundImageId := AddStatic(Theme.EditSub.BackgroundImage);
  Statics[BackgroundImageId].Visible := false;

  // note info
  // start header
  StartSlideId := AddSelectSlide(Theme.EditSub.SlideStart, StartData, StartVal);
  SelectsS[StartSlideId].Text.Align := 0;
  SelectsS[StartSlideId].Text.X := SelectsS[StartSlideId].Texture.X + 3;

  // duration header
  DurationSlideId := AddSelectSlide(Theme.EditSub.SlideDuration, DurationData, DurationVal);
  SelectsS[DurationSlideId].Text.Align := 0;
  SelectsS[DurationSlideId].Text.X := SelectsS[DurationSlideId].Texture.X + 3;

  // tone header
  ToneSlideId := AddSelectSlide(Theme.EditSub.SlideTone, ToneData, ToneVal);
  SelectsS[ToneSlideId].Text.Align := 0;
  SelectsS[ToneSlideId].Text.X := SelectsS[ToneSlideId].Texture.X + 3;

  // lyrics header
  LyricSlideId := AddSelectSlide(Theme.EditSub.SlideLyric, LyricData, LyricVal);
  SelectsS[LyricSlideId].Text.Align := 0;
  SelectsS[LyricSlideId].Text.X := SelectsS[LyricSlideId].Texture.X + 3;

  // control buttons
  UndoButtonId         := AddButton(Theme.EditSub.undo);
  PreviousSeqButtonID  := AddButton(Theme.EditSub.previousseq);
  NextSeqButtonID      := AddButton(Theme.EditSub.nextseq);
  FreestyleButtonID    := AddButton(Theme.EditSub.freestyle);
  GoldButtonID         := AddButton(Theme.EditSub.gold);
  PlayOnlyButtonID     := AddButton(Theme.EditSub.PlayOnly);
  PlayWithNoteButtonID := AddButton(Theme.EditSub.PlayWithNote);
  PlayNoteButtonID     := AddButton(Theme.EditSub.PlayNote);
  MicrophoneButtonId := AddButton(Theme.EditSub.Microphone);
  if Length(Button[MicrophoneButtonId].Text) = 0 then
    AddButtonText(4, 0, Theme.EditSub.TextInfo.ColR, Theme.EditSub.TextInfo.ColG,
      Theme.EditSub.TextInfo.ColB, Theme.EditSub.TextInfo.Font,
      Theme.EditSub.TextInfo.Style, 14, 0, '');
  SetMicrophoneEnabled(false);

  // current line
  TextSentence := AddButton(Theme.EditSub.ButtonCurrentLine);

  // current note
  TextNote := AddButton(Theme.EditSub.ButtonCurrentNote);

  // Audio Volume
  VolumeAudioSlideId := AddSelectSlide(Theme.EditSub.SelectVolAudio, VolumeAudioIndex, VolumeAudio);
  SelectsS[VolumeAudioSlideId].ClickSelectsPosition := true;

  // Midi Volume
  VolumeMidiSlideId := AddSelectSlide(Theme.EditSub.SelectVolMidi, VolumeMidiIndex, VolumeMidi);
  SelectsS[VolumeMidiSlideId].ClickSelectsPosition := true;

  // Click Volume
  VolumeClickSlideId := AddSelectSlide(Theme.EditSub.SelectVolClick, VolumeClickIndex, VolumeClick);
  SelectsS[VolumeClickSlideId].ClickSelectsPosition := true;

  {

  }

  // info text
  TextInfo := AddText(Theme.EditSub.TextInfo);

  // in notes place -> for move notes by mouse
  //NotesBackgroundId := AddSelectSlide(Theme.EditSub.NotesBackground, i, Empty);

  // Initialize Piano Keys to default values
  PianoKeysLow := Ini.PianoKeysLow;
  PianoKeysHigh := Ini.PianoKeysHigh;

  {$IFDEF MSWINDOWS}
  OpenMidiIn(OnMidiNote);
  {$ENDIF}
end;

destructor TScreenEditSub.Destroy;
var I: integer;
begin
  CloseMidiIn;
  for I := 0 to High(EditorLyrics) do EditorLyrics[I].Free;
  Tex_PrevBackground.Free;
  StopMidiPlayback;
  FreeAndNil(MidiOut);
  inherited;
end;

procedure TScreenEditSub.OnShow;
const
  SUPPORTED_EXTS_AUDIO: array[0..4]  of string = ('.mp3', '.flac', '.wav', '.ogg', '.m4a');
  SUPPORTED_EXTS_IMAGE: array[0..1]  of string = ('.jpg', '.png');
  SUPPORTED_EXTS_VIDEO: array[0..12] of string = ('.avi', '.mov', '.divx', '.mkv', '.mpeg', '.mpg', '.mp4', '.mpeg', '.m2v', '.ts', '.webm', '.wmv', '.gif');
var
  Files:       TPathDynArray;
  FileIndex:   Integer;
  TrackIndex, LineIndex, NoteIndex: Integer;
  VolumeIndex: Integer;
  Ext:         string;
  TimingErrors: UTF8String;

begin
  inherited;
  SoundLib.PauseBgMusic;
  // reset video playback engine
  CurrentTrack := 0;
  fCurrentVideo := nil;
  AudioPlayback.Stop;
  PlaySentence := false;
  PlayOne := false;
  PlaySentenceMidi := false;
  PlayOneMidi := false;
  ManualPreviewNavigation := false;
  MidiSyncToAudio := false;
  CuePlaybackActive := false;
  Text[TextInfo].Text := '';
  Log.LogStatus('Initializing', 'TEditScreen.OnShow');
  LoadSingScreenTextures;
  Xmouse := 0;
  VolumeDragSlideId := -1;

  ResetSingTemp;
  GoldenRec.KillAll;
//  SetLength(UndoSong, 0);
  SetLength(UndoLines, 0);
  SetLength(UndoStateNote, 0);
  SetLength(Undoheader, 0);

  try
    // reread header with custom tags
    Error := not CurrentSong.Analyse(true, false, false, 0, true);

    // with the duet/medley code, TSong.Analyse is already loading the song
    //if not Error then
    //  Error := not CurrentSong.LoadSong(false);
  except
    on E: Exception do
    begin
      Log.LogError(E.ClassName + ': ' + E.Message, 'Editor.LoadSong');
      Error := true;
    end;
  end;
  if Error then
    Log.LogError(CurrentSong.Path.Append(CurrentSong.FileName).ToUTF8 + ': ' + CurrentSong.LastError, 'Editor.LoadSong');

  if not Error then
  begin
    EditorVoiceCount := Length(CurrentSong.Tracks);
    ResizeEditorVoices;
  end;

  if Error then
  begin
    //Error Loading Song -> Go back to Song Screen and Show some Error Message
    FadeTo(@ScreenSong);
    ScreenPopupError.ShowPopup (Language.Translate('ERROR_CORRUPT_SONG'));
    Exit;
  end
  else
  begin
    for TrackIndex := 0 to High(CurrentSong.Tracks) do
      for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
        with CurrentSong.Tracks[TrackIndex].Lines[LineIndex] do
        begin
          BaseNote := High(Integer);
          for NoteIndex := 0 to HighNote do
            BaseNote := Min(BaseNote, Notes[NoteIndex].Tone);
        end;
    // run additional timing checks (note/linebreak overlaps)
    // if there are problems, show them in a popup but still allow editing
    // the function returns false if no errors were found
    if CheckTimingSyntaxErrors(TimingErrors) then
    begin
      if TimingErrors <> '' then
        ScreenPopupError.ShowPopup(TimingErrors);
    end;
    UpdateMidiPitchOffset;
    MidiOut := TMidiOutput.Create(nil);
      // run additional timing checks (note/linebreak overlaps)
      // if there are problems, show them in a popup but still allow editing
      if CheckTimingSyntaxErrors(TimingErrors) then
      begin
        if TimingErrors <> '' then
          ScreenPopupError.ShowPopup(TimingErrors);
      end;
    MidiOut.Open;

    if not Help.SetHelpID(ID) then
      Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenEditSub');

    //    Text[TextTitle].Text :=   CurrentSong.Title;

    // Header Title
    SetLength(TitleVal, 1);
    TitleVal[0] := CurrentSong.Title;
    SlideTitleIndex := 1;
    UpdateSelectSlideOptions(TitleSlideId,TitleVal,SlideTitleIndex);
    SelectsS[TitleSlideId].TextOpt[0].Align := 0;
    SelectsS[TitleSlideId].TextOpt[0].X := SelectsS[TitleSlideId].TextureSBG.X + 5;

    // Header Artist
    SetLength(ArtistVal, 1);
    ArtistVal[0] := CurrentSong.Artist;
    SlideArtistIndex := 1;
    UpdateSelectSlideOptions(ArtistSlideId,ArtistVal,SlideArtistIndex);
    SelectsS[ArtistSlideId].TextOpt[0].Align := 0;
    SelectsS[ArtistSlideId].TextOpt[0].X := SelectsS[ArtistSlideId].TextureSBG.X + 5;

    // Header Language
    SetLength(LanguageVal, 1);
    LanguageVal[0] := ifthen(CurrentSong.Language <> 'Unknown', CurrentSong.Language, NOT_SET);
    SlideLanguageIndex := 1;
    UpdateSelectSlideOptions(LanguageSlideId,LanguageVal,SlideLanguageIndex);
    SelectsS[LanguageSlideId].TextOpt[0].Align := 0;
    SelectsS[LanguageSlideId].TextOpt[0].X := SelectsS[LanguageSlideId].TextureSBG.X + 5;

    // Header Edition
    SetLength(EditionVal, 1);
    EditionVal[0] := ifthen(CurrentSong.Edition <> 'Unknown', CurrentSong.Edition, NOT_SET);
    SlideEditionIndex := 1;
    UpdateSelectSlideOptions(EditionSlideId,EditionVal,SlideEditionIndex);
    SelectsS[EditionSlideId].TextOpt[0].Align := 0;
    SelectsS[EditionSlideId].TextOpt[0].X := SelectsS[EditionSlideId].TextureSBG.X + 5;

    // Header Genre
    SetLength(GenreVal, 1);
    GenreVal[0] := ifthen(CurrentSong.Genre <> 'Unknown', CurrentSong.Genre, NOT_SET);
    SlideGenreIndex := 1;
    UpdateSelectSlideOptions(GenreSlideId,GenreVal,SlideGenreIndex);
    SelectsS[GenreSlideId].TextOpt[0].Align := 0;
    SelectsS[GenreSlideId].TextOpt[0].X := SelectsS[GenreSlideId].TextureSBG.X + 5;

    // Header Year
    SetLength(YearVal, 1);
    YearVal[0] := ifthen(CurrentSong.Year <> 0, IntToStr(CurrentSong.Year), NOT_SET);
    SlideYearIndex := 1;
    UpdateSelectSlideOptions(YearSlideId,YearVal,SlideYearIndex);
    SelectsS[YearSlideId].TextOpt[0].Align := 0;
    SelectsS[YearSlideId].TextOpt[0].X := SelectsS[YearSlideId].TextureSBG.X + 5;

    // Header Creator
    SetLength(CreatorVal, 1);
    CreatorVal[0] := ifthen(CurrentSong.Creator <> '', CurrentSong.Creator, NOT_SET);
    SlideCreatorIndex := 1;
    UpdateSelectSlideOptions(CreatorSlideId,CreatorVal,SlideCreatorIndex);
    SelectsS[CreatorSlideId].TextOpt[0].Align := 0;
    SelectsS[CreatorSlideId].TextOpt[0].X := SelectsS[CreatorSlideId].TextureSBG.X + 5;

    // Header MP3 / AUDIO
    SetLength(MP3Val, 0);
    SetLength(Files, 0);
    SlideMP3Index := -1;

    for Ext in SUPPORTED_EXTS_AUDIO do
      Songs.FindFilesByExtension(Path(includeTrailingPathDelimiter(CurrentSong.Path.ToNative)), Path(Ext), true, Files);

    for FileIndex := 0 to High(Files) do
    begin
      SetLength(MP3Val, High(MP3Val) + 2);
      MP3Val[FileIndex] := filesystem.ExtractFileName(Files[FileIndex]).ToUTF8;
      if (UTF8CompareText(MP3Val[FileIndex],CurrentSong.Audio.ToUTF8) = 0) then
            SlideMP3Index := FileIndex;
    end;
    UpdateSelectSlideOptions(MP3SlideId,MP3Val,SlideMP3Index);

    // Header Cover
    SetLength(Files, 0);
    SetLength(CoverVal, 0);
    SlideCoverIndex := -1;

    for Ext in SUPPORTED_EXTS_IMAGE do
      Songs.FindFilesByExtension(Path(includeTrailingPathDelimiter(CurrentSong.Path.ToNative)), Path(Ext), true, Files);

    for FileIndex := 0 to High(Files) do
    begin
      SetLength(CoverVal, High(CoverVal) + 2);
      CoverVal[FileIndex] := ExtractFileName(Files[FileIndex].ToUTF8());
      if UTF8CompareText(CoverVal[FileIndex], CurrentSong.Cover.ToUTF8) = 0 then
            SlideCoverIndex := FileIndex;
    end;

    if High(Files) < 0 then
    begin
      SetLength(CoverVal, 1);
      CoverVal[0] := CurrentSong.Cover.ToUTF8;
      SlideCoverIndex := 0;
    end;
    UpdateSelectSlideOptions(CoverSlideId,CoverVal,SlideCoverIndex);

    // Header Background
    SetLength(Files, 0);
    SetLength(BackgroundVal, 0);
    SlideBackgroundIndex := -1;

    for Ext in SUPPORTED_EXTS_IMAGE do
      Songs.FindFilesByExtension(Path(includeTrailingPathDelimiter(CurrentSong.Path.ToNative)), Path(Ext), true, Files);

    for FileIndex := 0 to High(Files) do
    begin
      SetLength(BackgroundVal, High(BackgroundVal) + 2);
      BackgroundVal[FileIndex] := ExtractFileName(Files[FileIndex].ToUTF8());
      if UTF8CompareText(BackgroundVal[FileIndex], CurrentSong.Background.ToUTF8) = 0 then
            SlideBackgroundIndex := FileIndex;
    end;

    if High(Files) < 0 then
    begin
      SetLength(BackgroundVal, 1);
      BackgroundVal[0] := CurrentSong.Background.ToUTF8;
      SlideBackgroundIndex := 0;
    end;
    UpdateSelectSlideOptions(BackgroundSlideId,BackgroundVal,SlideBackgroundIndex);

    // Header Video
    SetLength(Files, 0);
    SetLength(VideoVal, 0);
    SlideVideoIndex := -1;
    for Ext in SUPPORTED_EXTS_VIDEO do
      Songs.FindFilesByExtension(Path(includeTrailingPathDelimiter(CurrentSong.Path.ToNative)), Path(Ext), true, Files);

    for FileIndex := 0 to High(Files) do
    begin
      SetLength(VideoVal, High(VideoVal) + 2);
      VideoVal[FileIndex] := ExtractFileName(Files[FileIndex].ToUTF8());
      if UTF8CompareText(VideoVal[FileIndex], CurrentSong.Video.ToUTF8) = 0 then
            SlideVideoIndex := FileIndex;
    end;

    if High(Files) < 0 then
    begin
      SetLength(VideoVal, 1);
      VideoVal[0] := CurrentSong.Video.ToUTF8;
      SlideVideoIndex := 0;
    end;
    UpdateSelectSlideOptions(VideoSlideId,VideoVal,SlideVideoIndex);

    // Header VideoGap
    SetLength(VideoGapVal, 1);
    VideoGapVal[0] := '';
    SlideVideoGapIndex := 1;
    UpdateSelectSlideOptions(VideoGapSlideId,VideoGapVal,SlideVideoGapIndex);
    SelectsS[VideoGapSlideId].TextOpt[0].Align := 0;
    SelectsS[VideoGapSlideId].TextOpt[0].X := SelectsS[VideoGapSlideId].TextureSBG.X + 5;

    // Header BPM
    SetLength(BPMVal, 1);
    BPMVal[0] := '';
    SlideBPMIndex := 1;
    UpdateSelectSlideOptions(BPMSlideId,BPMVal,SlideBPMIndex);
    SelectsS[BPMSlideId].TextOpt[0].Align := 0;
    SelectsS[BPMSlideId].TextOpt[0].X := SelectsS[BPMSlideId].TextureSBG.X + 5;

    // Header GAP
    SetLength(GAPVal, 1);
    GAPVal[0] := '';
    SlideGAPIndex := 1;
    UpdateSelectSlideOptions(GAPSlideId,GAPVal,SlideGAPIndex);
    SelectsS[GAPSlideId].TextOpt[0].Align := 0;
    SelectsS[GAPSlideId].TextOpt[0].X := SelectsS[GAPSlideId].TextureSBG.X + 5;

    // Header StartTag
    SetLength(StartTagVal, 1);
    StartTagVal[0] := '';
    SlideStartTagIndex := 1;
    UpdateSelectSlideOptions(StartTagSlideId,StartTagVal,SlideStartTagIndex);
    SelectsS[StartTagSlideId].TextOpt[0].Align := 0;
    SelectsS[StartTagSlideId].TextOpt[0].X := SelectsS[StartTagSlideId].TextureSBG.X + 5;

    // Header EndTag
    SetLength(EndTagVal, 1);
    EndTagVal[0] := '';
    SlideEndTagIndex := 1;
    UpdateSelectSlideOptions(EndTagSlideId,EndTagVal,SlideEndTagIndex);
    SelectsS[EndTagSlideId].TextOpt[0].Align := 0;
    SelectsS[EndTagSlideId].TextOpt[0].X := SelectsS[EndTagSlideId].TextureSBG.X + 5;

    // Header MedleyStart
    SetLength(MedleyStartVal, 1);
    MedleyStartVal[0] := '';
    SlideMedleyStartIndex := 1;
    UpdateSelectSlideOptions(MedleyStartSlideId,MedleyStartVal,SlideMedleyStartIndex);
    SelectsS[MedleyStartSlideId].TextOpt[0].Align := 0;
    SelectsS[MedleyStartSlideId].TextOpt[0].X := SelectsS[MedleyStartSlideId].TextureSBG.X + 5;

    // Header MedleyEnd
    SetLength(MedleyEndVal, 1);
    MedleyEndVal[0] := '';
    SlideMedleyEndIndex := 1;
    UpdateSelectSlideOptions(MedleyEndSlideId,MedleyEndVal,SlideMedleyEndIndex);
    SelectsS[MedleyEndSlideId].TextOpt[0].Align := 0;
    SelectsS[MedleyEndSlideId].TextOpt[0].X := SelectsS[MedleyEndSlideId].TextureSBG.X + 5;

    // Header PreviewStart
    SetLength(PreviewStartVal, 1);
    PreviewStartVal[0] := '';
    SlidePreviewStartIndex := 1;
    UpdateSelectSlideOptions(PreviewStartSlideId,PreviewStartVal,SlidePreviewStartIndex);
    SelectsS[PreviewStartSlideId].TextOpt[0].Align := 0;
    SelectsS[PreviewStartSlideId].TextOpt[0].X := SelectsS[PreviewStartSlideId].TextureSBG.X + 5;

    // Header Relative
    SetLength(RelativeVal, 1);
    RelativeVal[0] := '';
    UpdateSelectSlideOptions(RelativeSlideId,RelativeVal,SlideRelativeIndex);
    SelectsS[RelativeSlideId].TextOpt[0].Align := 0;
    SelectsS[RelativeSlideId].TextOpt[0].X := SelectsS[RelativeSlideId].TextureSBG.X + 5;

    // Header Start
    SetLength(StartVal, 1);
    StartVal[0] := '';
    SlideStartIndex := 1;
    UpdateSelectSlideOptions(StartSlideId,StartVal,SlideStartIndex);
    SelectsS[StartSlideId].TextOpt[0].Align := 0;
    SelectsS[StartSlideId].TextOpt[0].X := SelectsS[StartSlideId].TextureSBG.X + 5;

    // Header Duration
    SetLength(DurationVal, 1);
    DurationVal[0] := '';
    SlideDurationIndex := 1;
    UpdateSelectSlideOptions(DurationSlideId,DurationVal,SlideDurationIndex);
    SelectsS[DurationSlideId].TextOpt[0].Align := 0;
    SelectsS[DurationSlideId].TextOpt[0].X := SelectsS[DurationSlideId].TextureSBG.X + 5;

    // Header Tone
    SetLength(ToneVal, 1);
    ToneVal[0] := '';
    SlideDurationIndex := 1;
    UpdateSelectSlideOptions(ToneSlideId,ToneVal,SlideToneIndex);
    SelectsS[ToneSlideId].TextOpt[0].Align := 0;
    SelectsS[ToneSlideId].TextOpt[0].X := SelectsS[ToneSlideId].TextureSBG.X + 5;

    // Header Lyric
    SetLength(LyricVal, 1);
    LyricVal[0] := '';
    SlideLyricIndex := 1;
    UpdateSelectSlideOptions(LyricSlideId,LyricVal,SlideLyricIndex);
    SelectsS[LyricSlideId].TextOpt[0].Align := 0;
    SelectsS[LyricSlideId].TextOpt[0].X := SelectsS[LyricSlideId].TextureSBG.X + 5;

    // volume slides
    SetLength(VolumeAudio, 0);
    SetLength(VolumeMidi, 0);
    SetLength(VolumeClick, 0);
    for VolumeIndex := 0 to 100 do
    begin
      SetLength(VolumeAudio, High(VolumeAudio) + 2);
      SetLength(VolumeMidi,  High(VolumeMidi)  + 2);
      SetLength(VolumeClick, High(VolumeClick) + 2);
      VolumeAudio[VolumeIndex] := IntToStr(VolumeIndex);
      VolumeMidi[VolumeIndex]  := IntToStr(VolumeIndex);
      VolumeClick[VolumeIndex] := IntToStr(VolumeIndex);
    end;
    VolumeAudioIndex := EnsureRange(Ini.AudioVolume, 0, 100);
    VolumeMidiIndex  := 100;
    VolumeClickIndex := EnsureRange(Ini.SfxVolume, 0, 100);
    UpdateSelectSlideOptions(VolumeAudioSlideId, VolumeAudio, VolumeAudioIndex);
    UpdateSelectSlideOptions(VolumeMidiSlideId,  VolumeMidi,  VolumeMidiIndex);
    UpdateSelectSlideOptions(VolumeClickSlideId, VolumeClick, VolumeClickIndex);

    for TrackIndex := 0 to High(CurrentSong.Tracks) do
    begin
      CurrentSong.Tracks[TrackIndex].CurrentLine := 0;
      CurrentNote[TrackIndex] := 0;
      CurrentSong.Tracks[TrackIndex].Lines[0].Notes[0].Color := P1_INVERTED;
      UpdateLineBaseNote(TrackIndex, 0);
    end;

    AudioPlayBack.Open(CurrentSong.Path.Append(CurrentSong.Audio),nil);
    //Set Down Music Volume for Better hearability of Midi Sounds
    //Music.SetVolume(0.4);

    // finding the note for the Medley section
    MedleyNotes := Default(TMedleyNotes);
    if (CurrentSong.Medley.Source = msTag) then
    begin
      if (CurrentSong.Medley.EndBeat > 0) then MedleyNotes.end_ := FindNote(CurrentSong.Medley.EndBeat);
      if (CurrentSong.Medley.EndBeat > CurrentSong.Medley.StartBeat) then MedleyNotes.start := FindNote(CurrentSong.Medley.StartBeat);

      MedleyNotes.isEnd   := (MedleyNotes.end_.line > 0)  or (MedleyNotes.end_.note  >= 0);
      MedleyNotes.isStart := (MedleyNotes.start.line > 0) or (MedleyNotes.start.note >= 0);
    end;

    // set preview start
    MedleyNotes.Preview := FindNote(round(GetMidBeat(CurrentSong.PreviewStart - CurrentSong.GAP/1000)));
    CurrentSong.Tracks[MedleyNotes.Preview.track].Lines[MedleyNotes.Preview.line].Notes[MedleyNotes.Preview.note].IsStartPreview := true;
    CurrentSong.PreviewStart := round(GetTimeFromBeat(CurrentSong.Tracks[MedleyNotes.Preview.track].Lines[MedleyNotes.Preview.line].Notes[MedleyNotes.Preview.note].StartBeat) * 1000) / 1000;

    for TrackIndex := 0 to High(CurrentSong.Tracks) do
    begin
      EditorLyrics[TrackIndex].Clear;

      EditorLyrics[TrackIndex].X     := Theme.EditSub.TextSentence.X;
      EditorLyrics[TrackIndex].Y     := Theme.EditSub.TextSentence.Y;
      EditorLyrics[TrackIndex].Align := Theme.EditSub.TextSentence.Align;
      EditorLyrics[TrackIndex].Size  := Theme.EditSub.TextSentence.Size;
      EditorLyrics[TrackIndex].ColR  := Theme.EditSub.TextSentence.ColR;
      EditorLyrics[TrackIndex].ColG  := Theme.EditSub.TextSentence.ColG;
      EditorLyrics[TrackIndex].ColB  := Theme.EditSub.TextSentence.ColB;
      EditorLyrics[TrackIndex].DColR := Theme.EditSub.TextSentence.DColR;
      EditorLyrics[TrackIndex].DColG := Theme.EditSub.TextSentence.DColG;
      EditorLyrics[TrackIndex].DColB := Theme.EditSub.TextSentence.DColB;

      EditorLyrics[TrackIndex].AddLine(TrackIndex, 0);
      EditorLyrics[TrackIndex].Selected := 0;
    end;

    NotesH[0] := 7;
    NotesW[0] := 4;
    ResizeNoteLeft := false;
    ResizeNoteRight := false;
    MoveNote := false;
    PressedNoteId := -1;
    DragHasMoved := false;
    DragUndoCopied := false;
    PendingNoteClickCooldownUntil := 0;
    CancelPendingNoteClick;
    //show transparent background for notes
    ShowInteractiveBackground;
    // Opening an editor must not acquire the microphone implicitly.
    SetMicrophoneEnabled(false);
  end;

  // background picture
  try
    if (not (CurrentSong.Background = PATH_NONE) and CurrentSong.Path.Append(CurrentSong.Background).Exists) then
    begin
      Tex_PrevBackground.Free;
      Tex_PrevBackground := Renderer.LoadTexture(CurrentSong.Path.Append(CurrentSong.Background));
      Statics[BackgroundImageId].Texture.Free;
      Statics[BackgroundImageId].Texture   := Tex_PrevBackground.Clone;
      Statics[BackgroundImageId].Texture.X := Theme.EditSub.BackgroundImage.X;
      Statics[BackgroundImageId].Texture.Y := Theme.EditSub.BackgroundImage.Y;
      Statics[BackgroundImageId].Texture.W := Theme.EditSub.BackgroundImage.W;
      Statics[BackgroundImageId].Texture.H := Theme.EditSub.BackgroundImage.H;
      Statics[BackgroundImageId].Visible := false;
    end;
  except
    Log.LogError('Background could not be loaded: ' + CurrentSong.Background.ToNative);
    FreeAndNil(Tex_PrevBackground);
  end;

  //Interaction := 0;
  TextEditMode := false;
  TitleEditMode := false;
  ArtistEditMode := false;
  LanguageEditMode := false;
  EditionEditMode := false;
  GenreEditMode := false;
  YearEditMode := false;
  CreatorEditMode := false;
  VoiceNameEditMode := false;
  VoiceCountEditMode := false;
  BPMEditMode := false;
  StopTextInput;

  editLengthText := 0;
  TextPosition := -1;
end;

procedure TScreenEditSub.OnShowFinish;
begin
  inherited;
  {$IF DEFINED(LINUX) OR DEFINED(DARWIN)}
  OpenMidiIn(OnMidiNote);
  {$ENDIF}
  // The outgoing song screen resets the shared playback volume in OnHide,
  // after this editor's OnShow opened its audio. Reapply the editor's setting.
  AudioPlayback.SetVolume(EnsureRange(Ini.AudioVolume, 0, 100) / 100);
end;

procedure TScreenEditSub.SyncVolumeSlidersFromIni;
var
  NewAudio: Integer;
  NewClick: Integer;
begin
  NewAudio := EnsureRange(Ini.AudioVolume, 0, 100);
  if (VolumeAudioIndex <> NewAudio) and
     (VolumeAudioSlideId >= 0) and (VolumeAudioSlideId <= High(SelectsS)) then
  begin
    VolumeAudioIndex := NewAudio;
    SelectsS[VolumeAudioSlideId].SelectedOption := VolumeAudioIndex;
  end;

  NewClick := EnsureRange(Ini.SfxVolume, 0, 100);
  if (VolumeClickIndex <> NewClick) and
     (VolumeClickSlideId >= 0) and (VolumeClickSlideId <= High(SelectsS)) then
  begin
    VolumeClickIndex := NewClick;
    SelectsS[VolumeClickSlideId].SelectedOption := VolumeClickIndex;
    RescheduleCuePlayback;
  end;
end;

function TScreenEditSub.Draw: boolean;
var
  LastLine:  Integer;
  NoteIndex: Integer;
  Count:     Integer;
begin
  {$IF DEFINED(LINUX) OR DEFINED(DARWIN)}
  PollMidiIn;
  {$ENDIF}
  SyncVolumeSlidersFromIni;
  PlayPendingNoteClick;

  // midi music
  if PlaySentenceMidi and not PlayOneMidi then
  begin
    MidiPos := GetPreviewPosition;

    // stop the music
    if (MidiPos > MidiStop) then
    begin
      StopMidiPlayback;
    end;

    // click
    CurrentBeat := Floor(GetMidBeat(MidiPos - CurrentSong.GAP / 1000));
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_CURRENT_BEAT') + ' ' + IntToStr(CurrentBeat);
  end; // if PlaySentenceMidi

  // Keep the playback clock moving even while browsing elsewhere.
  if (PlaySentence or PlayVideo) then
  begin
    CurrentBeat := Floor(GetMidBeat(AudioPlayback.Position - (CurrentSong.GAP) / 1000));
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_CURRENT_BEAT') + ' ' + IntToStr(CurrentBeat);
  end;

  // Follow playback until the user navigates to another note or line.
  if not ManualPreviewNavigation and
     (PlaySentence or PlaySentenceMidi or PlayVideo) and not PlayOne then
  begin

    // store current line, find next line to given beat
    LastLine := CurrentSong.Tracks[CurrentTrack].CurrentLine;
    while (CurrentSong.Tracks[CurrentTrack].CurrentLine < High(CurrentSong.Tracks[CurrentTrack].Lines)) and (CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat < CurrentBeat) do
      inc(CurrentSong.Tracks[CurrentTrack].CurrentLine);

    // only update lyric if line changes
    if CurrentSong.Tracks[CurrentTrack].CurrentLine <> LastLine then
    begin
      CurrentSong.Tracks[CurrentTrack].Lines[LastLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
      EditorLyrics[CurrentTrack].AddLine(CurrentTrack, CurrentSong.Tracks[CurrentTrack].CurrentLine);
      EditorLyrics[CurrentTrack].Selected := 0;
      CurrentNote[CurrentTrack] := 0;
      ShowInteractiveBackground;
      GoldenRec.KillAll;
    end;

    for NoteIndex := CurrentNote[CurrentTrack] to High(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes) do
    begin
      //note change
      if CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[NoteIndex].StartBeat < CurrentBeat then
      begin
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := 1;
        CurrentNote[CurrentTrack] := NoteIndex;
        EditorLyrics[CurrentTrack].Selected := CurrentNote[CurrentTrack];
        CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Color := P1_INVERTED;
      end; //if
    end; //for NoteIndex}
  end; //end move cursor

  // music
  if (PlaySentence or PlayVideo or PlayOne) then
  begin
    // stop the music
    if (AudioPlayback.Position >= PlayStopTime) or AudioPlayback.Finished then
    begin
      AudioPlayback.Stop;
      PlaySentence := false;
      PlayOne := false;
      PlayVideo := false;
      StopVideoPreview;
      if CuePlaybackActive then
        StopMidiPlayback;
    end;

  end; // if PlaySentence

  if PlayOneMidi then
  begin
    MidiPos := GetPreviewPosition;
    // stop the music
    if (MidiPos > MidiStop) then
    begin
      StopMidiPlayback;
    end;

    // click
    CurrentBeat := Floor(GetMidBeat(MidiPos - CurrentSong.GAP / 1000));
    Text[TextInfo].Text := Language.Translate('EDIT_INFO_CURRENT_BEAT') + ' ' + IntToStr(CurrentBeat);
  end; // if PlayOneNoteMidi

  Button[TextSentence].Text[0].Text := Language.Translate('EDIT_INFO_CURRENT_LINE') + ' ' + IntToStr(CurrentSong.Tracks[CurrentTrack].CurrentLine + 1) + ' / ' + IntToStr(CurrentSong.Tracks[CurrentTrack].Number);
  Button[TextNote].Text[0].Text :=  Language.Translate('EDIT_INFO_CURRENT_NOTE') + ' ' + IntToStr(CurrentNote[CurrentTrack] + 1) + ' / ' + IntToStr(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HighNote + 1);

  // Song info
  // VideoGap
  VideoGapVal[0] := ifthen(CurrentSong.VideoGAP <> 0, FloatToStr(CurrentSong.VideoGAP) + ' s', NOT_SET);
  SelectsS[VideoGapSlideId].TextOpt[0].Text := VideoGapVal[0];
  // BPM
  if not BPMEditMode then
  begin
    BPMVal[0] := FloatToStr(CurrentSong.BPM / 4);
    SelectsS[BPMSlideId].TextOpt[0].Text := BPMVal[0];
  end;
  // GAP
  GAPVal[0] := FloatToStr(CurrentSong.GAP) + ' ms';
  SelectsS[GAPSlideId].TextOpt[0].Text := GAPVal[0];
  // StartTag
  StartTagVal[0] := ifthen(CurrentSong.Start <> 0.0, FloatToStr(CurrentSong.Start) + ' s', NOT_SET);
  SelectsS[StartTagSlideId].TextOpt[0].Text := StartTagVal[0];
  // EndTag
  EndTagVal[0] := ifthen(CurrentSong.Finish > 0.0, FloatToStr(CurrentSong.Finish) + ' ms', NOT_SET);
  SelectsS[EndTagSlideId].TextOpt[0].Text := EndTagVal[0];
  SelectsS[MedleyStartSlideId].Text.Text := 'P' + IntToStr(CurrentTrack + 1) + ':';
  MedleyStartVal[0] := CurrentSong.DuetNames[CurrentTrack];
  SelectsS[MedleyStartSlideId].TextOpt[0].Text := MedleyStartVal[0];
  SelectsS[MedleyStartSlideId].TextOpt[0].Writable := true;
  SelectsS[MedleyStartSlideId].TextOpt[0].Align := 1;
  SelectsS[MedleyStartSlideId].TextOpt[0].X := SelectsS[MedleyStartSlideId].TextureSBG.X + SelectsS[MedleyStartSlideId].TextureSBG.W / 2;
  SelectsS[MedleyStartSlideId].TextOpt[0].W := Max(1, SelectsS[MedleyStartSlideId].TextureSBG.W -
    2 * (Max(SelectsS[MedleyStartSlideId].Tex_SelectS_ArrowL.W,
      SelectsS[MedleyStartSlideId].Tex_SelectS_ArrowR.W) + Theme.EditSub.VoiceFieldPadding));
  SelectsS[MedleyStartSlideId].ShowArrows := true;
  SelectsS[MedleyStartSlideId].Tex_SelectS_ArrowL.Alpha := 1;
  SelectsS[MedleyStartSlideId].Tex_SelectS_ArrowR.Alpha := 1;
  SelectsS[MedleyEndSlideId].Text.Text := Language.Translate('EDIT_VOICE_COUNT') + ':';
  MedleyEndVal[0] := IntToStr(EditorVoiceCount);
  SelectsS[MedleyEndSlideId].TextOpt[0].Text := MedleyEndVal[0];
  SelectsS[MedleyEndSlideId].TextOpt[0].Writable := true;
  SelectsS[MedleyEndSlideId].TextOpt[0].Align := 1;
  SelectsS[MedleyEndSlideId].TextOpt[0].X := SelectsS[MedleyEndSlideId].TextureSBG.X + SelectsS[MedleyEndSlideId].TextureSBG.W / 2;
  SelectsS[MedleyEndSlideId].TextOpt[0].W := Max(1, SelectsS[MedleyEndSlideId].TextureSBG.W -
    2 * (Max(SelectsS[MedleyEndSlideId].Tex_SelectS_ArrowL.W,
      SelectsS[MedleyEndSlideId].Tex_SelectS_ArrowR.W) + Theme.EditSub.VoiceFieldPadding));
  SelectsS[MedleyEndSlideId].ShowArrows := true;
  SelectsS[MedleyEndSlideId].Tex_SelectS_ArrowL.Alpha := Ord(EditorVoiceCount > 1);
  SelectsS[MedleyEndSlideId].Tex_SelectS_ArrowR.Alpha := Ord(EditorVoiceCount < SupportedSongVoices);
  // PreviewStart
  if (CurrentSong.HasPreview) then
    PreviewStartVal[0] := FloatToStr(CurrentSong.PreviewStart) + ' s'
  else
    PreviewStartVal[0] := NOT_SET;
  SelectsS[PreviewStartSlideId].TextOpt[0].Text := PreviewStartVal[0];
  if (CurrentSong.Relative) then
    RelativeVal[0] := Language.Translate('SONG_MENU_YES')
  else
    RelativeVal[0] := NOT_SET + ' (' + Language.Translate('SONG_MENU_NO') + ')';
  SelectsS[RelativeSlideId].TextOpt[0].Text := RelativeVal[0];

  //Error reading variables when no song is loaded
  if not (Error or TitleEditMode or TextEditMode) then
  begin
    // Note info
    StartVal[0] := IntToStr(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].StartBeat);
    SelectsS[StartSlideId].TextOpt[0].Text := StartVal[0];
    DurationVal[0] := IntToStr(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Duration);
    SelectsS[DurationSlideId].TextOpt[0].Text := DurationVal[0];
    ToneVal[0] := IntToStr(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Tone) + ' (' + GetNoteName(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Tone) + ')';
    SelectsS[ToneSlideId].TextOpt[0].Text := ToneVal[0];
    LyricVal[0] := CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[CurrentNote[CurrentTrack]].Text;
    SelectsS[LyricSlideId].TextOpt[0].Text := LyricVal[0];
  end;

  // Text Edit Mode
  if TextEditMode or
     TitleEditMode or
     ArtistEditMode or
     LanguageEditMode or
     EditionEditMode or
     GenreEditMode or
     YearEditMode or
     CreatorEditMode or
     VoiceNameEditMode or
     VoiceCountEditMode or
     BPMEditMode then
  begin
    if TextPosition >= 0 then
    SelectsS[CurrentSlideId].TextOpt[0].Text :=
      UTF8Copy(CurrentEditText, 1, TextPosition) + '|' + UTF8Copy(CurrentEditText, TextPosition+1, LengthUTF8(CurrentEditText)-TextPosition);
    editLengthText := LengthUTF8(SelectsS[CurrentSlideId].TextOpt[0].Text);
  end;

  // draw static menu
  DrawBG;

  // header background
  EditDrawBorderedBox(Theme.EditSub.HeaderBackground.X, Theme.EditSub.HeaderBackground.Y, Theme.EditSub.HeaderBackground.W, Theme.EditSub.HeaderBackground.H, Theme.EditSub.HeaderBackground.ColR, Theme.EditSub.HeaderBackground.ColG, Theme.EditSub.HeaderBackground.ColB, Theme.EditSub.HeaderBackground.Alpha);

  // currently selected note info background
  EditDrawBorderedBox(Theme.EditSub.CurrentNoteInfoBackground.X, Theme.EditSub.CurrentNoteInfoBackground.Y, Theme.EditSub.CurrentNoteInfoBackground.W, Theme.EditSub.CurrentNoteInfoBackground.H, Theme.EditSub.CurrentNoteInfoBackground.ColR, Theme.EditSub.CurrentNoteInfoBackground.ColG, Theme.EditSub.CurrentNoteInfoBackground.ColB, Theme.EditSub.CurrentNoteInfoBackground.Alpha);

  // volume slider background
  EditDrawBorderedBox(Theme.EditSub.VolumeSliderBackground.X, Theme.EditSub.VolumeSliderBackground.Y, Theme.EditSub.VolumeSliderBackground.W, Theme.EditSub.VolumeSliderBackground.H, Theme.EditSub.VolumeSliderBackground.ColR, Theme.EditSub.VolumeSliderBackground.ColG, Theme.EditSub.VolumeSliderBackground.ColB, Theme.EditSub.VolumeSliderBackground.Alpha);

  DrawInfoBar(Theme.EditSub.P1InfoBarBackground.X, Theme.EditSub.P1InfoBarBackground.Y,
    Theme.EditSub.P1InfoBarBackground.W, Theme.EditSub.P1InfoBarBackground.H,
    Theme.EditSub.P1InfoBarBackground.ColR, Theme.EditSub.P1InfoBarBackground.ColG,
    Theme.EditSub.P1InfoBarBackground.ColB, Theme.EditSub.P1InfoBarBackground.Alpha, CurrentTrack);

  // sentence background
  EditDrawBorderedBox(Theme.EditSub.SentenceBackground.X, Theme.EditSub.SentenceBackground.Y, Theme.EditSub.SentenceBackground.W, Theme.EditSub.SentenceBackground.H, Theme.EditSub.SentenceBackground.ColR, Theme.EditSub.SentenceBackground.ColG, Theme.EditSub.SentenceBackground.ColB, Theme.EditSub.SentenceBackground.Alpha);

  //inherited Draw;
  DrawFG;
  // draw notes

  //Error Drawing when no Song is loaded
  if not Error then
  begin
    if Xmouse < 0 then
    begin
      // notes background
      EditDrawBorderedBox(Theme.EditSub.NotesBackground.X, Theme.EditSub.NotesBackground.Y, Theme.EditSub.NotesBackground.W + Xmouse, Theme.EditSub.NotesBackground.H, Theme.EditSub.NotesBackground.ColR, Theme.EditSub.NotesBackground.ColG, Theme.EditSub.NotesBackground.ColB, Theme.EditSub.NotesBackground.Alpha);
      // horizontal lines
      SingDrawNoteLines(Theme.EditSub.NotesBackground.X, Theme.EditSub.NotesBackground.Y, Theme.EditSub.NotesBackground.X + Theme.EditSub.NotesBackground.W + Xmouse, 15, 2);
      // vertical lines
      EditDrawBeatDelimiters(Theme.EditSub.NotesBackground.X + NotesSkipX, Theme.EditSub.NotesBackground.Y, Theme.EditSub.NotesBackground.W - 2 * NotesSkipX + Xmouse, Theme.EditSub.NotesBackground.H, CurrentTrack);
      // Inactive song voices use the same axes behind the selected voice.
      EditDrawBackgroundVoices(Theme.EditSub.NotesBackground.X + NotesSkipX + Max(0, Xmouse),
        Theme.EditSub.NotesBackground.Y + (7/9) * Theme.EditSub.NotesBackground.H,
        Theme.EditSub.NotesBackground.W - 2 * NotesSkipX + Min(0, Xmouse),
        Theme.EditSub.NotesBackground.H, CurrentTrack, EditorVoiceCount);
      // draw notes
      EditDrawLine(Theme.EditSub.NotesBackground.X + NotesSkipX, Theme.EditSub.NotesBackground.Y + 7 * LineSpacing, Theme.EditSub.NotesBackground.W - 2 * NotesSkipX + Xmouse, Theme.EditSub.NotesBackground.W, CurrentTrack);
      // draw text on notes
      DrawText(Theme.EditSub.NotesBackground.X + NotesSkipX, Theme.EditSub.NotesBackground.Y + 7 * LineSpacing, Theme.EditSub.NotesBackground.W - 2 * NotesSkipX + Xmouse, Theme.EditSub.NotesBackground.H, CurrentTrack);
    end
    else
    begin
      // notes background
      EditDrawBorderedBox(Theme.EditSub.NotesBackground.X + Xmouse, Theme.EditSub.NotesBackground.Y, Theme.EditSub.NotesBackground.W - Xmouse, Theme.EditSub.NotesBackground.H, Theme.EditSub.NotesBackground.ColR, Theme.EditSub.NotesBackground.ColG, Theme.EditSub.NotesBackground.ColB, Theme.EditSub.NotesBackground.Alpha);
      // horizontal lines
      SingDrawNoteLines(Theme.EditSub.NotesBackground.X + Xmouse, Theme.EditSub.NotesBackground.Y, Theme.EditSub.NotesBackground.X + Theme.EditSub.NotesBackground.W, 15, 2);
      // vertical lines
      EditDrawBeatDelimiters(Theme.EditSub.NotesBackground.X + NotesSkipX + Xmouse, Theme.EditSub.NotesBackground.Y, Theme.EditSub.NotesBackground.W - 2 * NotesSkipX, Theme.EditSub.NotesBackground.H, CurrentTrack);
      // Inactive song voices use the same axes behind the selected voice.
      EditDrawBackgroundVoices(Theme.EditSub.NotesBackground.X + NotesSkipX + Max(0, Xmouse),
        Theme.EditSub.NotesBackground.Y + (7/9) * Theme.EditSub.NotesBackground.H,
        Theme.EditSub.NotesBackground.W - 2 * NotesSkipX + Min(0, Xmouse),
        Theme.EditSub.NotesBackground.H, CurrentTrack, EditorVoiceCount);
      // draw notes
      EditDrawLine(Theme.EditSub.NotesBackground.X + NotesSkipX + Xmouse, Theme.EditSub.NotesBackground.Y + (7/9) * Theme.EditSub.NotesBackground.H, Theme.EditSub.NotesBackground.W - 2 * NotesSkipX, Theme.EditSub.NotesBackground.H, CurrentTrack);
      // draw text on notes
      DrawText(Theme.EditSub.NotesBackground.X + NotesSkipX + Xmouse, Theme.EditSub.NotesBackground.Y + (7/9) * Theme.EditSub.NotesBackground.H, Theme.EditSub.NotesBackground.W - 2 * NotesSkipX, Theme.EditSub.NotesBackground.H, CurrentTrack);
    end;

    if Xmouse <> 0 then
       GoldenRec.KillAll;
  end;

  CurrentSound := AudioInputProcessor.Sound[0];
  CurrentSound.AnalyzeBuffer;
  if MicrophoneEnabled and (CurrentSound.ToneString <> '-') and
     CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].HasLength() then
  begin
    Count := trunc((720 / (GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].EndBeat) - GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat)))*(AudioPlayback.Position - GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[CurrentSong.Tracks[CurrentTrack].CurrentLine].Notes[0].StartBeat)));
    DrawPlayerTrack(CurrentSound.Tone, Count, CurrentNote[CurrentTrack], CurrentSound.ToneAbs);
  end;

  GoldenRec.SpawnRec;

  // draw text
  if TextEditMode then
    EditorLyrics[CurrentTrack].SetCursor(CurrentNote[CurrentTrack], TextPosition)
  else
    EditorLyrics[CurrentTrack].ClearCursor;
  EditorLyrics[CurrentTrack].Draw;

  DrawMaxScoreInfo(
    Theme.EditSub.BackgroundImage.X,
    Theme.EditSub.BackgroundImage.Y,
    Theme.EditSub.BackgroundImage.W,
    Theme.EditSub.BackgroundImage.H,
    CurrentTrack);

  //video
  if Assigned(fCurrentVideo) then
  begin
    fCurrentVideo.GetFrame(CurrentSong.VideoGAP + AudioPlayback.Position);
    fCurrentVideo.SetScreen(1);
    fCurrentVideo.Alpha := 1;
    fCurrentVideo.SetScreenPosition(theme.EditSub.BackgroundImage.X, theme.EditSub.BackgroundImage.Y, 1);
    fCurrentVideo.Width := theme.EditSub.BackgroundImage.W;
    fCurrentVideo.Height := theme.EditSub.BackgroundImage.H;
    fCurrentVideo.ReflectionSpacing := 1;
    fCurrentVideo.AspectCorrection := acoLetterBox;
    fCurrentVideo.Draw;
  end;

  Result := true;
end;

procedure TScreenEditSub.SetMicrophoneEnabled(Enabled: boolean);
begin
  if Enabled and not MicrophoneEnabled then
  begin
    OwnsMicrophoneCapture := not AudioInput.IsCapturing;
    if OwnsMicrophoneCapture then
      AudioInput.CaptureStart;
  end
  else if not Enabled and OwnsMicrophoneCapture then
  begin
    AudioInput.CaptureStop;
    OwnsMicrophoneCapture := false;
  end;
  MicrophoneEnabled := Enabled;
  if Enabled then
    Button[MicrophoneButtonId].Text[0].Text := Language.Translate('EDIT_MICROPHONE_ON')
  else
    Button[MicrophoneButtonId].Text[0].Text := Language.Translate('EDIT_MICROPHONE_OFF');
end;

procedure TScreenEditSub.OnHide;
begin
  inherited;
  {$IF DEFINED(LINUX) OR DEFINED(DARWIN)}
  CloseMidiIn;
  {$ENDIF}
  CancelPendingNoteClick;
  PressedNoteId := -1;
  StopMidiPlayback;
  FreeAndNil(MidiOut);

  //Music.SetVolume(1.0);
  SetMicrophoneEnabled(false);
end;

function TScreenEditSub.GetNoteName(Note: Integer): string;
var
  NormNote: Integer;
  Octave:   Integer;
const
  SUB_MINUS = #$E2#$82#$8B;
  SUB_0     = #$E2#$82#$80;
  SUB_1     = #$E2#$82#$81;
  SUB_2     = #$E2#$82#$82;
  SUB_3     = #$E2#$82#$83;
  SUB_4     = #$E2#$82#$84;
  SUB_5     = #$E2#$82#$85;
  SUB_6     = #$E2#$82#$86;
  SUB_7     = #$E2#$82#$87;
  SUB_8     = #$E2#$82#$88;
  SUB_9     = #$E2#$82#$89;
begin
  if (Note >= 0) then
  begin
    NormNote := Note mod 12;
    Octave := Note div 12;
  end
  else
  begin
    NormNote := (Note + (-Trunc(Note/12)+1)*12) mod 12;
    Octave := (Note + 1) div 12 - 1;
  end;

  case NormNote of
     0: Result := Language.Translate('EDIT_NOTENAME_C');
     1: Result := Language.Translate('EDIT_NOTENAME_C_SHARP');
     2: Result := Language.Translate('EDIT_NOTENAME_D');
     3: Result := Language.Translate('EDIT_NOTENAME_D_SHARP');
     4: Result := Language.Translate('EDIT_NOTENAME_E');
     5: Result := Language.Translate('EDIT_NOTENAME_F');
     6: Result := Language.Translate('EDIT_NOTENAME_F_SHARP');
     7: Result := Language.Translate('EDIT_NOTENAME_G');
     8: Result := Language.Translate('EDIT_NOTENAME_G_SHARP');
     9: Result := Language.Translate('EDIT_NOTENAME_A');
    10: Result := Language.Translate('EDIT_NOTENAME_A_SHARP');
    11: Result := Language.Translate('EDIT_NOTENAME_B');
  end;

  case Octave of
    -5: Result := Result + SUB_MINUS + SUB_1; // subsub-contra: '''C - '''B
    -4: Result := Result + SUB_0;             // sub-contra:     ''C - ''B
    -3: Result := Result + SUB_1;             // contra:          'C - 'B
    -2: Result := Result + SUB_2;             // great:            C - B
    -1: Result := Result + SUB_3;             // small:            c - b
     0: Result := Result + SUB_4;             // one-lined:       c' - b'
     1: Result := Result + SUB_5;             // two-lined:      c'' - b''
     2: Result := Result + SUB_6;             // three-lined:   c''' - b'''
     3: Result := Result + SUB_7;             // four-lined:   c'''' - b''''
     4: Result := Result + SUB_8;             // five-lined:  c''''' - b'''''
     5: Result := Result + SUB_9;             // six-lined:  c'''''' - b''''''
  end;
end;

function TScreenEditSub.GetMedleyLength: real;
begin
  if MedleyNotes.isStart and MedleyNotes.isEnd then
  begin
    Result := GetTimeFromBeat(
      CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes[MedleyNotes.end_.note].StartBeat +
      CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.end_.line].Notes[MedleyNotes.end_.note].Duration) -
      GetTimeFromBeat(CurrentSong.Tracks[CurrentTrack].Lines[MedleyNotes.start.line].Notes[MedleyNotes.start.note].StartBeat);
    Result := Round(Result * 100) / 100;
  end else
    Result := 0;
end;

end.
