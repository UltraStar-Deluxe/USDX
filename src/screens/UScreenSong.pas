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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/screens/UScreenSong.pas $
 * $Id: UScreenSong.pas 3152 2015-10-27 01:23:15Z basisbit $
 *}

unit UScreenSong;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UVoiceAssignments,
  Classes,

  ULibraryRefresh,
  UCatCovers,
  UCommon,
  UDataBase,
  UDisplay,
  UDLLManager,
  UFiles,
  UIni,
  ULanguage,
  UMenu,
  UMenuEqualizer,
  UMenuInteract,
  UMusic,
  UPlayerLayout,
  UPath,
  URenderer,
  UScale,
  USong,
  USongs,
  UThemes,
  UTime,
  UUnicodeStringHelper,
  sdl2,
  SysUtils;

type
  TVisArr = array of integer;
  TPreviewMediaLoad = class(TThread)
  private
    AllowDiskSnapshot: boolean;
  protected
    procedure Execute; override;
    procedure ReadSnapshot;
  public
    FileName: IPath;
    Data: TBytes;
    DiskSnapshot: IAudioFileSource;
    Discard, TooLarge: boolean;
    constructor Create(const Source: IPath; UseDiskSnapshot: boolean);
    procedure Cancel;
  end;

  TScreenSong = class(TMenu)
    private
      Equalizer: Tms_Equalizer;

      PreviewOpened: Integer; // interaction of the Song that is loaded for preview music
                              // -1 if nothing is opened
      PreviewEnd: real;
      AudioPreviewLoad, VideoPreviewLoad: TPreviewMediaLoad;
      RefreshingPlayingPreview, PreviewReloadPending: boolean;

      isScrolling: boolean;   // true if song flow is about to move

      fCurrentVideo: IVideo;
      MainChessboardMinLine: integer;
      MainListMinLine: integer;

      LastVisibleSongIndex: integer;
      FirstVisibleSongIndex: integer;

      LastSelectMouse: integer;
      LastSelectTime: integer;
      PreviewInteraction: integer;
      LastPreviewStartTime: integer;
      LastChangeSoundTime: integer;
      PreviewSettledTime: integer;
      LastPlaylistReloadTime: cardinal;
      PreviewEndReloaded: boolean;
      JokerDebounce: array of record
        LastTick: cardinal;
        Active: boolean;
      end;
      PartyDuetsHidden: boolean;

      SongReturnPending: boolean; // song selection is pending a return from singing

      RandomSongOrder, RandomSongPool: CardinalArray;
      NextRandomSongIdx: cardinal;
      RandomSearchOrder, RandomSearchPool: CardinalArray;
      MarkedPlaylistSong: integer;
      KeepPreviewMusicOnHide: boolean;
      TransitionSong: TSong;
      TransitionAction: integer;
      TransitionPreviewEnd: real;
      LastRemoteStateInteraction: integer;
      LastRemoteStateVisibleSongs: integer;
      LastRemoteStateTick: cardinal;
      ModernFooter: TMenu;
      function SuppressTransitionPreview(Song: TSong): boolean;
      function ModernKeyboard: boolean;
      procedure DrawSearchField;
      procedure DrawSongCoverTile(const Song: TSong; const Cover: TTexture);
      procedure LayoutSearchHeader;

      function HasSelection: boolean;
      procedure SchedulePreview(SelectionSettled: boolean = false);
      procedure StartMusicPreview(const Media: TBytes = nil; const DiskSnapshot: IAudioFileSource = nil);
      procedure StartVideoPreview(const Media: TBytes = nil);
      procedure FinishPreviewLoad(var Load: TPreviewMediaLoad; IsVideo: boolean);
      function GetSongButtonMouseOverArea(ButtonIndex: integer): TMouseOverRect;
      function ReloadCurrentPlaylist(ForceCheck: boolean): boolean;
    public
      TextConfiguration, StaticContinuousKey, StaticContinuousStatus: integer;
      TextArtist:   integer;
      TextTitle:    integer;
      TextNumber:   integer;
      TextYear:     integer;

      MakeMedley:   boolean;

      //Video Icon Mod
      VideoIcon: cardinal;

      TextMedleyArtist:   array of integer;
      TextMedleyTitle:    array of integer;
      TextMedleyNumber:   array of integer;
      StaticMedley:   array of integer;

      //Duet Icon
      DuetIcon:     cardinal;


      TextCat:   integer;
      StaticCat: integer;

      SongCurrent:  real;
      SongTarget:   real;

      HighSpeed:    boolean;
      CoverFull:    boolean;
      CoverTime:    real;

      CoverX:       integer;
      CoverY:       integer;
      CoverW:       integer;
      is_jump:      boolean; // Jump to Song Mod
      is_jump_title:boolean; //Jump to SOng MOd-YTrue if search for Title

      //Scores
      TextScore:       integer;
      TextMaxScore:    integer;
      TextMediaScore:  integer;
      TextMaxScore2:   integer;
      TextMediaScore2: integer;
      TextScoreUser:   integer;
      TextMaxScoreLocal:    integer;
      TextMediaScoreLocal:  integer;
      TextScoreUserLocal:   integer;

      //Help system
      ID:              string;

      //Party Mod
      Mode: TSingMode;

      //party Statics (Joker)
      StaticTeam1Joker1: cardinal;
      StaticTeam1Joker2: cardinal;
      StaticTeam1Joker3: cardinal;
      StaticTeam1Joker4: cardinal;
      StaticTeam1Joker5: cardinal;

      StaticTeam2Joker1: cardinal;
      StaticTeam2Joker2: cardinal;
      StaticTeam2Joker3: cardinal;
      StaticTeam2Joker4: cardinal;
      StaticTeam2Joker5: cardinal;

      StaticTeam3Joker1: cardinal;
      StaticTeam3Joker2: cardinal;
      StaticTeam3Joker3: cardinal;
      StaticTeam3Joker4: cardinal;
      StaticTeam3Joker5: cardinal;

      StaticParty:    array of cardinal;
      TextParty:      array of cardinal;
      StaticNonParty: array of cardinal;
      TextNonParty:   array of cardinal;

      // for chessboard songmenu
      StaticActual: integer;
      SelectedCoverButton: integer;
      ListSelectedText: array[0..2] of integer;

      // for list songmenu
      StaticList: array of integer;

      ListTextArtist:     array of integer;
      ListTextTitle:      array of integer;
      ListTextYear:       array of integer;
      ListVideoIcon:      array of integer;
      ListDuetIcon:       array of integer;

      PlayMidi: boolean;
      MidiFadeIn: boolean;
      FadeTime: cardinal;

      KeepPreviewPositionOnShow: boolean;

      InfoMessageBG: cardinal;
      InfoMessageText: cardinal;

      DuetSingerStatics: array[0..UIni.IMaxPlayerCount-1] of cardinal;
      DuetSingerTexts: array[0..UIni.IMaxPlayerCount-1] of cardinal;
      DuetSingerBaseStatic: TThemeStatic;
      DuetSingerBaseText: TThemeText;

      //CurrentPartyTime: cardinal;
      //PartyTime: cardinal;
      //TextPartyTime: cardinal;

      MessageTime: cardinal;
      MessageTimeFade: cardinal;

      ChessboardMinLine: integer;
      ListMinLine: integer;

      SongIndex:    integer; //Index of Song that is playing since UScreenScore...

      NextRandomSearchIdx: cardinal;

      procedure SendRemoteSongSelectState(Force: boolean);
      constructor Create; override;
      procedure SetScroll;
      procedure SetScrollRefresh;

      procedure SetRouletteScroll;
      procedure SetChessboardScroll;
      procedure SetListScroll;

      procedure SetRouletteScrollRefresh;
      procedure SetChessboardScrollRefresh;
      procedure SetListScrollRefresh;
      procedure UpdateSelectedCover;
      procedure ClearSharedSelectedCover;
      procedure UpdateListSelectedText;
      procedure SyncDuetSingerTheme;

      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;

      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
      function ParseMouseRoulette(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
      function ParseMouseList(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
      function ParseMouseChessboard(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;

      function Draw: boolean; override;
      function FinishedMusic: boolean;

      procedure WriteMessage(msg: UTF8String);
      procedure FadeMessage();
      procedure CloseMessage();

      procedure ClearSelection;
      procedure GenerateThumbnails();
      procedure SyncCoversToSongs();
      procedure ApplyLibraryRefresh;
      procedure OnShow; override;
      destructor Destroy; override;
      procedure OnWindowResized; override;
      procedure OnShowFinish; override;
      procedure OnHide; override;
      procedure SelectNext(onlyFix: boolean = true);
      procedure SelectPrev;
      procedure SelectNextRow;
      procedure SelectPrevRow;
      procedure SelectNextListRow;
      procedure SelectPrevListRow;
      procedure SkipTo(Target: cardinal; TargetInteraction: integer = -1; VS: integer = -1);
      procedure FixSelected; //Show Wrong Song when Tabs on Fix
      procedure FixSelected2; //Show Wrong Song when Tabs on Fix
      procedure ShowCatTL(Cat: integer);// Show Cat in Top left
      procedure ShowCatTLCustom(Caption: UTF8String);// Show Custom Text in Top left
      procedure HideCatTL;// Show Cat in Tob left
      procedure Refresh;//(GiveStats: boolean); //Refresh Song Sorting
      procedure ChangeMusic;
      procedure StartPreview;
      procedure StopPreview;

      function FreeListMode: boolean;

      //Party Mode
      function SelectRandomSong: boolean;
      procedure SetJoker;
      procedure SetStatics;
      procedure FilterDuetsInPartyMode;
      procedure ColorizeJokers;
      //procedure PartyTimeLimit;
      function PermitCategory(ID: integer): boolean;

      //procedures for Menu
      procedure StartSong;
      procedure OpenContinuousPlayback;
      procedure MarkSongStarted;
      procedure OpenEditor;
      procedure DoJoker(Team: integer; SDL_ModState: Word);
      procedure SelectPlayers;

      procedure OnSongSelect;   // called when song flows movement stops at a song
      procedure OnSongDeSelect; // called before current song is deselected

      procedure UnloadCover(NumberOfButtonInArray: integer);
      procedure LoadCover(NumberOfButtonInArray: integer);

      procedure SongScore;

      //Extensions
      procedure DrawExtensions;

      //Medley
      function  EnsureMedleyData(SongIndex: integer): boolean;
      procedure StartMedley(NumSongs: integer);

      procedure ColorDuetNameSingers;
      procedure LayoutDuetSingerWidgets(PlayerCount: integer);
      procedure SetDuetSingerVisibility(Count: integer);
      procedure SetDuetSingerTexts(Count, FirstNameIndex: integer);

      procedure StopMusicPreview();
      procedure StopVideoPreview();

      procedure ParseInputNextHorizontal(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);
      procedure ParseInputPrevHorizontal(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);

      procedure ParseInputNextVertical(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);
      procedure ParseInputPrevVertical(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);

        procedure ResetRandomSongState;
      procedure ResetScrollList;

      procedure PreservePreviewForReturn;
      procedure StartFinishedSong(Song: TSong; var EndPosition: real);
      procedure UpdateTransitionPreview;
      procedure OpenContinuousFromMainMenu;
  end;
implementation


uses
  {$IFDEF MSWINDOWS}
  Windows,
  {$ELSE}
  BaseUnix,
  {$ENDIF}
  URemoteSongLibrary,
  URecord,
  UInputSource,
  UJoystick,
  UAudioPlaybackBase,
  UGraphic,
  UHelp,
  ULog,
  UMain,
  UMenuButton,
  UMenuStatic,
  UNote,
  UParty,
  UPlaylist,
  URemoteBridgeIPC,
  UScreenSongMenu,
  USkins,
  UFont, UText, UUnicodeUtils,
  Math;

function GetSongPlayerColor(PlayerIndex: integer): TRGB;
begin
  Result := GetPlayerColor(Ini.SingColor[PlayerIndex]);
end;

procedure TScreenSong.SyncDuetSingerTheme;
begin
  DuetSingerBaseStatic := Theme.Song.Static2PlayersDuetSingerP1;
  DuetSingerBaseText := Theme.Song.Text2PlayersDuetSingerP1;
end;

const
  MAX_TIME = 30;
  MAX_MESSAGE = 3;
  MAX_TIME_MOUSE_SELECT = 800;
  CHANGE_SOUND_THROTTLE_MS = 200;
  PREVIEW_DEBOUNCE_MS = 150;
  PREVIEW_SNAPSHOT_LIMIT = 64 * 1024 * 1024;
  PLAYLIST_RELOAD_INTERVAL_MS = 10000;
  REMOTE_STATE_THROTTLE_MS = 100;

var
  AltJumpPrefix: UTF8String = '';
  AltJumpLastTick: cardinal = 0;
  AltJumpModifiers: word = 0;

// ***** Public methods ****** //
function TScreenSong.EnsureMedleyData(SongIndex: integer): boolean;
var
  PreviousSong: TSong;
begin
  Result := false;

  if (SongIndex < 0) or (SongIndex > High(CatSongs.Song)) then
    Exit;

  if CatSongs.Song[SongIndex].Main then
    Exit;

  if (CatSongs.Song[SongIndex].Medley.Source < msCalculated) then
  begin
    PreviousSong := CurrentSong;
    try
      CatSongs.Song[SongIndex].Analyse(false, false, false, 0, true);
    finally
      CurrentSong := PreviousSong;
    end;
  end;

  Result := CatSongs.Song[SongIndex].Medley.Source >= msCalculated;
end;

function TScreenSong.HasSelection: boolean;
begin
  Result := (Interaction >= 0) and (Interaction <= High(CatSongs.Song)) and
    CatSongs.Song[Interaction].Visible;
end;

function TScreenSong.FreeListMode: boolean;
begin
  if ((Mode = smNormal) or (Mode = smPartyTournament) or (Mode = smPartyFree)) then
    Result := true
  else
    Result := false;
end;


procedure TScreenSong.SendRemoteSongSelectState(Force: boolean);
var
  Tick: cardinal;
  I: integer;
  Sent: integer;
  SongId: integer;
  SongJson: string;
  ResultsJson: string;
  LibraryJson: string;
  Song: TSong;
  PreviewSongId: integer;
  PreviewActive: boolean;
  PreviewPosition: real;
  StateChanged: boolean;
  IncludeFullState: boolean;
  BaseJson: string;

  function BoolJson(Value: boolean): string;
  begin
    if Value then
      Result := 'true'
    else
      Result := 'false';
  end;


begin
  Tick := SDL_GetTicks();

  StateChanged := (LastRemoteStateInteraction <> Interaction) or
                  (LastRemoteStateVisibleSongs <> CatSongs.VisibleSongs);
  if (not Force) and (not StateChanged) and
     (Tick - LastRemoteStateTick < REMOTE_STATE_THROTTLE_MS) then
    Exit;

  IncludeFullState := Force or (LastRemoteStateVisibleSongs <> CatSongs.VisibleSongs);
  LastRemoteStateTick := Tick;
  LastRemoteStateInteraction := Interaction;
  LastRemoteStateVisibleSongs := CatSongs.VisibleSongs;

  SongId := Interaction;
  if (SongId < 0) or (SongId > High(CatSongs.Song)) then
    SongId := -1;

  PreviewSongId := PreviewOpened;
  if (PreviewSongId < 0) or (PreviewSongId > High(CatSongs.Song)) then
    PreviewSongId := -1;
  PreviewActive := (PreviewSongId >= 0) and (not AudioPlayback.Finished);
  if PreviewActive then
    PreviewPosition := AudioPlayback.Position
  else
    PreviewPosition := 0;

  SongJson := RemoteSongToJson(Interaction);
  BaseJson :=
    '{"type":"song.select.state","protocol":1' +
    ',"selectedSongId":' + IntToStr(SongId) +
    ',"previewSongId":' + IntToStr(PreviewSongId) +
    ',"previewActive":' + BoolJson(PreviewActive) +
    ',"previewPositionSec":' + StringReplace(FloatToStr(PreviewPosition), ',', '.', []) +
    ',"currentSong":' + SongJson;

  if not IncludeFullState then
  begin
    RemoteBridgeIPC.SendJsonMessage(BaseJson + '}');
    Exit;
  end;

  ResultsJson := '[';
  Sent := 0;
  for I := 0 to High(CatSongs.Song) do
  begin
    Song := CatSongs.Song[I];
    if Assigned(Song) and Song.Visible and (not Song.Main) then
    begin
      if Sent > 0 then
        ResultsJson := ResultsJson + ',';
      ResultsJson := ResultsJson + RemoteSongToJson(I);
      Inc(Sent);
      if Sent >= 30 then
        Break;
    end;
  end;
  ResultsJson := ResultsJson + ']';

  LibraryJson := RemoteSongLibraryJson;


  RemoteBridgeIPC.SendJsonMessage(
    BaseJson +
    ',"visibleSongs":' + IntToStr(CatSongs.VisibleSongs) +
    ',"totalSongs":' + IntToStr(Length(CatSongs.Song)) +
    ',"searchActive":' + BoolJson(CatSongs.CatNumShow = -2) +
    ',"playlistActive":' + BoolJson(CatSongs.CatNumShow = -3) +
    ',"results":' + ResultsJson +
    ',"library":' + LibraryJson +
    RemotePlaylistFieldsJson +
    '}'
  );
end;

//Show Wrong Song when Tabs on Fix
procedure TScreenSong.OpenContinuousFromMainMenu;
begin
  Mode := smNormal;
  ScreenContinuousPlayback.Enabled := 1;
end;

procedure TScreenSong.FixSelected;
var
  I2: integer;
begin
  if (CatSongs.VisibleSongs > 0) then
  begin
    if (Interaction >= Low(CatSongs.Song)) and (Interaction <= High(CatSongs.Song)) then
      I2 := CatSongs.VisibleIndex(Interaction)
    else
      I2 := CatSongs.VisibleSongs;

    SongCurrent := I2;
    SongTarget  := I2;
  end;
end;

procedure TScreenSong.FixSelected2;
var
  I2: integer;
begin
  if (CatSongs.VisibleSongs > 0) then
  begin
    if (Interaction >= Low(CatSongs.Song)) and (Interaction <= High(CatSongs.Song)) then
      I2 := CatSongs.VisibleIndex(Interaction)
    else
      I2 := CatSongs.VisibleSongs;

    SongTarget  := I2;
  end;
end;
//Show Wrong Song when Tabs on Fix End

procedure TScreenSong.ShowCatTLCustom(Caption: UTF8String);// Show Custom Text in Top left
begin
  Text[TextCat].Text := Caption;
  Text[TextCat].Visible := true;
  Statics[StaticCat].Visible := false;
end;

//Show Cat in Top Left Mod
procedure TScreenSong.ShowCatTL(Cat: integer);
begin
  //Change
  Text[TextCat].Text := CatSongs.Song[Cat].Artist;
  //Statics[StaticCat].Texture := Renderer.GetTexture(Button[Cat].Texture.Name, TEXTURE_TYPE_PLAIN, true);

  //Show
  Text[TextCat].Visible := true;
  Statics[StaticCat].Visible := true;
end;

procedure TScreenSong.HideCatTL;
begin
  //Hide
  //Text[TextCat].Visible := false;
  Statics[StaticCat].Visible := false;
  //New -> Show Text specified in Theme
  Text[TextCat].Visible := true;
  Text[TextCat].Text := Theme.Song.TextCat.Text;
end;
//Show Cat in Top Left Mod End

procedure TScreenSong.ResetRandomSongState;
begin
  SetLength(RandomSongOrder, 0);
  SetLength(RandomSearchOrder, 0);
  NextRandomSongIdx := High(cardinal);
  NextRandomSearchIdx := High(cardinal);
end;

procedure TScreenSong.ResetScrollList();
begin

  if (TSongMenuMode(Ini.SongMenu) = smList) then
  begin
    ListMinLine := 0;

    SetScrollRefresh;
  end;

end;

procedure TScreenSong.ClearSelection;
begin
  SelInteraction := -1;
end;

procedure TScreenSong.ParseInputNextHorizontal(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);
var
  SDL_ModState: word;
begin
  if not HasSelection then Exit;
  CloseMessage();

  SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT);

  if (Songs.SongList.Count > 0) and (FreeListMode) then
  begin
    if (SDL_ModState = KMOD_LCTRL) and (High(DLLMan.Websites) >= 0) then
    begin
      if (Ini.ShowWebScore < High(DLLMan.Websites)) then
        Ini.ShowWebScore := Ini.ShowWebScore + 1
      else
        Ini.ShowWebScore := 0;
      Ini.SaveShowWebScore;
      SongScore;
    end
    else
    begin
      if (TSongMenuMode(Ini.SongMenu) <> smList) then
      begin
        AudioPlayback.PlaySound(SoundLib.Change);
        SelectNext(false);
        SetScrollRefresh;
      end
      else
      begin
        // list change row
        SelectNextListRow;
        SetScrollRefresh;
      end;
    end;
  end;
end;

procedure TScreenSong.ParseInputPrevHorizontal(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);
var
  SDL_ModState: word;
begin
  if not HasSelection then Exit;
  CloseMessage();

  SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT);

  if (Songs.SongList.Count > 0) and (FreeListMode) then
  begin
    if (SDL_ModState = KMOD_LCTRL) and (High(DLLMan.Websites) >= 0) then
    begin
      if (Ini.ShowWebScore > 0) then
        Ini.ShowWebScore := Ini.ShowWebScore - 1
      else
        Ini.ShowWebScore := High(DLLMan.Websites);
      Ini.SaveShowWebScore;
      SongScore;
    end
    else
    begin
      if (TSongMenuMode(Ini.SongMenu) <> smList) then
      begin
        AudioPlayback.PlaySound(SoundLib.Change);
        SelectPrev;
        SetScrollRefresh;
      end
      else
      begin
        // list change row
        SelectPrevListRow;
        SetScrollRefresh;
      end;
    end;
  end;
end;

procedure TScreenSong.ParseInputNextVertical(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);
var
  I: integer;
begin
  if not HasSelection then Exit;
  CloseMessage();

  if (FreeListMode) and not (TSongMenuMode(Ini.SongMenu) in [smList]) then
  begin
    //Only Change Cat when not in Playlist or Search Mode
    if (CatSongs.CatNumShow > -2) then
    begin
      if (TSongMenuMode(Ini.SongMenu) <> smChessboard) then
      begin
        //Cat Change Hack
        if Ini.TabsAtStartup = 1 then
        begin

          I := Interaction;
          if I <= 0 then
            I := 1;

          while not catsongs.Song[I].Main do
          begin
            Inc (I);
            if (I > High(catsongs.Song)) then
              I := Low(catsongs.Song);
          end;

          Interaction := I;

          //Show Cat in Top Left Mod
          ShowCatTL (Interaction);

          CatSongs.ClickCategoryButton(Interaction);
          SelectNext;
          FixSelected;

          //Play Music:
          AudioPlayback.PlaySound(SoundLib.Change);
        end;
        //Cat Change Hack End}
      end
      else
      begin
        // chessboard change row
        SelectNextRow;
        SetScrollRefresh;
      end;

      ResetScrollList;

    end
    else
    begin
      if (TSongMenuMode(Ini.SongMenu) = smChessboard) then
      begin
        // chessboard change row
        SelectNextRow;
        SetScrollRefresh;
      end;
    end;
  end;
end;

procedure TScreenSong.ParseInputPrevVertical(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean);
var
  I, I2: integer;
begin
  if not HasSelection then Exit;
  CloseMessage();

  if (FreeListMode) and not (TSongMenuMode(Ini.SongMenu) in [smList]) then
  begin
    //Only Change Cat when not in Playlist or Search Mode
    if (CatSongs.CatNumShow > -2) then
    begin
      if (TSongMenuMode(Ini.SongMenu) <> smChessboard) then
      begin
        //Cat Change Hack
        if Ini.TabsAtStartup = 1 then
        begin
          I := Interaction;
          I2 := 0;
          if I <= 0 then
            I := 1;

          while not catsongs.Song[I].Main or (I2 = 0) do
          begin
            if catsongs.Song[I].Main then
              Inc(I2);
            Dec (I);
            if (I < Low(catsongs.Song)) then
              I := High(catsongs.Song);
          end;

          Interaction := I;

          //Show Cat in Top Left Mod
          ShowCatTL (I);

          CatSongs.ClickCategoryButton(I);
          SelectNext;
          FixSelected;

          //Play Music:
          AudioPlayback.PlaySound(SoundLib.Change);
        end;
        //Cat Change Hack End}
      end
      else
      begin
        // chessboard change row
        SelectPrevRow;
        SetScrollRefresh;
      end;

      ResetScrollList;

    end
    else
    begin
      if (TSongMenuMode(Ini.SongMenu) = smChessboard) then
      begin
        // chessboard change row
        SelectPrevRow;
        SetScrollRefresh;
      end;
    end;
  end;

end;

// Method for input parsing. If false is returned, GetNextWindow
// should be checked to know the next window to load;
function TScreenSong.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  I:      integer;
  I2:     integer;
  JumpStart: integer;
  JumpOffset: integer;
  JumpTarget: integer;
  JumpModifiers: word;
  SDL_ModState:  word;
  UpperLetter: UCS4Char;
  TempStr: UTF8String;
  VerifySong, WebList: string;
  Fix: boolean;
  VS: integer;
  NeedPlayersScreen: boolean;
  Candidates: CardinalArray;
  Query: UTF8String;

begin
  Result := true;

  VS := CatSongs.VisibleSongs;

  //Song Screen Extensions (Jumpto + Menu)
  if (ScreenSongMenu.Visible) then
  begin
    Result := ScreenSongMenu.ParseInput(PressedKey, CharCode, PressedDown);
    if not ScreenSongMenu.Visible then SetTextInput(ModernKeyboard);
    Exit;
  end
  else if (ScreenSongJumpto.Visible) then
  begin
    Result := ScreenSongJumpto.ParseInput(PressedKey, CharCode, PressedDown, Repeated);
    Exit;
  end;

  if (PressedDown) then
  begin // Key Down

    SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + KMOD_LCTRL + KMOD_RCTRL + KMOD_LALT  + KMOD_RALT);

    // Ctrl+F is shared by both modes; Ctrl+Shift+F retains custom medley.
    if (SDL_ModState and KMOD_CTRL <> 0) and (SDL_ModState and KMOD_ALT = 0) and
       (PressedKey = SDLK_f) and (SDL_ModState and KMOD_SHIFT = 0) then
    begin
      if (Songs.SongList.Count > 0) and FreeListMode then ScreenSongJumpto.Visible := true;
      Exit;
    end;
    if ModernKeyboard and not ControllerKeyInput then
    begin
      // SDL text events carry layout-aware Unicode. AltGr text is text, not a command.
      if (CharCode >= 32) and (CharCode <> 127) and
         ((SDL_ModState and (KMOD_CTRL or KMOD_ALT) = 0) or
          ((SDL_ModState and KMOD_CTRL <> 0) and (SDL_ModState and KMOD_ALT <> 0))) then
      begin
        if Songs.SongList.Count > 0 then
          ScreenSongJumpto.SetTypingQuery(ScreenSongJumpto.TypingQuery + UCS4ToUTF8String(CharCode));
        Exit;
      end;
      if SDL_ModState and KMOD_ALT <> 0 then Exit;
      Query := ScreenSongJumpto.TypingQuery;
      if PressedKey = SDLK_BACKSPACE then
      begin
        if Query <> '' then
          ScreenSongJumpto.SetTypingQuery(UTF8Copy(Query, 1, LengthUTF8(Query)-1));
        Exit;
      end;
      if (PressedKey = SDLK_ESCAPE) and Repeated then Exit;
      if SDL_ModState and KMOD_CTRL = 0 then
      begin
        if (PressedKey = SDLK_ESCAPE) and (Query <> '') then
        begin
          ScreenSongJumpto.SetTypingQuery('');
          Exit;
        end;
        // Printable keydowns wait for SDL_TEXTINPUT rather than invoking commands.
        if (PressedKey >= 32) and (PressedKey <= 126) then Exit;
      end
      else
        // Existing command logic sees only its original Shift modifier.
        SDL_ModState := SDL_ModState and not KMOD_CTRL;
    end;

    // Commands and navigation act on the complete typed query, without waiting.
    ScreenSongJumpto.FlushChanges;
    VS := CatSongs.VisibleSongs;

    // Left/right variants belong to the same prefix sequence.
    JumpModifiers := SDL_ModState;
    if JumpModifiers and KMOD_ALT <> 0 then
      JumpModifiers := (JumpModifiers and not KMOD_ALT) or KMOD_LALT;
    if JumpModifiers and KMOD_SHIFT <> 0 then
      JumpModifiers := (JumpModifiers and not KMOD_SHIFT) or KMOD_LSHIFT;
    if (JumpModifiers <> AltJumpModifiers) or (JumpModifiers and KMOD_LALT = 0) or ((AltJumpPrefix <> '') and (SDL_GetTicks - AltJumpLastTick > 1000)) then
      AltJumpPrefix := '';
    AltJumpModifiers := JumpModifiers;

    //Jump to Artist/Title (either Alt/Option key)
    if not ModernKeyboard and (SDL_ModState and KMOD_ALT <> 0) and (SDL_ModState and KMOD_CTRL = 0) and FreeListMode then
    begin
      if not HasSelection then Exit;
      if(PressedKey > 1114111) then
      begin
        Exit;
      end;
      UpperLetter := UCS4UpperCase(PressedKey);

      if (PressedKey in ([SDLK_a..SDLK_z, SDLK_0..SDLK_9])) then
      begin
        if AltJumpPrefix = '' then JumpOffset := 1 else JumpOffset := 0;
        AltJumpPrefix := AltJumpPrefix + UCS4ToUTF8String(UCS4UpperCase(PressedKey));
        AltJumpLastTick := SDL_GetTicks;
        I2 := Length(CatSongs.Song);

        //Jump To Title
        if ((SDL_ModState and (KMOD_LSHIFT + KMOD_RSHIFT)) <> 0) then
        begin
          for I := JumpOffset to High(CatSongs.Song) do
          begin
            if (CatSongs.Song[(I + Interaction) mod I2].Visible) then
            begin
              TempStr := CatSongs.Song[(I + Interaction) mod I2].Title;
              if (Length(TempStr) > 0) and UTF8StartsText(AltJumpPrefix, TempStr) then
              begin
                SkipTo(CatSongs.VisibleIndex((I + Interaction) mod I2), (I + Interaction) mod I2, VS);

                AudioPlayback.PlaySound(SoundLib.Change);

                SetScrollRefresh;
                //Break and Exit
                Exit;
              end;
            end;
          end;
        end
        //Jump to Artist
        else if ((SDL_ModState and (KMOD_LCTRL + KMOD_RCTRL)) = 0) then
        begin
          JumpStart := Interaction;
          for I := JumpOffset to High(CatSongs.Song) do
          begin
            if (CatSongs.Song[(I + JumpStart) mod I2].Visible) then
            begin
              // Category buttons store their name in Artist; songs use their artist even inside a folder.
              TempStr := CatSongs.Song[(I + JumpStart) mod I2].Artist;
              //in case of tabs, the artist string may be enclosed in brackets so we check the first charactere is a bracket then go to next
              // 91 -> '['
              if (Length(TempStr) > 1) and (TempStr[1] = '[') then
                TempStr := UTF8Copy(TempStr, 2, Length(TempStr) - 1);
              if (Length(TempStr) > 0) and UTF8StartsText(AltJumpPrefix, TempStr) then
              begin
                SkipTo(CatSongs.VisibleIndex((I + JumpStart) mod I2), (I + JumpStart) mod I2, VS);

                AudioPlayback.PlaySound(SoundLib.Change);

                SetScrollRefresh;

                //Break and Exit
                Exit;
              end;
            end;
          end;

          if (TSortingType(Ini.Sorting) in [sArtist, sArtist2, sFolder]) and (Ini.TabsAtStartup = 1) and
             (CatSongs.CatNumShow > -1) then
          begin
            JumpStart := -1;
            for I := 0 to High(CatSongs.Song) do
            begin
              if CatSongs.Song[I].Main and (CatSongs.Song[I].OrderNum = CatSongs.CatNumShow) then
              begin
                JumpStart := I;
                break;
              end;
            end;

            if (JumpStart <> -1) then
            begin
              JumpTarget := -1;
              for I := 1 to High(CatSongs.Song) do
              begin
                if CatSongs.Song[(I + JumpStart) mod I2].Main then
                begin
                  TempStr := CatSongs.Song[(I + JumpStart) mod I2].Artist;
                  if (Length(TempStr) > 1) and (TempStr[1] = '[') then
                    TempStr := UTF8Copy(TempStr, 2, Length(TempStr) - 1);
                  if (Length(TempStr) > 0) and UTF8StartsText(AltJumpPrefix, TempStr) then
                  begin
                    JumpTarget := (I + JumpStart) mod I2;
                    break;
                  end;
                end;
              end;

              if (JumpTarget <> -1) then
              begin
                CatSongs.ShowCategoryList;
                SkipTo(CatSongs.VisibleIndex(JumpTarget), JumpTarget, CatSongs.VisibleSongs);
                ShowCatTL(JumpTarget);

                AudioPlayback.PlaySound(SoundLib.Change);

                SetScrollRefresh;

                Exit;
              end;
            end;
          end;
        end;
      end;

      Exit;
    end
    else if (((PressedKey = SDLK_PAGEUP) or (PressedKey = SDLK_PAGEDOWN)) and (FreeListMode)) then
    begin
      if not HasSelection then Exit;
      I2 := Length(CatSongs.Song);
      //get first letter of artist of currently selected song
      UpperLetter := UCS4UpperCase(UTF8ToUCS4String(CatSongs.Song[(Interaction) mod I2].Artist)[0]);
      if (PressedKey = SDLK_PAGEDOWN) then
      begin
        for I := 1 to High(CatSongs.Song) do
        begin
          if (CatSongs.Song[(I + Interaction) mod I2].Visible) then
          begin
            TempStr := CatSongs.Song[(I + Interaction) mod I2].Artist;
            if (Length(TempStr) > 0) and
               (UCS4UpperCase(UTF8ToUCS4String(TempStr)[0]) <> UpperLetter) then
            begin
              SkipTo(CatSongs.VisibleIndex((I + Interaction) mod I2), (I + Interaction) mod I2, VS);
              AudioPlayback.PlaySound(SoundLib.Change);
              SetScrollRefresh;
              Exit;
            end;
          end;
        end;
      end
      else if (PressedKey = SDLK_PAGEUP) then
      begin
        for I := High(CatSongs.Song) downto 1 do
        begin
          if (CatSongs.Song[(I + Interaction) mod I2].Visible) then
          begin
            TempStr := CatSongs.Song[(I + Interaction) mod I2].Artist;
            if (Length(TempStr) > 0) and
               (UCS4UpperCase(UTF8ToUCS4String(TempStr)[0]) <> UpperLetter) then
            begin
              SkipTo(CatSongs.VisibleIndex((I + Interaction) mod I2), (I + Interaction) mod I2, VS);
              AudioPlayback.PlaySound(SoundLib.Change);
              SetScrollRefresh;
              Exit;
            end;
          end;
        end;
      end;
      Exit;
    end;

    // **********************
    // * workaround for LCTRL+R: it should be changed when we have a solution for the
    // * CTRL+'A'..'Z' problem
    if (SDL_ModState = KMOD_LCTRL) and (PressedKey = SDLK_R) then
      CharCode := UCS4Char('R');
    // **********************

    // check normal keys
    if (not ModernKeyboard) or (SDL_GetModState and KMOD_CTRL <> 0) then
    case PressedKey of
      SDLK_Q:
        begin
          Result := false;
          Exit;
        end;

      SDLK_F:
        begin
          if (Mode = smNormal) and EnsureMedleyData(Interaction) then
          begin
            MakeMedley := true;
            StartMedley(99);
          end;
        end;

      SDLK_M: //Show SongMenu
        begin
          if HasSelection then
          begin

            if not(MakeMedley) and (FreeListMode) and (Mode <> smPartyFree) and (Mode <> smPartyTournament) then
            begin
              if (not CatSongs.Song[Interaction].Main) then // clicked on Song
              begin
                if CatSongs.CatNumShow = -3 then
                begin
                  ScreenSongMenu.OnShow;
                  ScreenSongMenu.MenuShow(SM_Playlist);
                end
                else
                begin
                  ScreenSongMenu.OnShow;
                  ScreenSongMenu.MenuShow(SM_Main);
                end;
              end
              else
              begin
                ScreenSongMenu.OnShow;
                ScreenSongMenu.MenuShow(SM_Playlist_Load);
              end;
            end //Party Mode -> Show Party Menu
            else
            begin

              if (MakeMedley) then
              begin
                ScreenSongMenu.MenuShow(SM_Medley)
              end
              else
              begin
                ScreenSongMenu.OnShow;
                if (Mode <> smPartyFree) and (Mode <> smPartyTournament) then
                  ScreenSongMenu.MenuShow(SM_Party_Main)
                else
                  ScreenSongMenu.MenuShow(SM_Party_Free_Main);
              end;
            end;
          end;
          Exit;
        end;

      SDLK_P: //Show Playlist Menu
        begin
          if HasSelection and FreeListMode then
          begin
            ScreenSongMenu.OnShow;
            ScreenSongMenu.MenuShow(SM_Playlist_Load);
          end;
          Exit;
        end;

      SDLK_J: //Show Jumpto Menu
        begin
          if (Songs.SongList.Count > 0) and (FreeListMode) then
          begin
            ScreenSongJumpto.Visible := true;
          end;
          Exit;
        end;

      SDLK_E:
        begin
          OpenEditor;
          Exit;
        end;

      SDLK_S:
        begin
          if not MakeMedley and (Mode = smNormal) and EnsureMedleyData(Interaction) then
            StartMedley(0);
        end;

      SDLK_D:
        begin
          if (Mode = smNormal) and not MakeMedley then
            StartMedley(5);
        end;

      SDLK_R:
        begin
          if (Songs.SongList.Count > 0) and
             (FreeListMode) then
          begin
            if CatSongs.VisibleSongs <= 0 then
              Exit;

            if (SDL_ModState = KMOD_LSHIFT) and (Ini.TabsAtStartup = 1) then // random category
            begin
              I2 := 0; // count cats
              for I := 0 to High(CatSongs.Song) do
              begin
                if CatSongs.Song[I].Main then
                  Inc(I2);
              end;

              I2 := Random(I2 + 1); // random and include I2

              // find cat:
              for I := 0 to High(CatSongs.Song) do
                begin
                if CatSongs.Song[I].Main then
                  Dec(I2);
                if (I2 <= 0) then
                begin
                  // show cat in top left mod
                  ShowCatTL (I);

                  Interaction := I;

                  CatSongs.ShowCategoryList;
                  CatSongs.ClickCategoryButton(I);
                  SelectNext;
                  FixSelected;
                  break;
                end;
              end;
            end
            else if (SDL_ModState = KMOD_LCTRL) and (Ini.TabsAtStartup = 1) then // random in all categories
            begin
              repeat
                I2 := Random(High(CatSongs.Song) + 1);
              until (not CatSongs.Song[I2].Main);

              ScreenSongJumpto.ResetFilters;
              ScreenSongJumpto.SetFolderFilter(CatSongs.Song[I2].FolderPath);
              SkipTo(CatSongs.VisibleIndex(I2), I2, CatSongs.VisibleSongs);
            end
            else // random in one category
            begin
              SetLength(Candidates, Length(CatSongs.Song));
              I2 := 0;
              for I := 0 to High(CatSongs.Song) do
                if CatSongs.Song[I].Visible then
                begin
                  Candidates[I2] := I;
                  Inc(I2);
                end;
              SetLength(Candidates, I2);
              if CatSongs.CatNumShow = -2 then
                I := NextShuffled(Candidates, RandomSearchPool, RandomSearchOrder, NextRandomSearchIdx)
              else
                I := NextShuffled(Candidates, RandomSongPool, RandomSongOrder, NextRandomSongIdx);
              if I < 0 then Exit;
              SkipTo(CatSongs.VisibleIndex(I), I, CatSongs.VisibleSongs);
            end;
            AudioPlayback.PlaySound(SoundLib.Change);

            SetScrollRefresh;
          end;
          Exit;
        end;

      SDLK_C:
        OpenContinuousPlayback;

      SDLK_O: // O for Ordering
        begin
          // Only applicable in playlist view
          if (CatSongs.CatNumShow = -3) and (Length(PlayListMan.Playlists) > 0) then
          begin
            PlayListMan.Playlists[PlayListMan.CurPlaylist].FixedOrder :=
              not PlayListMan.Playlists[PlayListMan.CurPlaylist].FixedOrder;
            PlayListMan.SavePlayList(PlayListMan.CurPlaylist);
            PlayListMan.SetPlayList(PlayListMan.CurPlaylist);
            SetScrollRefresh;
          end;

        end;

      SDLK_V:
        begin
          CoverFull := not CoverFull;
          Exit;
        end;

      SDLK_W:
        begin

          if HasSelection and not CatSongs.Song[Interaction].Main then
          begin
            WebList := '';

            for I:= 0 to High(Database.NetworkUser) do
            begin
              DllMan.LoadWebsite(I);
              VerifySong := DllMan.WebsiteVerifySong(CatSongs.Song[Interaction].MD5);

              if (VerifySong = 'OK_SONG') then
                WebList := Database.NetworkUser[I].Website + #13
            end;

            if (WebList <> '') then
              ScreenPopupInfo.ShowPopup(Format(Language.Translate('WEBSITE_EXIST_SONG'), [WebList]))
            else
              ScreenPopupError.ShowPopup(Language.Translate('WEBSITE_NOT_EXIST_SONG'));
          end;
        end;

    end; // normal keys

    // check special keys
    case PressedKey of
      SDLK_ESCAPE,
      SDLK_BACKSPACE :
        begin
          CloseMessage();

          if (FreeListMode) then
          begin
            if ScreenSongJumpto.LeaveFolder then Exit;
            if not HasSelection then
            begin
              ScreenSongJumpto.ResetFilters;
              if (CatSongs.CatNumShow = -2) and (PlaylistMan.CurPlaylist <> -1) then
                PlaylistMan.SetPlayList(PlaylistMan.CurPlaylist)
              else
              begin
                CatSongs.ShowCategoryList;
                if Length(Button) > 0 then
                begin Interaction := 0; FixSelected; end;
              end;
              SetScroll;
              SetScrollRefresh;
              Exit;
            end;
            Fix := true;

            if (CatSongs.CatNumShow = -2) and (PlaylistMan.Mode = smPlaylist) and
              (PlaylistMan.CurPlayList <> -1) then
            begin
              PlaylistMan.SetPlayList(PlaylistMan.CurPlayList, Interaction);
              NextRandomSearchIdx := CatSongs.VisibleSongs;
              SelectNext;
              SelectPrev;
              FixSelected;
            end

            //On Escape goto Cat-List Hack
            else if (Ini.Tabs = 1) and (CatSongs.CatNumShow <> -1) then
            begin

              //Find Category
              I := Interaction;
              while (not CatSongs.Song[I].Main) do
              begin
                Dec(I);

                if (I < 0) then
                  break;
              end;

              if not (TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) then
              begin
                if (I <= 1) then
                  Interaction := High(CatSongs.Song)
                else
                  Interaction := I - 1;
              end
              else
              begin
                Interaction := I - 1;

                if (Interaction < 0) then
                begin
                  Interaction := 0;
                  Fix := false;
                end;
              end;

              //Stop Music
              //StopMusicPreview();
              OnSongDeSelect;

              if (CatSongs.CatNumShow = -3) then
              begin
                CatSongs.SetFilter('', fltAll);
                PlaylistMan.UnsetPlaylist;
              end
              else
                CatSongs.ShowCategoryList;

              //Show Cat in Top Left Mod
              HideCatTL;

              ChessboardMinLine := MainChessboardMinLine;
              ListMinLine := MainListMinLine;

              //Show Wrong Song when Tabs on Fix
              if (Fix) then
              begin
                SelectNext;
                if (TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) then
                  SkipTo(CatSongs.VisibleIndex(Interaction), Interaction, CatSongs.VisibleSongs)
                else
                  FixSelected;
              end;
            end
            else
            begin
              //On Escape goto Cat-List Hack End
              //Tabs off and in Search or Playlist -> Go back to Song view
              if (CatSongs.CatNumShow < -1) then
              begin
                //Atm: Set Empty Filter
                CatSongs.SetFilter('', fltAll);
                NextRandomSearchIdx := CatSongs.VisibleSongs;

                //Show Cat in Top Left Mod
                HideCatTL;
                Interaction := 0;

                ChessboardMinLine := MainChessboardMinLine;
                ListMinLine := MainListMinLine;

                PlaylistMan.UnsetPlaylist;

                //Show Wrong Song when Tabs on Fix
                SelectNext;
                SelectPrev;
                if (TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) then
                  SkipTo(CatSongs.VisibleIndex(Interaction), Interaction, CatSongs.VisibleSongs)
                else
                  FixSelected;
              end
              else
              begin
                StopMusicPreview();
                AudioPlayback.PlaySound(SoundLib.Back);

                //if (Mode = smPartyTournament) then
                //  CurrentPartyTime := MAX_TIME - StrToInt(Text[TextPartyTime].Text);

                case Mode of
                  smPartyFree: FadeTo(@ScreenPartyNewRound);
                  smPartyTournament: FadeTo(@ScreenPartyTournamentRounds);
                  else FadeTo(@ScreenMain);

                end;

              end;

            end;
          end
          //When in party Mode then Ask before Close
          else if (Mode = smPartyClassic) then
          begin
            AudioPlayback.PlaySound(SoundLib.Back);
            CheckFadeTo(@ScreenMain,'MSG_END_PARTY');
          end;

          if (TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) then
            SetScrollRefresh;

        end;

      SDLK_TAB:
        begin
          Help.SetHelpID(ID);
          ScreenPopupHelp.ShowPopup();
        end;

      SDLK_F5:
        begin
          if not Repeated and (Mode = smNormal) and not MakeMedley and
             (Length(PlaylistMedley.Song) = 0) then
            Songs.LoadSongList;
          Exit;
        end;

      SDLK_RETURN:
        begin
          CloseMessage();

          LastSelectTime := SDL_GetTicks;

          if HasSelection then
          begin
            if CatSongs.Song[Interaction].Main then
            begin // clicked on Category Button
              MainChessboardMinLine := ChessboardMinLine;
              ChessboardMinLine := 0;

              MainListMinLine := ListMinLine;
              ListMinLine := 0;

              //Show Cat in Top Left Mod
              ShowCatTL (Interaction);

              CatSongs.ClickCategoryButton(Interaction);
              FixSelected;

              SetScrollRefresh;

              ResetScrollList;
            end
            else
            begin // clicked on song

              // Duets Warning
              if (CatSongs.Song[Interaction].isDuet) and (Mode <> smNormal) then
              begin
                ScreenPopupError.ShowPopup(Language.Translate('SING_ERROR_DUET_MODE_PARTY'));
                Exit;
              end;

              NeedPlayersScreen := (Mode = smNormal) and (Ini.OnSongClick = 1);
              StopVideoPreview;
              if not NeedPlayersScreen then
                StopMusicPreview;

              if (Mode = smNormal) then //Normal Mode -> Start Song
              begin
                if MakeMedley then
                begin
                  Mode := smMedley;

                  //Do the Action that is specified in Ini
                  case Ini.OnSongClick of
                    0: StartSong;
                    1: SelectPlayers;
                    2: StartSong;
                  end;
                end
                else
                begin
                  //Do the Action that is specified in Ini
                  case Ini.OnSongClick of
                    0: StartSong;
                    1: SelectPlayers;
                    2:begin
                        if (CatSongs.CatNumShow = -3) then
                          ScreenSongMenu.MenuShow(SM_Playlist)
                        else
                          ScreenSongMenu.MenuShow(SM_Main);
                      end;
                  end;
                end;
              end
              else
                if (Mode = smPartyClassic) then //PartyMode -> Show Menu
                begin
                  if (Ini.PartyPopup = 1) then
                    ScreenSongMenu.MenuShow(SM_Party_Main)
                  else
                    Party.CallAfterSongSelect;
                end;

                if (Mode = smPartyFree) then
                begin
                  Party.CallAfterSongSelect;
                end;

                if (Mode = smPartyTournament) then
                begin
                  ScreenSong.StartSong;
                end;

              end;
          end;
        end;

      SDLK_HOME, SDLK_END:
        begin
          if not FreeListMode or (VS = 0) then Exit;
          if PressedKey = SDLK_HOME then
          begin
            I := 0;
            while not CatSongs.Song[I].Visible do Inc(I);
          end
          else
          begin
            I := High(CatSongs.Song);
            while not CatSongs.Song[I].Visible do Dec(I);
          end;
          if I = Interaction then Exit;
          CloseMessage;
          LastSelectTime := SDL_GetTicks;
          SkipTo(CatSongs.VisibleIndex(I), I, VS);
          AudioPlayback.PlaySound(SoundLib.Change);
          SetScrollRefresh;
        end;

      SDLK_DOWN:
        begin
          LastSelectTime := SDL_GetTicks;

          if (CatSongs.CatNumShow = -3) and (MarkedPlaylistSong <> -1) then
          begin
            MarkedPlaylistSong := PlaylistMan.MoveItem(MarkedPlaylistSong, 1);
            LastSelectTime := 0;
            FixSelected;
            SetScrollRefresh;
            Exit;
          end;

          if (TSongMenuMode(Ini.SongMenu) = smList) then
            ParseInputNextHorizontal(PressedKey, CharCode, PressedDown)
          else
            ParseInputNextVertical(PressedKey, CharCode, PressedDown);
        end;

      SDLK_UP:
        begin
          LastSelectTime := SDL_GetTicks;

          if (CatSongs.CatNumShow = -3) and (MarkedPlaylistSong <> -1) then
          begin
            MarkedPlaylistSong := PlaylistMan.MoveItem(MarkedPlaylistSong, -1);
            LastSelectTime := 0;
            FixSelected;
            SetScrollRefresh;
            Exit;
          end;

          if (TSongMenuMode(Ini.SongMenu) = smList) then
            ParseInputPrevHorizontal(PressedKey, CharCode, PressedDown)
          else
            ParseInputPrevVertical(PressedKey, CharCode, PressedDown);
        end;

      SDLK_RIGHT:
        begin
          LastSelectTime := SDL_GetTicks;

          if (CatSongs.CatNumShow = -3) and (MarkedPlaylistSong <> -1) then
          begin
            MarkedPlaylistSong := PlaylistMan.MoveItem(MarkedPlaylistSong, 1);
            LastSelectTime := 0;
            FixSelected;
            SetScrollRefresh;
            Exit;
          end;

          if (TSongMenuMode(Ini.SongMenu) = smList) then
            ParseInputNextVertical(PressedKey, CharCode, PressedDown)
          else
            ParseInputNextHorizontal(PressedKey, CharCode, PressedDown);
        end;

      SDLK_LEFT:
        begin
          LastSelectTime := SDL_GetTicks;

          if (CatSongs.CatNumShow = -3) and (MarkedPlaylistSong <> -1) then
          begin
            MarkedPlaylistSong := PlaylistMan.MoveItem(MarkedPlaylistSong, -1);
            LastSelectTime := 0;
            FixSelected;
            SetScrollRefresh;
            Exit;
          end;

          if (TSongMenuMode(Ini.SongMenu) = smList) then
            ParseInputPrevVertical(PressedKey, CharCode, PressedDown)
          else
            ParseInputPrevHorizontal(PressedKey, CharCode, PressedDown);
        end;
      SDLK_SPACE:
        begin
          if not HasSelection then Exit;
          if (CatSongs.CatNumShow = -3) and (not CatSongs.Song[Interaction].Main) then
          begin
            if MarkedPlaylistSong = -1 then
            begin
              MarkedPlaylistSong := Interaction;
            end
            else
            begin
              MarkedPlaylistSong := -1;
            end;
            SetScrollRefresh;
            Exit;
          end;

          if HasSelection and (Mode = smNormal) and (CatSongs.Song[Interaction].isDuet) then
            begin
              VoiceAssignments.SelectSong(CatSongs.Song[Interaction]);
              VoiceAssignments.Rotate(CatSongs.Song[Interaction].VoiceCount);
            end;
        end;
      SDLK_1:
        begin //Joker
          if Repeated then Exit;
          if (SDL_ModState = KMOD_LSHIFT) then
          begin
          end
          else
          begin
            if (SDL_ModState = KMOD_LCTRL) then
            begin
            end
            else
              DoJoker(0, SDL_ModState);
            end;
        end;

      SDLK_2:
        begin //Joker
          if Repeated then Exit;
          if (SDL_ModState = KMOD_LSHIFT) then
          begin
          end
          else
          begin
            if (SDL_ModState = KMOD_LCTRL) then
            begin
            end
            else
              DoJoker(1, SDL_ModState);
          end;

        end;

      SDLK_3:
        begin //Joker
          if Repeated then Exit;
          if (SDL_ModState = KMOD_LSHIFT) then
          begin
          end
          else
          begin
            if (SDL_ModState = KMOD_LCTRL) then
            begin
            end
            else
              DoJoker(2, SDL_ModState);
          end;
      end;
    end;
  end; // if (PressedDown)
end;

function TScreenSong.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  PointerScreen, FirstPlayer, PlayerCount, I, Voice: integer;
  FieldX, FieldY, FieldW, FieldH: real;
begin
  if BtnDown and not ScreenSongJumpto.Visible and not ScreenSongMenu.Visible then
    ScreenSongJumpto.FlushChanges;
  PointerScreen := EnsureRange(Trunc(X / (ScreenW / Screens)) + 1, 1, Screens);
  // Convert mouse coordinates to the virtual render coordinate space.
  X := Round((X / (ScreenW / Screens)) * RenderW);
  if (X > RenderW) then
    X := X - RenderW;
  Y := Round((Y / ScreenH) * RenderH);

  if ModernKeyboard and not CoverFull and not ScreenSongMenu.Visible and
     not ScreenSongJumpto.Visible and BtnDown and (MouseButton = SDL_BUTTON_LEFT) then
  begin
    FieldX := Theme.Song.SearchPanel.X; FieldY := Theme.Song.SearchPanel.Y;
    FieldW := Theme.Song.SearchPanel.W; FieldH := Theme.Song.SearchPanel.H;
    ResolveLayoutRect(FieldX, FieldY, FieldW, FieldH, Theme.Song.SearchPanel.ScaleMode);
    if (X >= FieldX) and (X <= FieldX + FieldW) and
       (Y >= FieldY) and (Y <= FieldY + FieldH) then
    begin ScreenSongJumpto.Visible := true; Exit(true); end;
  end;

  if (ScreenSongMenu.Visible) then
  begin
    Result := ScreenSongMenu.ParseMouse(MouseButton, BtnDown, X, Y);
    if not ScreenSongMenu.Visible then SetTextInput(ModernKeyboard);
    exit;
  end
  else if (ScreenSongJumpTo.Visible) then
  begin
    Result := ScreenSongJumpTo.ParseMouse(MouseButton, BtnDown, X, Y);
    exit;
  end
  else // no extension visible
  begin
    if (Mode = smNormal) and (Interaction >= 0) and
      (Interaction < Length(CatSongs.Song)) and CatSongs.Song[Interaction].isDuet then
    begin
      FirstPlayer := GetFirstPlayerIndexForScreen(PlayersPlay, Screens, PointerScreen);
      PlayerCount := GetScreenPlayerCount(PlayersPlay, Screens, PointerScreen);
      LayoutDuetSingerWidgets(PlayerCount);
      for I := 0 to PlayerCount - 1 do
        if InRegion(X, Y, Statics[DuetSingerStatics[I]].GetMouseOverArea) then
        begin
          if BtnDown and (MouseButton = SDL_BUTTON_LEFT) then
          begin
            VoiceAssignments.SelectSong(CatSongs.Song[Interaction]);
            Voice := VoiceAssignments.VoiceForPlayer(FirstPlayer + I, CatSongs.Song[Interaction].VoiceCount);
            VoiceAssignments.SetVoice(FirstPlayer + I, (Voice + 1) mod CatSongs.Song[Interaction].VoiceCount, CatSongs.Song[Interaction].VoiceCount);
          end;
          // Keep a voice click or hover from selecting a cover underneath it.
          Result := true;
          Exit;
        end;
    end;

    case TSongMenuMode(Ini.SongMenu) of
      smChessboard: Result := ParseMouseChessboard(MouseButton, BtnDown, X, Y);
      smList: Result := ParseMouseList(MouseButton, BtnDown, X, Y);
      else
        Result := ParseMouseRoulette(MouseButton, BtnDown, X, Y);
    end;

  end;
end;

function TScreenSong.ParseMouseList(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  B: integer;
begin
  Result := true;
  if (BtnDown) then begin
    if RightMbESC and (MouseButton = SDL_BUTTON_RIGHT) then begin
      //if RightMbESC is set, send ESC keypress
      Result:=ParseInput(SDLK_ESCAPE, 0, true);
    end else if (MouseButton = SDL_BUTTON_WHEELDOWN) then begin
      //song scrolling with mousewheel
      ParseInput(SDLK_DOWN, 0, true);
    end else if (MouseButton = SDL_BUTTON_WHEELUP) then begin
      ParseInput(SDLK_UP, 0, true);
    end else if (MouseButton = SDL_BUTTON_LEFT) then begin
      // LMB clicking anywhere starts whatever song is selected
      ParseInput(SDLK_RETURN, 0, true);
    end;
  end else begin
    // hover cover
    for B := 0 to High(Button) do begin
      if (Button[B].Visible) then begin
        if InRegion(X, Y, GetSongButtonMouseOverArea(B)) then begin
          if (Interaction <> B) then begin
            // play current hover
            isScrolling := false;
            OnSongDeSelect;
            Interaction := B;
            SetScrollRefresh;
            LastSelectMouse := SDL_GetTicks;
            LastSelectTime := SDL_GetTicks;
          end;
        end;
      end;
    end;
  end;
end;

function TScreenSong.GetSongButtonMouseOverArea(ButtonIndex: integer): TMouseOverRect;
var
  B: integer;
  ListIndex: integer;
begin
  Result := Button[ButtonIndex].GetMouseOverArea;

  if (TSongMenuMode(Ini.SongMenu) = smList) then
  begin
    ListIndex := -1;
    for B := 0 to ButtonIndex do
    begin
      if (Button[B].Visible) then
        Inc(ListIndex);
    end;

    if (ListIndex >= 0) and (ListIndex <= High(StaticList)) then
      Result := StaticsList[StaticList[ListIndex]].GetMouseOverArea;
  end;
end;

function TScreenSong.ParseMouseChessboard(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  B: integer;
begin
  Result := true;

  if (BtnDown) then
  begin
    //if RightMbESC is set, send ESC keypress
    if RightMbESC and (MouseButton = SDL_BUTTON_RIGHT) then
      Result:=ParseInput(SDLK_ESCAPE, 0, true)

    //song scrolling with mousewheel
    else if (MouseButton = SDL_BUTTON_WHEELDOWN) then
      ParseInput(SDLK_DOWN, 0, true)

    else if (MouseButton = SDL_BUTTON_WHEELUP) then
      ParseInput(SDLK_UP, 0, true)

    else
    begin

      // click cover
      for B := 0 to High(Button) do
      begin
        if (Button[B].Visible) then
        begin
          if InRegion(X, Y, GetSongButtonMouseOverArea(B)) then
          begin
            ParseInput(SDLK_RETURN, 0, true)
          end;
        end;
      end;
    end;

  end
  else
  begin

    // hover cover
    for B := 0 to High(Button) do
    begin
      if (Button[B].Visible) then
      begin
        if InRegion(X, Y, GetSongButtonMouseOverArea(B)) then
        begin
          if (Interaction <> B) then
          begin
            // play current hover
            isScrolling := false;
            OnSongDeSelect;
            Interaction := B;
            SetScrollRefresh;
            LastSelectMouse := SDL_GetTicks;
            LastSelectTime := SDL_GetTicks;
          end;
        end;
      end;
    end;

  end;
end;

function TScreenSong.ParseMouseRoulette(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
    I, J: Integer;
    Btn: Integer;
begin
  Result := true;

  if (BtnDown) then
  begin
    //if RightMbESC is set, send ESC keypress
    if RightMbESC and (MouseButton = SDL_BUTTON_RIGHT) then
      Result:=ParseInput(SDLK_ESCAPE, 0, true)

    //song scrolling with mousewheel
    else if (MouseButton = SDL_BUTTON_WHEELDOWN) then
      ParseInput(SDLK_RIGHT, 0, true)

    else if (MouseButton = SDL_BUTTON_WHEELUP) then
      ParseInput(SDLK_LEFT, 0, true)

    //LMB anywhere starts
    else if (MouseButton = SDL_BUTTON_LEFT) then
    begin
      if (CatSongs.VisibleSongs =3) or (CatSongs.VisibleSongs = 4) then
      begin
        // select the second visible button left from selected
        I := 0;
        Btn := Interaction;
        while (I < 1) do
        begin
          Dec(Btn);
          if (Btn < 0) then
            Btn := High(CatSongs.Song);

          if (CatSongs.Song[Btn].Visible) then
            Inc(I);
        end;

        // test the 3 front buttons for click
        for I := 0 to 2 do
        begin
          if InRegion(X, Y, GetSongButtonMouseOverArea(Btn)) then
          begin
            // song cover clicked
            if (I = 1) then
            begin // Selected Song clicked -> start singing
              ParseInput(SDLK_RETURN, 0, true);
            end
            else
            begin // one of the other 4 covers in the front clicked -> select it
              J := I - 1;
              while (J < 0) do
              begin
                ParseInput(SDLK_LEFT, 0, true);
                Inc(J);
              end;

              while (J > 0) do
              begin
                ParseInput(SDLK_RIGHT, 0, true);
                Dec(J);
              end;
            end;
            Break;
          end;

          Btn := CatSongs.FindNextVisible(Btn);
          if (Btn = -1) then
            Break;
        end;
      end
      else if (CatSongs.VisibleSongs > 4) then
      begin
        // select the second visible button left from selected
        I := 0;
        Btn := Interaction;
        while (I < 2) do
        begin
          Dec(Btn);
          if (Btn < 0) then
            Btn := High(CatSongs.Song);

          if (CatSongs.Song[Btn].Visible) then
            Inc(I);
        end;

        // test the 5 front buttons for click
        for I := 0 to 4 do
        begin

          if InRegion(X, Y, GetSongButtonMouseOverArea(Btn)) then
          begin
            // song cover clicked
            if (I = 2) then
            begin // Selected Song clicked -> start singing
              ParseInput(SDLK_RETURN, 0, true);
            end
            else
            begin // one of the other 4 covers in the front clicked -> select it
              J := I - 2;
              while (J < 0) do
              begin
                ParseInput(SDLK_LEFT, 0, true);
                Inc(J);
              end;

              while (J > 0) do
              begin
                ParseInput(SDLK_RIGHT, 0, true);
                Dec(J);
              end;
            end;
            Break;
          end;

          Btn := CatSongs.FindNextVisible(Btn);
          if (Btn = -1) then
            Break;
        end;
      end
      else
        ParseInput(SDLK_RETURN, 0, true);
    end;
  end;
end;

procedure TScreenSong.ColorizeJokers;
var
  StartJoker, I, J: integer;
  Col: TRGB;
  JokerTyp: TTextureType;
begin

  StartJoker := StaticTeam1Joker1;

  for I:= 0 to 2 do
  begin
    case I of
      0: JokerTyp := Theme.Song.StaticTeam1Joker1.Typ;
      1: JokerTyp := Theme.Song.StaticTeam2Joker1.Typ;
    else
      JokerTyp := Theme.Song.StaticTeam3Joker1.Typ;
    end;

    if (JokerTyp = TEXTURE_TYPE_COLORIZED) then
      Col := GetPlayerColor(Ini.SingColor[I])
    else
    begin
      Col.R := 1;
      Col.G := 1;
      Col.B := 1;
    end;

    for J := StartJoker + I * 5 to (StartJoker + I * 5 - 1) + 5  do
    begin
      Statics[J].Texture.ColR := Col.R;
      Statics[J].Texture.ColG := Col.G;
      Statics[J].Texture.ColB := Col.B;
    end;
  end;

end;

constructor TScreenSong.Create;
var
  I, Num, Padding: integer;
  ListStaticTheme: TThemeStatic;
  ArtistBottom, RowBottom: integer;
  StaticY: real;

  function AddListText(const Template: TThemeText; RowPadding, Bottom: integer): integer;
  var Item: TThemeText;
  begin
    Item := Template;
    // Older themes omit H. Keep long list text inside its own row, while
    // respecting any explicit height supplied by the theme.
    if (Item.H <= 0) and (Bottom > Item.Y) then
      Item.H := Bottom - Item.Y;
    Inc(Item.Y, RowPadding);
    Result := AddText(Item);
  end;
begin
  inherited Create;

  MarkedPlaylistSong := -1;
  SelectedCoverButton := -1;

  LoadFromTheme(Theme.Song);
  ModernFooter := TMenu.Create;
  for I := 0 to High(Theme.Song.ModernFooter) do ModernFooter.AddKeyHint(Theme.Song.ModernFooter[I]);

  TextArtist := AddText(Theme.Song.TextArtist);
  TextTitle  := AddText(Theme.Song.TextTitle);
  TextNumber := AddText(Theme.Song.TextNumber);
  TextYear   := AddText(Theme.Song.TextYear);
  StaticContinuousStatus := AddStatic(Theme.Song.StaticContinuousStatus);
  TextConfiguration := AddText(Theme.Song.TextConfiguration);
  StaticContinuousKey := AddStatic(Theme.Song.StaticContinuousKey);

  //Show Cat in Top Left mod
  TextCat := AddText(Theme.Song.TextCat);
  StaticCat :=  AddStatic(Theme.Song.StaticCat);

  //Show Video Icon Mod
  VideoIcon := AddStatic(Theme.Song.VideoIcon);

  //Duet Icon
  DuetIcon := AddStatic(Theme.Song.DuetIcon);

  //Show Scores
  TextScore       := AddText(Theme.Song.TextScore);
  TextMaxScore    := AddText(Theme.Song.TextMaxScore);
  TextMediaScore  := AddText(Theme.Song.TextMediaScore);
  TextMaxScore2   := AddText(Theme.Song.TextMaxScore2);
  TextMediaScore2 := AddText(Theme.Song.TextMediaScore2);
  TextScoreUser   := AddText(Theme.Song.TextScoreUser);
  TextMaxScoreLocal   := AddText(Theme.Song.TextMaxScoreLocal);
  TextMediaScoreLocal := AddText(Theme.Song.TextMediaScoreLocal);
  TextScoreUserLocal  := AddText(Theme.Song.TextScoreUserLocal);

  //Party Mode
  StaticTeam1Joker1 := AddStatic(Theme.Song.StaticTeam1Joker1);
  StaticTeam1Joker2 := AddStatic(Theme.Song.StaticTeam1Joker2);
  StaticTeam1Joker3 := AddStatic(Theme.Song.StaticTeam1Joker3);
  StaticTeam1Joker4 := AddStatic(Theme.Song.StaticTeam1Joker4);
  StaticTeam1Joker5 := AddStatic(Theme.Song.StaticTeam1Joker5);

  StaticTeam2Joker1 := AddStatic(Theme.Song.StaticTeam2Joker1);
  StaticTeam2Joker2 := AddStatic(Theme.Song.StaticTeam2Joker2);
  StaticTeam2Joker3 := AddStatic(Theme.Song.StaticTeam2Joker3);
  StaticTeam2Joker4 := AddStatic(Theme.Song.StaticTeam2Joker4);
  StaticTeam2Joker5 := AddStatic(Theme.Song.StaticTeam2Joker5);

  StaticTeam3Joker1 := AddStatic(Theme.Song.StaticTeam3Joker1);
  StaticTeam3Joker2 := AddStatic(Theme.Song.StaticTeam3Joker2);
  StaticTeam3Joker3 := AddStatic(Theme.Song.StaticTeam3Joker3);
  StaticTeam3Joker4 := AddStatic(Theme.Song.StaticTeam3Joker4);
  StaticTeam3Joker5 := AddStatic(Theme.Song.StaticTeam3Joker5);
  ColorizeJokers;

  //Load Party or NonParty specific Statics and Texts
  SetLength(StaticParty, Length(Theme.Song.StaticParty));
  for i := 0 to High(Theme.Song.StaticParty) do
    StaticParty[i] := AddStatic(Theme.Song.StaticParty[i]);

  SetLength(TextParty, Length(Theme.Song.TextParty));
  for i := 0 to High(Theme.Song.TextParty) do
    TextParty[i] := AddText(Theme.Song.TextParty[i]);

  SetLength(StaticNonParty, Length(Theme.Song.StaticNonParty));
  for i := 0 to High(Theme.Song.StaticNonParty) do
    StaticNonParty[i] := AddStatic(Theme.Song.StaticNonParty[i]);

  SetLength(TextNonParty, Length(Theme.Song.TextNonParty));
  for i := 0 to High(Theme.Song.TextNonParty) do
    TextNonParty[i] := AddText(Theme.Song.TextNonParty[i]);

  //TextPartyTime := AddText(Theme.Song.TextPartyTime);

  // Song List
  //Songs.LoadSongList; // moved to the UltraStar unit

  CatSongs.Refresh;
  GenerateThumbnails();

  // Randomize Patch
  Randomize;

  Equalizer := Tms_Equalizer.Create(AudioPlayback, Theme.Song.Equalizer);

  PreviewOpened := -1;
  PreviewEnd := 0;
  isScrolling := false;

  fCurrentVideo := nil;

  // Info Message
  InfoMessageBG := AddStatic(Theme.Song.InfoMessageBG);
  InfoMessageText := AddText(Theme.Song.InfoMessageText);

  // Duet singer labels are created from a single base template and laid out at runtime.
  SyncDuetSingerTheme;
  for I := 0 to High(DuetSingerStatics) do
  begin
    DuetSingerStatics[I] := AddStatic(DuetSingerBaseStatic);
    DuetSingerTexts[I] := AddText(DuetSingerBaseText);
  end;

  // Medley Playlist
  SetLength(TextMedleyArtist, Theme.Song.TextMedleyMax);
  SetLength(TextMedleyTitle, Theme.Song.TextMedleyMax);
  SetLength(TextMedleyNumber, Theme.Song.TextMedleyMax);
  SetLength(StaticMedley, Theme.Song.TextMedleyMax);

  for I := 0 to Theme.Song.TextMedleyMax - 1 do
  begin
    TextMedleyArtist[I] := AddText(Theme.Song.TextArtistMedley[I]);
    TextMedleyTitle[I] := AddText(Theme.Song.TextTitleMedley[I]);
    TextMedleyNumber[I] := AddText(Theme.Song.TextNumberMedley[I]);
    StaticMedley[I] := AddStatic(Theme.Song.StaticMedley[I]);
  end;

  StaticActual := AddStatic(Theme.Song.Cover.SelectX, Theme.Song.Cover.SelectY,
                            Theme.Song.Cover.SelectW, Theme.Song.Cover.SelectH, PATH_NONE);

  for I := 0 to High(ListSelectedText) do
  begin
    ListSelectedText[I] := -1;
    if Theme.Song.HasListSelectedText[I] then
      ListSelectedText[I] := AddText(Theme.Song.ListSelectedText[I]);
  end;

  Num := Theme.Song.ListCover.Rows;

  SetLength(StaticList, Num);
  for I := 0 to Num - 1 do
  begin
    StaticY := Theme.Song.ListCover.Y + I * (Theme.Song.ListCover.H + Theme.Song.ListCover.Padding);

    StaticList[I] := AddListItem(
      Theme.Song.ListCover.X,
      StaticY,
      Theme.Song.ListCover.W,
      Theme.Song.ListCover.H,
      Theme.Song.ListCover.Z,
      Theme.Song.ListCover.ColR,
      Theme.Song.ListCover.ColG,
      Theme.Song.ListCover.ColB,
      Theme.Song.ListCover.DColR,
      Theme.Song.ListCover.DColG,
      Theme.Song.ListCover.DColB,
      Skin.GetTextureFileName(Theme.Song.ListCover.Tex),
      Skin.GetTextureFileName(Theme.Song.ListCover.DTex),
      Theme.Song.ListCover.Typ,
      Theme.Song.ListCover.Reflection,
      Theme.Song.ListCover.ReflectionSpacing);
  end;

  SetLength(ListTextArtist, Num);
  SetLength(ListTextTitle, Num);
  SetLength(ListTextYear, Num);
  SetLength(ListVideoIcon, Num);
  SetLength(ListDuetIcon, Num);

  RowBottom := Theme.Song.ListCover.Y + Theme.Song.ListCover.H;
  ArtistBottom := RowBottom;
  if (Theme.Song.TextTitle.Y > Theme.Song.TextArtist.Y) and
     (Theme.Song.TextTitle.Y < ArtistBottom) then
    ArtistBottom := Theme.Song.TextTitle.Y;

  for I := 0 to Num - 1 do
  begin
    Padding := I * (Theme.Song.ListCover.H + Theme.Song.ListCover.Padding);
    ListTextArtist[I] := AddListText(Theme.Song.TextArtist, Padding, ArtistBottom);
    ListTextTitle[I] := AddListText(Theme.Song.TextTitle, Padding, RowBottom);
    ListTextYear[I] := AddListText(Theme.Song.TextYear, Padding, 0);

    ListStaticTheme := Theme.Song.VideoIcon;
    Inc(ListStaticTheme.Y, Padding);
    ListVideoIcon[I] := AddStatic(ListStaticTheme);
    ListStaticTheme := Theme.Song.DuetIcon;
    Inc(ListStaticTheme.Y, Padding);
    ListDuetIcon[I] := AddStatic(ListStaticTheme);
  end;

  MainChessboardMinLine := 0;
  MainListMinLine := 0;

  ChessboardMinLine := 0;
  ListMinLine := 0;

  LastSelectMouse := 0;
  LastSelectTime := 0;
  PreviewInteraction := -1;
  LastPreviewStartTime := 0;
  LastChangeSoundTime := 0;
  PreviewSettledTime := 0;
  LastPlaylistReloadTime := 0;
  PreviewEndReloaded := false;

  SongReturnPending := false;

  NextRandomSongIdx := High(cardinal);
  NextRandomSearchIdx := High(cardinal);

  KeepPreviewMusicOnHide := false;
  KeepPreviewPositionOnShow := false;

end;

procedure TScreenSong.ColorDuetNameSingers();
var
  LocalPlayerCount: integer;
  LocalStartIndex: integer;
  VisibleCount: integer;
  I: integer;
  procedure setColor(static: integer; color: TRGB);
  begin
    Statics[static].Texture.ColR := color.R;
    Statics[static].Texture.ColG := color.G;
    Statics[static].Texture.ColB := color.B;
  end;
begin
  if Screens > 1 then
  begin
    LocalPlayerCount := GetScreenPlayerCount(PlayersPlay, Screens, ScreenAct);
    LocalStartIndex := GetFirstPlayerIndexForScreen(PlayersPlay, Screens, ScreenAct);
  end
  else
  begin
    LocalPlayerCount := PlayersPlay;
    LocalStartIndex := 0;
  end;

  VisibleCount := LocalPlayerCount;
  LayoutDuetSingerWidgets(VisibleCount);
  VoiceAssignments.SelectSong(CatSongs.Song[Interaction]);
  SetDuetSingerVisibility(VisibleCount);
  SetDuetSingerTexts(VisibleCount, LocalStartIndex);
  for I := 0 to VisibleCount - 1 do
    setColor(DuetSingerStatics[I], GetSongPlayerColor(LocalStartIndex + I));
end;

procedure TScreenSong.LayoutDuetSingerWidgets(PlayerCount: integer);
var
  I, Columns, Rows, BoxWidth, BoxHeight, AreaWidth, AreaHeight, Gap: integer;
  Left, Top: real;
begin
  if PlayerCount <= 0 then Exit;
  Gap := Theme.Song.VoiceTileGap;
  SyncDuetSingerTheme;
  AreaWidth := Theme.Song.DuetSingerArea.W;
  if AreaWidth <= DuetSingerBaseStatic.W then
    AreaWidth := Max(64, RenderW - Theme.Song.DuetSingerArea.X - 8);
  AreaHeight := Theme.Song.DuetSingerArea.H;
  if AreaHeight <= DuetSingerBaseStatic.H then
    AreaHeight := Max(26, RenderH - Theme.Song.DuetSingerArea.Y - 55);
  BoxWidth := Min(Theme.Song.VoiceTileWidth, AreaWidth);
  Columns := Min(PlayerCount, Max(1, (AreaWidth + Gap) div (BoxWidth + Gap)));
  Rows := (PlayerCount + Columns - 1) div Columns;
  BoxHeight := Max(1, Min(Theme.Song.VoiceTileHeight,
    (AreaHeight - Gap * (Rows - 1)) div Rows));
  for I := 0 to PlayerCount - 1 do
  begin
    Left := Theme.Song.DuetSingerArea.X + (I mod Columns) * (BoxWidth + Gap);
    Top := Theme.Song.DuetSingerArea.Y + (I div Columns) * (BoxHeight + Gap);
    Statics[DuetSingerStatics[I]].Texture.X := Left;
    Statics[DuetSingerStatics[I]].Texture.Y := Top;
    Statics[DuetSingerStatics[I]].Texture.W := BoxWidth;
    Statics[DuetSingerStatics[I]].Texture.H := BoxHeight;
    Statics[DuetSingerStatics[I]].Texture.Z := Max(DuetSingerBaseStatic.Z, 0.995);
    Text[DuetSingerTexts[I]].X := Left + BoxWidth / 2;
    Text[DuetSingerTexts[I]].Y := Top + Theme.Song.VoiceTextPaddingY;
    Text[DuetSingerTexts[I]].W := Max(1, BoxWidth - 2 * Theme.Song.VoiceTextPaddingX);
    Text[DuetSingerTexts[I]].H := Max(1, BoxHeight - 2 * Theme.Song.VoiceTextPaddingY);
    Text[DuetSingerTexts[I]].Size := DuetSingerBaseText.Size;
    Text[DuetSingerTexts[I]].Z := Max(DuetSingerBaseText.Z, 0.996);
  end;
end;

procedure TScreenSong.SetDuetSingerVisibility(Count: integer);
var
  I: integer;
begin
  for I := 0 to High(DuetSingerStatics) do
  begin
    Statics[DuetSingerStatics[I]].Visible := I < Count;
    Text[DuetSingerTexts[I]].Visible := I < Count;
  end;
end;

procedure TScreenSong.SetDuetSingerTexts(Count, FirstNameIndex: integer);
var
  I: integer;
begin
  for I := 0 to High(DuetSingerTexts) do
  begin
    if I < Count then
      Text[DuetSingerTexts[I]].Text := CatSongs.Song[Interaction].DuetNames[VoiceAssignments.VoiceForPlayer(FirstNameIndex + I, CatSongs.Song[Interaction].VoiceCount)]
    else
      Text[DuetSingerTexts[I]].Text := '';
  end;
end;

procedure TScreenSong.GenerateThumbnails();
var
  I: integer;
  CoverButtonIndex: integer;
  CoverButton: TButton;
  CoverFile: IPath;
  Song: TSong;
  Event: TSDL_Event;
begin
  ClearSharedSelectedCover;
  for I := 0 to High(Button) do Button[I].Free;
  SetLength(Button, 0);
  SetLength(Interactions, 0);
  ButtonPos := -1;
  SelInteraction := 0;
  if (Length(CatSongs.Song) <= 0) then Exit;

  // set length of button array once instead for every song
  SetButtonLength(Length(CatSongs.Song));

  // create all buttons
  for I := 0 to High(CatSongs.Song) do
  begin
    while SDL_PollEvent(@Event) <> 0 do
      ;

    CoverButton := nil;

    // create a clickable cover
    CoverButtonIndex := AddButton(300 + I*250, 140, 200, 200, PATH_NONE, TEXTURE_TYPE_PLAIN, Theme.Song.Cover.Reflections);
    if (CoverButtonIndex > -1) then
      CoverButton := Button[CoverButtonIndex];
    if (CoverButton = nil) then
      Continue;

    // Covers must fill their themed slots without distorting the artwork.
    CoverButton.Texture.ScaleMode := Theme.Song.Cover.ScaleMode;
    CoverButton.DeSelectTexture.ScaleMode := Theme.Song.Cover.ScaleMode;
    CoverButton.Texture.CornerRadius := Theme.Song.Cover.CornerRadius;
    CoverButton.DeSelectTexture.CornerRadius := Theme.Song.Cover.CornerRadius;

    Song := CatSongs.Song[I];

    CoverFile := Song.Path.Append(Song.Cover);
    if (not CoverFile.IsFile()) then
      Song.Cover := PATH_NONE;

    if Song.Cover.IsUnset then
      CoverFile := PATH_NONE;

    CoverButton.Texture.Name := CoverFile;
    Song.CoverTex.Free;
    Song.CoverTex := CoverButton.Texture.Clone();
    CoverButton.Selected := False;
  end;

  // reset selection
  if (Length(CatSongs.Song) > 0) then
    Interaction := 0;
end;

procedure TScreenSong.SyncCoversToSongs();
var
  B: integer;
  CoverFile: IPath;
begin
  if (Length(Button) = 0) or (Length(CatSongs.Song) = 0) then
    Exit;

  ClearSharedSelectedCover;
  for B := 0 to High(Button) do
  begin
    if B > High(CatSongs.Song) then
      Break;

    UnloadCover(B);

    // Refresh creates new category songs without initialized cover textures.
    if not Assigned(CatSongs.Song[B].CoverTex) then
    begin
      CoverFile := CatSongs.Song[B].Path.Append(CatSongs.Song[B].Cover);
      if not CoverFile.IsFile() then
        CatSongs.Song[B].Cover := PATH_NONE;

      if CatSongs.Song[B].Cover.IsUnset then
        CoverFile := PATH_NONE;

      CatSongs.Song[B].CoverTex := Renderer.CreateEmptyTexture(CoverFile);
    end;

    Button[B].Texture.Free();
    Button[B].Texture := CatSongs.Song[B].CoverTex.Clone();
    Button[B].Texture.CornerRadius := Theme.Song.Cover.CornerRadius;
    Button[B].Texture.ScaleMode := Theme.Song.Cover.ScaleMode;
    Button[B].Selected := False;
  end;
end;

{ called when song flows movement stops at a song }
procedure TScreenSong.OnSongSelect;
begin
  SchedulePreview(true);

  // fade in detailed cover
  CoverTime := 0;

  SongIndex := -1;

  //SetScrollRefresh;
end;

{ called before current song is deselected }
procedure TScreenSong.OnSongDeSelect;
begin
  VoiceAssignments.SelectSong(nil);

  CoverTime := 10;
  //UnloadCover(Interaction);

  StopMusicPreview();
  StopVideoPreview();
  PreviewOpened := -1;
  PreviewEndReloaded := false;
  PreviewInteraction := -1;
  LastPreviewStartTime := 0;
  PreviewSettledTime := 0;

  //SetScrollRefresh;
end;

procedure TScreenSong.SetScrollRefresh;
begin
  if not HasSelection then Exit;
  SchedulePreview;
  case TSongMenuMode(Ini.SongMenu) of
    smRoulette: SetRouletteScrollRefresh;
    smChessboard: SetChessboardScrollRefresh;
    else SetListScrollRefresh;
  end;
  if (CatSongs.CatNumShow = -3) and (CatSongs.VisibleSongs = 0) then
    WriteMessage(Language.Translate('LOCKDOWN_NO_SONGS'));
  {if Button[Interaction].Texture.TexNum > 0 then
  begin
    glDeleteTextures(1, PGLuint(@Button[Interaction].Texture.TexNum));
    Button[Interaction].Texture.TexNum := 0;
  end;
  Button[Interaction].Texture := Texture.LoadTexture(Button[Interaction].Texture.Name);}
  //basisbit todo here
end;

procedure TScreenSong.SetScroll;
var
  VS, B, SongsInCat: integer;
  LocalPlayerCount: integer;
  LocalStartIndex: integer;
  BaseNameIndex: integer;
  VisibleCount: integer;
  TitleLeft, TitleHeight: real;
begin
  VS := CatSongs.VisibleSongs;
  UpdateListSelectedText;
  if HasSelection then
  begin

    case TSongMenuMode(Ini.SongMenu) of
      smRoulette: SetRouletteScroll;
      smChessboard: SetChessboardScroll;
      else SetListScroll;
    end;

    if (TSongMenuMode(Ini.SongMenu) <> smList) then
    begin
      // Set visibility of video icon
      Statics[VideoIcon].Visible := CatSongs.Song[Interaction].Video.IsSet;

      //Set Visibility of Duet Icon
      Statics[DuetIcon].Visible := CatSongs.Song[Interaction].isDuet;

      // Set texts
      Text[TextArtist].Size := Theme.Song.TextArtist.Size; // reset in case it was previously decreased by a too long artist
      Text[TextArtist].Text := CatSongs.Song[Interaction].Artist;
      if ((Ini.Tabs = 0) or (TSortingType(Ini.Sorting) <> sYear))
        and (CatSongs.Song[Interaction].Year <> 0) then
          Text[TextYear].Text  :=  InttoStr(CatSongs.Song[Interaction].Year)
      else
        Text[TextYear].Text  :=  '';
      TitleHeight := Theme.Song.TextTitle.H;
      TitleLeft := Text[TextTitle].X;
      case Text[TextTitle].Align of
        1: TitleLeft := TitleLeft - Text[TextTitle].W / 2;
        2: TitleLeft := TitleLeft - Text[TextTitle].W;
      end;
      // The year shares the title column on selected-song cards.
      if (Text[TextYear].Text <> '') and (Text[TextYear].Size > 0) and
         (Text[TextYear].Y > Text[TextTitle].Y + 4) and
         (Text[TextYear].X >= TitleLeft) and
         (Text[TextYear].X <= TitleLeft + Text[TextTitle].W) then
      begin
        if TitleHeight <= 0 then TitleHeight := Text[TextYear].Y - Text[TextTitle].Y - 4
        else TitleHeight := Min(TitleHeight, Text[TextYear].Y - Text[TextTitle].Y - 4);
      end;
      Text[TextTitle].Size := Theme.Song.TextTitle.Size;
      Text[TextTitle].H := TitleHeight;
      Text[TextTitle].Text := CatSongs.Song[Interaction].Title;
    end;

    SetDuetSingerVisibility(0);

    // Duet Singers
    if (CatSongs.Song[Interaction].isDuet) then
    begin
      if Screens > 1 then
      begin
        LocalPlayerCount := GetScreenPlayerCount(PlayersPlay, Screens, ScreenAct);
        LocalStartIndex := GetFirstPlayerIndexForScreen(PlayersPlay, Screens, ScreenAct);
      end
      else
      begin
        LocalPlayerCount := PlayersPlay;
        LocalStartIndex := 0;
      end;

      VisibleCount := LocalPlayerCount;
      LayoutDuetSingerWidgets(VisibleCount);
      SetDuetSingerVisibility(VisibleCount);

      VoiceAssignments.SelectSong(CatSongs.Song[Interaction]);
      BaseNameIndex := LocalStartIndex;
      SetDuetSingerTexts(VisibleCount, BaseNameIndex);
    end;
    //Set Song Score
    SongScore;

    if (Ini.TabsAtStartup = 1) and (CatSongs.CatNumShow = -1) then
    begin
      Text[TextNumber].Text := IntToStr(CatSongs.Song[Interaction].OrderNum) + '/' + IntToStr(CatSongs.CatCount);
      SongsInCat := CatSongs.Song[Interaction].CatNumber;
      if (SongsInCat = 1) then
        Text[TextTitle].Text  := '(' + IntToStr(CatSongs.Song[Interaction].CatNumber) + ' ' + Language.Translate('SING_SONG_IN_CAT') + ')'
      else
        Text[TextTitle].Text  := '(' + IntToStr(CatSongs.Song[Interaction].CatNumber) + ' ' + Language.Translate('SING_SONGS_IN_CAT') + ')';
    end
    else if (CatSongs.CatNumShow = -2) then
      Text[TextNumber].Text := IntToStr(CatSongs.VisibleIndex(Interaction)+1) + '/' + IntToStr(VS)
    else if (CatSongs.CatNumShow = -3) then
      Text[TextNumber].Text := IntToStr(CatSongs.VisibleIndex(Interaction)+1) + '/' + IntToStr(VS)
    else if (Ini.TabsAtStartup = 1) then
    begin
      Text[TextNumber].Text := IntToStr(CatSongs.Song[Interaction].CatNumber)+ '/' + IntToStr(VS);
      if not Interaction = 0 then Text[TextNumber].Text := Text[TextNumber].Text + '/' + IntToStr(CatSongs.Song[Interaction - CatSongs.Song[Interaction].CatNumber].CatNumber);
    end
    else
      Text[TextNumber].Text := IntToStr(Interaction+1) + '/' + IntToStr(Length(CatSongs.Song));
  end
  else
  begin
    SongScore;
    Text[TextNumber].Text := '0/0';
    Text[TextArtist].Text := '';
    Text[TextTitle].Text  := '';
    Text[TextYear].Text  := '';

    for B := 0 to High(ListTextArtist) do
    begin
      Text[ListTextArtist[B]].Text := '';
      Text[ListTextTitle[B]].Text := '';
      Text[ListTextYear[B]].Text := '';
      Statics[ListVideoIcon[B]].Visible := false;
      Statics[ListDuetIcon[B]].Visible := false;
    end;
    Statics[StaticActual].Visible := false;
    Statics[DuetIcon].Visible := false;
    Statics[VideoIcon].Visible := false;

    SetDuetSingerVisibility(0);

    for B := 0 to High(Button) do
      Button[B].Visible := false;

  end;
end;

(**
 * Roulette
 *)
procedure TScreenSong.SetRouletteScroll;
var
  B:      integer;
  Angle:    real;
  Pos:    real;
  VS:     integer;
  Padding:     real;
  X,AutoWidthCorrection:        real;
begin
  VS := CatSongs.VisibleSongs();

  //calculate Auto-Width-Correction
  AutoWidthCorrection:= (UGraphic.RenderH/UGraphic.ScreenH)*(UGraphic.ScreenW/UGraphic.RenderW); //ToDo basisbit: width for 2-screen-setup
  if Screens > 1 then
   AutoWidthCorrection:= AutoWidthCorrection / 2;
  // Keep ultrawide cover heights inside the widescreen layout.
  AutoWidthCorrection := Min(AutoWidthCorrection, 4 / 3);
  //LoadCover(Interaction);
  // Update positions of all buttons
  for B := 0 to High(Button) do
  begin
    Button[B].Visible := CatSongs.Song[B].Visible; // adjust visibility
    if Button[B].Visible then // Only change pos for visible buttons
    begin
      // Pos is the distance to the centered cover in the range [-VS/2..+VS/2]
      Pos := (CatSongs.VisibleIndex(B) - SongCurrent);
      if (Pos < -VS/2) then
        Pos := Pos + VS
      else if (Pos > VS/2) then
        Pos := Pos - VS;

      // Avoid overlapping of the front covers.
      // Use an alternate position for the five front covers.
      if (Abs(Pos) < 2.5) then
      begin
        LoadCover(B);
        Angle := Pi * (Pos / Min(VS, 5)); // Range: (-1/4*Pi .. +1/4*Pi)

        Button[B].H := Abs(Theme.Song.Cover.H * AutoWidthCorrection * cos(Angle*0.8));
        Button[B].W := Abs(Theme.Song.Cover.W * cos(Angle*0.8));

        //Button[B].Reflectionspacing := 15 * Button[B].H/Theme.Song.Cover.H;
        Button[B].DeSelectReflectionspacing := 15 * Button[B].H/Theme.Song.Cover.H;

        Padding := (Button[B].W - Theme.Song.Cover.W)/2;
        X := Sin(Angle*1.3) * 0.9 * 1.6;

        Button[B].X := Theme.Song.Cover.X + Theme.Song.Cover.W * X - Padding;
        Button[B].Y := ((Theme.Song.Cover.Y) + ((Theme.Song.Cover.H) - Abs(Theme.Song.Cover.H * cos(Angle))) * 0.5) - (Button[B].H - (Button[B].H/AutoWidthCorrection));
        Button[B].Z := 0.95 - Abs(Pos) * 0.01;

        if VS < 5 then
        begin
          Button[B].Texture.Alpha := 1 - Abs(Pos) / VS  * 2;
        end
        else
          Button[B].Texture.Alpha := 1;
      end
      { only draw 3 visible covers in the background
        (the 3 that are on the opposite of the front covers}
      (*else if (VS > 7) and (Abs(Pos) > floor(VS/2) - 1.5) then
      begin
        LoadCover(B);
        // Transform Pos to range [-1..-3/4, +3/4..+1]
        { the 3 covers at the back will show up in the gap between the
          front cover and its neighbors
          one cover will be hiddenbehind the front cover,
          but this will not be a lack of performance ;) }
        if Pos < 0 then
          Pos := (Pos - 2 + ceil(VS/2))/8 - 0.75
        else
          Pos := (Pos + 2 - floor(VS/2))/8 + 0.75;

        // angle in radians [-2Pi..-Pi, +Pi..+2Pi]
        Angle := 2*Pi * Pos;

        Button[B].H := 0.6*(Theme.Song.Cover.H-Abs(Theme.Song.Cover.H * cos(Angle/2)*0.8));
        Button[B].W := 0.6*(Theme.Song.Cover.W-Abs(Theme.Song.Cover.W * cos(Angle/2)*0.8));

        //Padding := (Button[B].H - Theme.Song.Cover.H)/2;

        Button[B].X :=  Theme.Song.Cover.X+Theme.Song.Cover.W/2-Button[b].W/2+Theme.Song.Cover.W/320*((Theme.Song.Cover.W)*sin(Angle/2)*1.52);
        Button[B].Y := Theme.Song.Cover.Y  - (Button[B].H - Theme.Song.Cover.H)*0.75;
        Button[B].Z := (0.4 - Abs(Pos/4)) -0.00001; //z < 0.49999 is behind the cover 1 is in front of the covers

        Button[B].Texture.Alpha := 1;

        //Button[B].Reflectionspacing := 15 * Button[B].H/Theme.Song.Cover.H;
        Button[B].DeSelectReflectionspacing := 15 * Button[B].H/Theme.Song.Cover.H;
      end*)
      { all other covers are not visible }
      else
      begin
        Button[B].Visible := false;
        UnLoadCover(B);
      end;
    end;
  end;
end;

procedure TScreenSong.SetRouletteScrollRefresh;
var
  B:      integer;
  Angle:  real;
  Z, Z2:  real;
  VS:     integer;
begin
  VS := CatSongs.VisibleSongs();

  for B := 0 to High(Button) do
  begin
    Button[B].Visible := CatSongs.Song[B].Visible;
    if Button[B].Visible then
    begin
      // angle between the cover and selected song-cover in radians
      Angle := 2*Pi * (CatSongs.VisibleIndex(B) - SongCurrent) /  VS;

      // calc z-position from angle
      Z := (1 + cos(Angle)) / 2;  // scaled to range [0..1]
      Z2 := (1 + 2*Z) / 3;        // scaled to range [1/3..1]

      // adjust cover's width and height according its z-position
      // Note: Theme.Song.Cover.W is not used as width and height are equal
      //   and Theme.Song.Cover.W is used as circle radius in Scroll5.
      Button[B].W := Theme.Song.Cover.W * Z2;
      Button[B].H := Theme.Song.Cover.H * Z2;//Button[B].W;

      // set cover position
      Button[B].X := Theme.Song.Cover.X +
                     (0.185 * Theme.Song.Cover.W * VS * sin(Angle)) * Z2 -
                     ((Button[B].W - Theme.Song.Cover.W)/2);
      Button[B].Y := Theme.Song.Cover.Y  +
                     (Theme.Song.Cover.H - Abs(Button[B].H)) * 0.7;
      Button[B].Z := Z / 2 + 0.3;
    end;
  end;
end;

(**
 * Chessboard
 *)
procedure TScreenSong.SetChessboardScroll;
var
  B:      integer;
  GridY, GridX, FactorH, FactorW: real;
  CoverH, CoverW, ZoomH, ZoomW, CurrentTick: integer;
  Padding:     integer;
  MaxRow, MaxCol, Line, LastLine, Index, Count: integer;
  CorrectX: real;
  First: boolean;
begin
  Padding := Theme.Song.Cover.Padding;
  GridX := Theme.Song.Cover.X;
  GridY := Theme.Song.Cover.Y;

  CoverH := Theme.Song.Cover.H;
  CoverW := Theme.Song.Cover.W;

  ZoomH := Theme.Song.Cover.ZoomThumbH;
  ZoomW := Theme.Song.Cover.ZoomThumbW;

  FactorH := Theme.Song.Cover.ZoomThumbH;
  FactorW := Theme.Song.Cover.ZoomThumbW;

  MaxRow := Theme.Song.Cover.Rows + ChessboardMinLine;
  MaxCol := Theme.Song.Cover.Cols;

  Index := 0;
  LastLine := 0;
  Count := 0;
  First := true;
  CorrectX := 0;

  // new song select by mouse
  if (LastSelectMouse <> 0) and (SDL_GetTicks > LastSelectMouse + MAX_TIME_MOUSE_SELECT) then
  begin
    LastSelectMouse := 0;
    OnSongSelect;
  end;

  // Update positions of all buttons
  for B := 0 to High(Button) do
  begin
    Button[B].Visible := CatSongs.Song[B].Visible; // adjust visibility

    if (Button[B].Visible) then
    begin
      LastVisibleSongIndex := B;

      if (First) then
      begin
        FirstVisibleSongIndex := B;
        First := false;
      end;
    end;

    Line := Count div MaxCol;

    if (Button[B].Visible) and (Line < MaxRow) then // Only change pos for visible buttons
    begin

      if (Line >= ChessboardMinLine) then
      begin
        LoadCover(B);
        if (Index = Interaction) then
        begin
          if (LastSelectTime <> 0) then
          begin
            CurrentTick := SDL_GetTicks;
            FactorH := CoverH + (1/((ZoomH - CoverH)/(CurrentTick - LastSelectTime)*0.6));
            FactorW := CoverW + (1/((ZoomW - CoverW)/(CurrentTick - LastSelectTime)*0.6));
          end
          else
          begin
            FactorH := ZoomH;
            FactorW := ZoomW;
          end;

          if (FactorH > ZoomH) then
            FactorH := ZoomH;

          if (FactorW > ZoomW) then
            FactorW := ZoomW;

          if (FactorW = ZoomW) and (FactorH = ZoomH) then
            LastSelectTime := 0;

          Button[B].H := FactorH;
          Button[B].W := FactorW;
          Button[B].Z := 1;
        end
        else
        begin
          Button[B].H := CoverH;
          Button[B].W := CoverW;
          Button[B].Z := 0.9;
        end;

        Button[B].Reflection := false;

        if (Count = 0) or (Line <> LastLine) then
        begin
          Button[B].X := GridX;
        end
        else
        begin
          Button[B].X := CorrectX + CoverW + Padding;
        end;

        CorrectX := Button[B].X;

        if (Index = Interaction) then
          Button[B].X := Button[B].X - (FactorW - CoverW)/2;

        if (Line = ChessboardMinLine)then
        begin
          Button[B].Y := GridY;

          if (Index = Interaction) then
            Button[B].Y := Button[B].Y - (FactorH - CoverH)/2;
        end
        else
        begin
          Button[B].Y := GridY + (CoverH + Padding) * (Line - ChessboardMinLine);

          if (Index = Interaction) then
            Button[B].Y := Button[B].Y - (FactorH - CoverH)/2;
        end;

        LastLine := Line;
      end
      else
      begin
        Button[B].Visible := false;
        Button[B].Z := 0;
        UnLoadCover(B);
      end;

      Count := Count + 1;
    end
    else
    begin
      Button[B].Visible := false;
      Button[B].Z := 0;
      UnLoadCover(B);
    end;

    Index := Index + 1;
  end;

end;

procedure TScreenSong.ClearSharedSelectedCover;
begin
  if SelectedCoverButton < 0 then Exit;
  Statics[StaticActual].Texture.Free;
  Statics[StaticActual].Texture := Renderer.CreateEmptyTexture(PATH_NONE);
  SelectedCoverButton := -1;
end;

procedure TScreenSong.UpdateSelectedCover;
var
  Cover: TTexture;
begin
  Statics[StaticActual].Visible := true;
  Statics[StaticActual].Texture.Free;
  SelectedCoverButton := -1;
  LoadCover(Interaction);
  Cover := Button[Interaction].Texture.Clone();
  if not Cover.IsEmpty then SelectedCoverButton := Interaction;
  Statics[StaticActual].Texture := Cover;

  Cover.ColR := 1;
  Cover.ColG := 1;
  Cover.ColB := 1;
  Cover.Int := 1;
  Cover.CornerRadius := Theme.Song.Cover.CornerRadius;
  Cover.ScaleMode := Theme.Song.Cover.ScaleMode;
  Cover.Alpha := 1;
  Cover.X := Theme.Song.Cover.SelectX;
  Cover.Y := Theme.Song.Cover.SelectY;
  Cover.W := Theme.Song.Cover.SelectW;
  Cover.H := Theme.Song.Cover.SelectH;
  Cover.Z := 1;

  Statics[StaticActual].Reflection := Theme.Song.Cover.SelectReflection;
  Statics[StaticActual].Reflectionspacing := Theme.Song.Cover.SelectReflectionSpacing;
end;

procedure TScreenSong.SetChessboardScrollRefresh;
begin
  if (Interaction < 0) or (Interaction > High(Button)) then Exit;
  UpdateSelectedCover;
end;

(**
 * List
 *)
procedure TScreenSong.SetListScroll;
var
  B, Line:  integer;
begin
  Line := 0;

  // line
  for B := 0 to High(Button) do
  begin
    Button[B].Visible := CatSongs.Song[B].Visible;

    if (Button[B].Visible) then
    begin
      if (Line >= ListMinLine) then
      begin

        if (Line - ListMinLine < Theme.Song.ListCover.Rows) then
        begin
          LoadCover(B);
          Button[B].Z := 1;

          // TODO: these should be using Theme.Song.ListCover instead of Theme.Song.Cover
          //  but then the cover also gets stretched to the entire list background element...
          //  this only affects selecting by hover
          Button[B].X := Theme.Song.Cover.X;
          Button[B].Y := Theme.Song.Cover.Y + (Line - ListMinLine) * (Theme.Song.Cover.H + Theme.Song.Cover.Padding);
          Button[B].W := Theme.Song.Cover.W;
          Button[B].H := Theme.Song.Cover.H;
          if Theme.Song.HasListRowCover then
          begin
            Button[B].X := Theme.Song.ListRowCover.X;
            Button[B].Y := Theme.Song.ListRowCover.Y + (Line - ListMinLine) *
              (Theme.Song.ListCover.H + Theme.Song.ListCover.Padding);
            Button[B].W := Theme.Song.ListRowCover.W;
            Button[B].H := Theme.Song.ListRowCover.H;
            Button[B].Texture.ScaleMode := Theme.Song.ListRowCover.ScaleMode;
            Button[B].Texture.CornerRadius := Theme.Song.ListRowCover.CornerRadius;
          end;


          Line := Line + 1;
        end
        else
        begin
          Button[B].Visible := false;
          UnloadCover(B);
        end;
      end
      else
      begin
        Line := Line + 1;
        Button[B].Visible := false;
        UnloadCover(B);
      end;
    end;
  end;

end;

procedure TScreenSong.UpdateListSelectedText;
var I: integer;
begin
  for I := 0 to High(ListSelectedText) do
    if ListSelectedText[I] >= 0 then
    begin
      Text[ListSelectedText[I]].Visible := (CatSongs.VisibleSongs > 0) and
        (Interaction >= 0) and (Interaction < Length(CatSongs.Song)) and
        CatSongs.Song[Interaction].Visible;
      if not Text[ListSelectedText[I]].Visible then
      begin
        Text[ListSelectedText[I]].Text := '';
        Continue;
      end;
      case I of
        0: Text[ListSelectedText[I]].Text := CatSongs.Song[Interaction].Title;
        1: Text[ListSelectedText[I]].Text := CatSongs.Song[Interaction].Artist;
        2: if CatSongs.Song[Interaction].Year <> 0 then
             Text[ListSelectedText[I]].Text := IntToStr(CatSongs.Song[Interaction].Year)
           else Text[ListSelectedText[I]].Text := '';
      end;
    end;

end;

procedure TScreenSong.SetListScrollRefresh;
var
  B, Count, I:  integer;
  SongID: array of integer;
  Alpha: real;
begin
  UpdateListSelectedText;
  if (Interaction < 0) or (Interaction > High(Button)) then Exit;

  UpdateSelectedCover;

  for I := 0 to High(StaticsList) do
  begin
    Text[ListTextArtist[I]].Text := '';
    Text[ListTextTitle[I]].Text  := '';
    Text[ListTextYear[I]].Text   := '';
    Statics[ListVideoIcon[I]].Visible  := false;
    Statics[ListDuetIcon[I]].Visible := false;

    //reset
    StaticsList[I].Texture.Free;
    StaticsList[I].Texture := StaticsList[I].TextureDeSelect.Clone();
    StaticsList[I].Texture.W := Theme.Song.ListCover.W;
    StaticsList[I].Texture.H := Theme.Song.ListCover.H;
    StaticsList[I].Texture.X := Theme.Song.ListCover.X;
  end;

  Count := 0;
  B := 0;
  SetLength(SongID, 0);

  while ((Count <= High(StaticsList) + ListMinLine) and (B <= High(CatSongs.Song))) do
  begin
    if (CatSongs.Song[B].Visible) then
    begin
      if Count >= ListMinLine then
      begin
        SetLength(SongID, Length(SongID) + 1);

        SongID[High(SongID)] := B;
      end;
      Count := Count + 1;
    end;

    B := B + 1;
  end;

  for I := 0 to High(SongID) do
  begin
    if (SongID[I] = Interaction) then
    begin
      Alpha := 1;
      StaticsList[I].Texture.Free;
      StaticsList[I].Texture := StaticsList[I].TextureSelect.Clone();
    end
    else
      Alpha := 0.7;

    // Set visibility of video icon
    Statics[ListVideoIcon[I]].Texture.Alpha := Alpha;
    Statics[ListVideoIcon[I]].Visible := CatSongs.Song[SongID[I]].Video.IsSet;

    //Set Visibility of Duet Icon
    Statics[ListDuetIcon[I]].Texture.Alpha := Alpha;
    Statics[ListDuetIcon[I]].Visible := CatSongs.Song[SongID[I]].isDuet;

    // Set texts
    Text[ListTextArtist[I]].Alpha := Alpha;
    Text[ListTextArtist[I]].Text := CatSongs.Song[SongID[I]].Artist;

    Text[ListTextTitle[I]].Alpha := Alpha;
    Text[ListTextTitle[I]].Text  :=  CatSongs.Song[SongID[I]].Title;

    Text[ListTextYear[I]].Alpha := Alpha;

    if ((Ini.Tabs = 0) or (TSortingType(Ini.Sorting) <> sYear))
      and (CatSongs.Song[SongID[I]].Year <> 0) then
        Text[ListTextYear[I]].Text  :=  '(' + InttoStr(CatSongs.Song[SongID[I]].Year) + ')'
    else
      Text[ListTextYear[I]].Text  :=  '';

  end;

end;

procedure TScreenSong.OnShow;
var
  I: integer;
  KeepPreview: boolean;
  TransitionCandidate: TSong;
begin
  inherited;
  SyncDuetSingerTheme;
  SetTextInput(ModernKeyboard);
  LayoutSearchHeader;
  AltJumpPrefix := '';
  AltJumpLastTick := 0;

  MarkedPlaylistSong := -1;
  KeepPreviewMusicOnHide := false;

  CloseMessage();

  if (TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) then
  begin
    Statics[StaticActual].Texture.X := Theme.Song.Cover.SelectX;
    Statics[StaticActual].Texture.Y := Theme.Song.Cover.SelectY;
    Statics[StaticActual].Texture.W := Theme.Song.Cover.SelectW;
    Statics[StaticActual].Texture.H := Theme.Song.Cover.SelectH;
    Statics[StaticActual].Texture.Z := 1;

    Statics[StaticActual].Reflection := Theme.Song.Cover.SelectReflection;
    Statics[StaticActual].Reflectionspacing := Theme.Song.Cover.SelectReflectionSpacing;

    Statics[StaticActual].Visible := true;
  end
  else
  begin
    Statics[StaticActual].Visible := false;
  end;

  if (TSongMenuMode(Ini.SongMenu) <> smList) then
  begin
    for I := 0 to High(StaticsList) do
    begin
      StaticsList[StaticList[I]].Visible := false;

      Text[ListTextArtist[I]].Visible := false;
      Text[ListTextTitle[I]].Visible  := false;
      Text[ListTextYear[I]].Visible   := false;
      Statics[ListVideoIcon[I]].Visible  := false;
      Statics[ListDuetIcon[I]].Visible := false;
    end;

    Text[TextArtist].Visible := true;
    Text[TextTitle].Visible  := true;
    Text[TextYear].Visible   := true;
    Statics[VideoIcon].Visible  := true;
    Statics[DuetIcon].Visible := true;
  end
  else
  begin
    for I := 0 to High(StaticsList) do
    begin
      StaticsList[StaticList[I]].Visible := true;

      Text[ListTextArtist[I]].Visible := true;
      Text[ListTextTitle[I]].Visible  := true;
      Text[ListTextYear[I]].Visible   := true;
      Statics[ListVideoIcon[I]].Visible  := false;
      Statics[ListDuetIcon[I]].Visible := false;
    end;

    Text[TextArtist].Visible := false;
    Text[TextTitle].Visible  := false;
    Text[TextYear].Visible   := false;
    Statics[VideoIcon].Visible  := false;
    Statics[DuetIcon].Visible := false;
  end;

  {**
   * Pause background music
   *}
  TransitionCandidate := nil;
  if (Interaction >= 0) and (Interaction < Length(CatSongs.Song)) then
    TransitionCandidate := CatSongs.Song[Interaction];
  if SuppressTransitionPreview(TransitionCandidate) and (TransitionAction = 3) then
    SoundLib.StartBgMusic
  else
    SoundLib.PauseBgMusic;

  if KeepPreviewPositionOnShow then
    StartFinishedSong(TransitionCandidate, PreviewEnd);
  KeepPreview := KeepPreviewPositionOnShow and
    (AudioPlayback.Length > 0) and not AudioPlayback.Finished;
  if (SongIndex <> Interaction) and not KeepPreview and not RefreshingPlayingPreview then
    AudioPlayback.Stop;
  if KeepPreview or SuppressTransitionPreview(TransitionCandidate) then
    PreviewOpened := Interaction
  else
    PreviewOpened := -1;
  KeepPreviewPositionOnShow := false;
  CoverFull := false;
  PreviewInteraction := -1;
  LastPreviewStartTime := 0;
  PreviewSettledTime := 0;

  // reset video playback engine
  fCurrentVideo := nil;
  PreviewEndReloaded := false;
  LastPlaylistReloadTime := SDL_GetTicks;
  // Keep a playing audio stream, but let the preview scheduler start video
  // after the screen transition. Ended audio uses the fresh-preview path.

  // reset Medley-Playlist
  SetLength(PlaylistMedley.Song, 0);
  MakeMedley := false;

  if Mode = smMedley then
    Mode := smNormal;

  Ini.ReloadNames;
  RemoteBridgeIPC.RefreshRemoteInputs(true);
  PlayersPlay := ScreenName.ActivePlayerCount;
  SetLength(Player, PlayersPlay);
  for I := 0 to PlayersPlay - 1 do
  begin
    if PlayerInputSource(I) = pisNone then
      Player[I].Name := Language.Translate('SING_OPTIONS_RECORD_NOONE')
    else
      Player[I].Name := Ini.Name[I];
    Player[I].Level := Ini.PlayerLevel[I];
  end;

  // The player-selection screen normally initializes Player. When players are
  // selected after the song, however, the song screen is shown first.
  ScreenName.LoadPlayersFromIni(false);

  FilterDuetsInPartyMode;

  //Cat Mod etc
  if (Ini.TabsAtStartup = 1) and (CatSongs.CatNumShow = -1) then
  begin
    CatSongs.ShowCategoryList;

    FixSelected;

    //Show Cat in Top Left Mod
    HideCatTL;
  end;

  case Mode of
    smNormal:
      begin
        if ModernKeyboard then ID := 'ID_083' else ID := 'ID_012';
        if not Help.SetHelpID(ID) then
          Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenSong, smNormal');
      end;
    smPartyClassic:
      begin
        ID := 'ID_013';
        if not Help.SetHelpID(ID) then
          Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenSong, smPartyClassic');
      end;
    smPartyFree:
      begin
        if ModernKeyboard then ID := 'ID_084' else ID := 'ID_014';
        if not Help.SetHelpID(ID) then
          Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenSong, smPartyFree');
      end;
    smPartyTournament:
      begin
        if ModernKeyboard then ID := 'ID_085' else ID := 'ID_015';
        if not Help.SetHelpID(ID) then
          Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenSong, smPartyTournament');
      end;
  end;

  if (Mode = smPartyClassic) then
  begin
    if (Ini.PartyPopup = 1) then
    begin
      ScreenSongMenu.MenuShow(SM_Party_Main);
    end;
  end;

  isScrolling := false;
  SetJoker;
  SetStatics;

  if (TSongMenuMode(Ini.SongMenu) = smList) then
  begin
    SetScroll;
    SetScrollRefresh;
  end;

  RemoteBridgeIPC.SendGameState('song_select', 0, 0);
  SendRemoteSongSelectState(true);
end;

procedure TScreenSong.OnShowFinish;
var
  PlaylistItem, TargetSongID, NextSongID: Integer;
  PlaylistReloaded, PlaylistReapplied: Boolean;
begin
  SetTextInput(ModernKeyboard);
  SyncDuetSingerTheme;

  isScrolling := true;
  CoverTime := 10;
  PlaylistReapplied := false;

  if (PlaylistMan.Mode = smPlaylist) and (PlaylistMan.CurPlayList <> -1) then
  begin
    PlaylistReloaded := PlaylistMan.ReloadPlayList(PlaylistMan.CurPlayList);

    if SongReturnPending then // restore playlist selection after singing
    begin
      TargetSongID := CatSongs.Selected;

      if Assigned(ScreenSing) and ScreenSing.SungToEnd then
      begin
        if PlaylistMan.Playlists[PlaylistMan.CurPlayList].FixedOrder then // continues with the next playlist item
        begin
          PlaylistItem := PlaylistMan.GetIndexbySongID(CatSongs.Selected);
          if (PlaylistItem <> -1) and
             (Length(PlaylistMan.Playlists[PlaylistMan.CurPlayList].Items) > 0) then
            TargetSongID := PlaylistMan.Playlists[PlaylistMan.CurPlayList]
              .Items[(PlaylistItem + 1) mod Length(PlaylistMan.Playlists[PlaylistMan.CurPlayList].Items)].SongID;
        end
        else
          TargetSongID := -1; // let SetPlayList select a random song
      end;

      PlaylistMan.SetPlayList(PlaylistMan.CurPlayList, TargetSongID);
      PlaylistReapplied := true;
    end
    else if PlaylistReloaded then
    begin
      NextSongID := SongIndex;
      if (NextSongID = -1) then
        NextSongID := CatSongs.Selected;
      if (NextSongID = -1) then
        NextSongID := Interaction;

      PlaylistMan.SetPlayList(PlaylistMan.CurPlayList, NextSongID);
      PlaylistReapplied := true;
    end;
  end;
  LastPlaylistReloadTime := SDL_GetTicks;

  SongReturnPending := false;

  FilterDuetsInPartyMode; // in party mode

  if (Mode = smPartyClassic) then
    SelectRandomSong;

  FixSelected;
  SetScroll;
  SetScrollRefresh;
end;

procedure TScreenSong.OnHide;
begin
  if Assigned(AudioPreviewLoad) then AudioPreviewLoad.Cancel;
  StopTextInput;
  inherited;
  if not KeepPreviewMusicOnHide then
  begin
    // turn music volume to 100%
    AudioPlayback.SetVolume(1.0);

    // stop preview
    StopMusicPreview();
    StopVideoPreview();
    RemoteBridgeIPC.SendJsonMessage(
      '{"type":"audio.stop","protocol":1,"reason":"song_select_left"}'
    );
  end
  else
  begin
    // keep music preview running (e.g., player select), but stop video preview
    StopVideoPreview();
    KeepPreviewMusicOnHide := false;
  end;
  CoverFull := false;
end;

destructor TScreenSong.Destroy;
begin
  if Assigned(AudioPreviewLoad) then AudioPreviewLoad.Cancel;
  if Assigned(VideoPreviewLoad) then VideoPreviewLoad.Cancel;
  AudioPreviewLoad.Free;
  VideoPreviewLoad.Free;
  ModernFooter.Free;
  inherited;
end;

function TScreenSong.ModernKeyboard: boolean;
begin
  Result := (Ini.SongKeyboard = 0) and FreeListMode;
end;

procedure TScreenSong.LayoutSearchHeader;
var
  Header: TThemeText;
  FontBounds: TBoundsDbl;
begin
  if Length(TextNonParty) = 0 then Exit;
  Header := Theme.Song.TextNonParty[0];
  if (Header.X >= Theme.Song.SearchPanel.X) or
     (Header.Y >= Theme.Song.SearchPanel.Y + Theme.Song.SearchPanel.H) then Exit;
  with Text[TextNonParty[0]] do
  begin
    Y := Header.Y;
    W := Header.W; H := Header.H; Size := Header.Size;
    if ModernKeyboard then
    begin
      W := Max(1, Theme.Song.SearchPanel.X - Header.X - 20);
      H := Theme.Song.SearchPanel.H;
    end;
    Text := Header.Text;
    if ModernKeyboard then
    begin
      SetFontFamily(ResolveThemeFont(FontFile, Font));
      SetFontStyle(Style);
      SetFontSize(Size);
      FontBounds := Fonts[CurrentFont.FontFamily][CurrentFont.FontStyle].Font.BBox(UTF8String('M'), false);
      Y := Theme.Song.SearchPanel.Y + H / 2 -
        Fonts[CurrentFont.FontFamily][CurrentFont.FontStyle].Font.Ascender +
        (FontBounds.Top + FontBounds.Bottom) / 2;
      ResetFont;
    end;
  end;
end;

procedure TScreenSong.OnWindowResized;
begin
  inherited;
  LayoutSearchHeader;
end;

procedure TScreenSong.DrawSongCoverTile(const Song: TSong; const Cover: TTexture);
var
  TileX, TileY, TileW, TileH: single;
  Accent: TRGB;
  Quads: TQuadList;
  Padding, AvailableWidth, Size, Brightness, TextShade, Peak: real;

  procedure DrawLabel(const Value: UTF8String; Style: integer; CenterY, FontSize, Shade: real);
  var
    LabelText: UTF8String;
    Bounds: TBoundsDbl;
    First, Last, Middle: integer;
  begin
    if Value = '' then Exit;
    SetFontStyle(Style);
    ResetFont;
    SetFontSize(FontSize);
    LabelText := StringReplace(StringReplace(Value, #13, ' ', [rfReplaceAll]), #10, ' ', [rfReplaceAll]);
    if TextWidth(LabelText) > AvailableWidth then
    begin
      if TextWidth('...') > AvailableWidth then Exit;
      First := 0;
      Last := LengthUTF8(LabelText);
      while First < Last do
      begin
        Middle := (First + Last + 1) div 2;
        if TextWidth(UTF8Copy(LabelText, 1, Middle) + '...') <= AvailableWidth then
          First := Middle
        else
          Last := Middle - 1;
      end;
      LabelText := UTF8Copy(LabelText, 1, First) + '...';
    end;
    Bounds := Fonts[CurrentFont.FontFamily][CurrentFont.FontStyle].Font.BBox(UTF8String('M'), false);
    SetFontPos(TileX + Padding, CenterY -
      Fonts[CurrentFont.FontFamily][CurrentFont.FontStyle].Font.Ascender +
      (Bounds.Top + Bounds.Bottom) / 2);
    SetFontZ(Min(Cover.Z, 0.998));
    SetFontColor(Shade, Shade, Shade, Cover.Alpha);
    PrintText(LabelText);
    ResetFont;
  end;

begin
  if Cover.Alpha <= 0 then Exit;
  TileX := Cover.X;
  TileY := Cover.Y;
  TileW := Cover.W;
  TileH := Cover.H;
  ResolveLayoutRect(TileX, TileY, TileW, TileH, Cover.ScaleMode);
  if (TileW <= 0) or (TileH <= 0) then Exit;

  with Theme.Main.Buttons[0] do
  begin
    Accent.R := ColR;
    Accent.G := ColG;
    Accent.B := ColB;
    if SameText(Color, 'ColorLight') then
    begin
      // Match the stronger color of the colorized button texture.
      Peak := Max(Accent.R, Max(Accent.G, Accent.B));
      Accent.R := Max(0, Peak - (Peak - Accent.R) * 1.6);
      Accent.G := Max(0, Peak - (Peak - Accent.G) * 1.6);
      Accent.B := Max(0, Peak - (Peak - Accent.B) * 1.6);
    end;
  end;
  // Some themes put the button color in the texture instead of the tint.
  if Max(Accent.R, Max(Accent.G, Accent.B)) -
     Min(Accent.R, Min(Accent.G, Accent.B)) < 0.05 then
    Accent := GetSystemColor(Skin.Color);
  // The chart clock stores four timing units per displayed BPM.
  Brightness := 0.76;
  if Song.BPM > 0 then
    Brightness := 0.86 - 0.16 * EnsureRange((Song.BPM / 4 - 70) / 110, 0.0, 1.0);
  if 0.78 * (0.213 * Accent.R + 0.715 * Accent.G + 0.072 * Accent.B) > 0.45 then
    TextShade := 0.06
  else
    TextShade := 1;
  SetLength(Quads, 1);
  with Quads[0] do
  begin
    X := TileX;
    Y := TileY;
    W := TileW;
    H := TileH;
    Z := Min(Cover.Z, 0.998) - 0.001;
    Gradient := gdVertical;
    ColR := (Brightness + 0.035) * Accent.R;
    ColG := (Brightness + 0.035) * Accent.G;
    ColB := (Brightness + 0.035) * Accent.B;
    Alpha := Cover.Alpha;
    ColR2 := (Brightness - 0.035) * Accent.R;
    ColG2 := (Brightness - 0.035) * Accent.G;
    ColB2 := (Brightness - 0.035) * Accent.B;
    Alpha2 := Cover.Alpha;
  end;
  Renderer.DrawQuads(Quads);

  Padding := Min(TileW, TileH) * 0.10;
  AvailableWidth := TileW - 2 * Padding;
  Size := Min(22, Min(TileW * 0.16, TileH * 0.25));
  if Size < 5 then Exit;
  if Song.Title = '' then
    DrawLabel(Song.Artist, ftBold, TileY + TileH * 0.5, Size, TextShade)
  else if Song.Artist = '' then
    DrawLabel(Song.Title, ftBold, TileY + TileH * 0.5, Size, TextShade)
  else
  begin
    DrawLabel(Song.Title, ftBold, TileY + TileH * 0.40, Size, TextShade);
    DrawLabel(Song.Artist, ftRegular, TileY + TileH * 0.65, Size * 0.78, TextShade);
  end;
end;

procedure TScreenSong.DrawSearchField;
var
  Query, Shown: UTF8String;
  X, Y, W, H, TX, TY, TW, TH, FontSize: real;
  Panel: TThemeStatic; Bounds: TBoundsDbl;
  LowChar, HighChar, MidChar, Count: integer;
  function Abbreviated(Chars: integer): UTF8String;
  begin
    Result := '...' + UTF8Copy(Query, Count - Chars + 1, Chars);
  end;
begin
  if not ModernKeyboard or CoverFull or ScreenSongJumpto.Visible or ScreenSongMenu.Visible then Exit;
  Panel := Theme.Song.SearchPanel;
  X := Panel.X; Y := Panel.Y; W := Panel.W; H := Panel.H;
  ResolveLayoutRect(X, Y, W, H, Panel.ScaleMode);
  Renderer.DrawQuad(X, Y, Panel.Z, W, H, Panel.ColR, Panel.ColG, Panel.ColB, Panel.Alpha);
  Renderer.DrawLine(X, Y+H, X+W, Y+H, Panel.Z+0.001, 1, 1, 1, 1, 0.5);
  Query := ScreenSongJumpto.TypingQuery;
  if Query <> '' then Query := Language.Translate('SONG_TYPING_SEARCH') + ': ' + Query
  else if CatSongs.CatNumShow = -2 then Query := ScreenSongJumpto.SearchSummary;
  if Query = '' then Query := Language.Translate('SONG_TYPING_SEARCH_HINT');
  Query := StringReplace(StringReplace(Query, #13, ' ', [rfReplaceAll]), #10, ' ', [rfReplaceAll]);
  TX := Theme.Song.SearchText.X; TY := Theme.Song.SearchText.Y;
  TW := Theme.Song.SearchText.W; TH := Theme.Song.SearchText.H;
  ResolveLayoutRect(TX, TY, TW, TH, Theme.Song.SearchText.ScaleMode);
  TW := Max(0, Min(TW, X+W-TX-4));
  if (TW <= 0) or (TH <= 0) then Exit;
  SetFontFamily(Theme.Song.SearchText.Font);
  SetFontStyle(Theme.Song.SearchText.Style);
  FontSize := Min(Theme.Song.SearchText.Size, TH);
  SetFontSize(FontSize);
  Shown := Query;
  if TextWidth(Shown) > TW then
  begin
    Count := LengthUTF8(Query); LowChar := 0; HighChar := Count;
    while LowChar < HighChar do
    begin
      MidChar := (LowChar + HighChar + 1) div 2;
      if TextWidth(Abbreviated(MidChar)) <= TW then LowChar := MidChar
      else HighChar := MidChar - 1;
    end;
    Shown := Abbreviated(LowChar);
    if TextWidth(Shown) > TW then Shown := '';
  end;
  Bounds := Fonts[CurrentFont.FontFamily][CurrentFont.FontStyle].Font.BBox(UTF8String('M'), false);
  // Draw a single literal line; the general menu text renderer treats \n as
  // a line break, which is inappropriate for Windows paths and filter queries.
  SetFontPos(TX, TY + TH / 2 - Fonts[CurrentFont.FontFamily][CurrentFont.FontStyle].Font.Ascender +
    (Bounds.Top + Bounds.Bottom) / 2);
  SetFontZ(Theme.Song.SearchText.Z);
  SetFontColor(Theme.Song.SearchText.ColR, Theme.Song.SearchText.ColG, Theme.Song.SearchText.ColB, 1);
  SetFontItalic(false); SetFontReflection(false, 0);
  PrintText(Shown);
  ResetFont;
end;

procedure TScreenSong.DrawExtensions;
begin
  DrawSearchField;
  //Draw Song Menu
  if (ScreenSongMenu.Visible) then
  begin
    ScreenSongMenu.Draw;
  end
  else if (ScreenSongJumpto.Visible) then
  begin
    ScreenSongJumpto.Draw;
  end;
end;

function TScreenSong.ReloadCurrentPlaylist(ForceCheck: boolean): boolean;
var
  CurrentSongRef: TSong;
  PreviewSongRef: TSong;
  NewInteraction: integer;
  NewPreviewOpened: integer;
  NowTicks: cardinal;

  function FindSongRefIndex(SongRef: TSong): integer;
  var
    I: integer;
  begin
    Result := -1;
    if not Assigned(SongRef) or (Length(CatSongs.Song) = 0) then
      Exit;

    for I := Low(CatSongs.Song) to High(CatSongs.Song) do
    begin
      if CatSongs.Song[I] = SongRef then
      begin
        Result := I;
        Exit;
      end;
    end;
  end;

begin
  Result := false;

  if not Assigned(PlayListMan) then
    Exit;

  if (PlayListMan.Mode <> smPlaylist) or (PlayListMan.CurPlayList < 0) or
     (PlayListMan.CurPlayList > High(PlayListMan.Playlists)) or
     (CatSongs.CatNumShow <> -3) then
    Exit;

  NowTicks := SDL_GetTicks;
  if not ForceCheck then
  begin
    if isScrolling or
       ((LastPlaylistReloadTime <> 0) and
        (NowTicks - LastPlaylistReloadTime < PLAYLIST_RELOAD_INTERVAL_MS)) then
      Exit;
  end;
  LastPlaylistReloadTime := NowTicks;

  CurrentSongRef := nil;
  PreviewSongRef := nil;
  if (Length(CatSongs.Song) > 0) then
  begin
    if (Interaction >= Low(CatSongs.Song)) and (Interaction <= High(CatSongs.Song)) then
      CurrentSongRef := CatSongs.Song[Interaction];

    if (PreviewOpened >= Low(CatSongs.Song)) and (PreviewOpened <= High(CatSongs.Song)) then
      PreviewSongRef := CatSongs.Song[PreviewOpened];
  end;

  if not PlayListMan.ReloadPlayList(Cardinal(PlayListMan.CurPlayList)) then
    Exit;

  if not PlayListMan.ApplyPlayList(PlayListMan.CurPlayList) then
    Exit;

  ResetRandomSongState;
  NewPreviewOpened := FindSongRefIndex(PreviewSongRef);
  if (NewPreviewOpened >= 0) and CatSongs.Song[NewPreviewOpened].Visible then
    PreviewOpened := NewPreviewOpened
  else if (PreviewOpened <> -1) then
  begin
    StopMusicPreview();
    StopVideoPreview();
    PreviewOpened := -1;
    PreviewEndReloaded := false;
  end;

  NewInteraction := FindSongRefIndex(CurrentSongRef);
  if (NewInteraction >= 0) and CatSongs.Song[NewInteraction].Visible then
  begin
    Interaction := NewInteraction;
    FixSelected;
    SetScrollRefresh;
    Result := true;
    Exit;
  end;

  StopMusicPreview();
  StopVideoPreview();
  PreviewOpened := -1;
  PreviewEndReloaded := false;

  if CatSongs.VisibleSongs > 0 then
  begin
    NewInteraction := CatSongs.FindNextVisible(Interaction);
    if NewInteraction = -1 then
      NewInteraction := CatSongs.FindPreviousVisible(Interaction);

    if NewInteraction <> -1 then
      Interaction := NewInteraction;

    FixSelected;
    SetScrollRefresh;
    PreviewInteraction := -1;
    SchedulePreview(true);
  end;

  Result := true;
end;

function TScreenSong.FinishedMusic: boolean;
begin

  Result := AudioPlayback.Finished;

end;

function TScreenSong.Draw: boolean;
var
  dx:         real;
  dt:         real;
  VideoAlpha: real;
  VideoReady, WasReady: boolean;
  FooterY: real;
  I, J, InsertAt: integer;
  RouletteCovers: array of integer;

  procedure DrawCover(Index: integer);
  begin
    Button[Index].SetSelect(Index = Interaction);
    Button[Index].Draw;
    if Button[Index].Visible and Button[Index].Texture.IsEmpty and
       ((TSongMenuMode(Ini.SongMenu) <> smList) or Theme.Song.HasListRowCover) then
      DrawSongCoverTile(CatSongs.Song[Index], Button[Index].Texture);
  end;

  function ReplacedFooterText(Index: integer): boolean;
  var
    LegendText: cardinal;
  begin
    if (Text[Index].Y < FooterY) or (Text[Index].Y >= RenderH) then Exit(false);
    for LegendText in TextNonParty do
      if LegendText = cardinal(Index) then Exit(true);
    for LegendText in TextParty do
      if LegendText = cardinal(Index) then Exit(true);
    Result := false;
  end;

  procedure SetMarkedCardTexture(StaticIndex: integer; const ThemeStatic: TThemeStatic);
  var
    NewTexture: TTexture;
    X, Y, W, H, Z, Alpha: real;
    Marked: boolean;
  begin
    if (StaticIndex < 0) or
       (StaticIndex > High(Statics)) or
       (not SameText(ThemeStatic.Tex, 'SongSelection2')) then
      Exit;

    Marked := (CatSongs.CatNumShow = -3) and (MarkedPlaylistSong = Interaction);

    X := Statics[StaticIndex].Texture.X;
    Y := Statics[StaticIndex].Texture.Y;
    W := Statics[StaticIndex].Texture.W;
    H := Statics[StaticIndex].Texture.H;
    Z := Statics[StaticIndex].Texture.Z;
    Alpha := Statics[StaticIndex].Texture.Alpha;

    if Marked then
      NewTexture := Renderer.GetTexture(
        Skin.GetTextureFileName(ThemeStatic.Tex),
        ThemeStatic.Typ,
        RGBFloatToInt(Theme.Song.ListCover.DColR, Theme.Song.ListCover.DColG, Theme.Song.ListCover.DColB))
    else
      NewTexture := Renderer.GetTexture(
        Skin.GetTextureFileName(ThemeStatic.Tex),
        ThemeStatic.Typ,
        RGBFloatToInt(ThemeStatic.ColR, ThemeStatic.ColG, ThemeStatic.ColB));

    Statics[StaticIndex].Texture := NewTexture;
    Statics[StaticIndex].Texture.X := X;
    Statics[StaticIndex].Texture.Y := Y;
    Statics[StaticIndex].Texture.W := W;
    Statics[StaticIndex].Texture.H := H;
    Statics[StaticIndex].Texture.Z := Z;
    Statics[StaticIndex].Texture.Alpha := Alpha;
    Statics[StaticIndex].Texture.TexX1 := ThemeStatic.TexX1;
    Statics[StaticIndex].Texture.TexY1 := ThemeStatic.TexY1;
    Statics[StaticIndex].Texture.TexX2 := ThemeStatic.TexX2;
    Statics[StaticIndex].Texture.TexY2 := ThemeStatic.TexY2;
  end;

begin
  ApplyLibraryRefresh;
  ScreenSongJumpto.UpdateFilter;
  UpdateTransitionPreview;

  FadeMessage();
  ReloadCurrentPlaylist(false);

  if CoverFull and (ScreenSongMenu.Visible or ScreenSongJumpto.Visible) then
    CoverFull := false;


  // Use the same preview scheduling for every way Interaction can change.
  SchedulePreview;
  FinishPreviewLoad(AudioPreviewLoad, false);
  FinishPreviewLoad(VideoPreviewLoad, true);

  if (PreviewEnd > 0) and (AudioPlayback.Position >= PreviewEnd) then
  begin
    AudioPlayback.Stop;
    PreviewEnd := 0;
  end;
  ReloadCurrentPlaylist(false);
  SendRemoteSongSelectState(false);

  if isScrolling then
  begin
    dx := SongTarget - SongCurrent;
    dt := TimeSkip * 7;

    if dt > 1 then
      dt := 1;

    SongCurrent := SongCurrent + dx*dt;

    if SameValue(SongCurrent, SongTarget, 0.002) and (CatSongs.VisibleSongs > 0) then
    begin
      isScrolling := false;
      SongCurrent := SongTarget;
      OnSongSelect;
    end;
  end;

  // Audio should react quickly, independently of the cover-scroll animation.
  if (Ini.PreviewVolume <> 0) and
     (AudioPreviewLoad = nil) and
     ((PreviewOpened <> Interaction) or PreviewReloadPending) and
     (LastPreviewStartTime > 0) and
     (SDL_GetTicks - LastPreviewStartTime >= PREVIEW_DEBOUNCE_MS) then
  begin
    LastPreviewStartTime := 0;
    PreviewReloadPending := false;
    StartMusicPreview;
  end;

  // Video opening may block the render thread, so wait until the screen
  // transition and selection movement have finished.
  if ShowFinish and (not isScrolling) and (Ini.PreviewVolume <> 0) and
     (PreviewOpened = Interaction) and (VideoPreviewLoad = nil) and
     (AudioPreviewLoad = nil) and (PreviewSettledTime > 0) and
     (SDL_GetTicks - PreviewSettledTime >= PREVIEW_DEBOUNCE_MS) then
  begin
    PreviewSettledTime := 0;
    StartVideoPreview;
  end;

  {   //basisbit todo this block was auskommentiert
  if SongCurrent > Catsongs.VisibleSongs then
  begin
    SongCurrent := SongCurrent - Catsongs.VisibleSongs;
    SongTarget := SongTarget - Catsongs.VisibleSongs;
  end;  }


  //Log.BenchmarkStart(5);

  // Song Menu Style
  SetScroll;

  //Log.BenchmarkEnd(5);
  //Log.LogBenchmark('SetScroll4', 5);

  if (AudioPlayback.Finished) then
  begin
    if (PreviewOpened <> -1) and not PreviewEndReloaded then
    begin
      PreviewEndReloaded := true;
      ReloadCurrentPlaylist(true);
    end;
    CoverTime := 0;
  end;

  WasReady := Assigned(fCurrentVideo) and fCurrentVideo.HasFrame;
  if HasSelection and Assigned(fCurrentVideo) and (ScreenAct = 1) then
  begin
    fCurrentVideo.GetFrame(CatSongs.Song[Interaction].VideoGAP + AudioPlayback.Position);
    if fCurrentVideo.Finished then StopVideoPreview;
  end;
  VideoReady := HasSelection and Assigned(fCurrentVideo) and fCurrentVideo.HasFrame;
  if VideoReady and not WasReady then CoverTime := 1;

  //Fading Functions, Only if Covertime is under 5 Seconds
  if (TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) then
  begin
    if not VideoReady then
      Statics[StaticActual].Texture.Alpha := 1
    else
    begin
      if (CoverTime < 9) then
      begin

        //Update Fading Time
        CoverTime := CoverTime + TimeSkip;

        //Update Fading Texture
        Statics[StaticActual].Texture.Alpha := 1 - (CoverTime - 1) * 1.5;
        if Statics[StaticActual].Texture.Alpha < 0 then
          Statics[StaticActual].Texture.Alpha := 0;
      end;
    end;
  end
  else
  begin
    // cover fade
    if (CoverTime < 9) then
    begin
      {if (CoverTime < 1) and (CoverTime + TimeSkip >= 1) then
      begin
        // load new texture
        //Renderer.GetTexture(Button[Interaction].Texture.Name, TEXTURE_TYPE_PLAIN, false);
        Button[Interaction].Texture.Alpha := 1;
        Button[Interaction].Texture2 := Renderer.GetTexture(Button[Interaction].Texture.Name, TEXTURE_TYPE_PLAIN, false);
        Button[Interaction].Texture2.Alpha := 1;
      end;}

      //Update Fading Time
      CoverTime := CoverTime + TimeSkip;

      {//Update Fading Texture
      Button[Interaction].Texture2.Alpha := (CoverTime - 1) * 1.5;
      if Button[Interaction].Texture2.Alpha > 1 then
        Button[Interaction].Texture2.Alpha := 1;
    }end;
  end;

  //inherited Draw;
  //heres a little Hack, that causes the Statics
  //are Drawn after the Buttons because of some Blending Problems.
  //This should cause no Problems because all Buttons on this screen
  //Has Z Position.
  //Draw BG
  Text[TextConfiguration].Visible := (Mode = smNormal) and not CoverFull and not ModernKeyboard;
  Statics[StaticContinuousKey].Visible := Text[TextConfiguration].Visible and
    not ScreenSongJumpto.Visible;
  Statics[StaticContinuousStatus].Visible := (Mode = smNormal) and not CoverFull and
    (ScreenContinuousPlayback.Enabled = 1);

  DrawBG;

  // StaticsList
  for I := 0 to High(StaticsList) do
  begin
    StaticsList[I].Draw;
  end;

  // Medley Playlist
  if Length(PlaylistMedley.Song) > Theme.Song.TextMedleyMax then
    J := Length(PlaylistMedley.Song) - Theme.Song.TextMedleyMax
  else
    J := 0;

  for I := 0 to Theme.Song.TextMedleyMax - 1 do
  begin
    if (Length(PlaylistMedley.Song) > I + J) and (MakeMedley) then
    begin
      Text[TextMedleyArtist[I]].Visible := true;
      Text[TextMedleyTitle[I]].Visible  := true;
      Text[TextMedleyNumber[I]].Visible := true;
      Statics[StaticMedley[I]].Visible  := true;

      Text[TextMedleyNumber[I]].Text := IntToStr(I + 1 + J);
      Text[TextMedleyArtist[I]].Text := CatSongs.Song[PlaylistMedley.Song[I + J]].Artist;
      Text[TextMedleyTitle[I]].Text  := CatSongs.Song[PlaylistMedley.Song[I + J]].Title;
    end
    else
    begin
      Text[TextMedleyArtist[I]].Visible := false;
      Text[TextMedleyTitle[I]].Visible  := false;
      Text[TextMedleyNumber[I]].Visible := false;
      Statics[StaticMedley[I]].Visible  := false;
    end;
  end;

  if HasSelection and (TSongMenuMode(Ini.SongMenu) = smRoulette) then
    VideoAlpha := Button[interaction].Texture.Alpha * (CoverTime-1)
  else
    VideoAlpha := 1;

  if TSongMenuMode(Ini.SongMenu) = smRoulette then
  begin
    // SetRouletteScroll exposes at most five covers. Draw each cover and
    // its labels together, from the farthest tile to the closest.
    for I := 0 to High(Button) do
    begin
      if not Button[I].Visible or
         ((I = Interaction) and VideoReady and (VideoAlpha >= 1) and not FinishedMusic) then
        Continue;
      InsertAt := Length(RouletteCovers);
      SetLength(RouletteCovers, InsertAt + 1);
      while InsertAt > 0 do
      begin
        J := RouletteCovers[InsertAt - 1];
        if Button[J].Z <= Button[I].Z then Break;
        RouletteCovers[InsertAt] := J;
        Dec(InsertAt);
      end;
      RouletteCovers[InsertAt] := I;
    end;
    for I := 0 to High(RouletteCovers) do
      DrawCover(RouletteCovers[I]);
  end
  else
    for I := 0 to High(Button) do
      DrawCover(I);

  if HasSelection and Statics[StaticActual].Visible and
     Statics[StaticActual].Texture.IsEmpty then
    DrawSongCoverTile(CatSongs.Song[Interaction], Statics[StaticActual].Texture);

  //  StopVideoPreview;

  if VideoReady then
  begin
    fCurrentVideo.SetScreen(ScreenAct);
    fCurrentVideo.Alpha := VideoAlpha;

    //set up window
    if CoverFull then
    begin
        fCurrentVideo.SetScreenPosition(0, 0, 1);
        fCurrentVideo.Width := RenderW;
        fCurrentVideo.Height := RenderH;
        fCurrentVideo.ReflectionSpacing := 0;
    end
    else if (TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) then
    begin
        fCurrentVideo.SetScreenPosition(Theme.Song.Cover.SelectX, Theme.Song.Cover.SelectY, 1);
        fCurrentVideo.Width := Theme.Song.Cover.SelectW;
        fCurrentVideo.Height := Theme.Song.Cover.SelectH;

        fCurrentVideo.ReflectionSpacing := Theme.Song.Cover.SelectReflectionSpacing;
    end
    else
    begin
      with Button[interaction] do
      begin
        fCurrentVideo.SetScreenPosition(X, Y, Z);
        fCurrentVideo.Width := W;
        fCurrentVideo.Height := H;
        fCurrentVideo.ReflectionSpacing := Reflectionspacing;
      end;
    end;
    fCurrentVideo.Reflection := (not CoverFull) and
      (Button[interaction].Reflection or Theme.Song.Cover.SelectReflection);

    if CoverFull then
      fCurrentVideo.AspectCorrection := acoLetterBox
    else
      fCurrentVideo.AspectCorrection := acoCrop;

     fCurrentVideo.Draw;

  end;

  // duet names
  if HasSelection and CatSongs.Song[Interaction].isDuet then
    ColorDuetNameSingers();

  for I := 0 to High(Theme.Song.Statics) do
    SetMarkedCardTexture(I, Theme.Song.Statics[I]);

  for I := 0 to High(Theme.Song.StaticNonParty) do
    SetMarkedCardTexture(StaticNonParty[I], Theme.Song.StaticNonParty[I]);

  // Filter hints replace legend items only; the existing footer bars stay intact.
  FooterY := RenderH + 8;
  if ScreenSongJumpto.Visible then
  begin
    if Length(Theme.SongJumpto.Footer.Text) > 0 then
      FooterY := Theme.SongJumpto.Footer.Text[0].Y;
  end
  else if ModernKeyboard and (Length(Theme.Song.ModernFooter) > 0) then
    FooterY := Theme.Song.ModernFooter[0].Y;
  if FooterY >= RenderH / 2 then FooterY := FooterY - 8
  else FooterY := RenderH;

  for I := 0 to High(Statics) do
  begin
    if (Statics[I].Texture.Y >= FooterY) and (Statics[I].Texture.Y < RenderH) then
    begin
      J := 0;
      while (J <= High(StaticNonParty)) and (StaticNonParty[J] <> cardinal(I)) do Inc(J);
      if J <= High(StaticNonParty) then Continue;
      J := 0;
      while (J <= High(StaticParty)) and (StaticParty[J] <> cardinal(I)) do Inc(J);
      if J <= High(StaticParty) then Continue;
    end;
    Statics[I].Draw;
  end;
  for I := 0 to High(Text) do
  begin
    // Modern search has one visible query in the header, not a duplicate subtitle.
    if ModernKeyboard and (I = TextCat) then Continue;
    if ReplacedFooterText(I) then Continue;
    Text[I].Draw;
  end;

  // Keep duet assignment widgets in the foreground to avoid mode-specific overlap.
  if HasSelection and CatSongs.Song[Interaction].isDuet then
  begin
    for I := 0 to High(DuetSingerStatics) do
      if Statics[DuetSingerStatics[I]].Visible then
        Statics[DuetSingerStatics[I]].Draw;
    for I := 0 to High(DuetSingerTexts) do
      if Text[DuetSingerTexts[I]].Visible then
        Text[DuetSingerTexts[I]].Draw;
  end;

  Equalizer.Draw;

  if ModernKeyboard and not ScreenSongJumpto.Visible and not CoverFull then ModernFooter.DrawFG;
  DrawExtensions;

  // Keep fullscreen preview video above all song-selection overlays/text.
  if HasSelection and Assigned(fCurrentVideo) and CoverFull then
  begin
    fCurrentVideo.SetScreen(ScreenAct);
    fCurrentVideo.Alpha := 1;
    fCurrentVideo.SetScreenPosition(0, 0, 1);
    fCurrentVideo.Width := RenderW;
    fCurrentVideo.Height := RenderH;
    fCurrentVideo.ReflectionSpacing := 0;
    fCurrentVideo.AspectCorrection := acoLetterBox;
    fCurrentVideo.Draw;
  end;

  //if (Mode = smPartyTournament) then
  //  PartyTimeLimit();

  Result := true;
end;

procedure TScreenSong.SelectNext(onlyFix: boolean = true);
var
  Skip: integer;
  VS:   integer;
  NextInt: integer;
  OriginalInteraction: integer;
begin
  if (Interaction < 0) or (Interaction >= Length(Interactions)) or
     (Interaction > High(CatSongs.Song)) then Exit;
  VS := CatSongs.VisibleSongs;

  if VS > 0 then
  begin
    if (not isScrolling) and (VS > 0) then
    begin
      isScrolling := true;
      OnSongDeselect;
    end;

    Skip := 1;

    // this 1 could be changed by CatSongs.FindNextVisible
    while (not CatSongs.Song[(Interaction + Skip) mod Length(Interactions)].Visible) do
      Inc(Skip);

    NextInt := (Interaction + Skip) mod Length(Interactions);
    OriginalInteraction := Interaction;

    if not ((TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) and (NextInt < Interaction)) then
      Interaction := NextInt;

    if (Interaction <> OriginalInteraction) then
      SongTarget := SongTarget + 1;//Skip;

    // try to keep all at the beginning
    if SongTarget > VS-1 then
    begin
      SongTarget := SongTarget - VS;
      SongCurrent := SongCurrent - VS;
    end;

   // if ((TSongMenuMode(Ini.SongMenu) in [smList]) and (NextInt = 0)) then
   //   SongCurrent := -1;

    if (not onlyFix) then
    begin
      if (TSongMenuMode(Ini.SongMenu) = smChessboard) then
      begin
        if (not Button[Interaction].Visible) then
          ChessboardMinLine := ChessboardMinLine + 1;
      end;
    end;

  end;
end;

procedure TScreenSong.SelectPrev;
var
  Skip: integer;
  VS:   integer;
  PrevInt: integer;
  OriginalInteraction: integer;
begin
  if not HasSelection then Exit;
  VS := CatSongs.VisibleSongs;

  if (VS > 0) then
  begin
    if (not isScrolling) then
    begin
      isScrolling := true;
      OnSongDeselect;
    end;

    Skip := 1;

    while (not CatSongs.Song[(Interaction - Skip + Length(Interactions)) mod Length(Interactions)].Visible) do
      Inc(Skip);

    PrevInt := (Interaction - Skip + Length(Interactions)) mod Length(Interactions);
    OriginalInteraction := Interaction;

    if not ((TSongMenuMode(Ini.SongMenu) in [smChessboard, smList]) and (PrevInt > Interaction)) then
      Interaction := PrevInt;

    if (Interaction <> OriginalInteraction) then
      SongTarget := SongTarget - 1;

    if (TSongMenuMode(Ini.SongMenu) = smChessboard) then
    begin
      if (not Button[Interaction].Visible) then
        ChessboardMinLine := ChessboardMinLine - 1;
    end;

    // try to keep all at the beginning
    if SongTarget < 0 then
    begin
      SongTarget := SongTarget + CatSongs.VisibleSongs;
      SongCurrent := SongCurrent + CatSongs.VisibleSongs;
    end;
  end;
end;

procedure TScreenSong.SelectNextRow;
var
  Skip, SongIndex: integer;
  VS:   integer;
  MaxLine: real;
  OriginalInteraction: integer;
begin
  if not HasSelection then Exit;
  VS := CatSongs.VisibleSongs;

  if (SDL_GetTicks - LastChangeSoundTime >= CHANGE_SOUND_THROTTLE_MS) then
  begin
    AudioPlayback.PlaySound(SoundLib.Change);
    LastChangeSoundTime := SDL_GetTicks;
  end;

  if VS > 0 then
  begin

    if (not isScrolling) and (VS > 0) then
    begin
      isScrolling := true;
      OnSongDeselect;
    end;

    OriginalInteraction := Interaction;
    Skip := 0;
    SongIndex := Interaction;

    while ((Skip <= Theme.Song.Cover.Cols) and (SongIndex < Length(CatSongs.Song))) do
    begin
      if (CatSongs.Song[SongIndex].Visible) then
      begin
        Inc(Skip);
      end;

      Inc(SongIndex);
    end;

    if (Skip <= Theme.Song.Cover.Cols) then
    begin
      Interaction := LastVisibleSongIndex;
    end
    else
    begin
      if (CatSongs.Song[SongIndex - 1].Visible) then
        Interaction := SongIndex - 1;
    end;

    if (Interaction <> OriginalInteraction) then
      SongTarget := SongTarget + 1;

    if (not Button[Interaction].Visible) then
    begin
      ChessboardMinLine := ChessboardMinLine + 1;

      MaxLine := (VS - Theme.Song.Cover.Cols * Theme.Song.Cover.Rows) / Theme.Song.Cover.Cols;
      if (Frac(Maxline) > 0) then
        MaxLine := Round(MaxLine) + 1
      else
        MaxLine := Round(MaxLine);

      if (ChessboardMinLine > Round(MaxLine)) then
        ChessboardMinLine := Round(MaxLine);
    end;
  end;
end;

procedure TScreenSong.SelectPrevRow;
var
  Skip, SongIndex: integer;
  VS:   integer;
  OriginalInteraction: integer;
begin
  if not HasSelection then Exit;
  VS := CatSongs.VisibleSongs;

  if (SDL_GetTicks - LastChangeSoundTime >= CHANGE_SOUND_THROTTLE_MS) then
  begin
    AudioPlayback.PlaySound(SoundLib.Change);
    LastChangeSoundTime := SDL_GetTicks;
  end;

  if (VS > 0) then
  begin

    if (not isScrolling) and (VS > 0) then
    begin
      isScrolling := true;
      OnSongDeselect;
    end;

    OriginalInteraction := Interaction;
    Skip := 0;
    SongIndex := Interaction;

    while ((Skip <= Theme.Song.Cover.Cols) and (SongIndex > -1)) do
    begin
      if (CatSongs.Song[SongIndex].Visible) then
      begin
        Inc(Skip);
      end;

      Dec(SongIndex);
    end;

    if (Skip <= Theme.Song.Cover.Cols) then
    begin
      Interaction := FirstVisibleSongIndex;
    end
    else
    begin
      if (CatSongs.Song[SongIndex + 1].Visible) then
        Interaction := SongIndex + 1;
    end;

    if (Interaction <> OriginalInteraction) then
      SongTarget := SongTarget - 1;

  end;

  if (not Button[Interaction].Visible) then
  begin
    ChessboardMinLine := ChessboardMinLine - 1;
    if (ChessboardMinLine < 0) then
      ChessboardMinLine := 0;
  end;
end;

procedure TScreenSong.SelectNextListRow;
begin
  if not HasSelection then Exit;
  AudioPlayback.PlaySound(SoundLib.Change);
  SelectNext;

  if (not Button[Interaction].Visible) then
  begin
    if ListMinLine + Theme.Song.ListCover.Rows < CatSongs.VisibleSongs then
      ListMinLine := ListMinLine + 1;
  end;
end;

procedure TScreenSong.SelectPrevListRow;
begin
  if not HasSelection then Exit;
  AudioPlayback.PlaySound(SoundLib.Change);
  SelectPrev;

  if (not Button[Interaction].Visible) then
  begin
    if ListMinLine > 0 then
      ListMinLine := ListMinLine - 1;
  end;
end;

type
  TPreviewDiskSnapshot = class(TInterfacedObject, IAudioFileSource)
  private
    FHandle: THandle;
    FStream: THandleStream;
  public
    constructor Create;
    destructor Destroy; override;
    function GetStream: TStream;
  end;

constructor TPreviewDiskSnapshot.Create;
var
  ID: TGUID;
  TempPath: IPath;
begin
  inherited Create;
  FHandle := THandle(-1);
  if CreateGUID(ID) <> 0 then
    raise EFCreateError.Create('Could not name temporary preview file');
  TempPath := Path(IncludeTrailingPathDelimiter(GetTempDir) + 'usce-preview-' + GUIDToString(ID));
  {$IFDEF MSWINDOWS}
  FHandle := CreateFileW(PWideChar(TempPath.ToWide), GENERIC_READ or GENERIC_WRITE,
    0, nil, CREATE_NEW, FILE_ATTRIBUTE_TEMPORARY or FILE_FLAG_DELETE_ON_CLOSE, 0);
  {$ELSE}
  FHandle := fpOpen(TempPath.ToNative, O_RDWR or O_CREAT or O_EXCL, &600);
  if (FHandle <> THandle(-1)) and (fpUnlink(TempPath.ToNative) <> 0) then
    raise EFCreateError.Create('Could not unlink temporary preview file');
  {$ENDIF}
  if FHandle = THandle(-1) then
    raise EFCreateError.Create('Could not create temporary preview file');
  FStream := THandleStream.Create(FHandle);
end;

destructor TPreviewDiskSnapshot.Destroy;
begin
  FStream.Free;
  if FHandle <> THandle(-1) then FileClose(FHandle);
  inherited;
end;

function TPreviewDiskSnapshot.GetStream: TStream;
begin
  Result := FStream;
end;

constructor TPreviewMediaLoad.Create(const Source: IPath; UseDiskSnapshot: boolean);
begin
  inherited Create(true);
  FileName := Source;
  AllowDiskSnapshot := UseDiskSnapshot;
  Start;
end;

procedure TPreviewMediaLoad.Cancel;
begin
  Discard := true;
  Terminate;
end;

procedure TPreviewMediaLoad.Execute;
var
  Attempt: integer;
begin
  for Attempt := 1 to 5 do
  begin
    if Terminated then Exit;
    ReadSnapshot;
    if (Data <> nil) or (DiskSnapshot <> nil) or
       (TooLarge and not AllowDiskSnapshot) or Terminated then Exit;
    if Attempt < 5 then Sleep(100);
  end;
end;

procedure TPreviewMediaLoad.ReadSnapshot;
var
  Input: TBinaryFileStream;
  Size, Offset: Int64;
  Count: integer;
  Snapshot: IAudioFileSource;
  Buffer: TBytes;
begin
  try
    Input := TBinaryFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
    try
      Size := Input.Size;
      TooLarge := Size > PREVIEW_SNAPSHOT_LIMIT;
      if (Size <= 0) or (TooLarge and not AllowDiskSnapshot) then Exit;
      if TooLarge then
      begin
        // Keep the decoder's handle off the original so tools can replace it on Windows.
        Snapshot := TPreviewDiskSnapshot.Create;
        SetLength(Buffer, 256 * 1024);
        Offset := 0;
        while (Offset < Size) and not Terminated do
        begin
          Count := Input.Read(Buffer[0], Min(Size - Offset, Length(Buffer)));
          if Count <= 0 then Break;
          Snapshot.GetStream.WriteBuffer(Buffer[0], Count);
          Inc(Offset, Count);
        end;
        if (Offset = Size) and (Input.Size = Size) and not Terminated then
        begin
          Snapshot.GetStream.Position := 0;
          DiskSnapshot := Snapshot;
        end;
        Exit;
      end;
      SetLength(Data, Size);
      Offset := 0;
      while (Offset < Length(Data)) and not Terminated do
      begin
        Count := Input.Read(Data[Offset], Min(Length(Data) - Offset, 256 * 1024));
        if Count <= 0 then Break;
        Inc(Offset, Count);
      end;
      if (Offset <> Length(Data)) or (Input.Size <> Size) or Terminated then Data := nil;
    finally
      Input.Free;
    end;
  except
    Data := nil;
  end;
end;

procedure TScreenSong.FinishPreviewLoad(var Load: TPreviewMediaLoad; IsVideo: boolean);
var
  Completed: TPreviewMediaLoad;
  Song: TSong;
  Source: IPath;
begin
  if (Load = nil) or not Load.Finished then Exit;
  Completed := Load;
  Load := nil;
  try
    if Completed.Discard or not HasSelection or
       (Display.NextScreen <> nil) or (Display.NextScreenWithCheck <> nil) then Exit;
    Song := CatSongs.Song[Interaction];
    if IsVideo then Source := Song.Video else Source := Song.Audio;
    if not Source.IsSet or
       (TLibraryRefresh.Key(Completed.FileName) <> TLibraryRefresh.Key(Song.Path.Append(Source))) then Exit;
    if IsVideo then
    begin
      if Completed.TooLarge then
      begin
        Log.LogInfo('Preview video exceeds the 64 MiB snapshot limit: ' +
          Completed.FileName.ToNative, 'TScreenSong.FinishPreviewLoad');
        StopVideoPreview;
      end
      else if Completed.Data <> nil then
        StartVideoPreview(Completed.Data);
    end
    else if (Completed.Data <> nil) or (Completed.DiskSnapshot <> nil) then
      StartMusicPreview(Completed.Data, Completed.DiskSnapshot)
    else if Completed.TooLarge then
      Log.LogError('Could not create disk snapshot for audio preview: ' +
        Completed.FileName.ToNative, 'TScreenSong.FinishPreviewLoad');
  finally
    Completed.Free;
  end;
end;

procedure TScreenSong.SchedulePreview(SelectionSettled: boolean);
begin
  if PreviewInteraction <> Interaction then
  begin
    PreviewReloadPending := false;
    if Assigned(AudioPreviewLoad) then AudioPreviewLoad.Cancel;
    if Assigned(VideoPreviewLoad) then VideoPreviewLoad.Cancel;
    if (Interaction >= 0) and (Interaction < Length(CatSongs.Song)) and
       (TransitionSong <> CatSongs.Song[Interaction]) then
    begin
      TransitionSong := nil;
      SoundLib.PauseBgMusic;
    end;
    // A newly selected song must not keep playing the previous preview while
    // cover loading or the debounce delays opening its replacement.
    if (PreviewOpened <> -1) and (PreviewOpened <> Interaction) then
    begin
      StopMusicPreview;
      StopVideoPreview;
      PreviewOpened := -1;
      PreviewEndReloaded := false;
    end;
    PreviewInteraction := Interaction;
    LastPreviewStartTime := SDL_GetTicks;
    PreviewSettledTime := 0;
    // Hover and direct selection changes have no scrolling completion callback.
    SelectionSettled := SelectionSettled or not isScrolling;
  end;

  if SelectionSettled then
    PreviewSettledTime := SDL_GetTicks;
end;

procedure TScreenSong.StartMusicPreview(const Media: TBytes; const DiskSnapshot: IAudioFileSource);
var
  Song: TSong;
  PreviewPos, PreviousPosition: real;
  PreviewVolume: single;
begin
  if SongIndex <> -1 then
  begin
    PreviewOpened := SongIndex;
    Exit;
  end;

  if not HasSelection then Exit;

  Song := CatSongs.Song[Interaction];
  if not assigned(Song) then
    Exit;

  //fix: if main cat than there is nothing to play
  if Song.main then
    Exit;

  if (Media = nil) and (DiskSnapshot = nil) then
  begin
    if AudioPreviewLoad = nil then
      AudioPreviewLoad := TPreviewMediaLoad.Create(Song.Path.Append(Song.Audio), true)
    else
      LastPreviewStartTime := SDL_GetTicks;
    Exit;
  end;

  PreviousPosition := -1;
  if (PreviewOpened = Interaction) and not AudioPlayback.Finished then
    PreviousPosition := AudioPlayback.Position;
  PlayMidi := false;
  if AudioPlayback.Open(Song.Path.Append(Song.Audio), nil, Media, DiskSnapshot) then
  begin
    PreviewOpened := Interaction;
    PreviewEndReloaded := false;

    Song.GetPreviewRange(AudioPlayback.Length, PreviewPos, PreviewEnd);

    if (PreviousPosition >= PreviewPos) and (PreviousPosition < PreviewEnd) then
      PreviewPos := PreviousPosition;
    AudioPlayback.Position := PreviewPos;
    if Assigned(fCurrentVideo) then
      fCurrentVideo.Position := Song.VideoGAP + PreviewPos;
  
    // set preview volume
    PreviewVolume := EnsureRange(Ini.PreviewVolume, 0, 100) / 100;
    if Ini.PreviewFading = 0 then
    begin
      // music fade disabled: start with full volume
      AudioPlayback.SetVolume(PreviewVolume);
      AudioPlayback.Play()
    end
    else
    begin
      // music fade enabled: start muted and fade-in
      AudioPlayback.SetVolume(0);
      AudioPlayback.FadeIn(Ini.PreviewFading, PreviewVolume);
    end;
    SendRemoteSongSelectState(false);
  end;
end;

procedure TScreenSong.StopMusicPreview();
begin
  if Assigned(AudioPreviewLoad) then AudioPreviewLoad.Cancel;
  PreviewReloadPending := false;
  if not RefreshingPlayingPreview then AudioPlayback.Stop;
  PreviewEnd := 0;
end;

procedure TScreenSong.StartPreview;
begin
  StopMusicPreview;
  StopVideoPreview;
  PreviewOpened := -1;
  StartMusicPreview;
  PreviewSettledTime := SDL_GetTicks;
end;

procedure TScreenSong.StopPreview;
begin
  StopMusicPreview;
  StopVideoPreview;
end;

procedure TScreenSong.StartVideoPreview(const Media: TBytes);
var
  VideoFile:  IPath;
  Song:       TSong;
  Video:      IVideo;

begin
  if (Ini.VideoPreview=0)  then
    Exit;

  //if no audio open => exit
  if (PreviewOpened = -1) then
    Exit;

  if CatSongs.VisibleSongs = 0 then
    Exit;

  Song := CatSongs.Song[Interaction];
  if not assigned(Song) then
    Exit;

  //fix: if main cat than there is nothing to play
  if Song.main then
    Exit;

  if SuppressTransitionPreview(Song) then Exit;

  VideoFile := Song.Path.Append(Song.Video);
  if not Song.Video.IsSet or ((Media = nil) and not VideoFile.IsFile) then
  begin
    StopVideoPreview;
    Exit;
  end;
  if Media = nil then
  begin
    if VideoPreviewLoad = nil then
      VideoPreviewLoad := TPreviewMediaLoad.Create(VideoFile, false)
    else
      PreviewSettledTime := SDL_GetTicks;
    Exit;
  end;
  Video := VideoPlayback.Open(VideoFile, Media);
  if Video <> nil then
  begin
    StopVideoPreview;
    fCurrentVideo := Video;
    fCurrentVideo.Position := Song.VideoGAP + AudioPlayback.Position;
    fCurrentVideo.Play;
    CoverTime := 0;
  end;
end;

procedure TScreenSong.StopVideoPreview();
begin
  if Assigned(VideoPreviewLoad) then VideoPreviewLoad.Cancel;
  // Stop video preview of previous song
  if Assigned(fCurrentVideo) then
  begin
    fCurrentVideo.Stop();
    fCurrentVideo := nil;
  end;
end;

procedure TScreenSong.PreservePreviewForReturn;
begin
  KeepPreviewPositionOnShow := true;
end;

function TScreenSong.SuppressTransitionPreview(Song: TSong): boolean;
begin
  Result := (Song <> nil) and (TransitionSong = Song) and
    (TransitionAction in [2, 3]);
end;

procedure TScreenSong.StartFinishedSong(Song: TSong; var EndPosition: real);
var PreviewPos: real; Volume: single;
begin
  if (Song = nil) or Song.Main or not AudioPlayback.Finished or
     SuppressTransitionPreview(Song) then Exit;
  // No opened song means there was no ended stream to resume.
  if AudioPlayback.Length <= 0 then Exit;
  EndPosition := 0;
  TransitionPreviewEnd := 0;
  TransitionSong := Song;
  TransitionAction := Ini.EndedSongAction;
  AudioPlayback.Close;
  if TransitionAction = 3 then
  begin
    SoundLib.StartBgMusic;
    Exit;
  end;
  SoundLib.PauseBgMusic;
  if (TransitionAction = 2) or (Ini.PreviewVolume = 0) then Exit;
  if not AudioPlayback.Open(Song.Path.Append(Song.Audio), nil) then Exit;
  PreviewPos := 0;
  if TransitionAction = 0 then
    Song.GetPreviewRange(AudioPlayback.Length, PreviewPos, EndPosition);
  TransitionPreviewEnd := EndPosition;
  AudioPlayback.Position := PreviewPos;
  Volume := EnsureRange(Ini.PreviewVolume, 0, 100) / 100;
  if Ini.PreviewFading = 0 then
  begin
    AudioPlayback.SetVolume(Volume);
    AudioPlayback.Play;
  end
  else
  begin
    AudioPlayback.SetVolume(0);
    AudioPlayback.FadeIn(Ini.PreviewFading, Volume);
  end;
end;

procedure TScreenSong.UpdateTransitionPreview;
begin
  if (TransitionSong <> nil) and (TransitionPreviewEnd > 0) and
     (AudioPlayback.Position >= TransitionPreviewEnd) then
  begin
    AudioPlayback.Stop;
    TransitionPreviewEnd := 0;
  end;
end;

// Changes previewed song
procedure TScreenSong.ChangeMusic;
begin
  TransitionSong := nil;
  SoundLib.PauseBgMusic;
  StopMusicPreview();
  StopVideoPreview();
  PreviewOpened := -1;
  PreviewInteraction := -1;
  LastPreviewStartTime := 0;
  PreviewSettledTime := 0;
  SchedulePreview(not isScrolling);
end;

procedure TScreenSong.SkipTo(Target: cardinal; TargetInteraction: integer = -1; VS: integer = -1);
var
  i: integer;
  MaxLine: integer;
  TargetLine: integer;
begin
  if (TSongMenuMode(Ini.SongMenu) = smRoulette) then
  begin
    if CatSongs.VisibleSongs = 0 then begin SelInteraction := -1; Exit; end;
    // SelectNext requires a visible starting selection, including in playlists.
    for i := High(CatSongs.Song) downto 0 do
      if CatSongs.Song[i].Visible then begin Interaction := i; Break; end;
    SongTarget  := 0;

    for i := 1 to Target+1 do
      SelectNext;

    FixSelected2;
  end
  else
  begin
    if TargetInteraction = -1 then
    begin
      i := 0;
      for TargetInteraction := 0 to High(CatSongs.Song) do
      begin
        if CatSongs.Song[TargetInteraction].Visible then
        begin
          if Target = i then
            break;
          Inc(i);
        end;
      end;
    end;
    if VS = -1 then
      VS := CatSongs.VisibleSongs;
  end;

  if (TSongMenuMode(Ini.SongMenu) = smChessboard) then
  begin
    Interaction := TargetInteraction;
    SongTarget := Interaction;

    if (VS > 0) and (Theme.Song.Cover.Cols > 0) and (Theme.Song.Cover.Rows > 0) then
    begin
      i := CatSongs.VisibleIndex(Interaction);

      MaxLine := 0;
      if (VS > Theme.Song.Cover.Cols * Theme.Song.Cover.Rows) then
        MaxLine := (VS - Theme.Song.Cover.Cols * Theme.Song.Cover.Rows + Theme.Song.Cover.Cols - 1) div Theme.Song.Cover.Cols;

      if ChessboardMinLine < 0 then
        ChessboardMinLine := 0;
      if ChessboardMinLine > MaxLine then
        ChessboardMinLine := MaxLine;

      TargetLine := i div Theme.Song.Cover.Cols;
      if TargetLine < ChessboardMinLine then
        ChessboardMinLine := TargetLine
      else if TargetLine >= ChessboardMinLine + Theme.Song.Cover.Rows then
        ChessboardMinLine := TargetLine - Theme.Song.Cover.Rows + 1;

      if ChessboardMinLine < 0 then
        ChessboardMinLine := 0;
      if ChessboardMinLine > MaxLine then
        ChessboardMinLine := MaxLine;
    end;

    FixSelected;
    OnSongSelect;
  end;

  if (TSongMenuMode(Ini.SongMenu) = smList) then
  begin
    Interaction := TargetInteraction;
    SongTarget := Interaction;

    if (VS > 0) and (Theme.Song.ListCover.Rows > 0) then
    begin
      i := CatSongs.VisibleIndex(Interaction);

      MaxLine := VS - Theme.Song.ListCover.Rows;
      if MaxLine < 0 then
        MaxLine := 0;

      if ListMinLine < 0 then
        ListMinLine := 0;
      if ListMinLine > MaxLine then
        ListMinLine := MaxLine;

      if i < ListMinLine then
        ListMinLine := i
      else if i >= ListMinLine + Theme.Song.ListCover.Rows then
        ListMinLine := i - Theme.Song.ListCover.Rows + 1;

      if ListMinLine < 0 then
        ListMinLine := 0;
      if ListMinLine > MaxLine then
        ListMinLine := MaxLine;
    end;

    FixSelected;
    OnSongSelect;
  end;
end;

function TScreenSong.SelectRandomSong: boolean;
var
  I, Target: integer;
  AllCategories: boolean;
  Candidates: CardinalArray;
begin
  Result := false;
  AllCategories := (PlayListMan.Mode = smAll) and (Ini.TabsAtStartup = 1);
  case PlayListMan.Mode of
    smCategory:
      begin
        CatSongs.ShowCategoryList;
        CatSongs.ClickCategoryButton(PlaylistMan.CurPlayList);
        ShowCatTL(PlaylistMan.CurPlayList);
        SelectNext;
        FixSelected2;
      end;
    smPlaylist:
      if PlaylistMan.CurPlayList <> -1 then
      begin
        PlaylistMan.ReloadPlayList(PlaylistMan.CurPlayList);
        PlaylistMan.SetPlayList(PlaylistMan.CurPlayList);
      end;
  end;

  SetLength(Candidates, Length(CatSongs.Song));
  Target := 0;
  for I := 0 to High(CatSongs.Song) do
    if not CatSongs.Song[I].Main and (AllCategories or CatSongs.Song[I].Visible) and
       ((Mode <> smPartyClassic) or not CatSongs.Song[I].isDuet) then
    begin
      Candidates[Target] := I;
      Inc(Target);
    end;
  SetLength(Candidates, Target);
  Target := Party.NextRandomSong(Candidates);
  if Target < 0 then
  begin
    ScreenPopupError.ShowPopup(Language.Translate('SONG_JUMPTO_NOSONGSFOUND'));
    Exit;
  end;

  if AllCategories then
    ScreenSongJumpto.SetFolderFilter(CatSongs.Song[Target].FolderPath);
  FilterDuetsInPartyMode;
  SkipTo(CatSongs.VisibleIndex(Target), Target, CatSongs.VisibleSongs);
  FixSelected2;
  AudioPlayback.PlaySound(SoundLib.Change);
  SetScroll;
  Result := true;
end;

function TScreenSong.PermitCategory(ID: integer): boolean;
var
  I, NextCat, Count: integer;
begin
  NextCat := -1;

  if Mode = smPartyClassic then
  begin
    for I := ID + 1 to High(CatSongs.Song) do
    begin
      if (CatSongs.Song[I].Main) then
      begin
        NextCat := I;
        Break;
      end;
    end;

    if (NextCat = -1) then
      NextCat := High(CatSongs.Song) + 1;

    Count := 0;
    for I := ID + 1 to NextCat - 1 do
    begin
      if not(CatSongs.Song[I].isDuet) then
      begin
        Inc(Count);
        Break;
      end;
    end;

    if (Count > 0) then
      Result := true
    else
      Result := false;
  end
  else
    Result := true;
end;

procedure TScreenSong.SetJoker;
begin
  // If Party Mode
  if Mode = smPartyClassic then //Show Joker that are available
  begin
    if (Length(Party.Teams) >= 1) then
    begin
      Statics[StaticTeam1Joker1].Visible := (Party.Teams[0].JokersLeft >= 1);
      Statics[StaticTeam1Joker2].Visible := (Party.Teams[0].JokersLeft >= 2);
      Statics[StaticTeam1Joker3].Visible := (Party.Teams[0].JokersLeft >= 3);
      Statics[StaticTeam1Joker4].Visible := (Party.Teams[0].JokersLeft >= 4);
      Statics[StaticTeam1Joker5].Visible := (Party.Teams[0].JokersLeft >= 5);
    end
    else
    begin
      Statics[StaticTeam1Joker1].Visible := false;
      Statics[StaticTeam1Joker2].Visible := false;
      Statics[StaticTeam1Joker3].Visible := false;
      Statics[StaticTeam1Joker4].Visible := false;
      Statics[StaticTeam1Joker5].Visible := false;
    end;

    if (Length(Party.Teams) >= 2) then
    begin
      Statics[StaticTeam2Joker1].Visible := (Party.Teams[1].JokersLeft >= 1);
      Statics[StaticTeam2Joker2].Visible := (Party.Teams[1].JokersLeft >= 2);
      Statics[StaticTeam2Joker3].Visible := (Party.Teams[1].JokersLeft >= 3);
      Statics[StaticTeam2Joker4].Visible := (Party.Teams[1].JokersLeft >= 4);
      Statics[StaticTeam2Joker5].Visible := (Party.Teams[1].JokersLeft >= 5);
    end
    else
    begin
      Statics[StaticTeam2Joker1].Visible := false;
      Statics[StaticTeam2Joker2].Visible := false;
      Statics[StaticTeam2Joker3].Visible := false;
      Statics[StaticTeam2Joker4].Visible := false;
      Statics[StaticTeam2Joker5].Visible := false;
    end;

    if (Length(Party.Teams) >= 3) then
    begin
      Statics[StaticTeam3Joker1].Visible := (Party.Teams[2].JokersLeft >= 1);
      Statics[StaticTeam3Joker2].Visible := (Party.Teams[2].JokersLeft >= 2);
      Statics[StaticTeam3Joker3].Visible := (Party.Teams[2].JokersLeft >= 3);
      Statics[StaticTeam3Joker4].Visible := (Party.Teams[2].JokersLeft >= 4);
      Statics[StaticTeam3Joker5].Visible := (Party.Teams[2].JokersLeft >= 5);
    end
    else
    begin
      Statics[StaticTeam3Joker1].Visible := false;
      Statics[StaticTeam3Joker2].Visible := false;
      Statics[StaticTeam3Joker3].Visible := false;
      Statics[StaticTeam3Joker4].Visible := false;
      Statics[StaticTeam3Joker5].Visible := false;
    end;
  end
  else
  begin //Hide all
    Statics[StaticTeam1Joker1].Visible := false;
    Statics[StaticTeam1Joker2].Visible := false;
    Statics[StaticTeam1Joker3].Visible := false;
    Statics[StaticTeam1Joker4].Visible := false;
    Statics[StaticTeam1Joker5].Visible := false;

    Statics[StaticTeam2Joker1].Visible := false;
    Statics[StaticTeam2Joker2].Visible := false;
    Statics[StaticTeam2Joker3].Visible := false;
    Statics[StaticTeam2Joker4].Visible := false;
    Statics[StaticTeam2Joker5].Visible := false;

    Statics[StaticTeam3Joker1].Visible := false;
    Statics[StaticTeam3Joker2].Visible := false;
    Statics[StaticTeam3Joker3].Visible := false;
    Statics[StaticTeam3Joker4].Visible := false;
    Statics[StaticTeam3Joker5].Visible := false;
  end;
end;

procedure TScreenSong.FilterDuetsInPartyMode;
var
  I: integer;
begin
  if (Mode in [smPartyClassic, smPartyFree, smPartyTournament]) then
  begin
    PartyDuetsHidden := true;
    for I := 0 to High(CatSongs.Song) do
      if CatSongs.Song[I].isDuet then
        CatSongs.Song[I].Visible := false;
    // Reset visible-index cache so VisibleIndex() recomputes correctly
    CatSongs.ResetVisibleIndexCache;
  end
  else if PartyDuetsHidden then
  begin
    PartyDuetsHidden := false;
    // Rebuild the active view, never blindly unhide songs excluded by a search,
    // playlist or the locked library.
    if CatSongs.CatNumShow = -2 then
      ScreenSongJumpto.ApplyFilter
    else if (PlaylistMan.Mode = smPlaylist) and (PlaylistMan.CurPlayList <> -1) then
      PlaylistMan.SetPlayList(PlaylistMan.CurPlayList, Interaction)
    else if CatSongs.CatNumShow >= 0 then
      CatSongs.ShowCategory(CatSongs.CatNumShow)
    else if Ini.Tabs = 1 then
      CatSongs.ShowCategoryList
    else
      CatSongs.SetFilter('', fltAll);
  end;
end;

procedure TScreenSong.SetStatics;
var
  I:       integer;
  Visible: boolean;
begin
  //Set Visibility of Party Statics and Text
  Visible := (Mode = smPartyClassic);

  for I := 0 to High(StaticParty) do
    Statics[StaticParty[I]].Visible := Visible;

  for I := 0 to High(TextParty) do
    Text[TextParty[I]].Visible := Visible;

  //Set Visibility of Non Party Statics and Text
  Visible := not Visible;

  for I := 0 to High(StaticNonParty) do
    Statics[StaticNonParty[I]].Visible := Visible;

  for I := 0 to High(TextNonParty) do
    Text[TextNonParty[I]].Visible := Visible;
end;

//Procedures for Menu

procedure TScreenSong.OpenContinuousPlayback;
begin
  if (Mode <> smNormal) or Party.bPartyGame then Exit;
  KeepPreviewMusicOnHide := true;
  StopVideoPreview;
  FadeTo(@ScreenContinuousPlayback);
end;

procedure TScreenSong.StartSong;
var
  I: integer;
begin
  if not HasSelection then Exit;
  // The sing and score screens are created by player setup.
  if not Assigned(ScreenSing) then
  begin
    SelectPlayers;
    Exit;
  end;
  CatSongs.Selected := Interaction;

  if (Mode = smPartyFree) then
    Party.SaveSungPartySong(Interaction);

  StopMusicPreview();

  if (not Party.bPartyGame) and (Mode <> smPartyTournament) then
  begin
    Ini.ReloadNames;
    RemoteBridgeIPC.RefreshRemoteInputs(true);
    PlayersPlay := ScreenName.ActivePlayerCount;
    SetLength(Player, PlayersPlay);

    for I := 0 to PlayersPlay - 1 do
    begin
      if PlayerInputSource(I) = pisNone then
        Player[I].Name := Language.Translate('SING_OPTIONS_RECORD_NOONE')
      else
        Player[I].Name := Ini.Name[I];
      Player[I].Level := Ini.PlayerLevel[I];
      ScreenSing.PlayerNames[I + 1] := Player[I].Name;
      ScreenSing.PlayerDuetNames[I + 1] := Player[I].Name;
    end;
  end;

  if (Mode = smNormal) and (ScreenContinuousPlayback.Enabled = 1) then
    ScreenContinuousPlayback.BeginSession
  else
    FadeTo(@ScreenSing);

end;

procedure TScreenSong.MarkSongStarted;
begin
  SoundLib.PauseBgMusic;
  TransitionSong := nil;
  SongReturnPending := (Mode = smNormal) and not ScreenContinuousPlayback.Session.Active; // only normal mode returns to song selection
end;

procedure TScreenSong.SelectPlayers;
begin
  if not HasSelection then Exit;
  CatSongs.Selected := Interaction;

  KeepPreviewMusicOnHide := true;
  ScreenName.Goto_SingScreen := true;
  FadeTo(@ScreenName);
end;

procedure TScreenSong.OpenEditor;
begin
  if not HasSelection then Exit;
  if (Songs.SongList.Count > 0) and
     (not CatSongs.Song[Interaction].Main) and
     // currently, the editor is not suitable to edit duets
     //(not CatSongs.Song[Interaction].isDuet) and
     (Mode = smNormal) then
  begin
    StopMusicPreview();
    AudioPlayback.PlaySound(SoundLib.Start);
    CurrentSong := CatSongs.Song[Interaction];
    FadeTo(@ScreenEditSub);
  end
  {else if (CatSongs.Song[Interaction].isDuet) then
  begin
    ScreenPopupError.ShowPopup (Language.Translate('ERROR_DUETS_NOT_EDITABLE'));
  end;}
end;

//Team No of Team (0-5)
procedure TScreenSong.DoJoker (Team: integer; SDL_ModState: Word);
var
  Tick: cardinal;
begin
  if (Team < 0) or (Team >= Length(Party.Teams)) then Exit;
  if (Mode = smPartyClassic) and
     (High(Party.Teams) >= Team) and
     (Party.Teams[Team].JokersLeft > 0) then
  begin
    if Length(JokerDebounce) <> Length(Party.Teams) then
      SetLength(JokerDebounce, Length(Party.Teams));
    Tick := SDL_GetTicks;
    if JokerDebounce[Team].Active and
      (cardinal(Tick - JokerDebounce[Team].LastTick) < 400) then Exit;
    if not SelectRandomSong then Exit;
    JokerDebounce[Team].LastTick := Tick;
    JokerDebounce[Team].Active := true;

    //Use Joker (unless ALT modifier is used to cheat)
    if (SDL_ModState <> KMOD_LALT) then
      Dec(Party.Teams[Team].JokersLeft);

    SetJoker;
    SetScrollRefresh;
    FixSelected;
  end;
end;

//Detailed Cover Unloading. Unloads the Detailed, uncached Cover of the Song Button
procedure TScreenSong.UnloadCover(NumberOfButtonInArray: integer);
begin
  // A texture clone borrows the tile's GPU image until selection changes.
  if NumberOfButtonInArray = SelectedCoverButton then Exit;
  // background texture (garbage disposal)
  if not Button[NumberOfButtonInArray].Texture.IsEmpty then
    Button[NumberOfButtonInArray].Texture.Release();
end;

//Detailled Cover Loading. Loads the Detailed, uncached Cover of the Song Button
procedure TScreenSong.LoadCover(NumberOfButtonInArray: integer);
var
  Tex: TTexture;
begin
  If (Button[NumberOfButtonInArray].Texture.IsEmpty) and not Button[NumberOfButtonInArray].Texture.Name.IsUnset then
  begin
    Tex := Renderer.LoadTexture(Button[NumberOfButtonInArray].Texture.Name);
    Tex.ScaleMode := Theme.Song.Cover.ScaleMode;
    Tex.CornerRadius := Theme.Song.Cover.CornerRadius;
    Button[NumberOfButtonInArray].Texture.Free;
    Button[NumberOfButtonInArray].Texture := Tex;
  end;
end;

procedure TScreenSong.ApplyLibraryRefresh;
var
  Retired: TList;
  SelectedPath, Category: UTF8String;
  OldCategory, P, Item, I, Index, NewIndex: integer;
  OldPosition, OldListTop, GridOffset, Candidate: integer;
  PlaylistPaths, NewIds, VisiblePaths: TStringList;
  Song: TSong;
  EmptyMainMenu, ReloadPreview, ResumeVideoPreview: boolean;
  SavedVideo: IVideo;
  SavedPreviewEnd: real;
  function SelectionKey(const Entry: TSong): UTF8String;
  begin
    if Entry.Main then Result := '#category:' + Entry.Artist
    else Result := TLibraryRefresh.Key(Entry.Path.Append(Entry.FileName));
  end;
  function VisiblePathIndex(const Key: UTF8String): integer;
  var Found: integer;
  begin
    Result := -1;
    Found := NewIds.IndexOf(Key);
    if Found < 0 then Exit;
    Found := PtrInt(NewIds.Objects[Found]) - 1;
    if CatSongs.Song[Found].Visible then Result := Found;
  end;
  function RestoredListTop: integer;
  var Position, Found: integer;
  begin
    Result := 0;
    if VisiblePaths.Count = 0 then Exit;
    // Keep the first visible song, or its next surviving neighbour if removed.
    for Position := EnsureRange(OldListTop, 0, VisiblePaths.Count - 1) to VisiblePaths.Count - 1 do
    begin
      Found := VisiblePathIndex(VisiblePaths[Position]);
      if Found >= 0 then Exit(CatSongs.VisibleIndex(Found));
    end;
    for Position := Min(OldListTop - 1, VisiblePaths.Count - 1) downto 0 do
    begin
      Found := VisiblePathIndex(VisiblePaths[Position]);
      if Found >= 0 then Exit(CatSongs.VisibleIndex(Found));
    end;
  end;
begin
  EmptyMainMenu := (Display.CurrentScreen = @ScreenMain) and (Songs.SongList.Count = 0);
  if EmptyMainMenu then
  begin
    if not ScreenMain.ShowFinish then Exit;
  end
  else if not ShowFinish or (Display.CurrentScreen <> @ScreenSong) then Exit;
  if (Display.NextScreen <> nil) or (Display.NextScreenWithCheck <> nil) or
     (Mode <> smNormal) or (isScrolling and (CatSongs.VisibleSongs > 0)) or
     MakeMedley or ScreenSongMenu.Visible or
     ScreenPopupError.Visible or ScreenPopupCheck.Visible or
     ScreenPopupHelp.Visible or ScreenPopupInfo.Visible or
     ScreenSongJumpto.Visible or ScreenContinuousPlayback.Session.Active or
     not Songs.RefreshReady then Exit;
  SelectedPath := '';
  SavedPreviewEnd := PreviewEnd;
  ReloadPreview := false;
  ResumeVideoPreview := false;
  Category := '';
  OldCategory := CatSongs.CatNumShow;
  OldPosition := 0;
  if (Interaction >= 0) and (Interaction < Length(CatSongs.Song)) then
  begin
    Song := CatSongs.Song[Interaction];
    SelectedPath := SelectionKey(Song);
    OldPosition := Max(0, CatSongs.VisibleIndex(Interaction));
  end;
  OldListTop := ListMinLine;
  GridOffset := EnsureRange(OldPosition div Max(1, Theme.Song.Cover.Cols) - ChessboardMinLine,
    0, Max(0, Theme.Song.Cover.Rows - 1));
  if OldCategory >= 0 then
    for I := 0 to High(CatSongs.Song) do
      if CatSongs.Song[I].Main and (CatSongs.Song[I].OrderNum = OldCategory) then
        Category := CatSongs.Song[I].Artist;
  PlaylistPaths := TStringList.Create;
  NewIds := TStringList.Create;
  VisiblePaths := TStringList.Create;
  try
    for I := 0 to High(CatSongs.Song) do
      if CatSongs.Song[I].Visible then VisiblePaths.Add(SelectionKey(CatSongs.Song[I]));
    for P := 0 to High(PlaylistMan.Playlists) do
      for Item := 0 to High(PlaylistMan.Playlists[P].Items) do
      begin
        I := PlaylistMan.Playlists[P].Items[Item].SongID;
        if (I >= 0) and (I < Length(CatSongs.Song)) then
          PlaylistPaths.Add(TLibraryRefresh.Key(CatSongs.Song[I].Path.Append(CatSongs.Song[I].FileName)))
        else PlaylistPaths.Add('');
      end;
    if not Songs.PublishRefresh(Retired) then
    begin
      WriteMessage(Language.Translate('LIBRARY_REFRESH_FAILED'));
      Exit;
    end;
    try
      RefreshingPlayingPreview := not EmptyMainMenu and HasSelection and
        (PreviewOpened = Interaction) and not AudioPlayback.Finished;
      if RefreshingPlayingPreview then
      begin
        ReloadPreview := Retired.IndexOf(CatSongs.Song[Interaction]) >= 0;
        ResumeVideoPreview := (PreviewSettledTime > 0) or
          (Assigned(VideoPreviewLoad) and not VideoPreviewLoad.Discard);
        SavedVideo := fCurrentVideo;
        fCurrentVideo := nil;
      end;
      StopMusicPreview;
      StopVideoPreview;
      if not RefreshingPlayingPreview then AudioPlayback.Close;
      TransitionSong := nil;
      CurrentSong := nil;
      VoiceAssignments.Reset;
      KeepPreviewPositionOnShow := false;
      for I := 0 to High(CatSongs.Song) do
        if CatSongs.Song[I].Main then CatSongs.Song[I].Free;
      SetLength(CatSongs.Song, 0);
      CatSongs.Refresh;
      GenerateThumbnails;
      if Length(Button) = 0 then SelInteraction := -1;
      NewIds.Sorted := true;
      NewIds.CaseSensitive := true;
      for I := 0 to High(CatSongs.Song) do
        if not CatSongs.Song[I].Main then
          NewIds.AddObject(TLibraryRefresh.Key(CatSongs.Song[I].Path.Append(CatSongs.Song[I].FileName)), TObject(PtrInt(I + 1)));
      // Resolve missing paths by name first, then retain exact surviving files.
      PlaylistMan.ReindexAllPlaylists;
      Index := 0;
      for P := 0 to High(PlaylistMan.Playlists) do
        for Item := 0 to High(PlaylistMan.Playlists[P].Items) do
        begin
          I := NewIds.IndexOf(PlaylistPaths[Index]);
          if I >= 0 then
          begin
            NewIndex := PtrInt(NewIds.Objects[I]) - 1;
            PlaylistMan.Playlists[P].Items[Item].SongID := NewIndex;
            PlaylistMan.Playlists[P].Items[Item].Artist := CatSongs.Song[NewIndex].Artist;
            PlaylistMan.Playlists[P].Items[Item].Title := CatSongs.Song[NewIndex].Title;
          end;
          Inc(Index);
        end;
      if not EmptyMainMenu then OnShow;
      if (OldCategory = -3) and (PlaylistMan.CurPlaylist >= 0) then
        PlaylistMan.ApplyPlayList(PlaylistMan.CurPlaylist)
      else if Category <> '' then
      begin
        for I := 0 to High(CatSongs.Song) do
          if CatSongs.Song[I].Main and (CatSongs.Song[I].Artist = Category) then
          begin CatSongs.ShowCategory(CatSongs.Song[I].OrderNum); Break; end;
      end;
      ScreenSongJumpto.LibraryChanged(OldCategory);
      // Playlist order/filter application can reorder category indices.
      NewIds.Clear;
      for I := 0 to High(CatSongs.Song) do
        NewIds.AddObject(SelectionKey(CatSongs.Song[I]), TObject(PtrInt(I + 1)));
      NewIndex := VisiblePathIndex(SelectedPath);
      // Keep a surviving neighbour in the old visible order, not the first song.
      if NewIndex < 0 then
        for Candidate := OldPosition + 1 to VisiblePaths.Count - 1 do
        begin
          NewIndex := VisiblePathIndex(VisiblePaths[Candidate]);
          if NewIndex >= 0 then Break;
        end;
      if NewIndex < 0 then
        for Candidate := Min(OldPosition - 1, VisiblePaths.Count - 1) downto 0 do
        begin
          NewIndex := VisiblePathIndex(VisiblePaths[Candidate]);
          if NewIndex >= 0 then Break;
        end;
      if NewIndex < 0 then
      begin
        Index := 0;
        for I := 0 to High(CatSongs.Song) do
          if CatSongs.Song[I].Visible then
          begin
            NewIndex := I;
            if Index >= OldPosition then Break;
            Inc(Index);
          end;
      end;
      if NewIndex >= 0 then Interaction := NewIndex else SelInteraction := -1;
      if Interaction >= 0 then
      begin
        I := CatSongs.VisibleIndex(Interaction);
        ListMinLine := RestoredListTop;
        ChessboardMinLine := I div Max(1, Theme.Song.Cover.Cols) - GridOffset;
        FixSelected;
        if TSongMenuMode(Ini.SongMenu) = smRoulette then
        begin
          isScrolling := false;
          OnSongSelect;
        end
        else SkipTo(CatSongs.VisibleIndex(Interaction), Interaction);
        CatSongs.Selected := Interaction;
        SetScrollRefresh;
      end;
      if RefreshingPlayingPreview then
      begin
        RefreshingPlayingPreview := false;
        if HasSelection and (SelectionKey(CatSongs.Song[Interaction]) = SelectedPath) then
        begin
          PreviewOpened := Interaction;
          PreviewInteraction := Interaction;
          PreviewEnd := SavedPreviewEnd;
          LastPreviewStartTime := 0;
          PreviewSettledTime := 0;
          fCurrentVideo := SavedVideo;
          if ReloadPreview then
          begin
            PreviewReloadPending := true;
            LastPreviewStartTime := SDL_GetTicks;
          end;
          if ReloadPreview or ResumeVideoPreview then
            PreviewSettledTime := SDL_GetTicks;
        end
        else
          AudioPlayback.Close;
      end;
      ResetRandomSongState;
      if Interaction < 0 then
      begin
        CatSongs.Selected := -1;
        isScrolling := false;
        SongCurrent := 0;
        SongTarget := 0;
        ListMinLine := 0;
        ChessboardMinLine := 0;
        PreviewEnd := 0;
        PreviewOpened := -1;
        LastPreviewStartTime := 0;
        PreviewSettledTime := 0;
        SetDuetSingerVisibility(0);
        for I := 0 to High(ListTextArtist) do
        begin
          Text[ListTextArtist[I]].Text := '';
          Text[ListTextTitle[I]].Text := '';
          Text[ListTextYear[I]].Text := '';
          Statics[ListVideoIcon[I]].Visible := false;
          Statics[ListDuetIcon[I]].Visible := false;
        end;
        Statics[VideoIcon].Visible := false;
        Statics[DuetIcon].Visible := false;
        Statics[StaticActual].Visible := false;
        Text[TextArtist].Text := '';
        Text[TextTitle].Text := '';
        Text[TextYear].Text := '';
        SongScore;
      end;
      if Songs.LastRefreshMembershipChanged then
        WriteMessage(Language.Translate('LIBRARY_REFRESH_FINISHED'));
    finally
      RefreshingPlayingPreview := false;
      for I := 0 to Retired.Count - 1 do TObject(Retired[I]).Free;
      Retired.Free;
    end;
  finally
    NewIds.Free;
    PlaylistPaths.Free;
    VisiblePaths.Free;
  end;
end;

procedure TScreenSong.Refresh;
begin

end;

//start Medley round
procedure TScreenSong.StartMedley(NumSongs: integer);
  procedure AddSong(SongNr: integer);
  begin
    SetLength(PlaylistMedley.Song, Length(PlaylistMedley.Song)+1);
    PlaylistMedley.Song[Length(PlaylistMedley.Song)-1] := SongNr;
  end;

  function SongAdded(SongNr: integer): boolean;
  var
    i: integer;
    skipped :boolean;
  begin
    skipped := false;
    for i := 0 to High(PlaylistMedley.Song) do
    begin
      if (SongNr=PlaylistMedley.Song[i]) then
      begin
        skipped:=true;
        break;
      end;
    end;
    Result:=skipped;
  end;

  function GetMedleyCandidateSongs: TVisArr;
  var
    I: integer;
  begin
    Result := nil;
    SetLength(Result, 0);

    for I := 0 to High(CatSongs.Song) do
    begin
      if CatSongs.Song[I].Main then
        Continue;
      if not CatSongs.Song[Interaction].Main and not CatSongs.Song[I].Visible then
        Continue;

      SetLength(Result, Length(Result) + 1);
      Result[Length(Result) - 1] := I;
    end;
  end;

  function TakeRandomCandidate(var Candidates: TVisArr): integer;
  var
    CandidateIndex: integer;
  begin
    if Length(Candidates) = 0 then
      Exit(-1);

    CandidateIndex := Random(Length(Candidates));
    Result := Candidates[CandidateIndex];
    Candidates[CandidateIndex] := Candidates[High(Candidates)];
    SetLength(Candidates, Length(Candidates) - 1);
  end;

var
  CandidateSongs: TVisArr;
  SongNr: integer;

begin
  if not HasSelection then Exit;
  //Sel3 := 0;
  if (NumSongs > 0) and not MakeMedley then
  begin
    //set up Playlist Medley
    SetLength(PlaylistMedley.Song, 0);
    CandidateSongs := GetMedleyCandidateSongs;

    while (Length(PlaylistMedley.Song) < NumSongs) and (Length(CandidateSongs) > 0) do
    begin
      SongNr := TakeRandomCandidate(CandidateSongs);
      if SongNr < 0 then
        Break;

      if EnsureMedleyData(SongNr) then
        AddSong(SongNr);
    end;

    PlaylistMedley.NumMedleySongs := Length(PlaylistMedley.Song);
  end else if not MakeMedley then //start this song
  begin
    SetLength(PlaylistMedley.Song, 0);
    if EnsureMedleyData(Interaction) then
    begin
      AddSong(Interaction);
      PlaylistMedley.NumMedleySongs := 1;
    end
    else
      PlaylistMedley.NumMedleySongs := 0;
  end
  else if MakeMedley then
  begin
    if EnsureMedleyData(Interaction) then
    begin
      AddSong(Interaction);
      PlaylistMedley.NumMedleySongs := Length(PlaylistMedley.Song);
    end;
  end;

  if Length(PlaylistMedley.Song) = 0 then
  begin
    PlaylistMedley.NumMedleySongs := 0;
    MakeMedley := false;
    Exit;
  end;

  if (Mode = smNormal) and not MakeMedley then
  begin
    Mode := smMedley;

    if (Ini.OnSongClick <> 1) then
      StopMusicPreview();

    //TODO: how about case 2? menu for medley mode?
    case Ini.OnSongClick of
      0: StartSong;
      1: SelectPlayers;
      2: StartSong;
      {2: begin
         if (CatSongs.CatNumShow = -3) then
           ScreenSongMenu.MenuShow(SM_Playlist)
         else
           ScreenSongMenu.MenuShow(SM_Main);
       end;}
    end;
  end
  else if MakeMedley then
  begin
    if PlaylistMedley.NumMedleySongs = NumSongs then
    begin
      Mode := smMedley;
      if (Ini.OnSongClick <> 1) then
        StopMusicPreview();

      //TODO: how about case 2? menu for medley mode?
      case Ini.OnSongClick of
        0: StartSong;
        1: SelectPlayers;
        2: StartSong;
        {2: begin
          if (CatSongs.CatNumShow = -3) then
            ScreenSongMenu.MenuShow(SM_Playlist)
          else
            ScreenSongMenu.MenuShow(SM_Main);
        end;}
      end;
    end;
  end;
end;

procedure TScreenSong.SongScore;
var Difficulty: integer;
  procedure setVisible(elements: array of integer; visible: boolean);
  var
    J: integer;
  begin
    for J := 0 to High(elements) do
      Text[elements[J]].Visible := visible;
  end;
  procedure hide(elements: array of integer);
  begin
    setVisible(elements, false);
  end;
  procedure show(elements: array of integer);
  begin
    setVisible(elements, true);
  end;
begin
  Difficulty := EnsureRange(Ini.Difficulty, 0, 2);
  if Length(Player) > 0 then Difficulty := Player[0].Level;
  if not HasSelection then
  begin
    hide([TextScore, TextMaxScore, TextMediaScore, TextScoreUser,
      TextMaxScore2, TextMediaScore2, TextScoreUserLocal, TextMaxScoreLocal, TextMediaScoreLocal]);
    Exit;
  end;

  if ((Mode <> smNormal) or (Ini.ShowScores = 0) or (CatSongs.Song[Interaction].Edition = '') or ((Ini.ShowScores = 1) and ((Text[TextMaxScore2].Text = '0') and (Text[TextMaxScoreLocal].Text = '0')))) then
  begin
    hide([
      TextScore, TextMaxScore, TextMediaScore,
      TextScoreUser, TextMaxScore2, TextMediaScore2,
      TextScoreUserLocal, TextMaxScoreLocal, TextMediaScoreLocal
    ]);
  end
  else
  begin
    // TODO: some of these if statements don't feel right? Like, unless ShowScores is inverted, most of these will still show them if there already is a score?
    if (Ini.ShowScores = 1) and (Text[TextMaxScoreLocal].Text = '0') and (High(DLLMan.Websites) < 0) then
    begin
      hide([TextScore, TextMaxScore, TextMediaScore]);
    end
    else
    begin
      show([TextScore, TextMaxScore, TextMediaScore]);
    end;

    if (Ini.ShowScores = 1) and (Text[TextMaxScore2].Text = '0') then
    begin
      hide([TextScoreUser, TextMaxScore2, TextMediaScore2]);
    end
    else
    begin
      show([TextScoreUser, TextMaxScore2, TextMediaScore2]);
    end;

    if (Ini.ShowScores = 1) and (Text[TextMaxScoreLocal].Text = '0') then
    begin
      hide([TextScoreUserLocal, TextMaxScoreLocal, TextMediaScoreLocal]);
    end
    else
    begin
      show([TextScoreUserLocal, TextMaxScoreLocal, TextMediaScoreLocal]);
    end;

  end;

  //Set score
  if (High(DLLMan.Websites) >= 0) then
  begin
    Text[TextScore].Text       := UTF8Encode(DLLMan.Websites[Ini.ShowWebScore].Name);
    Text[TextMaxScore2].Text   := IntToStr(DataBase.ReadMax_Score(CatSongs.Song[Interaction].Artist, CatSongs.Song[Interaction].Title, DllMan.Websites[Ini.ShowWebScore].ID, Difficulty));
    Text[TextMediaScore2].Text := IntToStr(DataBase.ReadMedia_Score(CatSongs.Song[Interaction].Artist, CatSongs.Song[Interaction].Title, DllMan.Websites[Ini.ShowWebScore].ID, Difficulty));
    Text[TextScoreUser].Text   := DataBase.ReadUser_Score(CatSongs.Song[Interaction].Artist, CatSongs.Song[Interaction].Title, DllMan.Websites[Ini.ShowWebScore].ID, Difficulty);
  end;

  Text[TextMaxScoreLocal].Text   := IntToStr(DataBase.ReadMax_ScoreLocal(CatSongs.Song[Interaction], Difficulty));
  Text[TextMediaScoreLocal].Text := IntToStr(DataBase.ReadMedia_ScoreLocal(CatSongs.Song[Interaction], Difficulty));
  Text[TextScoreUserLocal].Text  := DataBase.ReadUser_ScoreLocal(CatSongs.Song[Interaction], Difficulty);

end;


procedure TScreenSong.WriteMessage(msg: UTF8String);
begin

  MessageTime := SDL_GetTicks();

  Statics[InfoMessageBG].Texture.Alpha := 1;
  Text[InfoMessageText].Alpha := 1;

  Statics[InfoMessageBG].Visible := true;
  Text[InfoMessageText].Visible := true;
  Text[InfoMessageText].Text := msg;

end;

procedure TScreenSong.FadeMessage();
var
  factor: real;
begin

  if ((SDL_GetTicks - MessageTime)/1000 > MAX_MESSAGE) then
  begin
    if (MessageTimeFade = 0) then
      MessageTimeFade := SDL_GetTicks();

    factor := (SDL_GetTicks - MessageTimeFade)/1000/2;
    Statics[InfoMessageBG].Texture.Alpha := 1 - factor;
    Text[InfoMessageText].Alpha := 1 - factor;
  end
  else
    MessageTimeFade := 0;

  Statics[InfoMessageBG].Draw;
  Text[InfoMessageText].Draw;

end;

procedure TScreenSong.CloseMessage();
begin
  Statics[InfoMessageBG].Visible := false;
  Text[InfoMessageText].Visible := false;
end;

end.
