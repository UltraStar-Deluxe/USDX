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
 * $URL: https://ultrastardx.svn.sourceforge.net/svnroot/ultrastardx/trunk/src/base/UIni.pas $
 * $Id: UIni.pas 2630 2010-09-04 10:18:40Z brunzelchen $
 *}

//TODO: lots of parts in this code should be rewritten in a more object oriented way.

unit UIni;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  Math,
  URecentNames,
  UCompanionViews,
  UDisplayRoles,
  UContinuousPlayback,
  Classes,
  IniFiles,
  SysUtils,
  UText,
  UCommon,
  ULog,
  UTextEncoding,
  UFilesystem,
  UPath;

type
  TUTF8StringArray = array of UTF8String;
  {**
   * TInputDeviceConfig stores the configuration for an input device.
   * Configurations will be stored in the InputDeviceConfig array.
   * Note that not all devices listed in InputDeviceConfig are active devices.
   * Some might be unplugged and hence unavailable.
   * Available devices are held in TAudioInputProcessor.DeviceList. Each
   * TAudioInputDevice listed there has a CfgIndex field which is the index to
   * its configuration in the InputDeviceConfig array.
   *}
  PInputDeviceConfig = ^TInputDeviceConfig;
  TInputDeviceConfig = record
    Name:               string;  //**< Name of the input device
    Latency:            integer; //**< Latency in ms, or LATENCY_AUTODETECT for default

    {**
     * Mapping of recording channels to players, e.g. ChannelToPlayerMap[0] = 2
     * maps the channel 0 (left) to player 2.
     * A player index of 0 (CHANNEL_OFF) means that the channel is not assigned
     * to any player (the channel is off).
     *}
    ChannelToPlayerMap: array of integer;
  end;

{* Constants for TInputDeviceConfig *}
const
  CHANNEL_OFF = 0;         // for field ChannelToPlayerMap
  LATENCY_AUTODETECT = -1; // for field Latency
  DEFAULT_RESOLUTION = '800x600';
  DEFAULT_THEME = 'Modern';
  DEFAULT_HIGH_SCORE_SCREEN_ENTRIES = 5;
  MIN_HIGH_SCORE_SCREEN_ENTRIES = 5;
  MAX_HIGH_SCORE_SCREEN_ENTRIES = 30;
  IMaxPlayerCount = 24;

type
  TIntegerArray = array of integer;

function GetNameTemplateIndexFromKey(const Key: cardinal): integer;
function CreateNumericOptionArray(const FirstValue, LastValue: integer): TUTF8StringArray;
function GetPlayerColorOptionCount: integer;
function GetDisplayNames: TDisplayNames;
function TryGetMixedPlayerColorPair(ColorIndex: integer; out LeftColor, RightColor: integer): boolean;

const
  DEFAULT_REMOTE_BRIDGE_ENABLED = 0;
  DEFAULT_REMOTE_BRIDGE_IPC_HOST = '127.0.0.1';
  DEFAULT_REMOTE_BRIDGE_IPC_PORT = 8765;
  DEFAULT_REMOTE_BRIDGE_SERVER_URL = 'wss://usdx.at/ws/host';

type

//Options

  TVisualizerOption      = (voOff, voWhenNoVideo, voWhenNoVideoAndImage, voOn);
  TBackgroundMusicOption = (bmoOff, bmoOn);
  TSongMenuMode = ( smRoulette, smChessboard, smList);

  TIni = class
    private

      function ExtractKeyIndex(const Key, Prefix, Suffix: string): integer;
      function GetMaxKeyIndex(Keys: TStringList; const Prefix, Suffix: string): integer;
      function ReadArrayIndex(const SearchArray: array of UTF8String; IniFile: TCustomIniFile;
          IniSection: string; IniProperty: string; Default: integer; CaseInsensitive: boolean = false): integer; overload;
      function ReadArrayIndex(const SearchArray: array of UTF8String; IniFile: TCustomIniFile;
          IniSection: string; IniProperty: string; Default: integer; DefaultValue: UTF8String; CaseInsensitive: boolean = false): integer; overload;
      function InitializePianoKeyArray(const Values: array of Cardinal): TPianoKeyArray;

      procedure LoadInputDeviceCfg(IniFile: TMemIniFile);
      procedure SaveInputDeviceCfg(IniFile: TIniFile);
      procedure LoadThemes(IniFile: TCustomIniFile);

      procedure LoadPaths(IniFile: TCustomIniFile);
      procedure LoadScreenModes(IniFile: TCustomIniFile);
      procedure LoadDisplayAssignments(IniFile: TCustomIniFile; const Names: TDisplayNames);
      procedure WriteDisplayAssignments(IniFile: TCustomIniFile);
      procedure LoadSlotDelays(IniFile: TMemIniFile);
      procedure LoadWebcamSettings(IniFile: TCustomIniFile);

    public
      // Players or Teams colors
      SingColor:      array[0..(IMaxPlayerCount-1)] of integer;
      
      Name:           array[0..(IMaxPlayerCount-1)] of UTF8String;
      PlayerColor:    array[0..(IMaxPlayerCount-1)] of integer;
      TeamColor:      array[0..2] of integer;
      SlotDelay:    array[0..(IMaxPlayerCount-1)] of integer;

      PlayerAvatar:   array[0..(IMaxPlayerCount-1)] of UTF8String;
      PlayerLevel:    array[0..(IMaxPlayerCount-1)] of integer;

      // Templates for Names Mod
      NameTeam:       array[0..2] of UTF8String;
      NameTemplate:   array[0..(IMaxPlayerCount-1)] of UTF8String;

      // Filename of the opened iniFile
      RecentNames: TRecentNames;
      RecentTeamNames: TRecentNames;
      Filename:       IPath;

      // Game
      Players:        integer;
      SetupLocalPlayers: integer; // -1 uses the legacy player selection
      Difficulty:     integer;
      AgeCountry: UTF8String;
      ContinuousMode: integer;
      PlaybackProfiles: TPlaybackProfiles;
      Language:       integer;
      SongMenu:       integer;
      FolderFiltering, FolderDisplay: integer;
      Tabs:           integer;
      TabsAtStartup:  integer; // Tabs at Startup fix
      Sorting:        integer;
      ShowScores:     integer;
      ShowWebScore:   integer;
      Debug:          integer;
      AVDelay:        integer;
      MicDelay:       integer;

      // Graphics
      MaxFramerate:   byte;
      MaxFramerateGet: byte;
      DisplayRoles: string;
      DisplayRoleNames: TDisplayNames;
      Resolution:     integer;             // Resolution for windowed mode
      ResolutionFullscreen:     integer;   // Resolution for real fullscreen (changing Video mode)
      VisualizerOption: integer;
      FullScreen:     integer;
      TextureSize:    integer;
      Oscilloscope:   integer;
      PitchTrace:     integer;
      // not used
      //Spectrum:       integer;
      //Spectrograph:   integer;
      MovieSize:      integer;
      VideoPreview:   integer;
      VideoEnabled:   integer;
      PreferredCodecNames: string;
{$IFDEF UseMpvVideo}
      VideoBackend: string;
      VideoHardwareDecoding: string;
{$ENDIF}

      // Sound
      MicBoost:       integer;
      ClickAssist:    integer;
      SynthTone:      integer;
      ClickSound:     integer;
      SavePlayback:   integer;
      ThresholdIndex: integer;
      AudioOutputBufferSizeIndex: integer;
      VoicePassthrough: integer;
      ReplayGain:     integer;

      AudioVolume:    integer;
      VocalsVolume:   integer;
      LastPartialVocalsVolume: integer;
      SfxVolume:      integer;
      BackgroundMusicVolume: integer;

      SyncTo: integer;

      // Song Preview
      PreviewVolume:  integer;
      PreviewFading:  integer;
      EndedSongAction: integer;

      // Lyrics
      LyricsFont:     integer;
      LyricsStyle:    integer;
      LyricsEffect:   integer;
      NoteLines:      integer;
      GapCountdown:   integer;

      // Themes
      Theme:          integer;
      SkinNo:         integer;
      Color:          integer;
      HighScoreScreenEntries: integer;
      HighScoreScreenAllDifficulties: boolean;
      BackgroundMusicOption: integer;

      // Record
      InputDeviceConfig: array of TInputDeviceConfig;

      // Advanced
      LoadAnimation:  integer;
      EffectSing:     integer;
      ScreenFade:     integer;
      AskBeforeDel:   integer;
      OnSongClick:    integer;
      PartyPopup:     integer;
      PartyHighscores: integer;
      SingScores:     integer;
      DuetScores:     integer;
      TopScores:      integer;
      StatDetailCount:       integer;
      StatPeriod:            integer;
      SingTimebarMode:       integer;

      // Controller
      Joypad:         integer;
      SongKeyboard:   integer;

      // WebCam
      WebCamID:         integer;
      WebcamResolution: integer;
      WebCamFPS:        integer;
      WebCamFlip:       integer;
      WebCamBrightness: integer;
      WebCamSaturation: integer;
      WebCamHue:        integer;
      WebCamEffect:     integer;

      PianoKeysLow: TPianoKeyArray;
      PianoKeysHigh: TPianoKeyArray;

      // default encoding for texts (lyrics, song-name, ...)
      DefaultEncoding: TEncoding;
      LastReadNames: LongInt;
      LastReadDelays: LongInt;

      // Remote bridge
      RemoteBridgeEnabled: integer;
      RemoteBridgeServerUrl: string;
      RemoteBridgeViews: array[TCompanionView] of integer;
      RemoteBridgeDefaultView: TCompanionView;
      procedure NormalizeRemoteBridgeViews;
      function RemoteBridgeViewPolicy: LongInt;

      procedure Load();
      procedure Save();
      procedure SaveRecordingAssignments;
      procedure SaveNames;
      procedure RememberUsedNames(const Values: array of UTF8String);
      procedure RememberUsedTeamNames(const Values: array of UTF8String);
      function ReloadNames: boolean;
      procedure SaveDelays(Slots: cardinal);
      procedure ReloadDelays;
      procedure SaveLevel;
      procedure SavePlayerColors;
      procedure SavePlayerAvatars;
      procedure SavePlayerLevels;
      procedure SaveTeamColors;
      procedure SaveShowWebScore;
      procedure SaveHighScoreScreenSettings;
      procedure SaveWebcamSettings();
      procedure SaveNumberOfPlayers;
      procedure SaveStatDetailCount;
      procedure SaveStatPeriod;
      procedure SaveDisplaySettings;
      procedure SaveSingTimebarMode;

      procedure TranslateOptionValues;

      { Sets resolution.
        @return (@true when resolution was added, @false otherwise) }
      function SetResolution(ResolutionString: string; RemoveCurrent: boolean = false; NoSave: boolean = false): boolean; overload;
      { Sets resolution.
        @return (@true when resolution was added, @false otherwise) }
      function SetResolution(w,h: integer; RemoveCurrent: boolean = false; NoSave: boolean = false): boolean; overload;
      { Sets resolution given by the index pointing to a resolution in IResolution.
        @return (@true when resolution ID was found, @false otherwise) }
      function SetResolution(index: integer): boolean; overload;
      function GetResolution(): string; overload;
      function GetResolution(out w,h: integer): string; overload;
      function GetResolution(index: integer; out ResolutionString: string): boolean; overload;

      procedure SelectDesktopFullscreenResolution(DisplayIndex: integer);
      function GetDisplayAssignments(const Names: TDisplayNames): TDisplayRoles;
      function GetResolutionFullscreen(): string; overload;
      function GetResolutionFullscreen(out w,h: integer): string; overload;
      function GetResolutionFullscreen(index: integer; out ResolutionString: string): boolean; overload;

      procedure ClearCustomResolutions();

  end;

var
  Ini:                   TIni;
  IResolution:           TUTF8StringDynArray;
  IResolutionFullScreen: TUTF8StringDynArray;
  IResolutionCustom:     TUTF8StringDynArray;
  ILanguage:             TUTF8StringDynArray;
  ITheme:                TUTF8StringDynArray;
  ISkin:                 TUTF8StringDynArray;

{*
 * Options
 *}

const
  IDifficulty:  array[0..2] of UTF8String = ('Easy', 'Medium', 'Hard');
  IFolderModes: array[0..2] of UTF8String = ('Off', 'Root folders', 'All folders');
  IFolderModesTranslated: array[0..2] of UTF8String = ('Off', 'Root folders', 'All folders');
  ITabs:        array[0..1] of UTF8String = ('Off', 'On');

const
  ISorting:      array[0..10] of UTF8String = ('Edition', 'Genre', 'Language', 'Folder', 'Title', 'Artist', 'Artist2', 'Year', 'Year Reversed', 'Decade', 'Playlist');
  ISongMenuMode: array[0..2] of UTF8String = ('Roulette', 'Chessboard', 'List');

type
  TSortingType = (sEdition, sGenre, sLanguage, sFolder, sTitle, sArtist, sArtist2, sYear, sYearReversed, sDecade);

const
  IShowScores:       array[0..2] of UTF8String  = ('Off', 'When exists', 'On');

  IDebug:            array[0..1] of UTF8String  = ('Off', 'On');

  IMaxFramerate:     array[0..11] of UTF8String  = ('10', '20', '30', '40', '50', '60', '70', '80', '90', '100', '150', '200');
  IFullScreen:       array[0..2] of UTF8String  = ('Off', 'On', 'Borderless');
  IVisualizer:       array[0..3] of UTF8String  = ('Off', 'WhenNoVideo', 'WhenNoVideoAndImage', 'On');

  IBackgroundMusic:  array[0..1] of UTF8String  = ('Off', 'On');

  ITextureSize:      array[0..3] of UTF8String  = ('64', '128', '256', '512');
  ITextureSizeVals:  array[0..3] of integer     = ( 64,   128,   256,   512);

  // SingBar Mod
  IOscilloscope:     array[0..1] of UTF8String  = ('Off', 'On');
  IPitchTrace:       array[0..1] of UTF8String  = ('Off', 'On');

  ISpectrum:         array[0..1] of UTF8String  = ('Off', 'On');
  ISpectrograph:     array[0..1] of UTF8String  = ('Off', 'On');
  IMovieSize:        array[0..2] of UTF8String  = ('Half', 'Full [Vid]', 'Full [BG+Vid]');
  IVideoPreview:     array[0..1] of UTF8String  = ('Off', 'On');
  IVideoEnabled:     array[0..1] of UTF8String  = ('Off', 'On');

  IClickSound: array[0..1] of UTF8String = ('Original', 'HiHat');
  ISynthTone: array[0..5] of UTF8String = ('Organ', 'Triangle', 'Piano', 'Sine', 'Square', 'Sawtooth');
  IClickAssist:      array[0..3] of UTF8String  = ('Off', 'On', 'Synth', 'SynthAndClicks');
  ISavePlayback:     array[0..1] of UTF8String  = ('Off', 'On');
  IReplayGain:       array[0..1] of UTF8String  = ('Off', 'On');

  IThreshold:        array[0..7] of UTF8String  = ('5%', '10%', '15%', '20%', '25%', '30%', '40%', '60%');
  IThresholdVals:    array[0..7] of single      = (0.05, 0.10, 0.15,  0.20,  0.25,  0.30,  0.40,  0.60);

  IVoicePassthrough: array[0..1] of UTF8String  = ('Off', 'On');

const
  ISyncTo: array[0..2] of UTF8String  = ('Music', 'Lyrics', 'Off');
type
  TSyncToType = (stMusic, stLyrics, stOff);

const
  IAudioOutputBufferSize:     array[0..9] of UTF8String  = ('Auto', '256', '512', '1024', '2048', '4096', '8192', '16384', '32768', '65536');
  IAudioOutputBufferSizeVals: array[0..9] of integer     = ( 0,      256,   512 ,  1024 ,  2048 ,  4096 ,  8192 ,  16384 ,  32768 ,  65536 );

  IAudioInputBufferSize:      array[0..9] of UTF8String  = ('Auto', '256', '512', '1024', '2048', '4096', '8192', '16384', '32768', '65536');
  IAudioInputBufferSizeVals:  array[0..9] of integer     = ( 0,      256,   512 ,  1024 ,  2048 ,  4096 ,  8192 ,  16384 ,  32768 ,  65536 );

  // Song Preview
  IPreviewVolume:             array[0..12] of UTF8String = ('Off', '3%', '5%', '10%', '20%', '30%', '40%', '50%', '60%', '70%', '80%', '90%', '100%');
  IPreviewVolumeVals:         array[0..12] of single     = ( 0,  0.03,  0.05,  0.10,  0.20,  0.30,  0.40,  0.50,  0.60,  0.70,  0.80,  0.90,   1.00  );

  IEndedSongAction: array[0..3] of UTF8String = ('Preview', 'Beginning', 'Silence', 'Menu music');
  IEndedSongActionTranslated: array[0..3] of UTF8String = ('', '', '', '');

  IPreviewFading:             array[0..5] of UTF8String  = ('Off', '1 Sec', '2 Secs', '3 Secs', '4 Secs', '5 Secs');
  IPreviewFadingVals:         array[0..5] of integer     = ( 0,     1,       2,        3,        4,        5      );

  ILyricsStyleCompat:   array[0..2] of UTF8String = ('Plain', 'Oline1', 'Oline2');
  ILyricsStyle:   array[0..2] of UTF8String = ('Regular', 'Bold', 'Outline');
  ILyricsEffect:  array[0..4] of UTF8String = ('Simple', 'Zoom', 'Slide', 'Ball', 'Shift');
  ILyricsAlpha:   array[0..20] of UTF8String = ('0.00', '0.05', '0.10', '0.15', '0.20', '0.25', '0.30', '0.35', '0.40', '0.45', '0.50',
                                                '0.55', '0.60', '0.65', '0.70', '0.75', '0.80', '0.85', '0.90', '0.95', '1.00');
  ILyricsAlphaVals: array[0..20] of single = (0, 0.05, 0.10, 0.15, 0.20, 0.25, 0.30, 0.35, 0.40, 0.45, 0.50,
                                              0.55, 0.60, 0.65, 0.70, 0.75, 0.80, 0.85, 0.90, 0.95, 1.00);

  IGapCountdown: array[0..12] of UTF8String = ('Off', '5', '10', '15', '20', '25', '30', '35', '40', '45', '50', '55', '60');
  IGapCountdownTranslated: array[0..12] of UTF8String = ('Off', '5 s', '10 s', '15 s', '20 s', '25 s', '30 s', '35 s', '40 s', '45 s', '50 s', '55 s', '60 s');

  INoteLines:     array[0..1] of UTF8String = ('Off', 'On');

  // for lyric colors
  ILine:             array[0..2] of UTF8String = ('Sing', 'Actual', 'Next');
  IAttribute:        array[0..1] of UTF8String = ('Fill', 'Outline');
  ISingLineColor:    array[0..20] of UTF8String = ('Blue', 'Green', 'Pink', 'Red', 'Violet', 'Orange', 'Yellow', 'Brown', 'Black', 'Turquoise', 'Salmon', 'GreenYellow', 'Lavender', 'Beige', 'Teal', 'Orchid', 'SteelBlue', 'Plum', 'Chocolate', 'Gold', 'Other');
  IActualLineColor:  array[0..9] of UTF8String = ('Black', 'Gray +3', 'Gray +2', 'Gray +1', 'Gray', 'Gray -1', 'Gray -2', 'Gray -3', 'White', 'Other');
  INextLineColor:    array[0..9] of UTF8String = ('Black', 'Gray +3', 'Gray +2', 'Gray +1', 'Gray', 'Gray -1', 'Gray -2', 'Gray -3', 'White', 'Other');
  // outline
  ISingLineOColor:    array[0..2] of UTF8String = ('Black', 'White', 'Other');
  IActualLineOColor:  array[0..2] of UTF8String = ('Black', 'White', 'Other');
  INextLineOColor:    array[0..2] of UTF8String = ('Black', 'White', 'Other');

  IHexSingColor: array[0..20] of UTF8String = ('0096FF', '3FBF3F', 'FF3FC0', 'DC0000', 'B43FE6', 'FF9000', 'FFFF00', 'C07F1F', '000000', '00FFE6', 'FF7F66',
                                                '99FF66', 'CCCCFF', 'FFE6CC', '339999', '9900CC', '336699', 'FF99FF', '8A5C2E', 'FFCC33', '');
  IHexGrayColor: array[0..9] of UTF8String = ('000000', '202020', '404040', '606060', '808080', 'A0A0A0', 'C0C0C0', 'D6D6D6', 'FFFFFF', '');
  IHexOColor:    array[0..2] of UTF8String = ('000000', 'FFFFFF', '');

  IColor:         array[0..9] of UTF8String = ('Blue', 'Green', 'Pink', 'Red', 'Violet', 'Orange', 'Yellow', 'Brown', 'Black', 'Teal');

  // Advanced
  ILoadAnimation: array[0..1] of UTF8String = ('Off', 'On');
  IEffectSing:    array[0..1] of UTF8String = ('Off', 'On');
  IScreenFade:    array[0..1] of UTF8String = ('Off', 'On');
  IAskbeforeDel:  array[0..1] of UTF8String = ('Off', 'On');
  ISingScores:    array[0..3] of UTF8String = ('Off', 'On', 'Bar Rating', 'Remaining Score');
  IDuetScores:    array[0..3] of UTF8String = ('Off', 'Separate', 'Combined', 'Both');
  ITopScores:     array[0..1] of UTF8String = ('All', 'Player');
  IOnSongClick:   array[0..2] of UTF8String = ('Sing', 'Select Players', 'Open Menu');
  sStartSing = 0;
  sSelectPlayer = 1;
  sOpenMenu = 2;

  IPartyPopup:    array[0..1] of UTF8String = ('Off', 'On');
  IPartyHighscores: array[0..2] of UTF8String = ('Nothing', 'Duels', 'FullSongs');

  ISongKeyboard: array[0..1] of UTF8String = ('Modern', 'Classic');
  ISongKeyboardTranslated: array[0..1] of UTF8String = ('Modern', 'Classic');

  IJoypad:        array[0..1] of UTF8String = ('Off', 'On');

  ISingTimebarMode:    array[0..2] of UTF8String = ('Current', 'Remaining', 'Total');

  // Recording options
  IMicBoost:      array[0..3] of UTF8String = ('Off', '+6dB', '+12dB', '+18dB');

  // Webcam
  IWebcamResolution: array[0..5] of UTF8String = ('160x120', '176x144', '320x240', '352x288', '640x480', '800x600');
  IWebcamFPS:        array[0..8] of UTF8String = ('10', '12', '15', '18', '20', '22', '25', '28', '30');
  IWebcamFlip:       array[0..1] of UTF8String = ('Off', 'On');

{*
 * Translated options
 *}

var
  IPlayers:                    TUTF8StringArray;
  IPlayersVals:                TIntegerArray;
  IChannelPlayer:              TUTF8StringArray;
  ILanguageTranslated:         array of UTF8String;
  ILyricsFont:                 array of UTF8String;

  IDifficultyTranslated:       array[0..2] of UTF8String  = ('Easy', 'Medium', 'Hard');
  ITabsTranslated:             array[0..1] of UTF8String  = ('Off', 'On');

  ISongMenuTranslated:         array[0..2] of UTF8String  = ('Roulette', 'Chessboard', 'List');

  //ISortingTranslated:          array[0..9] of UTF8String  = ('Edition', 'Genre', 'Language', 'Folder', 'Title', 'Artist', 'Artist2', 'Year', 'Decade', 'Playlist');
  ISortingTranslated:          array[0..9] of UTF8String  = ('Edition', 'Genre', 'Language', 'Folder', 'Title', 'Artist', 'Artist2', 'Year', 'Year Reversed', 'Decade');

  IShowScoresTranslated:       array[0..2] of UTF8String  = ('Off', 'WhenExists', 'On');

  IDebugTranslated:            array[0..1] of UTF8String  = ('Off', 'On');
  IAVDelay:                    array of UTF8String;
  IMicDelay:                   array of UTF8String;

  IFullScreenTranslated:       array[0..2] of UTF8String  = ('Off', 'On', 'Borderless');
  IVisualizerTranslated:       array[0..3] of UTF8String  = ('Off', 'WhenNoVideo', 'WhenNoVideoAndImage','On');

  IBackgroundMusicTranslated:  array[0..1] of UTF8String  = ('Off', 'On');

  // SingBar Mod
  IOscilloscopeTranslated:     array[0..1] of UTF8String  = ('Off', 'On');

  ISpectrumTranslated:         array[0..1] of UTF8String  = ('Off', 'On');
  ISpectrographTranslated:     array[0..1] of UTF8String  = ('Off', 'On');
  IMovieSizeTranslated:        array[0..2] of UTF8String  = ('Half', 'Full [Vid]', 'Full [BG+Vid]');
  IVideoPreviewTranslated:     array[0..1] of UTF8String  = ('Off', 'On');
  IVideoEnabledTranslated:     array[0..1] of UTF8String  = ('Off', 'On');

  IClickSoundTranslated: array[0..1] of UTF8String = ('Drumstick', 'Hi-hat');
  ISynthToneTranslated: array[0..5] of UTF8String = ('Organ', 'Triangle', 'Piano', 'Sine', 'Square', 'Sawtooth');
  IClickAssistTranslated:      array[0..3] of UTF8String  = ('Off', 'On', 'Synth', 'SynthAndClicks');
  IReplayGainTranslated:       array[0..1] of UTF8String  = ('Off', 'On');

  ISavePlaybackTranslated:     array[0..1] of UTF8String  = ('Off', 'On');

  IVoicePassthroughTranslated: array[0..1] of UTF8String  = ('Off', 'On');

  ISyncToTranslated:           array[0..2] of UTF8String  = ('Music', 'Lyrics', 'Off');

  // Song Preview
  IPreviewVolumeTranslated:    array[0..12] of UTF8String = ('Off', '3%', '5%', '10%', '20%', '30%', '40%', '50%', '60%', '70%', '80%', '90%', '100%');

  IAudioOutputBufferSizeTranslated: array[0..9] of UTF8String  = ('Auto', '256', '512', '1024', '2048', '4096', '8192', '16384', '32768', '65536');

  IAudioInputBufferSizeTranslated:  array[0..9] of UTF8String  = ('Auto', '256', '512', '1024', '2048', '4096', '8192', '16384', '32768', '65536');

  IPreviewFadingTranslated:    array[0..5] of UTF8String  = ('Off', '1 Sec', '2 Secs', '3 Secs', '4 Secs', '5 Secs');

  ILyricsStyleTranslated:      array[0..2] of UTF8String = ('Regular', 'Bold', 'Outline');
  ILyricsEffectTranslated:     array[0..4] of UTF8String = ('Simple', 'Zoom', 'Slide', 'Ball', 'Shift');
  INoteLinesTranslated:        array[0..1] of UTF8String = ('Off', 'On');
  IColorTranslated:            array[0..9] of UTF8String = ('Blue', 'Green', 'Pink', 'Red', 'Violet', 'Orange', 'Yellow', 'Brown', 'Black', 'Teal');
  IPlayerColorTranslated:      TUTF8StringArray;

  // for lyric colors
  ILineTranslated:             array[0..2] of UTF8String = ('Sing', 'Actual', 'Next');
  IPropertyTranslated:         array[0..1] of UTF8String = ('Fill', 'Outline');

  ISingLineColorTranslated:    array[0..20] of UTF8String = ('Blue', 'Green', 'Pink', 'Red', 'Violet', 'Orange', 'Yellow', 'Brown', 'Black', 'Turquoise', 'Salmon', 'GreenYellow', 'Lavender', 'Beige', 'Teal', 'Orchid', 'SteelBlue', 'Plum', 'Chocolate', 'Gold', 'Other');
  IActualLineColorTranslated:  array[0..9] of UTF8String = ('Black', 'Gray +3', 'Gray +2', 'Gray +1', 'Gray', 'Gray -1', 'Gray -2', 'Gray -3', 'White', 'Other');
  INextLineColorTranslated:    array[0..9] of UTF8String = ('Black', 'Gray +3', 'Gray +2', 'Gray +1', 'Gray', 'Gray -1', 'Gray -2', 'Gray -3', 'White', 'Other');
  ISingLineOColorTranslated:   array[0..2] of UTF8String = ('Black', 'White', 'Other');
  IActualLineOColorTranslated: array[0..2] of UTF8String = ('Black', 'White', 'Other');
  INextLineOColorTranslated:   array[0..2] of UTF8String = ('Black', 'White', 'Other');

  // Advanced
  ILoadAnimationTranslated:    array[0..1] of UTF8String = ('Off', 'On');
  IEffectSingTranslated:       array[0..1] of UTF8String = ('Off', 'On');
  IScreenFadeTranslated:       array[0..1] of UTF8String = ('Off', 'On');
  IAskbeforeDelTranslated:     array[0..1] of UTF8String = ('Off', 'On');
  IOnSongClickTranslated:      array[0..2] of UTF8String = ('Sing', 'Select Players', 'Open Menu');
  IPartyPopupTranslated:       array[0..1] of UTF8String = ('Off', 'On');
  IPartyHighscoresTranslated: array[0..2] of UTF8String;
  ISingScoresTranslated:       array[0..3] of UTF8String = ('Off', 'On', 'Bar Rating', 'Remaining Score');
  IDuetScoresTranslated:       array[0..3] of UTF8String = ('Off', 'Separate', 'Combined', 'Both');
  ITopScoresTranslated:        array[0..1] of UTF8String = ('All', 'Player');

  IJoypadTranslated:           array[0..1] of UTF8String = ('Off', 'On');

  ISingTimebarModeTranslated:      array[0..2] of UTF8String = ('Current', 'Remaining', 'Total');

  // Recording options
  IChannelPlayerTranslated:    TUTF8StringArray;
  IMicBoostTranslated:         array[0..3] of UTF8String = ('Off', '+6dB', '+12dB', '+18dB');

  // Network
  ISendNameTranslated:        array[0..1] of UTF8String = ('Off', 'On');
  IAutoModeTranslated:        array[0..2] of UTF8String = ('Off', 'Send', 'Guardar');
  IAutoPlayerTranslated:      TUTF8StringArray;
  IAutoScoreEasyTranslated:   array of UTF8String;
  IAutoScoreMediumTranslated: array of UTF8String;
  IAutoScoreHardTranslated:   array of UTF8String;

  // Webcam
  IWebcamFlipTranslated:      array[0..1] of UTF8String = ('Off', 'On');
  IWebcamBrightness: array [0..200] of UTF8String;
  IWebcamSaturation: array [0..200] of UTF8String;
  IWebcamHue:        array [0..360] of UTF8String;
  IWebcamEffectTranslated:     array [0..10] of UTF8String;

  // Name
  IPlayerTranslated:      TUTF8StringArray;
  ITeamTranslated: array[0..2] of UTF8String;

  IRed:       array[0..255] of UTF8String;
  IGreen:     array[0..255] of UTF8String;
  IBlue:      array[0..255] of UTF8String;

implementation

uses
  StrUtils,
  sdl2,
  UCommandLine,
  UDataBase,
  UDllManager,
  UHelp,
  ULanguage,
  UPlatform,
  UMain,
  UMusic,
  URecord,
  USkins,
  UThemes,
  UPathUtils,
  UUnicodeUtils,
  UAge;

type
  TSafeIniFile = class(TIniFile)
    private
      FLogSource: string;
      FWriteFailed: boolean;
      procedure LogWriteError(const E: Exception);
    public
      constructor Create(const FileName, LogSource: string);
      procedure WriteString(const Section, Ident, Value: string); override;
      procedure DeleteKey(const Section, Ident: string); override;
      procedure UpdateFile; override;
  end;

const
  IGNORE_INDEX = -1;
  BASE_PLAYER_COLOR_COUNT = 16;

  PLAYER_COLOR_DEFAULTS: array[0..15] of UTF8String = (
    'Blue', 'Red', 'Green', 'Yellow', 'Orange', 'Pink', 'Violet', 'Brown',
    'Gray', 'Dark Blue', 'Sky', 'Cyan', 'Flame', 'Orchid', 'Harlequin', 'Lime'
  );

  PLAYER_COLOR_TRANSLATION_KEYS: array[0..15] of UTF8String = (
    'OPTION_VALUE_BLUE', 'OPTION_VALUE_RED', 'OPTION_VALUE_GREEN',
    'OPTION_VALUE_YELLOW', 'OPTION_VALUE_ORANGE', 'OPTION_VALUE_PINK',
    'OPTION_VALUE_VIOLET', 'OPTION_VALUE_BROWN', 'OPTION_VALUE_GRAY',
    'OPTION_VALUE_DARKBLUE', 'OPTION_VALUE_SKY', 'OPTION_VALUE_CYAN',
    'OPTION_VALUE_FLAME', 'OPTION_VALUE_ORCHID', 'OPTION_VALUE_HARLEQUIN',
    'OPTION_VALUE_GREENYELLOW'
  );

function GetNameTemplateIndexFromKey(const Key: cardinal): integer;
begin
  case Key of
    SDLK_F1:  Result := 0;
    SDLK_F2:  Result := 1;
    SDLK_F3:  Result := 2;
    SDLK_F4:  Result := 3;
    SDLK_F5:  Result := 4;
    SDLK_F6:  Result := 5;
    SDLK_F7:  Result := 6;
    SDLK_F8:  Result := 7;
    SDLK_F9:  Result := 8;
    SDLK_F10: Result := 9;
    SDLK_F11: Result := 10;
    SDLK_F12: Result := 11;
  else
    Result := -1;
  end;
end;

function CreateNumericOptionArray(const FirstValue, LastValue: integer): TUTF8StringArray;
var
  I: integer;
begin
  if LastValue < FirstValue then
  begin
    SetLength(Result, 0);
    Exit;
  end;

  SetLength(Result, LastValue - FirstValue + 1);
  for I := 0 to High(Result) do
    Result[I] := IntToStr(FirstValue + I);
end;

function GetPlayerColorOptionCount: integer;
begin
  Result := (IMaxPlayerCount * 3 + 1) div 2;
  if Result < BASE_PLAYER_COLOR_COUNT then
    Result := BASE_PLAYER_COLOR_COUNT;
end;

function TryGetMixedPlayerColorPair(ColorIndex: integer; out LeftColor, RightColor: integer): boolean;
var
  Remaining: integer;
  Sum: integer;
  LeftCandidate: integer;
  RightCandidate: integer;
begin
  Result := false;
  LeftColor := 0;
  RightColor := 0;

  if ColorIndex <= BASE_PLAYER_COLOR_COUNT then
    Exit;

  Remaining := ColorIndex - BASE_PLAYER_COLOR_COUNT;
  for Sum := BASE_PLAYER_COLOR_COUNT + 1 to BASE_PLAYER_COLOR_COUNT * 2 - 1 do
  begin
    LeftCandidate := Sum - BASE_PLAYER_COLOR_COUNT;
    if LeftCandidate < 1 then
      LeftCandidate := 1;
    while LeftCandidate <= ((Sum - 1) div 2) do
    begin
      RightCandidate := Sum - LeftCandidate;
      if LeftCandidate >= RightCandidate then
      begin
        Inc(LeftCandidate);
        Continue;
      end;

      Dec(Remaining);
      if Remaining = 0 then
      begin
        LeftColor := LeftCandidate;
        RightColor := RightCandidate;
        Result := true;
        Exit;
      end;

      Inc(LeftCandidate);
    end;
  end;
end;

function GetDefaultPlayerColor(PlayerIndex: integer): integer;
begin
  if Length(IPlayerColorTranslated) = 0 then
    Exit(0);

  Result := (PlayerIndex mod Length(IPlayerColorTranslated)) + 1;
end;

procedure InitializePlayerOptionArrays;
var
  I: integer;
  LeftColor: integer;
  RightColor: integer;
begin
  SetLength(IPlayerColorTranslated, GetPlayerColorOptionCount);
  for I := 0 to High(IPlayerColorTranslated) do
  begin
    if I < Length(PLAYER_COLOR_DEFAULTS) then
      IPlayerColorTranslated[I] := PLAYER_COLOR_DEFAULTS[I]
    else if TryGetMixedPlayerColorPair(I + 1, LeftColor, RightColor) then
      IPlayerColorTranslated[I] := PLAYER_COLOR_DEFAULTS[LeftColor - 1] + ' + ' + PLAYER_COLOR_DEFAULTS[RightColor - 1]
    else
      IPlayerColorTranslated[I] := PLAYER_COLOR_DEFAULTS[I mod Length(PLAYER_COLOR_DEFAULTS)];
  end;

  SetLength(IPlayers, IMaxPlayerCount);
  SetLength(IPlayersVals, IMaxPlayerCount);
  for I := 0 to IMaxPlayerCount - 1 do
  begin
    IPlayers[I] := IntToStr(I + 1);
    IPlayersVals[I] := I + 1;
  end;

  SetLength(IChannelPlayer, IMaxPlayerCount + 1);
  IChannelPlayer[0] := 'Off';
  for I := 1 to IMaxPlayerCount do
    IChannelPlayer[I] := IntToStr(I);

  SetLength(IChannelPlayerTranslated, IMaxPlayerCount + 1);
  SetLength(IAutoPlayerTranslated, IMaxPlayerCount + 1);
  SetLength(IPlayerTranslated, IMaxPlayerCount);

  IChannelPlayerTranslated[0] := 'Off';
  for I := 1 to IMaxPlayerCount do
    IChannelPlayerTranslated[I] := IntToStr(I);

  for I := 0 to IMaxPlayerCount - 1 do
    IPlayerTranslated[I] := 'Player ' + IntToStr(I + 1);

  for I := 0 to IMaxPlayerCount - 1 do
    IAutoPlayerTranslated[I] := 'Player ' + IntToStr(I + 1);
  IAutoPlayerTranslated[IMaxPlayerCount] := 'All';
end;

constructor TSafeIniFile.Create(const FileName, LogSource: string);
begin
  inherited Create(FileName);
  FLogSource := LogSource;
  FWriteFailed := false;
  // Each Save operation owns this object and frees it in a finally block.
  // TIniFile writes the dirty cache once when it is destroyed.
  CacheUpdates := true;
end;

procedure TSafeIniFile.UpdateFile;
begin
  if FWriteFailed then
    Exit;
  try
    inherited UpdateFile;
  except
    on E: Exception do
      LogWriteError(E);
  end;
end;

procedure TSafeIniFile.LogWriteError(const E: Exception);
begin
  if FWriteFailed then
    Exit;

  FWriteFailed := true;
  Log.LogError('Could not write to config-file: ' + E.Message, FLogSource);
end;

procedure TSafeIniFile.WriteString(const Section, Ident, Value: string);
begin
  if FWriteFailed then
    Exit;
  if ValueExists(Section, Ident) and (ReadString(Section, Ident, '') = Value) then
    Exit;

  try
    inherited WriteString(Section, Ident, Value);
  except
    on E: Exception do
      LogWriteError(E);
  end;
end;

procedure TSafeIniFile.DeleteKey(const Section, Ident: string);
begin
  if FWriteFailed then
    Exit;

  try
    inherited DeleteKey(Section, Ident);
  except
    on E: Exception do
      LogWriteError(E);
  end;
end;

(**
 * Translate and set the values of options, which need translation.
 *)
procedure TIni.TranslateOptionValues;
var
  I: integer;
  ActiveLanguage: AnsiString;
  Zeros: string;
  BasePlayerColorNames: array[0..BASE_PLAYER_COLOR_COUNT-1] of UTF8String;
  LeftColor: integer;
  RightColor: integer;
begin
  InitializePlayerOptionArrays;

  // Load language file, fallback to config language if param is invalid
  if (Params.Language > -1) and (Params.Language < Length(ILanguage)) then
    ActiveLanguage := ILanguage[Params.Language]
  else
    ActiveLanguage := ILanguage[Language];
  ULanguage.Language.ChangeLanguage(ActiveLanguage);
  if Assigned(Help) then
    Help.ChangeLanguage(ActiveLanguage);

  IDifficultyTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_EASY');
  IDifficultyTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_MEDIUM');
  IDifficultyTranslated[2]            := ULanguage.Language.Translate('OPTION_VALUE_HARD');

  IFolderModesTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IFolderModesTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_ROOT_FOLDERS');
  IFolderModesTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_ALL_FOLDERS');

  ITabsTranslated[0]                  := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  ITabsTranslated[1]                  := ULanguage.Language.Translate('OPTION_VALUE_ON');

  ISongMenuTranslated[0]              := ULanguage.Language.Translate('OPTION_VALUE_ROULETTE');
  ISongMenuTranslated[1]              := ULanguage.Language.Translate('OPTION_VALUE_CHESSBOARD');
  ISongMenuTranslated[2]              := ULanguage.Language.Translate('OPTION_VALUE_LIST');

  ISortingTranslated[0]               := ULanguage.Language.Translate('OPTION_VALUE_EDITION');
  ISortingTranslated[1]               := ULanguage.Language.Translate('OPTION_VALUE_GENRE');
  ISortingTranslated[2]               := ULanguage.Language.Translate('OPTION_VALUE_LANGUAGE');
  ISortingTranslated[3]               := ULanguage.Language.Translate('OPTION_VALUE_FOLDER');
  ISortingTranslated[4]               := ULanguage.Language.Translate('OPTION_VALUE_TITLE');
  ISortingTranslated[5]               := ULanguage.Language.Translate('OPTION_VALUE_ARTIST');
  ISortingTranslated[6]               := ULanguage.Language.Translate('OPTION_VALUE_ARTIST2');
  ISortingTranslated[7]               := ULanguage.Language.Translate('OPTION_VALUE_YEAR');
  ISortingTranslated[8]               := ULanguage.Language.Translate('OPTION_VALUE_YEAR_REVERSED');
  ISortingTranslated[9]               := ULanguage.Language.Translate('OPTION_VALUE_DECADE');
  //ISortingTranslated[10]               := ULanguage.Language.Translate('OPTION_VALUE_PLAYLIST');

  IShowScoresTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IShowScoresTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_WHENEXIST');
  IShowScoresTranslated[2]            := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IDebugTranslated[0]                 := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IDebugTranslated[1]                 := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IFullScreenTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IFullScreenTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_ON');
  IFullScreenTranslated[2]            := ULanguage.Language.Translate('OPTION_VALUE_BORDERLESS');

  IVisualizerTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IVisualizerTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_WHENNOVIDEO');
  IVisualizerTranslated[2]            := ULanguage.Language.Translate('OPTION_VALUE_WHENNOVIDEOANDIMAGE');
  IVisualizerTranslated[3]            := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IBackgroundMusicTranslated[0]       := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IBackgroundMusicTranslated[1]       := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IOscilloscopeTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IOscilloscopeTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');

  ISpectrumTranslated[0]              := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  ISpectrumTranslated[1]              := ULanguage.Language.Translate('OPTION_VALUE_ON');

  ISpectrographTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  ISpectrographTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IMovieSizeTranslated[0]             := ULanguage.Language.Translate('OPTION_VALUE_HALF');
  IMovieSizeTranslated[1]             := ULanguage.Language.Translate('OPTION_VALUE_FULL_VID');
  IMovieSizeTranslated[2]             := ULanguage.Language.Translate('OPTION_VALUE_FULL_VID_BG');

  IVideoPreviewTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IVideoPreviewTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IVideoEnabledTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IVideoEnabledTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');

  ISynthToneTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_SYNTH_ORGAN');
  ISynthToneTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_SYNTH_TRIANGLE');
  ISynthToneTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_SYNTH_PIANO');
  ISynthToneTranslated[3] := ULanguage.Language.Translate('OPTION_VALUE_SYNTH_SINE');
  ISynthToneTranslated[4] := ULanguage.Language.Translate('OPTION_VALUE_SYNTH_SQUARE');
  ISynthToneTranslated[5] := ULanguage.Language.Translate('OPTION_VALUE_SYNTH_SAWTOOTH');
  IClickSoundTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_CLICK_ORIGINAL');
  IClickSoundTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_CLICK_HIHAT');
  IClickAssistTranslated[0]           := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IClickAssistTranslated[1]           := ULanguage.Language.Translate('OPTION_VALUE_NOTE_CLICKS');
  IClickAssistTranslated[2]           := ULanguage.Language.Translate('OPTION_VALUE_NOTE_SYNTH');
  IClickAssistTranslated[3]           := ULanguage.Language.Translate('OPTION_VALUE_NOTE_SYNTH_CLICKS');


  IReplayGainTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IReplayGainTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_ON');

  ISavePlaybackTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  ISavePlaybackTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IVoicePassthroughTranslated[0]      := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IVoicePassthroughTranslated[1]      := ULanguage.Language.Translate('OPTION_VALUE_ON');

  ISyncToTranslated[Ord(stMusic)]     := ULanguage.Language.Translate('OPTION_VALUE_MUSIC');
  ISyncToTranslated[Ord(stLyrics)]    := ULanguage.Language.Translate('OPTION_VALUE_LYRICS');
  ISyncToTranslated[Ord(stOff)]       := ULanguage.Language.Translate('OPTION_VALUE_OFF');

  ILyricsStyleTranslated[0]           := ULanguage.Language.Translate('OPTION_VALUE_REGULAR');
  ILyricsStyleTranslated[1]           := ULanguage.Language.Translate('OPTION_VALUE_BOLD');
  ILyricsStyleTranslated[2]           := ULanguage.Language.Translate('OPTION_VALUE_TEXTOUTLINE');

  ILyricsEffectTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_SIMPLE');
  ILyricsEffectTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ZOOM');
  ILyricsEffectTranslated[2]          := ULanguage.Language.Translate('OPTION_VALUE_SLIDE');
  ILyricsEffectTranslated[3]          := ULanguage.Language.Translate('OPTION_VALUE_BALL');
  ILyricsEffectTranslated[4]          := ULanguage.Language.Translate('OPTION_VALUE_SHIFT');

  IGapCountdownTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_OFF');

  INoteLinesTranslated[0]             := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  INoteLinesTranslated[1]             := ULanguage.Language.Translate('OPTION_VALUE_ON');

  for I := 0 to 255 do
  begin
    IRed[I]   := IntToStr(I);
    IGreen[I] := IntToStr(I);
    IBlue[I]  := IntToStr(I);
  end;

  ILineTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_TO_SING');
  ILineTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_CURRENT');
  ILineTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_NEXT');

  IPropertyTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_FILL');
  IPropertyTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_OUTLINE');

  ISingLineColorTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_BLUE');
  ISingLineColorTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_GREEN');
  ISingLineColorTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_PINK');
  ISingLineColorTranslated[3] := ULanguage.Language.Translate('OPTION_VALUE_RED');
  ISingLineColorTranslated[4] := ULanguage.Language.Translate('OPTION_VALUE_VIOLET');
  ISingLineColorTranslated[5] := ULanguage.Language.Translate('OPTION_VALUE_ORANGE');
  ISingLineColorTranslated[6] := ULanguage.Language.Translate('OPTION_VALUE_YELLOW');
  ISingLineColorTranslated[7] := ULanguage.Language.Translate('OPTION_VALUE_BROWN');
  ISingLineColorTranslated[8] := ULanguage.Language.Translate('OPTION_VALUE_BLACK');
  ISingLineColorTranslated[9] := ULanguage.Language.Translate('OPTION_VALUE_TURQUOISE');
  ISingLineColorTranslated[10] := ULanguage.Language.Translate('OPTION_VALUE_SALMON');
  ISingLineColorTranslated[11] := ULanguage.Language.Translate('OPTION_VALUE_GREENYELLOW');
  ISingLineColorTranslated[12] := ULanguage.Language.Translate('OPTION_VALUE_LAVENDER');
  ISingLineColorTranslated[13] := ULanguage.Language.Translate('OPTION_VALUE_BEIGE');
  ISingLineColorTranslated[14] := ULanguage.Language.Translate('OPTION_VALUE_TEAL');
  ISingLineColorTranslated[15] := ULanguage.Language.Translate('OPTION_VALUE_ORCHID');
  ISingLineColorTranslated[16] := ULanguage.Language.Translate('OPTION_VALUE_STEELBLUE');
  ISingLineColorTranslated[17] := ULanguage.Language.Translate('OPTION_VALUE_PLUM');
  ISingLineColorTranslated[18] := ULanguage.Language.Translate('OPTION_VALUE_CHOCOLATE');
  ISingLineColorTranslated[19] := ULanguage.Language.Translate('OPTION_VALUE_GOLD');
  ISingLineColorTranslated[20] := ULanguage.Language.Translate('OPTION_VALUE_OTHER');

  IActualLineColorTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_BLACK');
  IActualLineColorTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' +3';
  IActualLineColorTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' +2';
  IActualLineColorTranslated[3] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' +1';
  IActualLineColorTranslated[4] := ULanguage.Language.Translate('OPTION_VALUE_GRAY');
  IActualLineColorTranslated[5] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' -1';
  IActualLineColorTranslated[6] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' -2';
  IActualLineColorTranslated[7] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' -3';
  IActualLineColorTranslated[8] := ULanguage.Language.Translate('OPTION_VALUE_WHITE');
  IActualLineColorTranslated[9] := ULanguage.Language.Translate('OPTION_VALUE_OTHER');

  INextLineColorTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_BLACK');
  INextLineColorTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' +3';
  INextLineColorTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' +2';
  INextLineColorTranslated[3] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' +1';
  INextLineColorTranslated[4] := ULanguage.Language.Translate('OPTION_VALUE_GRAY');
  INextLineColorTranslated[5] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' -1';
  INextLineColorTranslated[6] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' -2';
  INextLineColorTranslated[7] := ULanguage.Language.Translate('OPTION_VALUE_GRAY') + ' -3';
  INextLineColorTranslated[8] := ULanguage.Language.Translate('OPTION_VALUE_WHITE');
  INextLineColorTranslated[9] := ULanguage.Language.Translate('OPTION_VALUE_OTHER');

  ISingLineOColorTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_BLACK');
  ISingLineOColorTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_WHITE');
  ISingLineOColorTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_OTHER');

  IActualLineOColorTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_BLACK');
  IActualLineOColorTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_WHITE');
  IActualLineOColorTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_OTHER');

  INextLineOColorTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_BLACK');
  INextLineOColorTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_WHITE');
  INextLineOColorTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_OTHER');

  IColorTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_BLUE');
  IColorTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_GREEN');
  IColorTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_PINK');
  IColorTranslated[3] := ULanguage.Language.Translate('OPTION_VALUE_RED');
  IColorTranslated[4] := ULanguage.Language.Translate('OPTION_VALUE_VIOLET');
  IColorTranslated[5] := ULanguage.Language.Translate('OPTION_VALUE_ORANGE');
  IColorTranslated[6] := ULanguage.Language.Translate('OPTION_VALUE_YELLOW');
  IColorTranslated[7] := ULanguage.Language.Translate('OPTION_VALUE_BROWN');
  IColorTranslated[8] := ULanguage.Language.Translate('OPTION_VALUE_BLACK');
  IColorTranslated[9] := ULanguage.Language.Translate('OPTION_VALUE_TEAL');

  for I := 0 to High(BasePlayerColorNames) do
    BasePlayerColorNames[I] := ULanguage.Language.Translate(PLAYER_COLOR_TRANSLATION_KEYS[I]);

  for I := 0 to High(IPlayerColorTranslated) do
  begin
    if I < Length(BasePlayerColorNames) then
      IPlayerColorTranslated[I] := BasePlayerColorNames[I]
    else if TryGetMixedPlayerColorPair(I + 1, LeftColor, RightColor) then
      IPlayerColorTranslated[I] := BasePlayerColorNames[LeftColor - 1] + ' + ' + BasePlayerColorNames[RightColor - 1]
    else
      IPlayerColorTranslated[I] := BasePlayerColorNames[I mod Length(BasePlayerColorNames)];
  end;

  // Advanced
  ILoadAnimationTranslated[0]         := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  ILoadAnimationTranslated[1]         := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IEffectSingTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IEffectSingTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IScreenFadeTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IScreenFadeTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IAskbeforeDelTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IAskbeforeDelTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IOnSongClickTranslated[0]           := ULanguage.Language.Translate('OPTION_VALUE_SING');
  IOnSongClickTranslated[1]           := ULanguage.Language.Translate('OPTION_VALUE_SELECT_PLAYERS');
  IOnSongClickTranslated[2]           := ULanguage.Language.Translate('OPTION_VALUE_OPEN_MENU');

  IPartyPopupTranslated[0]            := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IPartyPopupTranslated[1]            := ULanguage.Language.Translate('OPTION_VALUE_ON');
  IPartyHighscoresTranslated[0] := ULanguage.Language.Translate('PARTY_HIGHSCORES_NOTHING');
  IPartyHighscoresTranslated[1] := ULanguage.Language.Translate('PARTY_HIGHSCORES_DUELS');
  IPartyHighscoresTranslated[2] := ULanguage.Language.Translate('PARTY_HIGHSCORES_FULL');

  ISingScoresTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  ISingScoresTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');
  ISingScoresTranslated[2]          := ULanguage.Language.Translate('OPTION_VALUE_BAR_RATING');
  ISingScoresTranslated[3]          := ULanguage.Language.Translate('OPTION_VALUE_REMAINING_SCORE');
  IDuetScoresTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IDuetScoresTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_SEPARATE');
  IDuetScoresTranslated[2]          := ULanguage.Language.Translate('OPTION_VALUE_COMBINED');
  IDuetScoresTranslated[3]          := ULanguage.Language.Translate('OPTION_VALUE_BOTH');
  ITopScoresTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_ALL');
  ITopScoresTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_PLAYER');

  ISongKeyboardTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_MODERN');
  ISongKeyboardTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_CLASSIC');

  IJoypadTranslated[0]                := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IJoypadTranslated[1]                := ULanguage.Language.Translate('OPTION_VALUE_ON');


  ISingTimebarModeTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_CURRENT');
  ISingTimebarModeTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_REMAINING');
  ISingTimebarModeTranslated[2]          := ULanguage.Language.Translate('OPTION_VALUE_TOTAL');

  IAudioOutputBufferSizeTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_AUTO');
  IAudioOutputBufferSizeTranslated[1] := '256';
  IAudioOutputBufferSizeTranslated[2] := '512';
  IAudioOutputBufferSizeTranslated[3] := '1024';
  IAudioOutputBufferSizeTranslated[4] := '2048';
  IAudioOutputBufferSizeTranslated[5] := '4096';
  IAudioOutputBufferSizeTranslated[6] := '8192';
  IAudioOutputBufferSizeTranslated[7] := '16384';
  IAudioOutputBufferSizeTranslated[8] := '32768';
  IAudioOutputBufferSizeTranslated[9] := '65536';

  IAudioInputBufferSizeTranslated[0]  := ULanguage.Language.Translate('OPTION_VALUE_AUTO');
  IAudioInputBufferSizeTranslated[1]  := '256';
  IAudioInputBufferSizeTranslated[2]  := '512';
  IAudioInputBufferSizeTranslated[3]  := '1024';
  IAudioInputBufferSizeTranslated[4]  := '2048';
  IAudioInputBufferSizeTranslated[5]  := '4096';
  IAudioInputBufferSizeTranslated[6]  := '8192';
  IAudioInputBufferSizeTranslated[7]  := '16384';
  IAudioInputBufferSizeTranslated[8]  := '32768';
  IAudioInputBufferSizeTranslated[9]  := '65536';

  // Song Preview
  IPreviewVolumeTranslated[0]         := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IPreviewVolumeTranslated[1]         := '3%';
  IPreviewVolumeTranslated[2]         := '5%';
  IPreviewVolumeTranslated[3]         := '10%';
  IPreviewVolumeTranslated[4]         := '20%';
  IPreviewVolumeTranslated[5]         := '30%';
  IPreviewVolumeTranslated[6]         := '40%';
  IPreviewVolumeTranslated[7]         := '50%';
  IPreviewVolumeTranslated[8]         := '60%';
  IPreviewVolumeTranslated[9]         := '70%';
  IPreviewVolumeTranslated[10]        := '80%';
  IPreviewVolumeTranslated[11]        := '90%';
  IPreviewVolumeTranslated[12]        := '100%';

  IEndedSongActionTranslated[0] := ULanguage.Language.Translate('OPTION_VALUE_ENDED_PREVIEW');
  IEndedSongActionTranslated[1] := ULanguage.Language.Translate('OPTION_VALUE_ENDED_BEGINNING');
  IEndedSongActionTranslated[2] := ULanguage.Language.Translate('OPTION_VALUE_ENDED_SILENCE');
  IEndedSongActionTranslated[3] := ULanguage.Language.Translate('OPTION_VALUE_ENDED_MENU');

  IPreviewFadingTranslated[0]         :=        ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IPreviewFadingTranslated[1]         := '1 ' + ULanguage.Language.Translate('OPTION_VALUE_SEC');
  IPreviewFadingTranslated[2]         := '2 ' + ULanguage.Language.Translate('OPTION_VALUE_SECS');
  IPreviewFadingTranslated[3]         := '3 ' + ULanguage.Language.Translate('OPTION_VALUE_SECS');
  IPreviewFadingTranslated[4]         := '4 ' + ULanguage.Language.Translate('OPTION_VALUE_SECS');
  IPreviewFadingTranslated[5]         := '5 ' + ULanguage.Language.Translate('OPTION_VALUE_SECS');

  // Recording options
  IChannelPlayerTranslated[0]         := ULanguage.Language.Translate('SING_OPTIONS_RECORD_NOONE');
  for I:=1 to IMaxPlayerCount do
  begin
    IChannelPlayerTranslated[I]       :=IntToStr(I);
  end;

  IMicBoostTranslated[0]              := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IMicBoostTranslated[1]              := '+6dB';
  IMicBoostTranslated[2]              := '+12dB';
  IMicBoostTranslated[3]              := '+18dB';

  // Network
  IAutoModeTranslated[0]         := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IAutoModeTranslated[1]         := ULanguage.Language.Translate('OPTION_VALUE_SEND');
  IAutoModeTranslated[2]         := ULanguage.Language.Translate('OPTION_VALUE_SAVE');

  for I:=0 to IMaxPlayerCount-1 do
  begin
    IAutoPlayerTranslated[I]       := ULanguage.Language.Translate('OPTION_PLAYER_' + IntToStr(I + 1));
  end;
  IAutoPlayerTranslated[IMaxPlayerCount] := ULanguage.Language.Translate('OPTION_ALL_PLAYERS');

  for I := 0 to IMaxPlayerCount - 1 do
    IPlayerTranslated[I] := ULanguage.Language.Translate('OPTION_VALUE_PLAYER') + ' ' + IntToStr(I + 1);

  for I := 0 to High(ITeamTranslated) do
    ITeamTranslated[I] := ULanguage.Language.Translate('OPTION_VALUE_TEAM') + ' ' + IntToStr(I + 1);

  // Webcam
  IWebcamFlipTranslated[0]          := ULanguage.Language.Translate('OPTION_VALUE_OFF');
  IWebcamFlipTranslated[1]          := ULanguage.Language.Translate('OPTION_VALUE_ON');

  IWebcamEffectTranslated[0] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_NORMAL');
  IWebcamEffectTranslated[1] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_GRAYSCALE');
  IWebcamEffectTranslated[2] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_BLACK_WHITE');
  IWebcamEffectTranslated[3] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_NEGATIVE');
  IWebcamEffectTranslated[4] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_BINARY_IMAGE');
  IWebcamEffectTranslated[5] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_DILATE');
  IWebcamEffectTranslated[6] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_THRESHOLD');
  IWebcamEffectTranslated[7] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_EDGES');
  IWebcamEffectTranslated[8] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_GAUSSIAN_BLUR');
  IWebcamEffectTranslated[9] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_EQUALIZED');
  IWebcamEffectTranslated[10] := ULanguage.Language.Translate('SING_OPTIONS_WEBCAM_EFFECT_ERODE');

  SetLength(IAutoScoreEasyTranslated, 10000);
  SetLength(IAutoScoreMediumTranslated, 10000);
  SetLength(IAutoScoreHardTranslated, 10000);

  for I := 0 to 9999 do
  begin
    case (I) of
      0..9 : Zeros := '000';
      10..99 : Zeros := '00';
      100..999 : Zeros := '0';
      1000..9999 : Zeros := '';
    end;

    IAutoScoreEasyTranslated[I]   := '+' + Zeros + IntToStr(I);
    IAutoScoreMediumTranslated[I] := '+' + Zeros + IntToStr(I);
    IAutoScoreHardTranslated[I]   := '+' + Zeros + IntToStr(I);
  end;

end;

procedure TIni.LoadWebcamSettings(IniFile: TCustomIniFile);
var
  I: integer;
begin
  for I:= 100 downto 1 do
  begin
    IWebcamBrightness[100 - I]   := '-' + IntToStr(I);
    IWebcamSaturation[100 - I]   := '-' + IntToStr(I);
  end;

  IWebcamBrightness[100]   := '0';
  IWebcamSaturation[100]   := '0';

  for I:= 1 to 100 do
  begin
    IWebcamBrightness[I + 100]   := '+' + IntToStr(I);
    IWebcamSaturation[I + 100]   := '+' + IntToStr(I);
  end;

  for I:= 180 downto 1 do
    IWebcamHue[180 - I]   := '-' + IntToStr(I);

  IWebcamHue[180]   := '0';

  for I:= 1 to 180 do
    IWebcamHue[I + 180]   := '+' + IntToStr(I);

end;

(**
 * Extracts an index of a key that is surrounded by a Prefix/Suffix pair.
 * Example: ExtractKeyIndex('MyKey[1]', '[', ']') will return 1.
 *)
function TIni.ExtractKeyIndex(const Key, Prefix, Suffix: string): integer;
var
  Value: string;
  Start: integer;
  PrefixPos, SuffixPos: integer;
begin
  Result := -1;

  PrefixPos := Pos(Prefix, Key);
  if (PrefixPos <= 0) then
    Exit;
  SuffixPos := Pos(Suffix, Key);
  if (SuffixPos <= 0) then
    Exit;

  Start := PrefixPos + Length(Prefix);

  // copy all between prefix and suffix
  Value  := Copy(Key, Start, SuffixPos - Start);
  Result := StrToIntDef(Value, -1);
end;

(**
 * Finds the maximum key-index in a key-list.
 * The indexes of the list are surrounded by Prefix/Suffix,
 * e.g. MyKey[1] (Prefix='[', Suffix=']')
 *)
function TIni.GetMaxKeyIndex(Keys: TStringList; const Prefix, Suffix: string): integer;
var
  i:        integer;
  KeyIndex: integer;
begin
  Result := -1;

  for i := 0 to Keys.Count-1 do
  begin
    KeyIndex := ExtractKeyIndex(Keys[i], Prefix, Suffix);
    if (KeyIndex > Result) then
      Result := KeyIndex;
  end;
end;

(**
 * Reads the property IniSeaction:IniProperty from IniFile and
 * finds its corresponding index in SearchArray.
 * If SearchArray does not contain the property value, the default value is
 * returned.
 *)
function TIni.ReadArrayIndex(const SearchArray: array of UTF8String; IniFile: TCustomIniFile;
    IniSection: string; IniProperty: string; Default: integer; CaseInsensitive: boolean = false): integer;
begin
  Result := ReadArrayIndex(SearchArray, IniFile, IniSection, IniProperty, Default, '', CaseInsensitive);
end;

function TIni.ReadArrayIndex(const SearchArray: array of UTF8String; IniFile: TCustomIniFile;
          IniSection: string; IniProperty: string; Default: integer; DefaultValue: UTF8String; CaseInsensitive: boolean = false): integer;
var
  StrValue: string;
begin
  StrValue := IniFile.ReadString(IniSection, IniProperty, '');
  Result := GetArrayIndex(SearchArray, StrValue, CaseInsensitive);
  if (Result < 0) then
  begin
    if (Default = IGNORE_INDEX) and (not UCommon.Equals(StrValue, DefaultValue, not CaseInsensitive)) then
    begin
      // prioritize default string value
      Result := GetArrayIndex(SearchArray, DefaultValue, CaseInsensitive);
    end;

    if (Result < 0) or (Result > High(SearchArray)) then Result := Default;
  end;
end;

procedure TIni.LoadInputDeviceCfg(IniFile: TMemIniFile);
var
  DeviceCfg:    PInputDeviceConfig;
  DeviceIndex:  integer;
  ChannelCount: integer;
  ChannelIndex: integer;
  PlayerNumber: integer;
  RecordKeys:   TStringList;
  i:            integer;
begin
  RecordKeys := TStringList.Create();

  // read all record-keys for filtering
  IniFile.ReadSection('Record', RecordKeys);

  SetLength(InputDeviceConfig, 0);

  for i := 0 to RecordKeys.Count-1 do
  begin
    // find next device-name
    DeviceIndex := ExtractKeyIndex(RecordKeys[i], 'DeviceName[', ']');
    if (DeviceIndex >= 0) then
    begin
      if not IniFile.ValueExists('Record', Format('DeviceName[%d]', [DeviceIndex])) then
        Continue;

      // resize list
      SetLength(InputDeviceConfig, Length(InputDeviceConfig)+1);

      // read an input device's config.
      // Note: All devices are appended to the list whether they exist or not.
      //   Otherwise an external device's config will be lost if it is not
      //   connected (e.g. singstar mics or USB-Audio devices).
      DeviceCfg := @InputDeviceConfig[High(InputDeviceConfig)];
      DeviceCfg.Name := IniFile.ReadString('Record', Format('DeviceName[%d]', [DeviceIndex]), '');
      DeviceCfg.Latency := IniFile.ReadInteger('Record', Format('Latency[%d]', [DeviceIndex]), LATENCY_AUTODETECT);

      // find the largest channel-number of the current device in the ini-file
      ChannelCount := GetMaxKeyIndex(RecordKeys, 'Channel', Format('[%d]', [DeviceIndex]));
      if (ChannelCount < 0) then
        ChannelCount := 0;

      SetLength(DeviceCfg.ChannelToPlayerMap, ChannelCount);

      // read channel-to-player mapping for every channel of the current device
      // or set non-configured channels to no player (=0).
      for ChannelIndex := 0 to High(DeviceCfg.ChannelToPlayerMap) do
      begin
        PlayerNumber :=
          IniFile.ReadInteger('Record', Format('Channel%d[%d]', [ChannelIndex+1, DeviceIndex]), CHANNEL_OFF);
        if (PlayerNumber < 1) or (PlayerNumber > IMaxPlayerCount) then
          PlayerNumber := CHANNEL_OFF;
        DeviceCfg.ChannelToPlayerMap[ChannelIndex] := PlayerNumber;
      end;
    end;
  end;

  RecordKeys.Free();

  // MicBoost
  MicBoost := ReadArrayIndex(IMicBoost, IniFile, 'Record', 'MicBoost', IGNORE_INDEX, 'Off');
  // Threshold
  ThresholdIndex := ReadArrayIndex(IThreshold, IniFile, 'Record', 'Threshold', 1);
end;

procedure TIni.SaveInputDeviceCfg(IniFile: TIniFile);
var
  DeviceIndex:  integer;
  ChannelIndex: integer;
  PlayerNumber: integer;
begin
  for DeviceIndex := 0 to High(InputDeviceConfig) do
  begin
    // DeviceName
    IniFile.WriteString('Record', Format('DeviceName[%d]', [DeviceIndex+1]),
                        InputDeviceConfig[DeviceIndex].Name);
    IniFile.WriteInteger('Record', Format('Latency[%d]', [DeviceIndex+1]),
                        InputDeviceConfig[DeviceIndex].Latency);

    // Channel-to-Player Mapping
    for ChannelIndex := 0 to High(InputDeviceConfig[DeviceIndex].ChannelToPlayerMap) do
    begin
      PlayerNumber := InputDeviceConfig[DeviceIndex].ChannelToPlayerMap[ChannelIndex];
      if (PlayerNumber >= 1) and (PlayerNumber <= IMaxPlayerCount) then
      begin
        IniFile.WriteInteger('Record',
            Format('Channel%d[%d]', [ChannelIndex+1, DeviceIndex+1]),
            PlayerNumber);
      end
      else
      begin
        IniFile.DeleteKey('Record',
            Format('Channel%d[%d]', [ChannelIndex+1, DeviceIndex+1]));
      end;
    end;
  end;

  // MicBoost
  IniFile.WriteString('Record', 'MicBoost', IMicBoost[MicBoost]);
  // Threshold
  IniFile.WriteString('Record', 'Threshold', IThreshold[ThresholdIndex]);
end;

procedure TIni.LoadPaths(IniFile: TCustomIniFile);
var
  PathStrings: TStringList;
  I:           integer;
begin
  PathStrings := TStringList.Create;
  IniFile.ReadSection('Directories', PathStrings);

  // Load song-paths
  for I := 0 to PathStrings.Count-1 do
  begin
    if (Pos('SONGDIR', UpperCase(PathStrings[I])) = 1) then
    begin
      AddSongPath(Path(IniFile.ReadString('Directories', PathStrings[I], '')), false);
    end;
  end;

  PathStrings.Free;
end;

procedure TIni.LoadThemes(IniFile: TCustomIniFile);
begin
  // No Theme Found
  if (Length(ITheme) = 0) then
  begin
    Log.CriticalError('Could not find any valid Themes.');
  end;

  Theme := ReadArrayIndex(ITheme, IniFile, 'Themes', 'Theme', IGNORE_INDEX, DEFAULT_THEME, true);
  if (Theme = -1) then
    Theme := 0;

  // Skin
  Skin.onThemeChange;

  SkinNo := ReadArrayIndex(ISkin, IniFile, 'Themes', 'Skin', UThemes.Theme.Themes[Theme].DefaultSkin);

  { there may be a not existing skin in the ini file
    e.g. due to manual edit or corrupted file.
    in this case we load the first Skin }
  if SkinNo = -1 then
    SkinNo := 0;

  // Color
  Color := ReadArrayIndex(IColor, IniFile, 'Themes', 'Color', Skin.GetDefaultColor(SkinNo));
end;

function GetDisplayNames: TDisplayNames;
var
  I: integer;
  Name: PAnsiChar;
begin
  Result := nil;
  SetLength(Result, Max(0, SDL_GetNumVideoDisplays));
  for I := 0 to High(Result) do
  begin
    Name := SDL_GetDisplayName(I);
    if Name <> nil then Result[I] := StrPas(Name);
  end;
end;

function TIni.GetDisplayAssignments(const Names: TDisplayNames): TDisplayRoles;
begin
  Result := ReadDisplayRoles(DisplayRoles, DisplayRoleNames, Names);
  if Assigned(Params) and (Params.LegacyScreens > 0) then
    Result := LegacyDisplayRoles(Length(Names), DisplayForRole(Result, drPlayer1), Params.LegacyScreens);
end;

procedure TIni.LoadDisplayAssignments(IniFile: TCustomIniFile; const Names: TDisplayNames);
var
  X, Y, I, Primary, Players, Count: integer;
  Bounds: TSDL_Rect;
begin
  DisplayRoles := IniFile.ReadString('Graphics', 'DisplayRoles', '');
  DisplayRoleNames := ReadDisplayNames(IniFile.ReadString('Graphics', 'DisplayRoleNames', ''));
  if Length(DisplayRoleNames) = 0 then DisplayRoleNames := Names;
  if DisplayRoles <> '' then Exit;

  Players := IniFile.ReadInteger('Graphics', 'Screens', 1);
  X := IniFile.ReadInteger('Graphics', 'PositionX', 0);
  Y := IniFile.ReadInteger('Graphics', 'PositionY', 0);
  Primary := 0;
  for I := 0 to High(Names) do
    if (SDL_GetDisplayBounds(I, @Bounds) = 0) and
       (X >= Bounds.x) and (Int64(X) - Bounds.x < Bounds.w) and
       (Y >= Bounds.y) and (Int64(Y) - Bounds.y < Bounds.h) then
    begin
      Primary := I;
      Break;
    end;
  Count := Max(Length(Names), 1);
  // Keep the second role in the saved config if its display is disconnected.
  if Players = 2 then Count := Max(Count, 2);
  DisplayRoles := WriteDisplayRoles(LegacyDisplayRoles(Count, Primary, Players));
end;

procedure TIni.WriteDisplayAssignments(IniFile: TCustomIniFile);
begin
  IniFile.WriteString('Graphics', 'DisplayRoles', DisplayRoles);
  IniFile.WriteString('Graphics', 'DisplayRoleNames', WriteDisplayNames(DisplayRoleNames));
  IniFile.DeleteKey('Graphics', 'Screens');
  IniFile.DeleteKey('Graphics', 'Split');
  IniFile.DeleteKey('Graphics', 'PositionX');
  IniFile.DeleteKey('Graphics', 'PositionY');
end;

procedure TIni.LoadScreenModes(IniFile: TCustomIniFile);

  // swap two strings
  procedure swap(var s1, s2: UTF8String);
  var
    s3: string;
  begin
    s3 := s1;
    s1 := s2;
    s2 := s3;
  end;

var
  I, Success, DisplayIndex:     integer;
  CurrentMode, ModeIter, MaxMode: TSDL_DisplayMode;
  CurrentRes, ResString: string;
  Names: TDisplayNames;
begin
  MaxFramerate := ReadArrayIndex(IMaxFramerate, IniFile, 'Graphics', 'MaxFramerate', IGNORE_INDEX, '60');
  MaxFramerateGet:= StrToInt(IMaxFramerate[MaxFramerate]);
  Names := GetDisplayNames;
  LoadDisplayAssignments(IniFile, Names);

  // FullScreen
  FullScreen := ReadArrayIndex(IFullScreen, IniFile, 'Graphics', 'FullScreen', IGNORE_INDEX, 'Borderless');

  // standard fallback resolutions
  SetLength(IResolution, 27);
  IResolution[0] := '640x480'; // VGA
  IResolution[1] := '720x480'; // SDTV 480i, EDTV 480p [TV]
  IResolution[2] := '720x576'; // SDTV 576i, EDTV 576p [TV]
  IResolution[3] := '768x576'; // SDTV 576i, EDTV 576p [TV]
  IResolution[4] := '800x600'; // SVGA
  IResolution[5] := '960x540'; // Quarter FHD
  IResolution[6] := '1024x768'; // XGA
  IResolution[7] := '1152x666';
  IResolution[8] := '1152x864'; // XGA+
  IResolution[9] := '1280x720'; // WXGA-H
  IResolution[10] := '1280x800'; // WXGA
  IResolution[11] := '1280x960'; // WXGA
  IResolution[12] := '1280x1024'; // SXGA
  IResolution[13] := '1366x768'; // HD
  IResolution[14] := '1400x1050'; // SXGA+
  IResolution[15] := '1440x900'; // WXGA+
  IResolution[16] := '1600x900'; // HD+
  IResolution[17] := '1600x1200'; // UXGA
  IResolution[18] := '1680x1050'; // WSXGA+
  IResolution[19] := '1920x1080'; // FHD
  IResolution[20] := '1920x1200'; // WUXGA
  IResolution[21] := '2048x1152'; // QWXGA
  IResolution[22] := '2560x1440'; // WQHD
  IResolution[23] := '2560x1600'; // WQXGA
  IResolution[24] := '3840x2160'; // 4K UHD
  IResolution[25] := '4096x2304'; // 4K
  IResolution[26] := '4096x3072'; // HXGA

  // Check if there are any modes available

  // retrieve currently used Video Display
  DisplayIndex := -1;
  MaxMode.h := 0; MaxMode.w := 0;
  CurrentMode.h := -1; CurrentMode.w := -1;
  for I := 0 to SDL_GetNumVideoDisplays() - 1 do
  begin
    Success := SDL_GetCurrentDisplayMode(I,  @CurrentMode);
    if Success = 0 then
    begin
      DisplayIndex := I;
      CurrentRes := BuildResolutionString(CurrentMode.w, CurrentMode.h);
      Break
    end;
  end;

  // retrieve available display modes, store into separate array
  if DisplayIndex >= 0 then
  begin
    for I := 0 to SDL_GetNumDisplayModes(DisplayIndex) - 1 do
    begin
      Success := SDL_GetDisplayMode(DisplayIndex, I, @ModeIter);
      if Success <> 0 then continue;

      ResString := BuildResolutionString(ModeIter.w, ModeIter.h);
      if GetArrayIndex(IResolutionFullScreen, ResString) < 0 then
      begin
        Log.LogStatus('Found Video Mode: ' + ResString, 'Video');
        SetLength(IResolutionFullScreen, Length(IResolutionFullScreen) + 1);
        IResolutionFullScreen[High(IResolutionFullScreen)] := ResString;

        if (ModeIter.w > MaxMode.w) or (ModeIter.h > ModeIter.h) then
        begin
          MaxMode := ModeIter;
        end;
      end;
    end;
  end;

  // if display modes are found, override fallback ones
  if Length(IResolutionFullScreen) > 0 then
  begin
    Log.LogStatus( 'Found resolutions: ' + IntToStr(Length(IResolutionFullScreen)), 'Video');
    IResolution := IResolutionFullScreen;

    // reverse order
    for I := 0 to (Length(IResolution) div 2) - 1 do swap(IResolution[I], IResolution[High(IResolution)-I]);
  end;

  // read fullscreen resolution and verify if possible
  ResString := IniFile.ReadString('Graphics', 'ResolutionFullscreen', CurrentRes);
  ResolutionFullscreen := GetArrayIndex(IResolutionFullScreen, ResString);

  // Check if there is a resolution configured, try using it
  ResString := IniFile.ReadString('Graphics', 'Resolution', '');
  if ResString = '' then
  begin
    ResString := CurrentRes; // either store desktop resolution or invalid which results into DEFAULT
  end;

  // check if stored resolution is valid
  Resolution := GetArrayIndex(IResolution, ResString);

  // if resolution cannot be found, check if is larger than max resolution
  if (Resolution < 0) and (MaxMode.w > 0) and (MaxMode.h > 0) and
     (ParseResolutionString(ResString, ModeIter.w, ModeIter.h)) and
     ((ModeIter.w > MaxMode.w) or (ModeIter.h > MaxMode.h)) then
  begin
    Log.LogInfo(Format('Exceeding resoluton found (%s). Reverting to standard resolution.', [ResString]), 'Video');
    ResString := CurrentRes;
    Resolution := GetArrayIndex(IResolution, ResString);
  end;

  // append unknown mode to list
  if (Resolution = -1) and (Length(ResString) >= 3) then
  begin
    SetLength(IResolution, Length(IResolution) + 1);
    IResolution[High(IResolution)] := ResString;
    Resolution := High(IResolution);

    // store also as custom resolution to eventually remove it upon window size change
    SetLength(IResolutionCustom, Length(IResolutionCustom) + 1);
    IResolutionCustom[High(IResolutionCustom)] := ResString;
  end;

  if (Length(IResolution) = 0) or (Resolution < 0) then
  begin
    // if no modes were set, then failback to DEFAULT_RESOLUTION (800x600)
    // as per http://sourceforge.net/forum/message.php?msg_id=4544965
    // THANKS : linnex at users.sourceforge.net
    SetLength(IResolution, Length(IResolution) + 1);
    IResolution[High(IResolution)] := DEFAULT_RESOLUTION;
    Resolution := GetArrayIndex(IResolution, DEFAULT_RESOLUTION);
    if Resolution < 0 then Resolution := 0;

    Log.LogStatus( Format('No video mode found! Default to: %s ', [IResolution[Resolution]]), 'Video');
    FullScreen := 0; // default to fullscreen OFF in this case
  end;
end;

function TIni.InitializePianoKeyArray(const Values: array of Cardinal): TPianoKeyArray;
var
  i: Integer;
begin
  Result := nil;
  SetLength(Result, Length(Values));
  for i := Low(Values) to High(Values) do
    Result[i] := Values[i];
end;

procedure TIni.NormalizeRemoteBridgeViews;
var View: TCompanionView;
begin
  if RemoteBridgeViews[RemoteBridgeDefaultView] <> 0 then Exit;
  for View := Low(TCompanionView) to High(TCompanionView) do
    if RemoteBridgeViews[View] <> 0 then
    begin
      RemoteBridgeDefaultView := View;
      Exit;
    end;
  RemoteBridgeViews[cvFull] := 1;
  RemoteBridgeDefaultView := cvFull;
end;

function TIni.RemoteBridgeViewPolicy: LongInt;
var View: TCompanionView;
begin
  Result := Ord(RemoteBridgeDefaultView) shl 3;
  for View := Low(TCompanionView) to High(TCompanionView) do
    if RemoteBridgeViews[View] <> 0 then Result := Result or (1 shl Ord(View));
end;

procedure TIni.LoadSlotDelays(IniFile: TMemIniFile);
var
  I: integer;
  Key: string;
  Migrate: boolean;
begin
  Migrate := IniFile.SectionExists('PlayerDelay');
  for I := 0 to High(SlotDelay) do
  begin
    Key := 'P' + IntToStr(I + 1);
    if Migrate and IniFile.ValueExists('PlayerDelay', Key) and
        not IniFile.ValueExists('SlotDelay', Key) then
      IniFile.WriteString('SlotDelay', Key, IniFile.ReadString('PlayerDelay', Key, ''));
    SlotDelay[I] := IniFile.ReadInteger('SlotDelay', Key, 0);
  end;

  if Migrate then
  begin
    IniFile.EraseSection('PlayerDelay');
    try
      IniFile.UpdateFile;
    except
      on E: Exception do
        Log.LogError('Could not migrate microphone trims: ' + E.Message, 'Ini');
    end;
  end;
end;

procedure TIni.Load();
var
  IniFile: TMemIniFile;
  I:       integer;
  NoteType: TNoteType;
  IShowWebScore: array of UTF8String;
  KeysLow: string;
  KeysHigh: string;
  ReadPianoKeysLow: TPianoKeyArray;
  ReadPianoKeysHigh: TPianoKeyArray;
  View: TCompanionView;
  LegacyWebApp: string;

  function ReadVolumePercent(const Section, Key: string; DefaultValue: integer): integer;
  var
    RawValue: UTF8String;
    NumericValue: integer;
    Parsed: boolean;
    OldIndex: integer;
  begin
    Result := DefaultValue;

    if not IniFile.ValueExists(Section, Key) then
      Exit;

    RawValue := Trim(IniFile.ReadString(Section, Key, IntToStr(DefaultValue)));
    Parsed := TryStrToInt(RawValue, NumericValue);
    if (not Parsed) and (Length(RawValue) > 0) and (RawValue[Length(RawValue)] = '%') then
    begin
      Delete(RawValue, Length(RawValue), 1);
      Parsed := TryStrToInt(RawValue, NumericValue);
    end;

    if Parsed then
      Result := NumericValue
    else
    begin
      OldIndex := ReadArrayIndex(IPreviewVolume, IniFile, Section, Key, -1);
      if OldIndex >= 0 then
        Result := Round(IPreviewVolumeVals[OldIndex] * 100)
      else
        Result := DefaultValue;
    end;

    if Result < 0 then
      Result := 0
    else if Result > 100 then
      Result := 100;
  end;


begin
  InitializePlayerOptionArrays;
  LoadFontFamilyNames;
  ILyricsFont := FontFamilyNames;

  if (Params.ConfigFile.IsSet) then
    FileName := Params.ConfigFile
  else
    FileName := Platform.GetGameUserPath().Append('config.ini');

  Log.LogStatus('Using config : ' + FileName.ToNative, 'Ini');
  IniFile := TMemIniFile.Create(FileName.ToNative);

  for I := 0 to High(Name) do
  begin
    // Name
    Name[I] := IniFile.ReadString('Name', 'P'+IntToStr(I+1), 'Player'+IntToStr(I+1));
    // Color Player
    PlayerColor[I] := IniFile.ReadInteger('PlayerColor', 'P'+IntToStr(I+1), GetDefaultPlayerColor(I));
    // Initialize session sing colors from the saved player colors so they are usable before the first song
    SingColor[I] := PlayerColor[I];
    // Avatar Player
    PlayerAvatar[I] := IniFile.ReadString('PlayerAvatar', 'P'+IntToStr(I+1), '');
    // Level Player
    PlayerLevel[I] := IniFile.ReadInteger('PlayerLevel', 'P'+IntToStr(I+1), 1);
  end;
  LoadSlotDelays(IniFile);

  // Color Team
  for I := 0 to 2 do
    TeamColor[I] := IniFile.ReadInteger('TeamColor', 'T'+IntToStr(I+1), I + 1);

  // Templates for Names Mod
  for I := 0 to 2 do
    NameTeam[I] := IniFile.ReadString('NameTeam', 'T'+IntToStr(I+1), 'Team'+IntToStr(I+1));
  for I := 0 to High(NameTemplate) do
    NameTemplate[I] := IniFile.ReadString('NameTemplate', 'Name'+IntToStr(I+1), 'Template'+IntToStr(I+1));

  // Players
  Players := ReadArrayIndex(IPlayers, IniFile, 'Game', 'Players', 0);
  SetupLocalPlayers := EnsureRange(IniFile.ReadInteger('Game', 'LocalPlayers', -1),
    -1, IMaxPlayerCount);

  // Difficulty
  Difficulty := ReadArrayIndex(IDifficulty, IniFile, 'Game', 'Difficulty', IGNORE_INDEX, 'Medium');

  // Language
  Language := ReadArrayIndex(ILanguage, IniFile, 'Game', 'Language', IGNORE_INDEX, 'English');
  if Language < 0 then Language := GetArrayIndex(ILanguage, 'English'); // Default to english
  if Language < 0 then Language := 0; // Default to first available

  // SongMenu
  SongMenu := ReadArrayIndex(ISongMenuMode, IniFile, 'Game', 'SongMenu', Ord(smRoulette));

  // Tabs
  Tabs := ReadArrayIndex(ITabs, IniFile, 'Game', 'Tabs', 0);
  FolderFiltering := ReadArrayIndex(IFolderModes, IniFile, 'Game', 'FolderFiltering', 2);
  FolderDisplay := ReadArrayIndex(IFolderModes, IniFile, 'Game', 'FolderDisplay', Tabs);
  Tabs := Ord(FolderDisplay > 0);
  TabsAtStartup := Tabs;	//Tabs at Startup fix

  // Song Sorting
  Sorting := ReadArrayIndex(ISorting, IniFile, 'Game', 'Sorting', Ord(sArtist));

  // Show Score
  ShowScores := ReadArrayIndex(IShowScores, IniFile, 'Game', 'ShowScores', IGNORE_INDEX, 'On');

  AVDelay := IniFile.ReadInteger('Game', 'AVDelay', 0);

  MicDelay := IniFile.ReadInteger('Game', 'MicDelay', 140);
  RemoteBridgeEnabled := ReadArrayIndex(ITabs, IniFile, 'RemoteBridge', 'Enabled', DEFAULT_REMOTE_BRIDGE_ENABLED);
  if (RemoteBridgeEnabled < 0) then
    RemoteBridgeEnabled := DEFAULT_REMOTE_BRIDGE_ENABLED;
  RemoteBridgeServerUrl := Trim(IniFile.ReadString('RemoteBridge', 'ServerUrl', DEFAULT_REMOTE_BRIDGE_SERVER_URL));
  if (RemoteBridgeServerUrl = '') then
    RemoteBridgeServerUrl := DEFAULT_REMOTE_BRIDGE_SERVER_URL;
  LegacyWebApp := Trim(IniFile.ReadString('RemoteBridge', 'WebApp', ''));
  if LegacyWebApp = '' then LegacyWebApp := GetEnvironmentVariable('USDX_REMOTE_WEB_APP');
  RemoteBridgeDefaultView := CompanionViewFromName(Trim(
    IniFile.ReadString('RemoteBridge', 'DefaultView', LegacyWebApp)));
  for View := Low(TCompanionView) to High(TCompanionView) do
    RemoteBridgeViews[View] := Ord(IniFile.ReadBool('RemoteBridge', 'View_' + CompanionViewNames[View], true));
  NormalizeRemoteBridgeViews;

  // Read Users Info (Network)
  DataBase.ReadUsers;

  // Update Webs Scores
  DataBase.AddWebsite;

  // Webs Scores Path
  WebScoresPath := Path(IniFile.ReadString('Directories', 'WebScoresDir', IPath(WebsitePaths[0]).ToNative));
  if not(DirectoryExists(WebScoresPath.ToNative)) then
    WebScoresPath :=  WebsitePaths[0] as IPath;

  // ShowWebScore
  if (Length(DllMan.Websites) > 0) then
  begin
    SetLength(IShowWebScore, Length(DLLMan.Websites));
    for I:= 0 to High(DllMan.Websites) do
      IShowWebScore[I] := DllMan.Websites[I].Name;
    ShowWebScore := ReadArrayIndex(IShowWebScore, IniFile, 'Game', 'ShowWebScore', 0);
    if (ShowWebScore = -1) then
      ShowWebScore := 0;
  end;

  // Debug
  RecentNames := LoadRecentNames(IniFile);
  RecentTeamNames := LoadRecentNames(IniFile, 'RecentTeamNames');
  ContinuousMode := EnsureRange(IniFile.ReadInteger('Playback', 'Continuous', 0), 0, 1);
  for I := 0 to 1 do
  begin
    with PlaybackProfiles[I] do
    begin
      RepeatSelection := EnsureRange(IniFile.ReadInteger('Playback' + IntToStr(I), 'Repeat', 0), 0, 1);
      PlayerTime := EnsureRange(IniFile.ReadInteger('Playback' + IntToStr(I), 'PlayerSetup', 1), 0, 8);
      ResultTime := EnsureRange(IniFile.ReadInteger('Playback' + IntToStr(I), 'Results', I), 0, 8);
      HighScoreTime := EnsureRange(IniFile.ReadInteger('Playback' + IntToStr(I), 'HighScores', I), 0, 8);
      SongDisplay := EnsureRange(IniFile.ReadInteger('Playback' + IntToStr(I), 'SongDisplay', 0), 0, 3);
      SingingDisplay := EnsureRange(IniFile.ReadInteger('Playback' + IntToStr(I), 'SingingDisplay', 0), 0, 4);
    end;
  end;
  AgeCountry := UpperCase(Trim(IniFile.ReadString('Game', 'AgeCountry', SystemAgeRegion)));
  Debug := ReadArrayIndex(IDebug, IniFile, 'Game', 'Debug', 0);

  LoadScreenModes(IniFile);

  LoadWebcamSettings(IniFile);

  // TextureSize (aka CachedCoverSize)
  TextureSize := ReadArrayIndex(ITextureSize, IniFile, 'Graphics', 'TextureSize', IGNORE_INDEX, '256');

  // Oscilloscope
  Oscilloscope := ReadArrayIndex(IOscilloscope, IniFile, 'Graphics', 'Oscilloscope', 1);

  // PitchTrace - extend the normal sung bars through gaps, including
  // the gaps between notes where the game normally draws nothing
  PitchTrace := ReadArrayIndex(IPitchTrace, IniFile, 'Graphics', 'PitchTrace', 0);

  // Spectrum
  //Spectrum := ReadArrayIndex(ISpectrum, IniFile, 'Graphics', 'Spectrum', IGNORE_INDEX, 'Off');

  // Spectrograph
  //Spectrograph := ReadArrayIndex(ISpectrograph, IniFile, 'Graphics', 'Spectrograph', IGNORE_INDEX, 'Off');

  // MovieSize
  MovieSize := ReadArrayIndex(IMovieSize, IniFile, 'Graphics', 'MovieSize', 2);

  // VideoPreview
  VideoPreview := ReadArrayIndex(IVideoPreview, IniFile, 'Graphics', 'VideoPreview', 1);

  // VideoEnabled
  VideoEnabled := ReadArrayIndex(IVideoEnabled, IniFile, 'Graphics', 'VideoEnabled', 1);

  PreferredCodecNames := IniFile.ReadString('Graphics', 'PreferredCodecs', '');
{$IFDEF UseMpvVideo}
  VideoBackend := LowerCase(IniFile.ReadString('Graphics', 'VideoBackend', 'ffmpeg'));
  if (VideoBackend <> 'ffmpeg') and (VideoBackend <> 'mpv') then
  begin
    Log.LogError('Unknown VideoBackend; using ffmpeg', 'TIni.Load');
    VideoBackend := 'ffmpeg';
  end;
  VideoHardwareDecoding := LowerCase(IniFile.ReadString('Graphics', 'VideoHardwareDecoding', 'auto'));
  if (VideoHardwareDecoding <> 'auto') and (VideoHardwareDecoding <> 'no') then
  begin
    Log.LogError('Unknown VideoHardwareDecoding; using auto', 'TIni.Load');
    VideoHardwareDecoding := 'auto';
  end;
{$ENDIF}

  ClickSound := ReadArrayIndex(IClickSound, IniFile, 'Sound', 'ClickSound', IGNORE_INDEX, 'Original');
  SynthTone := ReadArrayIndex(ISynthTone, IniFile, 'Sound', 'SynthTone', IGNORE_INDEX, 'Organ');

  // ClickAssist
  ClickAssist := ReadArrayIndex(IClickAssist, IniFile, 'Sound', 'ClickAssist', IGNORE_INDEX, 'Off');


  // SavePlayback
  SavePlayback := ReadArrayIndex(ISavePlayback, IniFile, 'Sound', 'SavePlayback', 0);

  // AudioOutputBufferSize
  AudioOutputBufferSizeIndex := ReadArrayIndex(IAudioOutputBufferSize, IniFile, 'Sound', 'AudioOutputBufferSize', 0);

  AudioVolume  := ReadVolumePercent('Sound', 'AudioVolume', 100);
  VocalsVolume := ReadVolumePercent('Sound', 'VocalsVolume', 100);
  LastPartialVocalsVolume := ReadVolumePercent('Sound', 'LastPartialVocalsVolume', 0);
  SfxVolume    := ReadVolumePercent('Sound', 'SfxVolume', 100);
  PreviewVolume := ReadVolumePercent('Sound', 'PreviewVolume', 30);
  BackgroundMusicVolume := ReadVolumePercent('Sound', 'BackgroundMusicVolume', 40);

  // ReplayGain
  ReplayGain := ReadArrayIndex(IReplayGain, IniFile, 'Sound', 'ReplayGain', 0);

  EndedSongAction := ReadArrayIndex(IEndedSongAction, IniFile, 'Sound', 'EndedSongAction', 0);

  //Preview Fading
  PreviewFading := ReadArrayIndex(IPreviewFading, IniFile, 'Sound', 'PreviewFading', 3);

  //AudioRepeat aka VoicePassthrough
  VoicePassthrough := ReadArrayIndex(IVoicePassthrough, IniFile, 'Sound', 'VoicePassthrough', 0);

  // Lyrics Font
  LyricsFont := ReadArrayIndex(ILyricsFont, IniFile, 'Lyrics', 'LyricsFont', 0);

  // Lyrics Style
  LyricsStyle := ReadArrayIndex(ILyricsStyleCompat, IniFile, 'Lyrics', 'LyricsStyle', -1);
  if (LyricsStyle = -1) then
    LyricsStyle := ReadArrayIndex(ILyricsStyle, IniFile, 'Lyrics', 'LyricsStyle', 2);

  // Lyrics Effect
  LyricsEffect := ReadArrayIndex(ILyricsEffect, IniFile, 'Lyrics', 'LyricsEffect', 2);

  GapCountdown := ReadArrayIndex(IGapCountdown, IniFile, 'Lyrics', 'GapCountdown', 0);

  // NoteLines
  NoteLines := ReadArrayIndex(INoteLines, IniFile, 'Lyrics', 'NoteLines', 1);

  // DefaultEncoding
  DefaultEncoding := ParseEncoding(IniFile.ReadString('Lyrics', 'Encoding', ''), encAuto);

  LoadThemes(IniFile);

  LoadInputDeviceCfg(IniFile);

  // LoadAnimation
  LoadAnimation := ReadArrayIndex(ILoadAnimation, IniFile, 'Advanced', 'LoadAnimation', IGNORE_INDEX, 'On');

  // ScreenFade
  ScreenFade := ReadArrayIndex(IScreenFade, IniFile, 'Advanced', 'ScreenFade', IGNORE_INDEX, 'On');

  // Visualizations
  // <mog> this could be of use later..
  //  VisualizerOption :=
  //    TVisualizerOption(GetEnumValue(TypeInfo(TVisualizerOption),
  //            IniFile.ReadString('Graphics', 'Visualization', 'Off')));
  // || VisualizerOption := TVisualizerOption(GetArrayIndex(IVisualizer, IniFile.ReadString('Graphics', 'Visualization', 'Off')));
  VisualizerOption := ReadArrayIndex(IVisualizer, IniFile, 'Graphics', 'Visualization', IGNORE_INDEX, 'Off');

{**
 * Background music
 *}
  BackgroundMusicOption := ReadArrayIndex(IBackgroundMusic, IniFile, 'Sound', 'BackgroundMusic', IGNORE_INDEX, 'On');

  // EffectSing
  EffectSing := ReadArrayIndex(IEffectSing, IniFile, 'Advanced', 'EffectSing', IGNORE_INDEX, 'On');

  // AskbeforeDel
  AskBeforeDel := ReadArrayIndex(IAskbeforeDel, IniFile, 'Advanced', 'AskbeforeDel', IGNORE_INDEX, 'On');

  // OnSongClick
  OnSongClick := ReadArrayIndex(IOnSongClick, IniFile, 'Advanced', 'OnSongClick', IGNORE_INDEX, 'Sing');

  // PartyPopup
  PartyPopup := ReadArrayIndex(IPartyPopup, IniFile, 'Advanced', 'PartyPopup', IGNORE_INDEX, 'On');
  PartyHighscores := ReadArrayIndex(IPartyHighscores, IniFile, 'Party', 'Highscores', IGNORE_INDEX, 'Nothing');

  // SingScores
  SingScores := ReadArrayIndex(ISingScores, IniFile, 'Advanced', 'SingScores', IGNORE_INDEX, 'On');

  // DuetScores
  DuetScores := ReadArrayIndex(IDuetScores, IniFile, 'Advanced', 'DuetScores', IGNORE_INDEX, 'Separate');
  if SameText(IniFile.ReadString('Advanced', 'DuetScores', ''), 'On') then
    DuetScores := 1;

  // TopScores
  TopScores := ReadArrayIndex(ITopScores, IniFile, 'Advanced', 'TopScores', IGNORE_INDEX, 'Player');

  // Last list length selected on the high-score screen
  HighScoreScreenAllDifficulties := IniFile.ReadBool(
    'Advanced', 'HighScoreScreenAllDifficulties', false);
  HighScoreScreenEntries := IniFile.ReadInteger(
    'Advanced', 'HighScoreScreenEntries', DEFAULT_HIGH_SCORE_SCREEN_ENTRIES);
  if (HighScoreScreenEntries < MIN_HIGH_SCORE_SCREEN_ENTRIES) then
    HighScoreScreenEntries := MIN_HIGH_SCORE_SCREEN_ENTRIES
  else if (HighScoreScreenEntries > MAX_HIGH_SCORE_SCREEN_ENTRIES) then
    HighScoreScreenEntries := MAX_HIGH_SCORE_SCREEN_ENTRIES;

  for NoteType := Low(TNoteType) to High(TNoteType) do
    ScoreFactor[NoteType] := EnsureRange(
      IniFile.ReadInteger('Scoring', ScoreFactorName[NoteType],
        StandardScoreFactor[NoteType]), 0, MaxScoreFactor);

  StatPeriod := IniFile.ReadInteger('Advanced', 'StatPeriod', 0);
  if (StatPeriod < 0) or (StatPeriod > 4) then
    StatPeriod := 0;

  // StatDetailCount
  StatDetailCount := IniFile.ReadInteger('Advanced', 'StatDetailCount', 0);

  // SyncTo
  SyncTo := ReadArrayIndex(ISyncTo, IniFile, 'Advanced', 'SyncTo', Ord(stMusic));

  SongKeyboard := ReadArrayIndex(ISongKeyboard, IniFile, 'Controller', 'SongKeyboard', 0);

  // Joypad
  Joypad := ReadArrayIndex(IJoypad, IniFile, 'Controller', 'Joypad', 0);

  // SingTimebarMode
  SingTimebarMode := ReadArrayIndex(ISingTimebarMode, IniFile, 'Advanced', 'SingTimebarMode', IGNORE_INDEX, 'Remaining');

  // WebCam
  WebCamID := IniFile.ReadInteger('Webcam', 'ID', 0);
  WebCamResolution := ReadArrayIndex(IWebcamResolution, IniFile, 'Webcam', 'Resolution', IGNORE_INDEX, '320x240');
  if (WebCamResolution = -1) then
    WebcamResolution := 2;
  WebCamFPS := ReadArrayIndex(IWebcamFPS, IniFile, 'Webcam', 'FPS', 4);
  WebCamFlip := ReadArrayIndex(IWebcamFlip, IniFile, 'Webcam', 'Flip', IGNORE_INDEX, 'On');
  WebCamBrightness := ReadArrayIndex(IWebcamBrightness, IniFile, 'Webcam', 'Brightness', IGNORE_INDEX, '0');
  WebCamSaturation := ReadArrayIndex(IWebcamSaturation, IniFile, 'Webcam', 'Saturation', IGNORE_INDEX, '0');
  WebCamHue := ReadArrayIndex(IWebcamHue, IniFile, 'Webcam', 'Hue', IGNORE_INDEX, '0');
  WebCamEffect := IniFile.ReadInteger('Webcam', 'Effect', 0);

  // default values
  PianoKeysLow := InitializePianoKeyArray([60, 97, 121, 115, 120, 100, 99, 118, 103, 98, 104, 110, 109, 107, 44, 108, 46, 246, 45]);
  PianoKeysHigh := InitializePianoKeyArray([49, 113, 50, 119, 51, 101, 114, 53, 116, 54, 122, 117, 56, 105, 57, 111, 48, 112, 252, 96, 43]);
  // read from config if available
  KeysLow := IniFile.ReadString('KeyBindings', 'PianoKeysLow', '');
  KeysHigh := IniFile.ReadString('KeyBindings', 'PianoKeysHigh', '');
  ReadPianoKeysLow := SplitStringToIntArray(KeysLow);
  ReadPianoKeysHigh := SplitStringToIntArray(KeysHigh);
  // only use config if it matches the expected lengths
  if Length(ReadPianoKeysLow) = 19 then
    PianoKeysLow := ReadPianoKeysLow;
  if Length(ReadPianoKeysHigh) = 21 then
    PianoKeysHigh := ReadPianoKeysHigh;

  LoadPaths(IniFile);

  TranslateOptionValues;

  IniFile.Free;
end;

procedure TIni.Save;
var
  I: integer;
  View: TCompanionView;
  IniFile: TIniFile;
  NoteType: TNoteType;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.Save');

  try
  begin
    // Players
    IniFile.WriteString('Game', 'Players', IPlayers[Players]);

    // Difficulty
    IniFile.WriteString('Game', 'Difficulty', IDifficulty[Difficulty]);

    // Language
    IniFile.WriteString('Game', 'Language', ILanguage[Language]);

    // Tabs
    IniFile.WriteString('Game', 'FolderFiltering', IFolderModes[FolderFiltering]);
    IniFile.WriteString('Game', 'FolderDisplay', IFolderModes[FolderDisplay]);

    // SongMenu
    IniFile.WriteString('Game', 'SongMenu', ISongMenuMode[Ord(SongMenu)]);

    // Sorting
    IniFile.WriteString('Game', 'Sorting', ISorting[Sorting]);

    // Show Scores
    IniFile.DeleteKey('Game', 'StatisticsView');
    IniFile.WriteString('Game', 'ShowScores', IShowScores[ShowScores]);

    // Debug
    IniFile.WriteInteger('Playback', 'Continuous', ContinuousMode);
    for I := 0 to 1 do
      with PlaybackProfiles[I] do
      begin
        IniFile.WriteInteger('Playback' + IntToStr(I), 'Repeat', RepeatSelection);
        IniFile.WriteInteger('Playback' + IntToStr(I), 'PlayerSetup', PlayerTime);
        IniFile.WriteInteger('Playback' + IntToStr(I), 'Results', ResultTime);
        IniFile.WriteInteger('Playback' + IntToStr(I), 'HighScores', HighScoreTime);
        IniFile.WriteInteger('Playback' + IntToStr(I), 'SongDisplay', SongDisplay);
        IniFile.WriteInteger('Playback' + IntToStr(I), 'SingingDisplay', SingingDisplay);
      end;
    IniFile.WriteString('Game', 'AgeCountry', AgeCountry);
    IniFile.WriteString('Game', 'Debug', IDebug[Debug]);

    IniFile.WriteInteger('Game', 'AVDelay', AVDelay);
    IniFile.WriteInteger('Game', 'MicDelay', MicDelay);
    IniFile.WriteString('RemoteBridge', 'Enabled', ITabs[RemoteBridgeEnabled]);
    IniFile.WriteString('RemoteBridge', 'ServerUrl', RemoteBridgeServerUrl);
    for View := Low(TCompanionView) to High(TCompanionView) do
      IniFile.WriteBool('RemoteBridge', 'View_' + CompanionViewNames[View], RemoteBridgeViews[View] <> 0);
    IniFile.WriteString('RemoteBridge', 'DefaultView', CompanionViewNames[RemoteBridgeDefaultView]);

    // MaxFramerate
    IniFile.WriteString('Graphics', 'MaxFramerate', IMaxFramerate[MaxFramerate]);

    WriteDisplayAssignments(IniFile);

    // FullScreen
    IniFile.WriteString('Graphics', 'FullScreen', IFullScreen[FullScreen]);

    // Visualization
    IniFile.WriteString('Graphics', 'Visualization', IVisualizer[VisualizerOption]);

    // Resolution
    IniFile.WriteString('Graphics', 'Resolution', GetResolution);
    IniFile.WriteString('Graphics', 'ResolutionFullscreen', GetResolutionFullscreen);

    // TextureSize
    IniFile.WriteString('Graphics', 'TextureSize', ITextureSize[TextureSize]);

    // Oscilloscope
    IniFile.WriteString('Graphics', 'Oscilloscope', IOscilloscope[Oscilloscope]);

    // PitchTrace
    IniFile.WriteString('Graphics', 'PitchTrace', IPitchTrace[PitchTrace]);

    // Spectrum
    //IniFile.WriteString('Graphics', 'Spectrum', ISpectrum[Spectrum]);

    // Spectrograph
    //IniFile.WriteString('Graphics', 'Spectrograph', ISpectrograph[Spectrograph]);

    // Movie Size
    IniFile.WriteString('Graphics', 'MovieSize', IMovieSize[MovieSize]);

    // VideoPreview
    IniFile.WriteString('Graphics', 'VideoPreview', IVideoPreview[VideoPreview]);

    // VideoEnabled
    IniFile.WriteString('Graphics', 'VideoEnabled', IVideoEnabled[VideoEnabled]);
{$IFDEF UseMpvVideo}
    IniFile.WriteString('Graphics', 'VideoBackend', VideoBackend);
    IniFile.WriteString('Graphics', 'VideoHardwareDecoding', VideoHardwareDecoding);
{$ENDIF}

    IniFile.WriteString('Sound', 'ClickSound', IClickSound[ClickSound]);
    IniFile.WriteString('Sound', 'SynthTone', ISynthTone[SynthTone]);

    // ClickAssist
    IniFile.WriteString('Sound', 'ClickAssist', IClickAssist[ClickAssist]);

    IniFile.DeleteKey('Sound', 'BeatClick');

    // ReplayGain
    IniFile.WriteString('Sound', 'ReplayGain', IReplayGain[ReplayGain]);

    // AudioOutputBufferSize
    IniFile.WriteString('Sound', 'AudioOutputBufferSize', IAudioOutputBufferSize[AudioOutputBufferSizeIndex]);

    // Background music
    IniFile.WriteString('Sound', 'BackgroundMusic', IBackgroundMusic[BackgroundMusicOption]);

    // Volume Settings
    IniFile.WriteInteger('Sound', 'AudioVolume', AudioVolume);
    IniFile.WriteInteger('Sound', 'VocalsVolume', VocalsVolume);
    IniFile.WriteInteger('Sound', 'LastPartialVocalsVolume', LastPartialVocalsVolume);
    IniFile.WriteInteger('Sound', 'SfxVolume', SfxVolume);
    IniFile.WriteInteger('Sound', 'BackgroundMusicVolume', BackgroundMusicVolume);
    IniFile.WriteInteger('Sound', 'PreviewVolume', PreviewVolume);

    IniFile.WriteString('Sound', 'EndedSongAction', IEndedSongAction[EndedSongAction]);

    // PreviewFading
    IniFile.WriteString('Sound', 'PreviewFading', IPreviewFading[PreviewFading]);

    // SavePlayback
    IniFile.WriteString('Sound', 'SavePlayback', ISavePlayback[SavePlayback]);

    // VoicePasstrough
    IniFile.WriteString('Sound', 'VoicePassthrough', IVoicePassthrough[VoicePassthrough]);

    // Lyrics Font
    IniFile.WriteString('Lyrics', 'LyricsFont', ILyricsFont[LyricsFont]);

    // Lyrics Style
    IniFile.WriteString('Lyrics', 'LyricsStyle', ILyricsStyle[LyricsStyle]);

    // Lyrics Effect
    IniFile.WriteString('Lyrics', 'LyricsEffect', ILyricsEffect[LyricsEffect]);

    IniFile.WriteString('Lyrics', 'GapCountdown', IGapCountdown[GapCountdown]);

    // NoteLines
    IniFile.WriteString('Lyrics', 'NoteLines', INoteLines[NoteLines]);

    //Encoding default
    IniFile.WriteString('Lyrics', 'Encoding', EncodingName(DefaultEncoding));

    // Theme
    IniFile.WriteString('Themes', 'Theme', ITheme[Theme]);

    // Skin
    IniFile.WriteString('Themes', 'Skin', ISkin[SkinNo]);

    // Color
    IniFile.WriteString('Themes', 'Color', IColor[Color]);

    SaveInputDeviceCfg(IniFile);

    //LoadAnimation
    IniFile.WriteString('Advanced', 'LoadAnimation', ILoadAnimation[LoadAnimation]);

    //EffectSing
    IniFile.WriteString('Advanced', 'EffectSing', IEffectSing[EffectSing]);

    //ScreenFade
    IniFile.WriteString('Advanced', 'ScreenFade', IScreenFade[ScreenFade]);

    //AskbeforeDel
    IniFile.WriteString('Advanced', 'AskbeforeDel', IAskbeforeDel[AskBeforeDel]);

    //OnSongClick
    IniFile.WriteString('Advanced', 'OnSongClick', IOnSongClick[OnSongClick]);

    //Party Popup
    IniFile.WriteString('Advanced', 'PartyPopup', IPartyPopup[PartyPopup]);
    IniFile.WriteString('Party', 'Highscores', IPartyHighscores[PartyHighscores]);

    //SingScores
    IniFile.WriteString('Advanced', 'SingScores', ISingScores[SingScores]);

    //DuetScores
    IniFile.WriteString('Advanced', 'DuetScores', IDuetScores[DuetScores]);

    //TopScores
    IniFile.WriteString('Advanced', 'TopScores', ITopScores[TopScores]);

    // Last list length selected on the high-score screen
    IniFile.WriteInteger('Advanced', 'HighScoreScreenEntries', HighScoreScreenEntries);
    IniFile.WriteBool('Advanced', 'HighScoreScreenAllDifficulties', HighScoreScreenAllDifficulties);

    for NoteType := Low(TNoteType) to High(TNoteType) do
      IniFile.WriteInteger('Scoring', ScoreFactorName[NoteType],
        ScoreFactor[NoteType]);

    IniFile.WriteInteger('Advanced', 'StatPeriod', StatPeriod);

    //StatDetailCount
    IniFile.WriteInteger('Advanced', 'StatDetailCount', StatDetailCount);

    //SyncTo
    IniFile.WriteString('Advanced', 'SyncTo', ISyncTo[SyncTo]);

    IniFile.WriteString('Controller', 'SongKeyboard', ISongKeyboard[SongKeyboard]);

    // Joypad
    IniFile.WriteString('Controller', 'Joypad', IJoypad[Joypad]);

    // Mouse

    // SingTimebarMode
    IniFile.WriteString('Advanced', 'SingTimebarMode', ISingTimebarMode[SingTimebarMode]);

    // Directories (add a template if section is missing)
    // Note: Value must be ' ' and not '', otherwise no key is generated on Linux
    if (not IniFile.SectionExists('Directories')) then
      IniFile.WriteString('Directories', 'SongDir1', ' ');

    if (not IniFile.ValueExists('Directories', 'WebScoresDir')) then
      IniFile.WriteString('Directories', 'WebScoresDir', ' ');

    IniFile.WriteString('KeyBindings', 'PianoKeysLow', MergeIntArrayToString(PianoKeysLow));
    IniFile.WriteString('KeyBindings', 'PianoKeysHigh', MergeIntArrayToString(PianoKeysHigh));
  end;
  finally
    IniFile.Free;
  end;
end;

procedure TIni.RememberUsedNames(const Values: array of UTF8String);
var I: integer;
begin
  // Preserve screen order when several names were used together.
  for I := High(Values) downto 0 do RememberRecentName(RecentNames, Values[I]);
end;

procedure TIni.RememberUsedTeamNames(const Values: array of UTF8String);
var I: integer;
begin
  for I := High(Values) downto 0 do RememberRecentName(RecentTeamNames, Values[I]);
end;

procedure TIni.SaveRecordingAssignments;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(FileName.ToNative, 'TIni.SaveRecordingAssignments');
  try
    SaveInputDeviceCfg(IniFile);
  finally
    IniFile.Free;
  end;
  // This write changes only capture assignments, not the names being edited.
  LastReadNames := FileAge(FileName.ToNative);
end;

procedure TIni.SaveNames;
var
  IniFile: TIniFile;
  I:       integer;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveNames');
  try
    SaveRecentNames(IniFile, RecentNames);
    SaveRecentNames(IniFile, RecentTeamNames, 'RecentTeamNames');
    //Name Templates for Names Mod
    for I := 0 to High(Name) do
      IniFile.WriteString('Name', 'P' + IntToStr(I+1), Name[I]);
    for I := 0 to High(NameTeam) do
      IniFile.WriteString('NameTeam', 'T' + IntToStr(I+1), NameTeam[I]);
    for I := 0 to High(NameTemplate) do
      IniFile.WriteString('NameTemplate', 'Name' + IntToStr(I+1), NameTemplate[I]);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveDelays(Slots: cardinal);
var
  IniFile: TIniFile;
  I: integer;
  PreviousAge, SavedAge: LongInt;
begin
  PreviousAge := FileAge(Filename.ToNative);
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveDelays');
  try
    for I := 0 to High(SlotDelay) do
      if (Slots and (cardinal(1) shl I)) <> 0 then
        IniFile.WriteInteger('SlotDelay', 'P' + IntToStr(I+1), SlotDelay[I]);
  finally
    IniFile.Free;
  end;
  SavedAge := FileAge(Filename.ToNative);
  if LastReadNames >= PreviousAge then LastReadNames := SavedAge;
  if LastReadDelays >= PreviousAge then LastReadDelays := SavedAge;
end;

procedure TIni.ReloadDelays;
var
  IniFile: TMemIniFile;
begin
  if not FileExists(Filename.ToNative) or (FileAge(Filename.ToNative) <= LastReadDelays) then
  begin
    Exit;
  end;
  LastReadDelays := FileAge(Filename.ToNative);
  IniFile := TMemIniFile.Create(Filename.ToNative);

  try
    LoadSlotDelays(IniFile);
  finally
    IniFile.Free;
  end;
end;

function TIni.ReloadNames: boolean;
var
  IniFile: TIniFile;
  I:       integer;
begin
  if not FileExists(Filename.ToNative) or (FileAge(Filename.ToNative) <= LastReadNames) then
  begin
    Result := false;
    Exit;
  end;
  LastReadNames := FileAge(Filename.ToNative);

  IniFile := TIniFile.Create(Filename.ToNative);

  //Name Templates for Names Mod
  for I := 0 to High(Name) do
    Name[I] := IniFile.ReadString('Name', 'P'+IntToStr(I+1), 'Player'+IntToStr(I+1));

  // Players
  Players := ReadArrayIndex(IPlayers, IniFile, 'Game', 'Players', 0);

  IniFile.Free;

  Result := true;
end;

procedure TIni.SaveLevel;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveLevel');
  try
    // Difficulty
    IniFile.WriteString('Game', 'Difficulty', IDifficulty[Difficulty]);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveShowWebScore;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveShowWebScore');
  try
    // ShowWebScore
    IniFile.WriteString('Game', 'ShowWebScore', DllMan.Websites[ShowWebScore].Name);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveHighScoreScreenSettings;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveHighScoreScreenSettings');
  try
    IniFile.WriteInteger('Advanced', 'HighScoreScreenEntries', HighScoreScreenEntries);
    IniFile.WriteBool('Advanced', 'HighScoreScreenAllDifficulties', HighScoreScreenAllDifficulties);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SavePlayerColors;

var
  IniFile: TIniFile;
  I: integer;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SavePlayerColors');
  try
    //Colors for Names Mod
    for I := 1 to IMaxPlayerCount do
      IniFile.WriteString('PlayerColor', 'P' + IntToStr(I), IntToStr(PlayerColor[I-1]));
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SavePlayerAvatars;
var
  IniFile: TIniFile;
  I: integer;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SavePlayerAvatars');
  try
    //Colors for Names Mod
    for I := 1 to IMaxPlayerCount do
      IniFile.WriteString('PlayerAvatar', 'P' + IntToStr(I), PlayerAvatar[I-1]);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SavePlayerLevels;
var
  IniFile: TIniFile;
  I: integer;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SavePlayerLevels');
  try
    for I := 1 to IMaxPlayerCount do
      IniFile.WriteInteger('PlayerLevel', 'P' + IntToStr(I), PlayerLevel[I-1]);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveTeamColors;
var
  IniFile: TIniFile;
  I: integer;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveTeamColors');
  try
    //Colors for Names Mod
    for I := 1 to 3 do
      IniFile.WriteString('TeamColor', 'T' + IntToStr(I), IntToStr(TeamColor[I-1]));
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveWebcamSettings;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveWebcamSettings');
  try
    // WebCam
    IniFile.WriteInteger('Webcam', 'ID', WebCamID);
    IniFile.WriteString('Webcam', 'Resolution', IWebcamResolution[WebcamResolution]);
    IniFile.WriteInteger('Webcam', 'FPS', StrToInt(IWebcamFPS[WebCamFPS]));

    IniFile.WriteString('Webcam', 'Flip', IWebcamFlip[WebcamFlip]);
    IniFile.WriteString('Webcam', 'Brightness', IWebcamBrightness[WebcamBrightness]);
    IniFile.WriteString('Webcam', 'Saturation', IWebcamSaturation[WebcamSaturation]);
    IniFile.WriteString('Webcam', 'Hue', IWebcamHue[WebcamHue]);
    IniFile.WriteInteger('Webcam', 'Effect', WebcamEffect);
  finally
    IniFile.Free;
  end;

end;

procedure TIni.SaveNumberOfPlayers;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveNumberOfPlayers');
  try
    // Players
    IniFile.WriteString('Game', 'Players', IPlayers[Players]);
    if SetupLocalPlayers >= 0 then
      IniFile.WriteInteger('Game', 'LocalPlayers', SetupLocalPlayers);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveStatDetailCount;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveStatDetailCount');
  try
    IniFile.WriteInteger('Advanced', 'StatDetailCount', StatDetailCount);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveDisplaySettings;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveDisplaySettings');
  try
    WriteDisplayAssignments(IniFile);
    IniFile.WriteString('Graphics', 'FullScreen', IFullScreen[FullScreen]);
    IniFile.WriteString('Graphics', 'Resolution', GetResolution);
    IniFile.WriteString('Graphics', 'ResolutionFullscreen', GetResolutionFullscreen);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveStatPeriod;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveStatPeriod');
  try
    IniFile.WriteInteger('Advanced', 'StatPeriod', StatPeriod);
  finally
    IniFile.Free;
  end;
end;

procedure TIni.SaveSingTimebarMode;
var
  IniFile: TIniFile;
begin
  IniFile := TSafeIniFile.Create(Filename.ToNative, 'TIni.SaveSingTimebarMode');
  try
    // Players
    IniFile.WriteString('Advanced', 'SingTimebarMode', ISingTimebarMode[SingTimebarMode]);
  finally
    IniFile.Free;
  end;
end;

function TIni.SetResolution(ResolutionString: string; RemoveCurrent: boolean; NoSave: boolean): boolean;
  var
    Index: integer;
    Dirty: boolean;
begin
  Result := false;
  Dirty := false;

  // check if current resolution is custom and then remove anyway (no matter what RemoveCurrent is set)
  if (Resolution >= 0) then
  begin
    Index := GetArrayIndex(IResolutionCustom, IResolution[Resolution]);
    if Index >= 0 then
    begin
      StringDeleteFromArray(IResolutionCustom, Index);
      StringDeleteFromArray(IResolution, Resolution);
    end;
  end;

  Index := GetArrayIndex(IResolution, ResolutionString);
  if not NoSave and (Resolution <> Index) then Dirty := true;
  if (Resolution >= 0) and (RemoveCurrent) then StringDeleteFromArray(IResolution, Resolution);
  if Index < 0 then
  begin
    SetLength(IResolution, Length(IResolution) + 1);
    IResolution[High(IResolution)] := ResolutionString;
    index := High(IResolution);
    Result := true;

    if GetArrayIndex(IResolutionCustom, ResolutionString) < 0 then
    begin
      SetLength(IResolutionCustom, Length(IResolutionCustom) + 1);
      IResolutionCustom[High(IResolutionCustom)] := ResolutionString;
    end;
  end;

  if SetResolution(index) and Dirty then
  begin
    Log.LogStatus('Resolution overridden to: ' + ResolutionString, 'Video');
    Save();
  end;
end;

function TIni.SetResolution(w,h: integer; RemoveCurrent: boolean; NoSave: boolean): boolean;
begin
  Result := SetResolution(BuildResolutionString(w, h), RemoveCurrent, NoSave);
end;

function TIni.SetResolution(index: integer): boolean;
begin
  Result := false;
  if (index >= 0) and (index < Length(IResolution)) then
  begin
      Resolution := index;
      Result := true;
  end;
end;

function TIni.GetResolution(): string;
begin
  if Resolution >= 0 then Result := IResolution[Resolution]
  else if Length(IResolution) = 0 then Result := DEFAULT_RESOLUTION
  else Result := IResolution[0];
end;

function TIni.GetResolution(out w,h: integer): string;
begin
  Result := GetResolution();
  ParseResolutionString(Result, w, h);
end;

function TIni.GetResolution(index: integer; out ResolutionString: string): boolean;
begin
  Result := false;
  if (index >= 0) and (index < Length(IResolution)) then
  begin
      ResolutionString := IResolution[index];
      Result := true;
  end;
end;

procedure TIni.SelectDesktopFullscreenResolution(DisplayIndex: integer);
var
  Desktop: TSDL_DisplayMode;
  DesktopResolution: UTF8String;
begin
  if (DisplayIndex < 0) or (SDL_GetDesktopDisplayMode(DisplayIndex, @Desktop) <> 0) then Exit;
  DesktopResolution := BuildResolutionString(Desktop.w, Desktop.h);
  ResolutionFullscreen := GetArrayIndex(IResolutionFullScreen, DesktopResolution);
  if ResolutionFullscreen >= 0 then Exit;

  ResolutionFullscreen := Length(IResolutionFullScreen);
  SetLength(IResolutionFullScreen, ResolutionFullscreen + 1);
  IResolutionFullScreen[ResolutionFullscreen] := DesktopResolution;
end;

function TIni.GetResolutionFullscreen(): string;
begin
  if ResolutionFullscreen >= 0 then Result := IResolutionFullScreen[ResolutionFullscreen]
  else if Length(IResolutionFullScreen) = 0 then Result := DEFAULT_RESOLUTION
  else Result := IResolutionFullScreen[0];
end;

function TIni.GetResolutionFullscreen(out w,h: integer): string;
begin
  Result := GetResolutionFullscreen();
  ParseResolutionString(Result, w, h);
end;

function TIni.GetResolutionFullscreen(index: integer; out ResolutionString: string): boolean;
begin
  Result := false;
  if (index >= 0) and (index < Length(IResolutionFullScreen)) then
  begin
      ResolutionString := IResolutionFullScreen[index];
      Result := true;
  end;
end;

procedure TIni.ClearCustomResolutions();
  var
    Index, i, custom: integer;
    ResString: string;
begin
  if Resolution < 0 then Exit;

  // check if current resolution is a custom one
  ResString := IResolution[Resolution];
  Index := GetArrayIndex(IResolutionCustom, ResString);
  for i := High(IResolutionCustom) downto 0 do
  begin
    custom := GetArrayIndex(IResolution, IResolutionCustom[i]);
    if (custom >= 0) and (Index <> i) then
    begin
      StringDeleteFromArray(IResolution, custom);
      StringDeleteFromArray(IResolutionCustom, i);
    end;
  end;

  // update index
  Resolution := GetArrayIndex(IResolution, ResString);
end;

end.
