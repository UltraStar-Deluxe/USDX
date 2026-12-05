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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/base/UThemes.pas $
 * $Id: UThemes.pas 3131 2015-09-07 00:11:32Z basisbit $
 *}

unit UThemes;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  IniFiles,
  SysUtils,
  Classes,
  UCommon,
  ULog,
  UIni,
  UPlayerLayout,
  URenderer,
  UPath,
  UScale;

const
  STAT_DETAIL_MAX_COLUMNS = 6;

type
  TBackgroundType =
    (bgtNone, bgtColor, bgtTexture, bgtVideo, bgtFade, bgtAuto);

const
  BGT_Names: array [TBackgroundType] of string =
    ('none', 'color', 'texture', 'video', 'fade', 'auto');

type
  TThemeBackground = record
    BGType: TBackgroundType;
    Color:  TRGB;
    Tex:    string;
    Alpha:  real;
    Motion: real; // optional texture background drift speed
  end;

const
  //Defaul Background for Screens w/o Theme e.g. editor
  DEFAULT_BACKGROUND: TThemeBackground = (
    BGType: bgtColor;
    Color:  (R:1; G:1; B:1);
    Tex:    '';
    Alpha:  1.0;
    Motion: 0
  );

  OPTIONS_DESC_INDEX_BACK      = 0;
  OPTIONS_DESC_INDEX_GAME      = 1;
  OPTIONS_DESC_INDEX_GRAPHICS  = 2;
  OPTIONS_DESC_INDEX_SOUND     = 3;
  OPTIONS_DESC_INDEX_LYRICS    = 4;
  OPTIONS_DESC_INDEX_THEMES    = 5;
  OPTIONS_DESC_INDEX_RECORD    = 6;
  OPTIONS_DESC_INDEX_ADVANCED  = 7;
  OPTIONS_DESC_INDEX_NETWORK   = 8;
  OPTIONS_DESC_INDEX_WEBCAM    = 9;
  OPTIONS_DESC_INDEX_INPUT     = 11;


type
  TThemePosition = record
    X: integer;
    Y: integer;
    H: integer;
    W: integer;
    ScaleMode: TLayoutScaleMode;
  end;

  TThemeStaticRectangle = record
    X:      integer;
    Y:      integer;
    Z:      real;
    W:      integer;
    H:      integer;
    ScaleMode: TLayoutScaleMode;
    CornerRadius: real;
  end;

  TThemeStaticAlphaRectangle = record
    X:      integer;
    Y:      integer;
    Z:      real;
    W:      integer;
    H:      integer;
    Alpha:  real;
    ScaleMode: TLayoutScaleMode;
    CornerRadius: real;
  end;

  TThemeStaticColorRectangle = record
    X:      integer;
    Y:      integer;
    Z:      real;
    W:      integer;
    H:      integer;
    Color:  string;
    ColR:   real;
    ColG:   real;
    ColB:   real;
    ScaleMode: TLayoutScaleMode;
  end;

  TThemeStatic = record
    X:      integer;
    Y:      integer;
    Z:      real;
    W:      integer;
    H:      integer;
    Color:  string;
    ColR:   real;
    ColG:   real;
    ColB:   real;
    Tex:    string;
    KeyCap: UTF8String;
    Typ:    TTextureType;
    TexX1:  real;
    TexY1:  real;
    TexX2:  real;
    TexY2:  real;
    Alpha:  real;
    CornerRadius: real;
    //Reflection
    Reflection:           boolean;
    Reflectionspacing:    real;
    ScaleMode:            TLayoutScaleMode;
  end;
  AThemeStatic = array of TThemeStatic;

  TThemeText = record
    EllipsisWidth: integer;
    X:        integer;
    Y:        integer;
    W:        integer;
    H:        integer;
    Z:        real;
    Color:    string;
    DColor:   string;
    ColR:     real;
    ColG:     real;
    ColB:     real;
    DColR:    real;
    DColG:    real;
    DColB:    real;
    Font:     integer;
    FontFile: IPath;
    Style:    integer;
    Size:     integer;
    Align:    integer;
    Text:     UTF8String;
    FocusColors: boolean;
    Writable: boolean; // true -> add a blink char (|) at the end
    //Reflection
    Reflection:           boolean;
    ReflectionSpacing:    real;
    ScaleMode:            TLayoutScaleMode;
  end;
  AThemeText = array of TThemeText;

  TThemeButton = record
    HasDAlpha: boolean;
    DAlpha: real;
    Text:   AThemeText;
    X:      integer;
    Y:      integer;
    Z:      real;
    W:      integer;
    H:      integer;
    Color:  string;
    ColR:   real;
    ColG:   real;
    ColB:   real;
    Int:    real;
    DColor: string;
    DColR:  real;
    DColG:  real;
    DColB:  real;
    DInt:   real;
    Tex:    string;
    Typ:    TTextureType;

    Visible: boolean;

    //Reflection Mod
    Reflection:           boolean;
    Reflectionspacing:    real;
    //Fade Mod
    SelectH:    integer;
    SelectW:    integer;
    Fade:       boolean;
    FadeText:   boolean;
    DeSelectReflectionspacing : real;
    FadeTex:    string;
    FadeTexPos: integer;

    Alpha: real;
    FocusWidth, FocusInset, FocusRadius: real;
    FocusColR, FocusColG, FocusColB, FocusAlpha: real;
    FocusDuration: integer;

    //Button Collection Mod
    Parent: byte; //Number of the Button Collection this Button is assigned to. IF 0: No Assignement
    ScaleMode: TLayoutScaleMode;
  end;

  //Button Collection Mod
  TThemeButtonCollection = record
    Style: TThemeButton;
    ChildCount: byte; //No of assigned Childs
    FirstChild: byte; //No of Child on whose Interaction Position the Button should be
  end;

  AThemeButtonCollection = array of TThemeButtonCollection;
  PAThemeButtonCollection = ^AThemeButtonCollection;

  TThemeSelectSlide = record
    Tex:    string;
    Typ:    TTextureType;
    TexSBG: string;
    TypSBG: TTextureType;
    X:      integer;
    Y:      integer;
    W:      integer;
    H:      integer;
    Z:      real;
    SBGW:   integer;

    TextSize: integer;
    ArrowW: integer;
    ArrowH: integer;

    showArrows:boolean;
    oneItemOnly:boolean;
    UseInactiveValueColor: boolean;

    Text:   UTF8String;
    ColR,  ColG,  ColB,  Int:     real;
    DColR, DColG, DColB, DInt:    real;
    TColR,  TColG,  TColB,  TInt:     real;
    TDColR, TDColG, TDColB, TDInt:    real;
    SBGColR,  SBGColG,  SBGColB,  SBGInt:     real;
    SBGDColR, SBGDColG, SBGDColB, SBGDInt:    real;
    STColR,  STColG,  STColB,  STInt:     real;
    STDColR, STDColG, STDColB, STDInt:    real;
    SkipX:    integer;
  end;

  TThemeEqualizer = record
    Visible: boolean;
    Direction: boolean;
    Alpha: real;
    X: integer;
    Y: integer;
    Z: real;
    W: integer;
    H: integer;
    Space: integer;
    Bands: integer;
    Length: integer;
    ColR, ColG, ColB: real;
    Reflection:           boolean;
    Reflectionspacing:    real;
  end;

  PThemeBasic = ^TThemeBasic;
  TThemeDuplicateSongs = record
    Panel: TThemeStatic;
    Heading, Hint: TThemeText;
    Labels, Paths: array[0..1] of TThemeText;
    Inputs: array[0..3] of TThemeButton;
    Actions: array[0..1] of TThemeButton;
  end;

  TThemeBasic = class
    Background:       TThemeBackground;
    Text:             AThemeText;
    Statics:           AThemeStatic;

    //Button Collection Mod
    ButtonCollection: AThemeButtonCollection;
  end;

  TThemeSingPlayer = record
    Name: TThemeText;
    NameEnabled: boolean;
    Score: TThemeText;
    ScoreBackground: TThemePosition;
    AvatarFrame: TThemeStatic; // TODO: is this actually the frame?
    Avatar: TThemeStaticAlphaRectangle;
    SingBar: TThemePosition;
    Oscilloscope: TThemePosition;
  end;

  TThemeNamePlayerSelectLayout = record
    Area: TPlayerSlotRect;
    MinPlayerCount: integer;
    MaxColumns: integer;
    RowHeightDivisor: real;
    MaxScaleSmall: real;
    MaxScaleMedium: real;
    MaxScaleDefault: real;
  end;

  TThemeSingPlayerWidgetLayout = record
    MinFrameW: integer;
    MinFrameH: integer;
    MinScoreW: integer;
    MinScoreH: integer;
    DockTop: boolean;
    DockY, DockW: integer;
    HeaderOffsetTopBase: integer;
    HeaderOffsetTopPerExtraRow: integer;
    ReferenceX: integer;
    ReferenceY: integer;
    ReferenceW: integer;
    AvatarAnchorX: real;
    NameAnchorX: real;
    ScoreAnchorX: real;
    OscilloscopeAnchorX: real;
    NameMinW: integer;
    NameMinH: integer;
    NameMinSize: integer;
    ScoreWidthFraction: real;
    OscilloscopeMinW: integer;
    OscilloscopeMinH: integer;
    PopupYOffsetSolo: integer;
    PopupYOffsetDuet: integer;
    PopupFontSizeSolo: integer;
    PopupFontSizeDuet: integer;
  end;

  TThemeLoading = class(TThemeBasic)
    StaticAnimation:  TThemeStatic;
    TextLoading:      TThemeText;
  end;

  TThemeMain = class(TThemeBasic)
    Buttons: array[0..3] of TThemeButton;
    ButtonAbout, ButtonExit: TThemeButton;
    Preview: array[0..5] of AThemeStatic;
    PreviewFadeTime, PreviewSlideX: real;
    DynamicDescription: boolean;

    TextDescription:      TThemeText;
    TextDescriptionLong:  TThemeText;
    TextSongLoadWarning:  TThemeText;
    Description:          array[0..5] of UTF8String;
    DescriptionLong:      array[0..5] of UTF8String;
  end;

  TThemeName = class(TThemeBasic)
    Cards: record
      Enabled: boolean;
      Area: TPlayerSlotRect;
      Columns, Rows, Gap, MaxH: integer;
      Panel, Focus: TThemeStatic;
      Avatar: TThemePosition;
      NameText: TThemeText;
      EditOutside, ShowLabel, LevelSegments, Initials: boolean;
    end;
    TintControls:              boolean;
    PlayerButtonName:          TThemeButton;
    PlayerButtonAvatar:        TThemeButton;

    PlayerScrollAvatar: record
      NumAvatars: integer;
      DistanceAvatars: integer;
    end;

    PlayerAvatar:        TThemeButton;

    PlayerSelectTemplateFrame:   TThemeStatic;
    PlayerSelectTemplateText:    TThemeText;
    PlayerSelectTemplateAvatar:  TThemeStaticRectangle;
    PlayerSelectLayout:          TThemeNamePlayerSelectLayout;
    PlayerSelect:        array [0..UIni.IMaxPlayerCount-1] of TThemeStatic;
    PlayerSelectText:    array [0..UIni.IMaxPlayerCount-1] of TThemeText;
    PlayerSelectAvatar:  array [0..UIni.IMaxPlayerCount-1] of TThemeStaticRectangle;
    PlayerSelectCurrent: TThemeButton;

    SelectPlayersCount:  TThemeSelectSlide;
    SelectPlayerColor:   TThemeSelectSlide;
    SelectPlayerLevel:   TThemeSelectSlide;
    SelectPlayerVoice:   TThemeSelectSlide;
    SelectPlayerMic:     TThemeSelectSlide;
    AutoPlacePlayerMic:  boolean;
    DelayHint:           TThemeText;
    DelayApplyButton, DelayCancelButton: TThemeButton;
    DelayText: TThemeText;
  end;

  TThemeSong = class(TThemeBasic)
    SearchPanel: TThemeStatic;
    SearchText: TThemeText;
    ModernFooter: AThemeText;
    TextConfiguration: TThemeText;
    ListRowCover: TThemeStatic;
    HasListRowCover: boolean;
    ListSelectedText: array[0..2] of TThemeText;
    HasListSelectedText: array[0..2] of boolean;
    StaticContinuousKey, StaticContinuousStatus: TThemeStatic;
    TextArtist:       TThemeText;
    TextTitle:        TThemeText;
    TextNumber:       TThemeText;
    TextYear:         TThemeText;

    TextMedleyMax:    integer;

    TextArtistMedley: array of TThemeText;
    TextTitleMedley:  array of TThemeText;
    StaticMedley:     array of TThemeStatic;
    TextNumberMedley: array of TThemeText;

    //Video Icon Mod
    VideoIcon:        TThemeStatic;

    //Duet Icon
    DuetIcon:         TThemeStatic;

    //Show Cat in TopLeft Mod
    TextCat:          TThemeText;
    StaticCat:        TThemeStatic;


    //Cover Mod
    Cover: record
      Reflections: boolean;
      CornerRadius: real;
      ScaleMode: TLayoutScaleMode;
      X: integer;
      Y: integer;
      Z: integer;
      W: integer;
      H: integer;
      Rows: integer;
      Cols: integer;
      Padding: integer;
      SelectX: integer;
      SelectY: integer;
      SelectW: integer;
      SelectH: integer;
      SelectReflection: boolean;
      SelectReflectionSpacing: integer;
      ZoomThumbW: integer;
      ZoomThumbH: integer;
      ZoomThumbStyle: integer;
      Tex: string;
    end;

    //Equalizer Mod
    Equalizer: TThemeEqualizer;

    //List Song Mod
    ListCover: record
      X: integer;
      Y: integer;
      Z: integer;
      W: integer;
      H: integer;
      Rows: integer;
      Padding: integer;
      Reflection: boolean;
      ReflectionSpacing: integer;
      Typ:    TTextureType;
      Tex: string;
      DTex: string;
      Color:  string;
      DColor:  string;
      ColR, ColG, ColB: real;
      DColR, DColG, DColB: real;
    end;


    //Party and Non Party specific Statics and Texts
    StaticParty:    AThemeStatic;
    TextParty:      AThemeText;

    StaticNonParty: AThemeStatic;
    TextNonParty:   AThemeText;

    InfoMessageText: TThemeText;
    InfoMessageBG:   TThemeStatic;

    //Screen Song Scores
    TextScore:       TThemeText;
    TextMaxScore:    TThemeText;
    TextMediaScore:  TThemeText;
    TextMaxScore2:   TThemeText;
    TextMediaScore2: TThemeText;
    TextScoreUser:   TThemeText;
    TextMaxScoreLocal:   TThemeText;
    TextMediaScoreLocal: TThemeText;
    TextScoreUserLocal:  TThemeText;

    //Party Mode
    StaticTeam1Joker1: TThemeStatic;
    StaticTeam1Joker2: TThemeStatic;
    StaticTeam1Joker3: TThemeStatic;
    StaticTeam1Joker4: TThemeStatic;
    StaticTeam1Joker5: TThemeStatic;
    StaticTeam2Joker1: TThemeStatic;
    StaticTeam2Joker2: TThemeStatic;
    StaticTeam2Joker3: TThemeStatic;
    StaticTeam2Joker4: TThemeStatic;
    StaticTeam2Joker5: TThemeStatic;
    StaticTeam3Joker1: TThemeStatic;
    StaticTeam3Joker2: TThemeStatic;
    StaticTeam3Joker3: TThemeStatic;
    StaticTeam3Joker4: TThemeStatic;
    StaticTeam3Joker5: TThemeStatic;

    Static2PlayersDuetSingerP1: TThemeStatic;
    Text2PlayersDuetSingerP1:   TThemeText;
    DuetSingerArea:             TThemePosition;
    VoiceTileWidth, VoiceTileHeight, VoiceTileGap: integer;
    VoiceTextPaddingX, VoiceTextPaddingY: integer;
  end;

  TThemeSing = class(TThemeBasic)
    Header: TThemeStatic;
    HasHeader: boolean;
    DefaultAvatarTex: string;
    HelperAbove: boolean;
    LaneAccentWidth: integer;
    ScoreThemedText, ScorePlayerColor, PlainNotesUsePlayerColor: boolean;
    ScoreDigits: integer;
    ScoreAlpha, NoteScale, GuideAlpha: real;
    ProgressVoiceColors, TimeShowTitle: boolean;
    LyricActive, LyricCurrent, LyricNext: TRGB;
    LyricOutlineActive, LyricOutlineCurrent, LyricOutlineNext: TRGB;
    LyricUsePlayerColors: boolean;
    VoicePreviewAlpha: real;
    VoiceLabel: TThemeText;
    VoiceLabelVisible, VoiceLabelUseVoiceColor: boolean;
    VoiceLabelGutter, VoiceCellPadding: integer;
    FreestyleNoteAlpha: real;
    StaticLyricsBar:       TThemeStatic;
    StaticLyricsBarDuet:   TThemeStatic;

    //TimeBar mod
    StaticTimeBar:         TThemeStatic;
    StaticTimeProgress:    TThemeStaticColorRectangle;
    TextTimeLabelText:     TThemeText;
    TextTimeText:          TThemeText;
    //eoa TimeBar mod

    PlayerTemplate:          TThemeSingPlayer;
    PlayerLayout:            TSingPlayerLayoutConfig;
    LanePanel: TThemeStatic;
    HasLanePanel: boolean;
    LanePanelPadding: integer;
    PlayerWidgetLayout:      TThemeSingPlayerWidgetLayout;

    StaticSongName:   TThemeStatic;
    TextSongName:     TThemeText;
    PracticeMarkerColor, PracticeRangeColor: record R, G, B: real; end;
    PracticeMarkerAlpha, PracticeRangeAlpha, PracticeMarkerWidth: real;
    Countdown: record
      X, Y, Size, ColR, ColG, ColB, Alpha: real;
      Font, Style: integer;
    end;

    //Linebonus Translations
    LineBonusText:    array [0..8] of UTF8String;

    //Pause Popup
    PausePopUp:      TThemeStatic;

    InfoMessageText: TThemeText;
    InfoMessageBG:   TThemeStatic;
  end;

  TThemeLyricBar = record
     IndicatorYOffset, UpperX, UpperW, UpperY, UpperH,
     LowerX, LowerW, LowerY, LowerH  : integer;
  end;

  TThemeScore = class(TThemeBasic)
    TextArtist:       TThemeText;
    TextTitle:        TThemeText;

    TextArtistTitle:  TThemeText;
    PlayerLayoutArea: TPlayerSlotRect;
    PlayerLayoutExtraColsBias: integer;
    HorizontalBars: boolean;
    LayoutPlayers, LayoutScreens: integer;

    PlayerStatic:     array[1..UIni.IMaxPlayerCount] of AThemeStatic;
    PlayerTexts:      array[1..UIni.IMaxPlayerCount] of AThemeText;

    TextName:         array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextScore:        array[1..UIni.IMaxPlayerCount] of TThemeText;

    AvatarStatic:     array[1..UIni.IMaxPlayerCount] of TThemeStatic;

    TextNotes:            array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextNotesScore:       array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextLineBonus:        array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextLineBonusScore:   array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextGoldenNotes:      array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextGoldenNotesScore: array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextTotal:            array[1..UIni.IMaxPlayerCount] of TThemeText;
    TextTotalScore:       array[1..UIni.IMaxPlayerCount] of TThemeText;

    StaticBoxLightest:    array[1..UIni.IMaxPlayerCount] of TThemeStatic;
    StaticBoxLight:       array[1..UIni.IMaxPlayerCount] of TThemeStatic;
    StaticBoxDark:        array[1..UIni.IMaxPlayerCount] of TThemeStatic;

    StaticRatings:        array[1..UIni.IMaxPlayerCount] of TThemeStatic;

    StaticBackLevel:        array[1..UIni.IMaxPlayerCount] of TThemeStatic;
    StaticBackLevelRound:   array[1..UIni.IMaxPlayerCount] of TThemeStatic;
    StaticLevel:            array[1..UIni.IMaxPlayerCount] of TThemeStatic;
    StaticLevelRound:       array[1..UIni.IMaxPlayerCount] of TThemeStatic;

    ButtonSend:  array[1..3] of TThemeButton;

    StaticNavigate:   TThemeStatic;
    TextNavigate:     TThemeText;
  end;

  TThemeHighScoreList = record
    ColumnGap: real;
    TwoColumnMinEntries: integer;
    BottomY: integer;
    MinTextSize: integer;
    DefaultEntries: integer;
    MaxEntries: integer;
  end;

  TThemeHighScores = class(TThemeBasic)
    TextTitle:            TThemeText;
    TextWhereAmI:         TThemeText;
    TextArtistTitle:      TThemeText;
    TextDifficultyLabel:  TThemeText;
    TextDifficulty:       TThemeText;
    TextContinue:         TThemeText;
    TextNavigate:         TThemeText;

    List:                 TThemeHighScoreList;
    RowNumberStatic:      TThemeStatic;
    RowNumberText:        TThemeText;
    RowNameText:          TThemeText;
    RowScoreText:         TThemeText;
    RowDateText:          TThemeText;
    RowDifficultyText:    TThemeText;
  end;

  TThemeOptions = class(TThemeBasic)
    ButtonGame:       TThemeButton;
    ButtonGraphics:   TThemeButton;
    ButtonSound:      TThemeButton;
    ButtonInput:      TThemeButton;
    ButtonLyrics:     TThemeButton;
    ButtonThemes:     TThemeButton;
    ButtonRecord:     TThemeButton;
    ButtonAdvanced:   TThemeButton;
    ButtonNetwork:    TThemeButton;
    ButtonWebcam:     TThemeButton;
    ButtonExit:       TThemeButton;

    TextDescription:      TThemeText;
    Description:          array[0..11] of UTF8String;
  end;

  TThemeScrollBar = record
    HSpacing: integer;
    W: integer;
    ColR, ColG, ColB: real; // Default color
    HColR, HColG, HColB: real; // Color when hovered with mouse
    CColR, CColG, CColB: real; // Color when clicked and scrolling
  end;

  TThemeOptionsSub = class(TThemeBasic)
    Area:               TThemePosition;
    WidgetVSpacing:     integer;
    ScrollBar:          TThemeScrollBar;
    SelectS:            TThemeSelectSlide;
    Button:             TThemeButton;
    ButtonBack:         TThemeButton;
    ButtonBackVSpacing: integer;
    TextDescription:    TThemeText;
    TextWhereAmI:       TThemeText;
    LegendStatic:       array of TThemeStatic;
    LegendText:         array of TThemeText;
  end;


  TThemeEditSub = class(TThemeBasic)
      InactiveVoiceColor: TRGB;
      InactiveVoiceAlpha: real;
      VoiceFieldPadding: integer;
      // statics
      BackgroundImage:              TThemeStatic;
      HeaderBackground:             TThemeStatic;
      CurrentNoteInfoBackground:    TThemeStatic;
      VolumeSliderBackground:       TThemeStatic;
      NotesBackground:              TThemeStatic;
      P1InfoBarBackground:          TThemeStatic;
      P2InfoBarBackground:          TThemeStatic;
      SentenceBackground:           TThemeStatic;

      // buttons
      ButtonCurrentLine:   TThemeButton;
      ButtonCurrentNote:   TThemeButton;
      PlayOnly:            TThemeButton;
      PlayWithNote:        TThemeButton;
      PlayNote:            TThemeButton;
      previousseq:         TThemeButton;
      nextseq:             TThemeButton;
      undo:                TThemeButton;
      gold:                TThemeButton;
      freestyle:           TThemeButton;

      // sliders
      SlideTitle:          TThemeSelectSlide;
      SlideArtist:         TThemeSelectSlide;
      SlideLanguage:       TThemeSelectSlide;
      SlideEdition:        TThemeSelectSlide;
      SlideGenre:          TThemeSelectSlide;
      SlideYear:           TThemeSelectSlide;
      SlideCreator:        TThemeSelectSlide;
      SlideMP3:            TThemeSelectSlide;
      SlideCover:          TThemeSelectSlide;
      SlideBackground:     TThemeSelectSlide;
      SlideVideo:          TThemeSelectSlide;
      SlideBPM:            TThemeSelectSlide;
      SlideGAP:            TThemeSelectSlide;
      SlideStartTag:       TThemeSelectSlide;
      SlideEndTag:         TThemeSelectSlide;
      SlideMedleyStart:    TThemeSelectSlide;
      SlideMedleyEnd:      TThemeSelectSlide;
      SlidePreviewStart:   TThemeSelectSlide;
      SlideRelative:       TThemeSelectSlide;
      SlideStart:          TThemeSelectSlide;
      SlideDuration:       TThemeSelectSlide;
      SlideTone:           TThemeSelectSlide;
      SlideLyric:          TThemeSelectSlide;
      SelectVolAudio:      TThemeSelectSlide;
      SelectVolMidi:       TThemeSelectSlide;
      Microphone:          TThemeButton;
      SelectVolClick:      TThemeSelectSlide;
      SlideVideoGap:       TThemeSelectSlide;

      // texts
      TextInfo:            TThemeText;
      TextSentence:        TThemeText;
      TextCurrentTone:     TThemeText;
  end;

  //Error- and Check-Popup
  TThemeError = class(TThemeBasic)
    Button1: TThemeButton;
    TextError: TThemeText;
  end;

  TThemeCheck = class(TThemeBasic)
    Button1: TThemeButton;
    Button2: TThemeButton;
    TextCheck: TThemeText;
  end;

  //Help-Popup
  TThemeHelp = class(TThemeBasic)
    Button1:    TThemeButton;
    SelectVolAudio:    TThemeSelectSlide;
    SelectVolVocals:   TThemeSelectSlide;
    SelectVolSfx:      TThemeSelectSlide;
    SelectVolPreview:  TThemeSelectSlide;
  end;

  TThemeInsertUser = class(TThemeBasic)
    TextInsertUser: TThemeText;
    ButtonUsername: TThemeButton;
    ButtonPassword: TThemeButton;
    Button1: TThemeButton;
    Button2: TThemeButton;
  end;

  TThemeSendScore = class(TThemeBasic)
    SelectSlide1: TThemeSelectSlide;
    SelectSlide2: TThemeSelectSlide;
    SelectSlide3: TThemeSelectSlide;
    ButtonUsername: TThemeButton;
    ButtonPassword: TThemeButton;
    Button1:  TThemeButton;
    Button2:  TThemeButton;
  end;

  TThemeScoreDownload = class(TThemeBasic)
    Button1: TThemeButton;
    TextSongScoreDownload: TThemeText;
    TextWebScoreDownload: TThemeText;
    DownloadProgressSong: TThemeStatic;
    DownloadProgressWeb: TThemeStatic;
  end;

  //ScreenSong Menu
  TThemeSongMenu = class(TThemeBasic)
    Button1: TThemeButton;
    Button2: TThemeButton;
    Button3: TThemeButton;
    Button4: TThemeButton;
    Button5: TThemeButton;

    SelectSlide1: TThemeSelectSlide;
    SelectSlide2: TThemeSelectSlide;
    SelectSlide3: TThemeSelectSlide;

    TextMenu: TThemeText;
  end;

  TThemeSongJumpTo = class(TThemeBasic)
    ButtonLock: TThemeButton;
    Footer: TThemeBasic;
    ButtonSearchText: TThemeButton;
    ButtonRemove: TThemeButton;
    FilterActions: array[0..3] of TThemeButton;
    RowSpacing, AutoHeightStatic: integer;
    CenterVertical: boolean;
    SuggestionWidth, SuggestionRowHeight, SuggestionMargin, SuggestionGap: integer;
    SuggestionPanel: TThemeStatic;
    SuggestionButton: TThemeButton;
    FocusColor: TRGB;
    FocusAlpha, FocusWidth: real;
    CustomLockIcons: boolean;
    LockedIcon, UnlockedIcon: TThemeStatic;
    SelectSlideType:  TThemeSelectSlide;
    TextFound:        TThemeText;

    //Translated Texts
    Songsfound:       UTF8String;
    NoSongsfound:     UTF8String;
    CatText:          UTF8String;
    IType:            array [0..11] of UTF8String;
    constructor Create;
    destructor Destroy; override;
  end;

  //Party Screens
  TThemePartyNewRound = class(TThemeBasic)
    TextRound1:        TThemeText;
    TextRound2:        TThemeText;
    TextRound3:        TThemeText;
    TextRound4:        TThemeText;
    TextRound5:        TThemeText;
    TextRound6:        TThemeText;
    TextRound7:        TThemeText;
    TextWinner1:       TThemeText;
    TextWinner2:       TThemeText;
    TextWinner3:       TThemeText;
    TextWinner4:       TThemeText;
    TextWinner5:       TThemeText;
    TextWinner6:       TThemeText;
    TextWinner7:       TThemeText;
    TextNextRound:     TThemeText;
    TextNextRoundNo:   TThemeText;
    TextNextPlayer1:   TThemeText;
    TextNextPlayer2:   TThemeText;
    TextNextPlayer3:   TThemeText;

    StaticRound1:      TThemeStatic;
    StaticRound2:      TThemeStatic;
    StaticRound3:      TThemeStatic;
    StaticRound4:      TThemeStatic;
    StaticRound5:      TThemeStatic;
    StaticRound6:      TThemeStatic;
    StaticRound7:      TThemeStatic;

    TextScoreTeam1:    TThemeText;
    TextScoreTeam2:    TThemeText;
    TextScoreTeam3:    TThemeText;
    TextNameTeam1:     TThemeText;
    TextNameTeam2:     TThemeText;
    TextNameTeam3:     TThemeText;
    TextTeam1Players:  TThemeText;
    TextTeam2Players:  TThemeText;
    TextTeam3Players:  TThemeText;

    StaticTeam1:       TThemeStatic;
    StaticTeam2:       TThemeStatic;
    StaticTeam3:       TThemeStatic;
    StaticNextPlayer1: TThemeStatic;
    StaticNextPlayer2: TThemeStatic;
    StaticNextPlayer3: TThemeStatic;
  end;

  TThemePartyScore = class(TThemeBasic)
    RoundPoints:      array[0..2] of TThemeText;
    RoundPointsEnabled: array[0..2] of boolean;
    TextScoreTeam1:    TThemeText;
    TextScoreTeam2:    TThemeText;
    TextScoreTeam3:    TThemeText;
    TextNameTeam1:     TThemeText;
    TextNameTeam2:     TThemeText;
    TextNameTeam3:     TThemeText;
    StaticTeam1:       TThemeStatic;
    StaticTeam1BG:     TThemeStatic;
    StaticTeam1Deco:   TThemeStatic;
    StaticTeam2:       TThemeStatic;
    StaticTeam2BG:     TThemeStatic;
    StaticTeam2Deco:   TThemeStatic;
    StaticTeam3:       TThemeStatic;
    StaticTeam3BG:     TThemeStatic;
    StaticTeam3Deco:   TThemeStatic;

    DecoTextures:      record
      ChangeTextures:  boolean;

      FirstTexture:    string;
      FirstTyp:        TTextureType;
      FirstColor:      string;

      SecondTexture:   string;
      SecondTyp:       TTextureType;
      SecondColor:     string;

      ThirdTexture:    string;
      ThirdTyp:        TTextureType;
      ThirdColor:      string;
    end;


    TextWinner:        TThemeText;
  end;

  TThemePartyWin = class(TThemeBasic)
    TextScoreTeam1:    TThemeText;
    TextScoreTeam2:    TThemeText;
    TextScoreTeam3:    TThemeText;
    TextNameTeam1:     TThemeText;
    TextNameTeam2:     TThemeText;
    TextNameTeam3:     TThemeText;
    StaticTeam1:       TThemeStatic;
    StaticTeam1BG:     TThemeStatic;
    StaticTeam1Deco:   TThemeStatic;
    StaticTeam2:       TThemeStatic;
    StaticTeam2BG:     TThemeStatic;
    StaticTeam2Deco:   TThemeStatic;
    StaticTeam3:       TThemeStatic;
    StaticTeam3BG:     TThemeStatic;
    StaticTeam3Deco:   TThemeStatic;

    TextWinner:        TThemeText;
  end;

  TThemePartyOptions = class(TThemeBasic)
    SelectMode:  TThemeSelectSlide;
    SelectLevel: TThemeSelectSlide;
    SelectPlayList: TThemeSelectSlide;
    SelectPlayList2: TThemeSelectSlide;
    SelectHighscores: TThemeSelectSlide;

    {ButtonNext: TThemeButton;
    ButtonPrev: TThemeButton;}
  end;

  TThemePartyPlayer = class(TThemeBasic)
    SelectTeams: TThemeSelectSlide;
    SelectPlayers1: TThemeSelectSlide;
    SelectPlayers2: TThemeSelectSlide;
    SelectPlayers3: TThemeSelectSlide;

    Team1Name: TThemeButton;
    Player1Name: TThemeButton;
    Player2Name: TThemeButton;
    Player3Name: TThemeButton;
    Player4Name: TThemeButton;

    Team2Name: TThemeButton;
    Player5Name: TThemeButton;
    Player6Name: TThemeButton;
    Player7Name: TThemeButton;
    Player8Name: TThemeButton;

    Team3Name: TThemeButton;
    Player9Name: TThemeButton;
    Player10Name: TThemeButton;
    Player11Name: TThemeButton;
    Player12Name: TThemeButton;

    {ButtonNext: TThemeButton;
    ButtonPrev: TThemeButton;}
  end;

  TThemePartyRounds = class(TThemeBasic)
    SelectRoundCount: TThemeSelectSlide;
    SelectRound: array [0..6] of TThemeSelectSlide;
  end;

  TThemePartyTournamentPlayer = class(TThemeBasic)
    SelectPlayers: TThemeSelectSlide;

    Player1Name: TThemeButton;
    Player2Name: TThemeButton;
    Player3Name: TThemeButton;
    Player4Name: TThemeButton;
    Player5Name: TThemeButton;
    Player6Name: TThemeButton;
    Player7Name: TThemeButton;
    Player8Name: TThemeButton;
    Player9Name: TThemeButton;
    Player10Name: TThemeButton;
    Player11Name: TThemeButton;
    Player12Name: TThemeButton;
    Player13Name: TThemeButton;
    Player14Name: TThemeButton;
    Player15Name: TThemeButton;
    Player16Name: TThemeButton;
  end;

  TThemePartyTournamentOptions = class(TThemeBasic)
    SelectRoundsFinal:  TThemeSelectSlide;
    SelectRounds2Final: TThemeSelectSlide;
    SelectRounds4Final: TThemeSelectSlide;
    SelectRounds8Final: TThemeSelectSlide;
  end;

  TThemePartyTournamentRounds = class(TThemeBasic)
    TextNamePlayer: array[0..1, 0..7] of TThemeButton;
    BracketLineR, BracketLineG, BracketLineB: real;
    BracketLineAlpha: real;
    TextWinner: TThemeText;
    TextResult: TThemeText;
    NextPlayers: TThemeText;
  end;

  TThemePartyTournamentWin = class(TThemeBasic)
    TextScorePlayer1:    TThemeText;
    TextScorePlayer2:    TThemeText;
    TextNamePlayer1:     TThemeText;
    TextNamePlayer2:     TThemeText;
    StaticBGPlayer1:     TThemeStatic;
    StaticBGPlayer2:     TThemeStatic;
  end;

  //About
  TThemeAboutMain = class(TThemeBasic)
    ButtonCredits:    TThemeButton;
    ButtonExit:       TThemeButton;

    TextOverview:     TThemeText;
  end;

  //Stats Screens
  TThemeStatMainRecentPeriod = record
    TitleTextID: RawByteString;
    Days: integer;
  end;

  TThemeStatDetailColumn = record
    Width:     real;
    GapBefore: real;
    Align:     integer;
    AutoWidth: boolean;
    CompactGap: boolean;
    Flexible:  boolean;
  end;

  TThemeStatDetailTable = record
    ColumnCount:       integer;
    RightInset:        real;
    Column:            array[0..STAT_DETAIL_MAX_COLUMNS - 1] of TThemeStatDetailColumn;
  end;

  TThemeStatMain = class(TThemeBasic)
    ButtonScores:     TThemeButton;
    ButtonSingers:    TThemeButton;
    ButtonSongs:      TThemeButton;
    ButtonBands:      TThemeButton;
    ButtonExit:       TThemeButton;

    TextOverview:     TThemeText;
    RecentPeriod:     array of TThemeStatMainRecentPeriod;
  end;

  TThemeStatDetail = class(TThemeBasic)
    TextDescription:  TThemeText;
    TextPage:         TThemeText;
    StaticMinMedian:  TThemeStatic;
    TextMinMedian:    TThemeText;
    TextHeader:       TThemeText;
    TextList:         AThemeText;
    ListX:            integer;
    ListY:            integer;
    ListW:            integer;
    ListBottomY:      integer;
    ListHeaderY:      integer;
    MinTextSize:      real;
    FontSizeRelaxed:  real;
    FontSizeDense:    real;
    FontSizeCurve:    real;
    LineHeight:       real;
    MinColumnGap:     real;
    TwoColumnMinEntries: integer;
    TableColumnGap: real;
    ColumnPadding:    real;
    FallbackRowPitch: real;
    MinEntries:       integer;
    DefaultEntries:   integer;
    MaxEntries:       integer;
    PaddingRows:      integer;
    FirstContentRow:  integer;
    BestScoresTable:  TThemeStatDetailTable;
    BestSingersTable: TThemeStatDetailTable;
    PopularTable:     TThemeStatDetailTable;

    Description:      array[0..3] of UTF8String;
    PageStr:          UTF8String;
  end;

  //Playlist Translations
  TThemePlaylist = record
    CatText:    UTF8String;
  end;

  TThemeEntry = record
    Name: string;
    BaseTheme: string;
    Filename: IPath;
    DefaultSkin: integer;
    Creator: string;
  end;

  TThemeSection = record
    Name: string;
    IniFile: TMemIniFile;
  end;
  TThemeSectionlist = array of TThemeSection;

  TInputSourceBadgeTheme = record
    Visible: boolean;
    Size, Inset, Alpha: single;
    Corner: integer; // 0 top-left, 1 top-right, 2 bottom-left, 3 bottom-right
    Color, ServerColor, ConflictColor: TRGB;
    LocalTexture, DirectTexture, ServerTexture, ConflictTexture: string;
  end;

  TTheme = class
  private
    ThemeIni:         TMemIniFile;
    BaseThemeInis:    array of TMemIniFile;
    KeycapSections:   TThemeSectionList;

    LastThemeBasic:   TThemeBasic;
    DefaultButtonAlpha: real;
    procedure CreateThemeObjects();
    procedure OpenFile(ThemeNum: integer);
    procedure CloseFile;
    procedure LoadHeader(FileName: IPath);
    function FindThemeIndex(const ThemeName: string): integer;
    procedure AddBaseThemeChain(const ThemeName: string; Depth: integer);
    function ResolveThemeFile(SectionName: string): TMemIniFile;
    function SectionExists(const Name: string; var Enabled: boolean): boolean;
    function GetSectionList(const Name: string): TThemeSectionList;
    function ReadString(const Sections: TThemeSectionList; const Key: string; const DefaultValue: string): string;
    function ReadInteger(const Sections: TThemeSectionList; const Key: string; DefaultValue: integer): integer;
    function ReadBool(const Sections: TThemeSectionList; const Key: string; DefaultValue: boolean): boolean;
    function ReadFloat(const Sections: TThemeSectionList; const Key: string; DefaultValue: real): real;
    procedure LoadStatMainRecentPeriods;
    procedure LoadSongFilterLayout;
    procedure LoadInputSourceBadges;
    procedure LoadDuplicateSongLayout;

    procedure LoadStatDetailColumn(var Column: TThemeStatDetailColumn; const SectionName: string);
    procedure LoadStatDetailTable(var Table: TThemeStatDetailTable; const SectionName: string);
  public
    Themes:           array of TThemeEntry;
    Loading:          TThemeLoading;
    Main:             TThemeMain;
    // [NameSuggestions] Alpha: suffix opacity, 0..1; default 0.5, zero disables suggestions.
    NameSuggestionAlpha: real;
    Name:             TThemeName;
    Song:             TThemeSong;
    Sing:             TThemeSing;
    RemoteRoomText: TThemeText;
    RemoteRoomVisible, RemoteRoomAnchorRight: boolean;
    RemoteRoomAlpha: real;
    InputSourceBadges: array[0..2] of TInputSourceBadgeTheme; // setup, singing, results
    LyricBar:         TThemeLyricBar;
    LyricBarDuetP1:   TThemeLyricBar;
    LyricBarDuetP2:   TThemeLyricBar;
    Score:            TThemeScore;
    HighScores:       TThemeHighScores;
    Options:          TThemeOptions;
    OptionsSub:       TThemeOptionsSub;

    //edit
    EditSub:          TThemeEditSub;
    //error and check popup
    ErrorPopup:         TThemeError;
    CheckPopup:         TThemeCheck;
    InsertUserPopup:    TThemeInsertUser;
    SendScorePopup:     TThemeSendScore;
    ScoreDownloadPopup: TThemeScoreDownload;
    //help popup
    HelpPopup:          TThemeHelp;
    //ScreenSong extensions
    SongMenu:         TThemeSongMenu;
    SongJumpto:       TThemeSongJumpTo;
    DuplicateSongs: TThemeDuplicateSongs;
    BoldSelection: boolean;
    SongProblemIndicator: TThemeStatic;
    //Party Screens:
    PartyNewRound:    TThemePartyNewRound;
    PartyScore:       TThemePartyScore;
    PartyWin:         TThemePartyWin;
    PartyOptions:     TThemePartyOptions;
    PartyPlayer:      TThemePartyPlayer;
    PartyRounds:      TThemePartyRounds;

    //Tournament
    PartyTournamentPlayer: TThemePartyTournamentPlayer;
    PartyTournamentOptions: TThemePartyTournamentOptions;
    PartyTournamentRounds: TThemePartyTournamentRounds;
    PartyTournamentWin: TThemePartyTournamentWin;

    // About
    AboutMain:        TThemeAboutMain;

    //Stats Screens:
    StatMain:         TThemeStatMain;
    StatDetail:       TThemeStatDetail;

    Playlist:         TThemePlaylist;

    ILevel: array[0..2] of UTF8String;
    IMode:  array[0..2] of UTF8String;
    OptionsNetworkLegendStatic: array of TThemeStatic;
    OptionsNetworkLegendText: array of TThemeText;
    LayoutScreenW: integer;
    LayoutScreenH: integer;

    constructor Create;

    procedure LoadList;
    function ThemeExists(Name: string): boolean;

    function LoadTheme(ThemeNum: integer; sColor: integer): boolean; // Load some theme settings from file

    procedure LoadColors;

    procedure ThemeLoadBasic(Theme: TThemeBasic; const Name: string);
    procedure ThemeLoadOptionsSub;
    procedure ThemeLoadBackground(var ThemeBackground: TThemeBackground; const Name: string);
    procedure ThemeLoadHighScores;
    procedure ThemeLoadMainButtons;
    procedure ThemeLoadMainPreviews;
    procedure ThemeLoadHighScoreList(var List: TThemeHighScoreList; const Name: string);
    procedure ThemeLoadText(var ThemeText: TThemeText; const Name: string; KeepStyle: boolean = false);
    procedure ThemeLoadTexts(var ThemeText: AThemeText; const Name: string);

    procedure ThemeLoadOptionalStatic(var ThemeStatic: TThemeStatic; const Name: string);
    procedure ThemeLoadStatic(var ThemeStatic: TThemeStatic; const Name: string);
    procedure ThemeLoadStatics(var ThemeStatic: AThemeStatic; const Name: string);
    procedure ThemeLoadOptionalStaticRectangle(var ThemeStaticRectangle: TThemeStaticRectangle; const Name: string);
    procedure ThemeLoadStaticRectangle(var ThemeStaticRectangle: TThemeStaticRectangle; const Name: string);
    procedure ThemeLoadStaticAlphaRectangle(var static: TThemeStaticAlphaRectangle; const Name: string);
    procedure ThemeLoadStaticColorRectangle(var ThemeStaticColorRectangle: TThemeStaticColorRectangle; const Name: string);
    procedure ThemeLoadSingPlayerStatics(var ThemeSingPlayer: TThemeSingPlayer; const Name: string);

    procedure ThemeLoadButton(var ThemeButton: TThemeButton; const Name: string; Collections: PAThemeButtonCollection = nil);
    procedure ThemeLoadButtonCollection(var Collection: TThemeButtonCollection; const Name: string);
    procedure ThemeLoadButtonCollections(var Collections: AThemeButtonCollection; const Name: string);
    procedure ThemeLoadSelectSlide(var ThemeSelectS: TThemeSelectSlide; const Name: string);
    procedure ThemeLoadEqualizer(var ThemeEqualizer: TThemeEqualizer; const Name: string);
    procedure ThemeLoadPosition(var ThemePosition: TThemePosition; const Name: string);
    procedure ThemeLoadLyricBar(var LyricBar: TThemeLyricBar; const Name: string);

    procedure ThemeScoreLoadData(PlayerCount: integer = -1);
    procedure ThemeScoreLoad(PlayerCount: integer = -1);
    procedure ThemePartyLoad;
    procedure ThemeSongLoad;
    procedure ThemeSongReload;
  end;

  TColor = record
    Name:   string;
    RGB:    TRGB;
  end;

function ColorExists(Name: string): integer;
procedure LoadColor(var R, G, B: real; ColorName: string);
function GetSystemColor(Color: integer): TRGB;
function ColorSqrt(RGB: TRGB): TRGB;

function GetLyricColor(Color: integer): TRGB;
function GetLyricGrayColor(Color: integer): TRGB;
function GetLyricOutlineColor(Color: integer): TRGB;
function GetLyricBarColor(Color: integer): TRGB;

function GetThemePlayerBounds(const ThemePlayer: TThemeSingPlayer): TPlayerSlotRect;
function GetThemePlayerScoreLayoutBounds(const BaseBounds, LayoutArea: TPlayerSlotRect;
  PlayerCountOnScreen: integer): TPlayerSlotRect;
function GetNamePlayerSelectBaseBounds(const NameTheme: TThemeName): TPlayerSlotRect;
function GetNamePlayerSelectLayoutBounds(const BaseBounds: TPlayerSlotRect;
  const Layout: TThemeNamePlayerSelectLayout): TPlayerSlotRect;
function GetNamePlayerSelectSlotRect(PlayerIndex, PlayerCount: integer;
  const BaseBounds, LayoutBounds: TPlayerSlotRect; const Layout: TThemeNamePlayerSelectLayout): TPlayerSlotRect;
function GetNamePlayerSelectMaxScale(PlayerCount: integer; const Layout: TThemeNamePlayerSelectLayout): real;
procedure GetSingHeaderPlacement(PlayerCount, PlayerIndex: integer; const Lane: TSingLaneLayout;
  const Config: TThemeSingPlayerWidgetLayout; out Left, Width, Top: integer; out Scale: real; ReserveTopLyrics: boolean = false);
function GetSingHeaderTopOffset(const Layout: TThemeSingPlayerWidgetLayout;
  RowCount: integer; Scale: real): integer;
function GetSingPlayerWidgetX(BaseX, BaseW, ActualW, LaneLeft, LaneWidth: integer;
  AnchorX, Scale: real; const Layout: TThemeSingPlayerWidgetLayout): integer;
function GetSingPlayerWidgetY(BaseY, GroupTop: integer; Scale: real;
  const Layout: TThemeSingPlayerWidgetLayout): integer;

function GetPlayerColor(Color: integer): TRGB;
function GetPlayerLightColor(Color: integer): TRGB;
procedure LoadPlayersColors;
procedure LoadTeamsColors;
function ResolveThemeAsset(const RelativePath: IPath; IncludeBaseTheme: boolean = true): IPath;

var
  //Skin:         TSkin;
  Theme:        TTheme;
  Color:        array of TColor;
  LastC:        integer;

implementation

uses
  UGraphic,
  ULanguage,
  USkins,
  UPathUtils,
  UFileSystem,
  UText,
  math,
  StrUtils;

const
  MAX_INHERITANCE = 10;
var
  CurrentThemeIndex: integer = -1;
  CurrentBaseThemeIndexes: array of integer;

function GetThemeFolder(ThemeIndex: integer): IPath;
begin
  Result := PATH_NONE;
  if not Assigned(Theme) then
    Exit;

  if (ThemeIndex < Low(Theme.Themes)) or (ThemeIndex > High(Theme.Themes)) then
    Exit;

  Result := Theme.Themes[ThemeIndex].FileName.SetExtension('');
  if not Result.IsDirectory then
    Result := Theme.Themes[ThemeIndex].FileName.GetPath.Append(Theme.Themes[ThemeIndex].Name);

  if not Result.IsDirectory then
    Result := PATH_NONE;
end;

function ResolveThemeAsset(const RelativePath: IPath; IncludeBaseTheme: boolean = true): IPath;
var
  ThemeDir, Candidate: IPath;
  I: integer;
begin
  Result := PATH_NONE;
  if not Assigned(Theme) or (RelativePath = nil) or RelativePath.IsUnset then
    Exit;
  if (CurrentThemeIndex < Low(Theme.Themes)) or (CurrentThemeIndex > High(Theme.Themes)) then
    Exit;

  ThemeDir := GetThemeFolder(CurrentThemeIndex);
  if ThemeDir.IsSet then
  begin
    Candidate := ThemeDir.Append(RelativePath);
    if Candidate.IsFile then
      Exit(Candidate);
  end;
  if not IncludeBaseTheme then
    Exit;
  for I := Low(CurrentBaseThemeIndexes) to High(CurrentBaseThemeIndexes) do
  begin
    ThemeDir := GetThemeFolder(CurrentBaseThemeIndexes[I]);
    if ThemeDir.IsSet then
    begin
      Candidate := ThemeDir.Append(RelativePath);
      if Candidate.IsFile then
        Exit(Candidate);
    end;
  end;
end;

function ParseScaleMode(const Value: string; Default: TLayoutScaleMode): TLayoutScaleMode;
begin
  if SameText(Value, 'stretch') then
    Result := lsStretch
  else if SameText(Value, 'uniform') then
    Result := lsUniform
  else if SameText(Value, 'crop') then
    Result := lsCrop
  else
    Result := Default;
end;

type
  TScoreSlotThemeTemplate = record
    PlayerStatic: AThemeStatic;
    PlayerTexts: AThemeText;
    TextName: TThemeText;
    TextScore: TThemeText;
    AvatarStatic: TThemeStatic;
    TextNotes: TThemeText;
    TextNotesScore: TThemeText;
    TextLineBonus: TThemeText;
    TextLineBonusScore: TThemeText;
    TextGoldenNotes: TThemeText;
    TextGoldenNotesScore: TThemeText;
    TextTotal: TThemeText;
    TextTotalScore: TThemeText;
    StaticBoxLightest: TThemeStatic;
    StaticBoxLight: TThemeStatic;
    StaticBoxDark: TThemeStatic;
    StaticRatings: TThemeStatic;
    StaticBackLevel: TThemeStatic;
    StaticBackLevelRound: TThemeStatic;
    StaticLevel: TThemeStatic;
    StaticLevelRound: TThemeStatic;
  end;

  TNamePlayerSelectTemplate = record
    Frame: TThemeStatic;
    Text: TThemeText;
    Avatar: TThemeStaticRectangle;
  end;

procedure ExpandScoreBounds(var Bounds: TPlayerSlotRect; X, Y, W, H: integer; var Initialized: boolean);
var
  MaxX: integer;
  MaxY: integer;
begin
  MaxX := X + W;
  MaxY := Y + H;

  if not Initialized then
  begin
    Bounds.X := X;
    Bounds.Y := Y;
    Bounds.W := W;
    Bounds.H := H;
    Initialized := true;
    Exit;
  end;

  Bounds.W := Max(Bounds.X + Bounds.W, MaxX) - Min(Bounds.X, X);
  Bounds.H := Max(Bounds.Y + Bounds.H, MaxY) - Min(Bounds.Y, Y);
  Bounds.X := Min(Bounds.X, X);
  Bounds.Y := Min(Bounds.Y, Y);
end;

function GetScoreTemplateBounds(const Template: TScoreSlotThemeTemplate): TPlayerSlotRect;
var
  Initialized: boolean;
  I: integer;
begin
  Initialized := false;

  ExpandScoreBounds(Result, Template.TextName.X, Template.TextName.Y, Template.TextName.W, Template.TextName.H, Initialized);
  ExpandScoreBounds(Result, Template.TextScore.X, Template.TextScore.Y, Template.TextScore.W, Template.TextScore.H, Initialized);
  ExpandScoreBounds(Result, Template.AvatarStatic.X, Template.AvatarStatic.Y, Template.AvatarStatic.W, Template.AvatarStatic.H, Initialized);
  ExpandScoreBounds(Result, Template.TextNotes.X, Template.TextNotes.Y, Template.TextNotes.W, Template.TextNotes.H, Initialized);
  ExpandScoreBounds(Result, Template.TextNotesScore.X, Template.TextNotesScore.Y, Template.TextNotesScore.W, Template.TextNotesScore.H, Initialized);
  ExpandScoreBounds(Result, Template.TextLineBonus.X, Template.TextLineBonus.Y, Template.TextLineBonus.W, Template.TextLineBonus.H, Initialized);
  ExpandScoreBounds(Result, Template.TextLineBonusScore.X, Template.TextLineBonusScore.Y, Template.TextLineBonusScore.W, Template.TextLineBonusScore.H, Initialized);
  ExpandScoreBounds(Result, Template.TextGoldenNotes.X, Template.TextGoldenNotes.Y, Template.TextGoldenNotes.W, Template.TextGoldenNotes.H, Initialized);
  ExpandScoreBounds(Result, Template.TextGoldenNotesScore.X, Template.TextGoldenNotesScore.Y, Template.TextGoldenNotesScore.W, Template.TextGoldenNotesScore.H, Initialized);
  ExpandScoreBounds(Result, Template.TextTotal.X, Template.TextTotal.Y, Template.TextTotal.W, Template.TextTotal.H, Initialized);
  ExpandScoreBounds(Result, Template.TextTotalScore.X, Template.TextTotalScore.Y, Template.TextTotalScore.W, Template.TextTotalScore.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticBoxLightest.X, Template.StaticBoxLightest.Y, Template.StaticBoxLightest.W, Template.StaticBoxLightest.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticBoxLight.X, Template.StaticBoxLight.Y, Template.StaticBoxLight.W, Template.StaticBoxLight.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticBoxDark.X, Template.StaticBoxDark.Y, Template.StaticBoxDark.W, Template.StaticBoxDark.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticRatings.X, Template.StaticRatings.Y, Template.StaticRatings.W, Template.StaticRatings.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticBackLevel.X, Template.StaticBackLevel.Y, Template.StaticBackLevel.W, Template.StaticBackLevel.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticBackLevelRound.X, Template.StaticBackLevelRound.Y, Template.StaticBackLevelRound.W, Template.StaticBackLevelRound.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticLevel.X, Template.StaticLevel.Y, Template.StaticLevel.W, Template.StaticLevel.H, Initialized);
  ExpandScoreBounds(Result, Template.StaticLevelRound.X, Template.StaticLevelRound.Y, Template.StaticLevelRound.W, Template.StaticLevelRound.H, Initialized);

  for I := 0 to High(Template.PlayerStatic) do
    ExpandScoreBounds(Result, Template.PlayerStatic[I].X, Template.PlayerStatic[I].Y, Template.PlayerStatic[I].W, Template.PlayerStatic[I].H, Initialized);

  for I := 0 to High(Template.PlayerTexts) do
    ExpandScoreBounds(Result, Template.PlayerTexts[I].X, Template.PlayerTexts[I].Y, Template.PlayerTexts[I].W, Template.PlayerTexts[I].H, Initialized);
end;

function GetThemePlayerBounds(const ThemePlayer: TThemeSingPlayer): TPlayerSlotRect;
var
  MinX: integer;
  MinY: integer;
  MaxX: integer;
  MaxY: integer;
begin
  MinX := Min(ThemePlayer.ScoreBackground.X, ThemePlayer.SingBar.X);
  MinY := Min(ThemePlayer.ScoreBackground.Y, ThemePlayer.Score.Y);
  MaxX := Max(ThemePlayer.ScoreBackground.X + ThemePlayer.ScoreBackground.W,
              ThemePlayer.SingBar.X + ThemePlayer.SingBar.W);
  MaxY := Max(ThemePlayer.ScoreBackground.Y + ThemePlayer.ScoreBackground.H,
              ThemePlayer.SingBar.Y + ThemePlayer.SingBar.H);

  Result.X := MinX;
  Result.Y := MinY;
  Result.W := MaxX - MinX;
  Result.H := MaxY - MinY;
end;

function GetNamePlayerSelectTemplateBounds(const Template: TNamePlayerSelectTemplate): TPlayerSlotRect;
var
  Initialized: boolean;
begin
  Initialized := false;
  ExpandScoreBounds(Result, Template.Frame.X, Template.Frame.Y, Template.Frame.W, Template.Frame.H, Initialized);
  ExpandScoreBounds(Result, Template.Avatar.X, Template.Avatar.Y, Template.Avatar.W, Template.Avatar.H, Initialized);
  ExpandScoreBounds(Result, Template.Text.X, Template.Text.Y, Max(Template.Frame.W, 1), Max(Template.Text.H, 1), Initialized);
end;

function GetNamePlayerSelectBaseBounds(const NameTheme: TThemeName): TPlayerSlotRect;
var
  Initialized: boolean;
begin
  Initialized := false;
  ExpandScoreBounds(Result, NameTheme.PlayerSelectTemplateFrame.X, NameTheme.PlayerSelectTemplateFrame.Y,
    NameTheme.PlayerSelectTemplateFrame.W, NameTheme.PlayerSelectTemplateFrame.H, Initialized);
  ExpandScoreBounds(Result, NameTheme.PlayerSelectTemplateAvatar.X, NameTheme.PlayerSelectTemplateAvatar.Y,
    NameTheme.PlayerSelectTemplateAvatar.W, NameTheme.PlayerSelectTemplateAvatar.H, Initialized);
  ExpandScoreBounds(Result, NameTheme.PlayerSelectTemplateText.X, NameTheme.PlayerSelectTemplateText.Y,
    Max(NameTheme.PlayerSelectTemplateFrame.W, 1), Max(NameTheme.PlayerSelectTemplateText.H, 1), Initialized);
end;

function GetNamePlayerSelectLayoutBounds(const BaseBounds: TPlayerSlotRect;
  const Layout: TThemeNamePlayerSelectLayout): TPlayerSlotRect;
begin
  Result := Layout.Area;

  if BaseBounds.W > 0 then
    Result.W := Max(Result.W, BaseBounds.W);
  if BaseBounds.H > 0 then
    Result.H := Max(Result.H, BaseBounds.H);
end;

function GetNamePlayerSelectSlotRect(PlayerIndex, PlayerCount: integer;
  const BaseBounds, LayoutBounds: TPlayerSlotRect; const Layout: TThemeNamePlayerSelectLayout): TPlayerSlotRect;
var
  LayoutPlayerCount: integer;
  Cols: integer;
  Rows: integer;
  ColIndex: integer;
  RowIndex: integer;
  SlotWidth: integer;
  SlotHeight: integer;
begin
  Result := BaseBounds;

  if (PlayerIndex < 0) or (PlayerIndex >= PlayerCount) then
    Exit;

  LayoutPlayerCount := Max(PlayerCount, Layout.MinPlayerCount);
  Cols := Min(Layout.MaxColumns, LayoutPlayerCount);
  Rows := (LayoutPlayerCount + Cols - 1) div Cols;
  if (Cols <= 0) or (Rows <= 0) then
    Exit;

  ColIndex := PlayerIndex mod Cols;
  RowIndex := PlayerIndex div Cols;

  SlotWidth := LayoutBounds.W div Cols;
  SlotHeight := LayoutBounds.H div Rows;

  Result.X := LayoutBounds.X + ColIndex * SlotWidth;
  Result.Y := LayoutBounds.Y + Round(RowIndex * (SlotHeight / Max(Layout.RowHeightDivisor, 1.0)));

  if ColIndex = Cols - 1 then
    Result.W := LayoutBounds.X + LayoutBounds.W - Result.X
  else
    Result.W := SlotWidth;

  if RowIndex = Rows - 1 then
    Result.H := LayoutBounds.Y + LayoutBounds.H - Result.Y
  else
    Result.H := SlotHeight;
end;

function GetNamePlayerSelectMaxScale(PlayerCount: integer; const Layout: TThemeNamePlayerSelectLayout): real;
begin
  if PlayerCount <= 2 then
    Exit(Layout.MaxScaleSmall);
  if PlayerCount <= 4 then
    Exit(Layout.MaxScaleMedium);
  Result := Layout.MaxScaleDefault;
end;

procedure GetSingHeaderPlacement(PlayerCount, PlayerIndex: integer; const Lane: TSingLaneLayout;
  const Config: TThemeSingPlayerWidgetLayout; out Left, Width, Top: integer; out Scale: real; ReserveTopLyrics: boolean);
var CellWidth: real;
begin
  Left := Lane.ColumnLeft;
  Width := Lane.ColumnWidth;
  Scale := Lane.WidgetScale;
  Top := Max(10, Lane.RowAnchorY - GetSingHeaderTopOffset(Config, Lane.GridRows, Scale));
  if not Config.DockTop or ReserveTopLyrics then Exit;
  // Share the available width across any number of players on this screen.
  CellWidth := Theme.Sing.PlayerLayout.ColumnContainerWidth / Max(1, PlayerCount);
  Width := Min(Config.DockW, Max(1, Floor(CellWidth)));
  Scale := Min(1.0, Width / Config.ReferenceW);
  if PlayerCount > 1 then
    Left := Theme.Sing.PlayerLayout.ColumnContainerLeft + Round(PlayerIndex *
      (Theme.Sing.PlayerLayout.ColumnContainerWidth - Width) / (PlayerCount - 1))
  else Left := Theme.Sing.PlayerLayout.ColumnContainerLeft;
  Top := Config.DockY;
end;

function GetSingHeaderTopOffset(const Layout: TThemeSingPlayerWidgetLayout;
  RowCount: integer; Scale: real): integer;
var
  BaseOffset: integer;
begin
  BaseOffset := Layout.HeaderOffsetTopBase +
    Max(0, RowCount - 1) * Layout.HeaderOffsetTopPerExtraRow;
  Result := Round(BaseOffset * Scale);
end;

function GetSingPlayerWidgetX(BaseX, BaseW, ActualW, LaneLeft, LaneWidth: integer;
  AnchorX, Scale: real; const Layout: TThemeSingPlayerWidgetLayout): integer;
var
  ClampedAnchor: real;
  ReferenceAnchor: real;
  ElementAnchor: real;
  TargetAnchor: real;
begin
  ClampedAnchor := EnsureRange(AnchorX, 0.0, 1.0);
  ReferenceAnchor := Layout.ReferenceX + Layout.ReferenceW * ClampedAnchor;
  ElementAnchor := BaseX + BaseW * ClampedAnchor;
  TargetAnchor := LaneLeft + LaneWidth * ClampedAnchor;
  Result := Round(TargetAnchor + (ElementAnchor - ReferenceAnchor) * Scale -
    ActualW * ClampedAnchor);
end;

function GetSingPlayerWidgetY(BaseY, GroupTop: integer; Scale: real;
  const Layout: TThemeSingPlayerWidgetLayout): integer;
begin
  Result := GroupTop + Round((BaseY - Layout.ReferenceY) * Scale);
end;

function TransformNamePlayerSelectStatic(const Source: TThemeStatic; const SourceBounds, SlotRect: TPlayerSlotRect): TThemeStatic;
var
  FittedRect: TPlayerSlotRect;
begin
  Result := Source;
  FittedRect := GetFittedSlotRect(SourceBounds, SlotRect, 1.0);
  Result.X := ScaleCoordToSlot(Source.X, SourceBounds.X, SourceBounds.W, FittedRect.X, FittedRect.W);
  Result.Y := ScaleCoordToSlot(Source.Y, SourceBounds.Y, SourceBounds.H, FittedRect.Y, FittedRect.H);
  Result.W := ScaleLengthToSlot(Source.W, SourceBounds.W, FittedRect.W);
  Result.H := ScaleLengthToSlot(Source.H, SourceBounds.H, FittedRect.H);
end;

function TransformNamePlayerSelectText(const Source: TThemeText; const SourceBounds, SlotRect: TPlayerSlotRect): TThemeText;
var
  FittedRect: TPlayerSlotRect;
begin
  Result := Source;
  FittedRect := GetFittedSlotRect(SourceBounds, SlotRect, 1.0);
  Result.X := ScaleCoordToSlot(Source.X, SourceBounds.X, SourceBounds.W, FittedRect.X, FittedRect.W);
  Result.Y := ScaleCoordToSlot(Source.Y, SourceBounds.Y, SourceBounds.H, FittedRect.Y, FittedRect.H);
  Result.Size := Max(8, ScaleLengthToSlot(Source.Size, SourceBounds.H, FittedRect.H));
end;

function TransformNamePlayerSelectAvatar(const Source: TThemeStaticRectangle; const SourceBounds, SlotRect: TPlayerSlotRect): TThemeStaticRectangle;
var
  FittedRect: TPlayerSlotRect;
begin
  Result := Source;
  FittedRect := GetFittedSlotRect(SourceBounds, SlotRect, 1.0);
  Result.X := ScaleCoordToSlot(Source.X, SourceBounds.X, SourceBounds.W, FittedRect.X, FittedRect.W);
  Result.Y := ScaleCoordToSlot(Source.Y, SourceBounds.Y, SourceBounds.H, FittedRect.Y, FittedRect.H);
  Result.W := ScaleLengthToSlot(Source.W, SourceBounds.W, FittedRect.W);
  Result.H := ScaleLengthToSlot(Source.H, SourceBounds.H, FittedRect.H);
end;

procedure AssignNamePlayerSelectSlot(var NameTheme: TThemeName; const Template: TNamePlayerSelectTemplate;
  const SourceBounds, LayoutBounds: TPlayerSlotRect; PlayerIndex: integer);
var
  SlotRect: TPlayerSlotRect;
begin
  SlotRect := GetNamePlayerSelectSlotRect(PlayerIndex, UIni.IMaxPlayerCount, SourceBounds, LayoutBounds, NameTheme.PlayerSelectLayout);
  NameTheme.PlayerSelect[PlayerIndex] := TransformNamePlayerSelectStatic(Template.Frame, SourceBounds, SlotRect);
  NameTheme.PlayerSelectText[PlayerIndex] := TransformNamePlayerSelectText(Template.Text, SourceBounds, SlotRect);
  NameTheme.PlayerSelectAvatar[PlayerIndex] := TransformNamePlayerSelectAvatar(Template.Avatar, SourceBounds, SlotRect);
end;

function GetThemePlayerScoreLayoutBounds(const BaseBounds, LayoutArea: TPlayerSlotRect;
  PlayerCountOnScreen: integer): TPlayerSlotRect;
var
  Grid: TPlayerGrid;
begin
  Grid := GetScorePlayerGrid(PlayerCountOnScreen, LayoutArea.W, LayoutArea.H,
    Theme.Score.PlayerLayoutExtraColsBias);
  Result := GetScaledGridLayoutBounds(BaseBounds, LayoutArea, Grid);
end;

function TransformScoreStatic(const Source: TThemeStatic; const SourceBounds, SlotRect: TPlayerSlotRect): TThemeStatic;
var
  Scale: real;
begin
  Result := Source;
  Result.X := ScaleCoordToSlot(Source.X, SourceBounds.X, SourceBounds.W, SlotRect.X, SlotRect.W);
  Result.Y := ScaleCoordToSlot(Source.Y, SourceBounds.Y, SourceBounds.H, SlotRect.Y, SlotRect.H);
  Result.W := ScaleLengthToSlot(Source.W, SourceBounds.W, SlotRect.W);
  Result.H := ScaleLengthToSlot(Source.H, SourceBounds.H, SlotRect.H);
  // Preserve 1px theme separators as hairlines instead of scaling them into bands.
  if Source.W = 1 then
    Result.W := 1;
  if Source.H = 1 then
    Result.H := 1;
  Scale := Min(SlotRect.W / Max(1.0, SourceBounds.W), SlotRect.H / Max(1.0, SourceBounds.H));
  Result.Reflectionspacing := Source.Reflectionspacing * Scale;
end;

function TransformScoreText(const Source: TThemeText; const SourceBounds, SlotRect: TPlayerSlotRect): TThemeText;
var
  Scale: real;
begin
  Result := Source;
  Result.X := ScaleCoordToSlot(Source.X, SourceBounds.X, SourceBounds.W, SlotRect.X, SlotRect.W);
  Result.Y := ScaleCoordToSlot(Source.Y, SourceBounds.Y, SourceBounds.H, SlotRect.Y, SlotRect.H);
  Result.W := ScaleLengthToSlot(Source.W, SourceBounds.W, SlotRect.W);
  Result.H := ScaleLengthToSlot(Source.H, SourceBounds.H, SlotRect.H);

  Scale := Min(SlotRect.W / Max(1.0, SourceBounds.W), SlotRect.H / Max(1.0, SourceBounds.H));
  Result.Size := Max(1, Round(Source.Size * Scale));
  Result.ReflectionSpacing := Source.ReflectionSpacing * Scale;
end;

function TransformScoreStatics(const Source: AThemeStatic; const SourceBounds, SlotRect: TPlayerSlotRect): AThemeStatic;
var
  I: integer;
begin
  SetLength(Result, Length(Source));
  for I := 0 to High(Source) do
    Result[I] := TransformScoreStatic(Source[I], SourceBounds, SlotRect);
end;

function TransformScoreTexts(const Source: AThemeText; const SourceBounds, SlotRect: TPlayerSlotRect): AThemeText;
var
  I: integer;
begin
  SetLength(Result, Length(Source));
  for I := 0 to High(Source) do
    Result[I] := TransformScoreText(Source[I], SourceBounds, SlotRect);
end;

procedure AssignScoreThemeSlot(var ScoreTheme: TThemeScore; const Template: TScoreSlotThemeTemplate;
  const SourceBounds, LayoutBounds: TPlayerSlotRect; LayoutPlayerCount, LayoutPlayerIndex, TargetSlotIndex: integer);
var
  SlotRect: TPlayerSlotRect;
  Grid: TPlayerGrid;
begin
  Grid := GetScorePlayerGrid(LayoutPlayerCount, LayoutBounds.W, LayoutBounds.H,
    ScoreTheme.PlayerLayoutExtraColsBias);
  SlotRect := GetPlayerSlotRect(LayoutPlayerIndex, Grid, LayoutBounds.X, LayoutBounds.Y, LayoutBounds.W, LayoutBounds.H);

  ScoreTheme.PlayerStatic[TargetSlotIndex] := TransformScoreStatics(Template.PlayerStatic, SourceBounds, SlotRect);
  ScoreTheme.PlayerTexts[TargetSlotIndex] := TransformScoreTexts(Template.PlayerTexts, SourceBounds, SlotRect);
  ScoreTheme.TextName[TargetSlotIndex] := TransformScoreText(Template.TextName, SourceBounds, SlotRect);
  ScoreTheme.TextScore[TargetSlotIndex] := TransformScoreText(Template.TextScore, SourceBounds, SlotRect);
  ScoreTheme.AvatarStatic[TargetSlotIndex] := TransformScoreStatic(Template.AvatarStatic, SourceBounds, SlotRect);
  ScoreTheme.TextNotes[TargetSlotIndex] := TransformScoreText(Template.TextNotes, SourceBounds, SlotRect);
  ScoreTheme.TextNotesScore[TargetSlotIndex] := TransformScoreText(Template.TextNotesScore, SourceBounds, SlotRect);
  ScoreTheme.TextLineBonus[TargetSlotIndex] := TransformScoreText(Template.TextLineBonus, SourceBounds, SlotRect);
  ScoreTheme.TextLineBonusScore[TargetSlotIndex] := TransformScoreText(Template.TextLineBonusScore, SourceBounds, SlotRect);
  ScoreTheme.TextGoldenNotes[TargetSlotIndex] := TransformScoreText(Template.TextGoldenNotes, SourceBounds, SlotRect);
  ScoreTheme.TextGoldenNotesScore[TargetSlotIndex] := TransformScoreText(Template.TextGoldenNotesScore, SourceBounds, SlotRect);
  ScoreTheme.TextTotal[TargetSlotIndex] := TransformScoreText(Template.TextTotal, SourceBounds, SlotRect);
  ScoreTheme.TextTotalScore[TargetSlotIndex] := TransformScoreText(Template.TextTotalScore, SourceBounds, SlotRect);
  ScoreTheme.StaticBoxLightest[TargetSlotIndex] := TransformScoreStatic(Template.StaticBoxLightest, SourceBounds, SlotRect);
  ScoreTheme.StaticBoxLight[TargetSlotIndex] := TransformScoreStatic(Template.StaticBoxLight, SourceBounds, SlotRect);
  ScoreTheme.StaticBoxDark[TargetSlotIndex] := TransformScoreStatic(Template.StaticBoxDark, SourceBounds, SlotRect);
  ScoreTheme.StaticRatings[TargetSlotIndex] := TransformScoreStatic(Template.StaticRatings, SourceBounds, SlotRect);
  ScoreTheme.StaticBackLevel[TargetSlotIndex] := TransformScoreStatic(Template.StaticBackLevel, SourceBounds, SlotRect);
  ScoreTheme.StaticBackLevelRound[TargetSlotIndex] := TransformScoreStatic(Template.StaticBackLevelRound, SourceBounds, SlotRect);
  ScoreTheme.StaticLevel[TargetSlotIndex] := TransformScoreStatic(Template.StaticLevel, SourceBounds, SlotRect);
  ScoreTheme.StaticLevelRound[TargetSlotIndex] := TransformScoreStatic(Template.StaticLevelRound, SourceBounds, SlotRect);
end;

constructor TTheme.Create;
begin
  inherited Create();

  Loading := TThemeLoading.Create;
  Main := TThemeMain.Create;
  Name := TThemeName.Create;
  Song := TThemeSong.Create;
  Sing := TThemeSing.Create;
  Score := TThemeScore.Create;
  HighScores := TThemeHighScores.Create;
  Options := TThemeOptions.Create;
  OptionsSub := TThemeOptionsSub.Create;

  EditSub := TThemeEditSub.Create;

  ErrorPopup := TThemeError.Create;
  CheckPopup := TThemeCheck.Create;
  InsertUserPopup := TThemeInsertUser.Create;
  SendScorePopup := TThemeSendScore.Create;
  ScoreDownloadPopup := TThemeScoreDownload.Create;

  HelpPopup := TThemeHelp.Create;

  SongMenu := TThemeSongMenu.Create;
  SongJumpto := TThemeSongJumpto.Create;
  //Party Screens
  PartyNewRound := TThemePartyNewRound.Create;
  PartyWin := TThemePartyWin.Create;
  PartyScore := TThemePartyScore.Create;
  PartyOptions := TThemePartyOptions.Create;
  PartyPlayer := TThemePartyPlayer.Create;
  PartyRounds := TThemePartyRounds.Create;

  // Tournament
  PartyTournamentPlayer := TThemePartyTournamentPlayer.Create;
  PartyTournamentOptions := TThemePartyTournamentOptions.Create;
  PartyTournamentRounds := TThemePartyTournamentRounds.Create;
  PartyTournamentWin := TThemePartyTournamentWin.Create;

  // About
  AboutMain :=   TThemeAboutMain.Create;

  //Stats Screens:
  StatMain :=   TThemeStatMain.Create;
  StatDetail := TThemeStatDetail.Create;

  LayoutScreenW := 800;
  LayoutScreenH := 600;

  //LoadTheme(FileName, Color);
  LoadList;
end;

procedure TTheme.OpenFile(ThemeNum: integer);
begin
  CurrentThemeIndex := ThemeNum;
  SetLength(CurrentBaseThemeIndexes, 0);

  ThemeIni := TMemIniFile.Create(Themes[ThemeNum].FileName.ToNative);
  SetLength(BaseThemeInis, 0);

  // Load base theme if declared
  if (Themes[ThemeNum].BaseTheme <> '') then
    AddBaseThemeChain(Themes[ThemeNum].BaseTheme, 0);

  KeycapSections := GetSectionList('Keycaps');
end;

procedure TTheme.CloseFile;
var
  I: integer;
begin
  KeycapSections := nil;
  freeandnil(ThemeIni);
  for I := Low(BaseThemeInis) to High(BaseThemeInis) do
    FreeAndNil(BaseThemeInis[I]);
  SetLength(BaseThemeInis, 0);
end;

function TTheme.FindThemeIndex(const ThemeName: string): integer;
var
  I: integer;
begin
  Result := -1;
  for I := Low(Themes) to High(Themes) do
  begin
    if CompareText(ThemeName, Themes[I].Name) = 0 then
    begin
      Result := I;
      Exit;
    end;
  end;
end;

procedure TTheme.AddBaseThemeChain(const ThemeName: string; Depth: integer);
var
  ThemeIndex: integer;
  BaseIndex: integer;
begin
  if ThemeName = '' then
    Exit;

  if Depth >= MAX_INHERITANCE then
  begin
    Log.LogError('Maximum base theme inheritance depth exceeded for theme "' + ThemeName + '"', 'TTheme.LoadTheme');
    Exit;
  end;

  ThemeIndex := FindThemeIndex(ThemeName);
  if ThemeIndex < 0 then
  begin
    Log.LogError('Base theme not found: ' + ThemeName, 'TTheme.LoadTheme');
    Exit;
  end;

  for BaseIndex := Low(BaseThemeInis) to High(BaseThemeInis) do
  begin
    if CompareText(Themes[ThemeIndex].FileName.ToNative, BaseThemeInis[BaseIndex].FileName) = 0 then
    begin
      Log.LogError('Circular base theme inheritance detected for theme "' + ThemeName + '"', 'TTheme.LoadTheme');
      Exit;
    end;
  end;

  BaseIndex := Length(BaseThemeInis);
  SetLength(BaseThemeInis, BaseIndex + 1);
  BaseThemeInis[BaseIndex] := TMemIniFile.Create(Themes[ThemeIndex].FileName.ToNative);
  SetLength(CurrentBaseThemeIndexes, Length(CurrentBaseThemeIndexes) + 1);
  CurrentBaseThemeIndexes[High(CurrentBaseThemeIndexes)] := ThemeIndex;

  if Themes[ThemeIndex].BaseTheme <> '' then
    AddBaseThemeChain(Themes[ThemeIndex].BaseTheme, Depth + 1);
end;

procedure TTheme.LoadHeader(FileName: IPath);
  var
    Entry: TThemeEntry;
    Ini: TMemIniFile;
    SkinName: string;
    SkinsFound: boolean;
    ThemeVersion: string;
    I: integer;
    Len: integer;
    Skins: TUTF8StringDynArray;
begin
  Entry.Filename := Path(FileName.ToNative());
  //read info from theme header
  Ini := TMemIniFile.Create(Entry.Filename.ToNative);

  Entry.Name := Ini.ReadString('Theme', 'Name', FileName.GetName().SetExtension('').ToNative);
  Entry.BaseTheme := Ini.ReadString('Theme', 'BaseTheme', '');
  ThemeVersion := Trim(UpperCase(Ini.ReadString('Theme', 'US_Version', 'no version tag')));
  Entry.Creator := Ini.ReadString('Theme', 'Creator', 'Unknown');
  SkinName := Ini.ReadString('Theme', 'DefaultSkin', FileName.SetExtension('').ToNative);

  Ini.Free;

  if (ThemeExists(Entry.Name)) then
    Exit;

  // don't load theme with wrong version tag
  if ThemeVersion <> 'USD 110' then
  begin
    Log.LogWarn('Wrong Version (' + ThemeVersion + ') in Theme : ' + Entry.Name, 'Theme.LoadHeader');
  end
  else
  begin
    //Search for Skins for this Theme
    SkinsFound := false;
    for I := Low(Skin.Skin) to High(Skin.Skin) do
    begin
      if (CompareText(Skin.Skin[I].Theme, Entry.Name) = 0) then
      begin
        SkinsFound := true;
        break;
      end;
    end;

    if SkinsFound then
    begin
      { found a valid Theme }
      // set correct default skin
      Skin.GetSkinsByTheme(Entry.Name, Skins);
      Entry.DefaultSkin := max(0, GetArrayIndex(Skins, SkinName, true));

      Len := Length(Themes);
      SetLength(Themes, Len + 1);
      SetLength(ITheme, Len + 1);
      Themes[Len] := Entry;
      ITheme[Len] := Entry.Name;
    end;
  end;
end;

procedure TTheme.LoadList;
  var
    Iter: IFileIterator;
    FileInfo: TFileInfo;
    I: integer;
    ThemePath: IPath;
begin
  for I := 0 to ThemePaths.Count - 1 do
  begin
    ThemePath := IPath(ThemePaths[I]);
    Log.LogStatus('Searching for Theme : ' + ThemePath.ToNative + '*.ini', 'Theme.LoadList');
    Iter := FileSystem.FileFind(ThemePath.Append('*.ini'), 0);
    while (Iter.HasNext) do
    begin
      FileInfo := Iter.Next;
      Log.LogStatus('Found Theme: ' + FileInfo.Name.ToNative, 'Theme.LoadList');
      LoadHeader(ThemePath.Append(Fileinfo.Name));
    end;
  end;
end;

function TTheme.ThemeExists(Name: string): boolean;
var
  I: integer;
begin
  Result := false;
  for I := Low(Themes) to High(Themes) do
  begin
    if (Themes[I].Name = Name) then
    begin
      Result := true;
      Exit;
    end;
  end;
end;

function TTheme.LoadTheme(ThemeNum: integer; sColor: integer): boolean;
var
  I, J:    integer;
  IniFile: TMemIniFile;
  SectionList: TThemeSectionList;
  NamePlayerSelectTemplate: TNamePlayerSelectTemplate;
  NamePlayerSelectBounds: TPlayerSlotRect;
  NamePlayerSelectLayoutBounds: TPlayerSlotRect;
begin
  Result := false;

  CreateThemeObjects();

  Log.LogStatus('Loading: '+ Themes[ThemeNum].FileName.ToNative, 'TTheme.LoadTheme');

  if not Themes[ThemeNum].FileName.IsFile() then
  begin
    Log.LogError('Theme does not exist ('+ Themes[ThemeNum].FileName.ToNative +')', 'TTheme.LoadTheme');
  end;

  if Themes[ThemeNum].FileName.IsFile() then
  begin
    Result := true;
    OpenFile(ThemeNum);
    BoldSelection := ReadBool(GetSectionList('Selection'), 'Bold', false);
    DefaultButtonAlpha := 0.9;
    for I := High(BaseThemeInis) downto Low(BaseThemeInis) do
      DefaultButtonAlpha := StrToFloatDef(
          BaseThemeInis[I].ReadString('Theme', 'ButtonAlpha', ''), DefaultButtonAlpha);
    DefaultButtonAlpha := EnsureRange(ReadFloat(GetSectionList('Theme'),
        'ButtonAlpha', DefaultButtonAlpha), 0.0, 1.0);
    SectionList := GetSectionList('SongProblemIndicator');
    with SongProblemIndicator do
    begin
      X := ReadInteger(SectionList, 'X', 748);
      Y := ReadInteger(SectionList, 'Y', 10);
      W := Max(0, ReadInteger(SectionList, 'W', 42));
      H := Max(0, ReadInteger(SectionList, 'H', 42));
      Z := ReadFloat(SectionList, 'Z', 0.99);
      Tex := ReadString(SectionList, 'Tex', 'IconSongProblem');
      ColR := EnsureRange(ReadFloat(SectionList, 'ColR', 1), 0.0, 1.0);
      ColG := EnsureRange(ReadFloat(SectionList, 'ColG', 1), 0.0, 1.0);
      ColB := EnsureRange(ReadFloat(SectionList, 'ColB', 1), 0.0, 1.0);
      Alpha := EnsureRange(ReadFloat(SectionList, 'Alpha', 0.6), 0.0, 1.0);
    end;
    if ThemeIni.ReadString('Theme', 'Name', '') <> '' then
    begin
      LayoutScreenW := ThemeIni.ReadInteger('Theme', 'ScreenW', 0);
      LayoutScreenH := ThemeIni.ReadInteger('Theme', 'ScreenH', 0);
      for I := Low(BaseThemeInis) to High(BaseThemeInis) do
      begin
        if LayoutScreenW <= 0 then
          LayoutScreenW := BaseThemeInis[I].ReadInteger('Theme', 'ScreenW', 0);
        if LayoutScreenH <= 0 then
          LayoutScreenH := BaseThemeInis[I].ReadInteger('Theme', 'ScreenH', 0);
      end;
      if LayoutScreenW <= 0 then
        LayoutScreenW := 800;
      if LayoutScreenH <= 0 then
        LayoutScreenH := 600;

      {Skin.SkinName := ThemeIni.ReadString('Theme', 'Name', 'Singstar');
      Skin.SkinPath := 'Skins\' + Skin.SkinName + '\';
      Skin.SkinReg := false; }
      Skin.Color := sColor;

      if (Length(ISkin) = 0) then
      begin
        Log.LogError('Theme has no selectable skins (' + Themes[ThemeNum].Name + ')', 'TTheme.LoadTheme');
        CloseFile;
        Exit(false);
      end;

      if (Ini.SkinNo < Low(ISkin)) or (Ini.SkinNo > High(ISkin)) then
        Ini.SkinNo := EnsureRange(Themes[ThemeNum].DefaultSkin, Low(ISkin), High(ISkin));

      Skin.LoadSkin(ISkin[Ini.SkinNo], Themes[ThemeNum].Name);

      LoadColors;
      NameSuggestionAlpha := EnsureRange(ReadFloat(GetSectionList('NameSuggestions'), 'Alpha', 0.5), 0.0, 1.0);

//      ThemeIni.Free;
//      ThemeIni := TIniFile.Create('Themes\Singstar\Main.ini');

      // Loading
      ThemeLoadBasic(Loading, 'Loading');
      ThemeLoadText(Loading.TextLoading, 'LoadingTextLoading');
      ThemeLoadOptionalStatic(Loading.StaticAnimation, 'LoadingStaticAnimation');

      // Main
      ThemeLoadBasic(Main, 'Main');

      ThemeLoadText(Main.TextDescription, 'MainTextDescription');
      ThemeLoadText(Main.TextDescriptionLong, 'MainTextDescriptionLong');
      Main.TextSongLoadWarning := Main.TextDescriptionLong;
      Main.TextSongLoadWarning.X := 40; Main.TextSongLoadWarning.Y := 510;
      Main.TextSongLoadWarning.W := 400; Main.TextSongLoadWarning.H := 28;
      Main.TextSongLoadWarning.Size := 18; Main.TextSongLoadWarning.Align := 0;
      Main.TextSongLoadWarning.ColR := 1; Main.TextSongLoadWarning.ColG := 0.85;
      Main.TextSongLoadWarning.ColB := 0.45;
      Main.TextSongLoadWarning.Reflection := false;
      if Length(GetSectionList('MainTextSongLoadWarning')) > 0 then
        ThemeLoadText(Main.TextSongLoadWarning, 'MainTextSongLoadWarning');
      ThemeLoadMainButtons;
      ThemeLoadMainPreviews;
      SetLength(Main.ButtonCollection, 0);

      Main.Description[0] := Language.Translate('SING_SING');
      Main.DescriptionLong[0] := Language.Translate('SING_SING_DESC');
      Main.Description[1] := Language.Translate('SING_MULTI');
      Main.DescriptionLong[1] := Language.Translate('SING_MULTI_DESC');
      Main.Description[2] := Language.Translate('SING_STATS');
      Main.DescriptionLong[2] := Language.Translate('SING_STATS_DESC');
      Main.Description[3] := Language.Translate('SING_SETTINGS');
      Main.DescriptionLong[3] := Language.Translate('SING_GAME_OPTIONS_DESC');
      Main.Description[4] := Language.Translate('SING_ABOUT');
      Main.DescriptionLong[4] := Language.Translate('SING_ABOUT_DESC');
      Main.Description[5] := Language.Translate('SING_EXIT');
      Main.DescriptionLong[5] := Language.Translate('SING_EXIT_DESC');

      //Main Desc Text Translation End

      if Main.DynamicDescription then
      begin
        Main.TextDescription.Text := Main.Description[0];
        Main.TextDescriptionLong.Text := Main.DescriptionLong[0];
      end;

      // Name
      ThemeLoadBasic(Name, 'Name');
      Name.TintControls := ReadBool(GetSectionList('Name'), 'TintControls', true);

      SectionList := GetSectionList('NameCards');
      Name.Cards.Enabled := ReadBool(SectionList, 'Enabled', false);
      Name.Cards.Area.X := ReadInteger(SectionList, 'X', 30);
      Name.Cards.Area.Y := ReadInteger(SectionList, 'Y', 172);
      Name.Cards.Area.W := Max(1, ReadInteger(SectionList, 'W', 740));
      Name.Cards.Area.H := Max(1, ReadInteger(SectionList, 'H', 320));
      Name.Cards.Columns := EnsureRange(ReadInteger(SectionList, 'Columns', 3), 1, UIni.IMaxPlayerCount);
      Name.Cards.Rows := EnsureRange(ReadInteger(SectionList, 'Rows', 2), 1, UIni.IMaxPlayerCount);
      Name.Cards.Gap := Max(0, ReadInteger(SectionList, 'Gap', 12));
      Name.Cards.MaxH := Max(1, ReadInteger(SectionList, 'MaxH', 225));
      if Name.Cards.Enabled then
      begin
        ThemeLoadStatic(Name.Cards.Panel, 'NameCardPanel');
        ThemeLoadStatic(Name.Cards.Focus, 'NameCardFocus');
        ThemeLoadPosition(Name.Cards.Avatar, 'NameCardAvatar');
        ThemeLoadText(Name.Cards.NameText, 'NameCardName');
        Name.Cards.EditOutside := ReadBool(SectionList, 'EditOutside', false);
        Name.Cards.ShowLabel := ReadBool(SectionList, 'ShowLabel', true);
        Name.TintControls := ReadBool(SectionList, 'TintControls', Name.TintControls);
        Name.Cards.Initials := ReadBool(SectionList, 'Initials', false);
        Name.Cards.LevelSegments := ReadBool(SectionList, 'LevelSegments', false);
      end;
      ThemeLoadButton(Name.PlayerButtonName, 'NamePlayerButtonName');
      ThemeLoadButton(Name.PlayerButtonAvatar, 'NamePlayerButtonAvatar');

      IniFile := ResolveThemeFile('NamePlayerScrollAvatar');
      Name.PlayerScrollAvatar.NumAvatars := IniFile.ReadInteger('NamePlayerScrollAvatar', 'Count', 5);
      Name.PlayerScrollAvatar.DistanceAvatars := IniFile.ReadInteger('NamePlayerScrollAvatar', 'Distance', 40);

      ThemeLoadButton(Name.PlayerAvatar, 'NamePlayerAvatar');

      ThemeLoadSelectSlide(Name.SelectPlayersCount, 'NameSelectPlayerCount');
      // Some older themes place the count control outside the screen.
      // Keep the local player count available when there are no microphones.
      // Some older themes place the count control outside the screen.
      // Player setup now needs it to reach lyrics-only and phone-only modes.
      with Name.SelectPlayersCount do
        if (X < 0) or (Y < 0) or (X + W + SkipX + SBGW > 800) or
           (Y + H > 600) or (H <= 1) or (SBGW <= 1) then
        begin
          ThemeLoadSelectSlide(Name.SelectPlayersCount, 'OptionsSubSelectSlide');
          X := 170;
          Y := 130;
          W := 200;
          H := 32;
          SkipX := 8;
          SBGW := 270;
          TextSize := 16;
          Text := Language.Translate('NAME_PLAYERS_COUNT');
          ArrowW := 16;
          ArrowH := 18;
        end;
      ThemeLoadSelectSlide(Name.SelectPlayerColor, 'NameSelectPlayerColor');
      ThemeLoadSelectSlide(Name.SelectPlayerLevel, 'NameSelectPlayerLevel');
      Name.SelectPlayerVoice := Name.SelectPlayerLevel;
      Name.SelectPlayerVoice.Y := Name.SelectPlayerLevel.Y + Name.SelectPlayerLevel.H + 5;
      if ThemeIni.SectionExists('NameSelectPlayerVoice') then
        ThemeLoadSelectSlide(Name.SelectPlayerVoice, 'NameSelectPlayerVoice');
      Name.AutoPlacePlayerMic := ResolveThemeFile('NameSelectPlayerMic') = nil;
      if not Name.AutoPlacePlayerMic then
        ThemeLoadSelectSlide(Name.SelectPlayerMic, 'NameSelectPlayerMic')
      else
      begin
        Name.SelectPlayerMic := Name.SelectPlayerLevel;
        if Name.SelectPlayerMic.TexSBG = '' then
          ThemeLoadSelectSlide(Name.SelectPlayerMic, 'OptionsSubSelectSlide');
        with Name.SelectPlayerMic do
        begin
          X := 0;
          Y := 0;
          W := 0;
          H := 20;
          SBGW := 260;
          SkipX := 0;
          TextSize := 15;
          ArrowW := 16;
          ArrowH := 18;
        end;
      end;
      Name.SelectPlayerMic.Text := '';

      ThemeLoadStatic(NamePlayerSelectTemplate.Frame, 'NamePlayerSelectTemplateFrame');
      ThemeLoadText(NamePlayerSelectTemplate.Text, 'NamePlayerSelectTemplateText');
      ThemeLoadStaticRectangle(NamePlayerSelectTemplate.Avatar, 'NamePlayerSelectTemplateAvatar');
      Name.PlayerSelectTemplateFrame := NamePlayerSelectTemplate.Frame;
      Name.PlayerSelectTemplateText := NamePlayerSelectTemplate.Text;
      Name.PlayerSelectTemplateAvatar := NamePlayerSelectTemplate.Avatar;
      SectionList := GetSectionList('NamePlayerSelectGrid');
      if Length(SectionList) = 0 then
        SectionList := GetSectionList('NamePlayerSelectLayout');
      Name.PlayerSelectLayout.Area.X := ReadInteger(SectionList, 'GridX', ReadInteger(SectionList, 'X', 30));
      Name.PlayerSelectLayout.Area.Y := ReadInteger(SectionList, 'GridY', ReadInteger(SectionList, 'Y', 185));
      Name.PlayerSelectLayout.Area.W := ReadInteger(SectionList, 'GridW', ReadInteger(SectionList, 'W', 760));
      Name.PlayerSelectLayout.Area.H := ReadInteger(SectionList, 'GridH', ReadInteger(SectionList, 'H', 155));
      Name.PlayerSelectLayout.MinPlayerCount := ReadInteger(SectionList, 'MinimumVisibleSlots',
        ReadInteger(SectionList, 'MinPlayerCount', 2));
      Name.PlayerSelectLayout.MaxColumns := ReadInteger(SectionList, 'MaximumColumns',
        ReadInteger(SectionList, 'MaxColumns', 12));
      Name.PlayerSelectLayout.RowHeightDivisor := ReadFloat(SectionList, 'RowVerticalSpreadDivisor',
        ReadFloat(SectionList, 'RowHeightDivisor', 1.5));
      Name.PlayerSelectLayout.MaxScaleSmall := ReadFloat(SectionList, 'MaxScaleUpTo2Players',
        ReadFloat(SectionList, 'MaxScaleSmall', 1.35));
      Name.PlayerSelectLayout.MaxScaleMedium := ReadFloat(SectionList, 'MaxScaleUpTo4Players',
        ReadFloat(SectionList, 'MaxScaleMedium', 1.15));
      Name.PlayerSelectLayout.MaxScaleDefault := ReadFloat(SectionList, 'MaxScaleDefault',
        ReadFloat(SectionList, 'MaxScaleDefault', 1.0));
      NamePlayerSelectBounds := GetNamePlayerSelectTemplateBounds(NamePlayerSelectTemplate);
      NamePlayerSelectLayoutBounds := GetNamePlayerSelectLayoutBounds(NamePlayerSelectBounds, Name.PlayerSelectLayout);

      for I := 0 to UIni.IMaxPlayerCount-1 do
        AssignNamePlayerSelectSlot(Name, NamePlayerSelectTemplate, NamePlayerSelectBounds, NamePlayerSelectLayoutBounds, I);

      ThemeLoadButton(Name.PlayerSelectCurrent, 'NamePlayerSelectCurrent');

      //Song
      ThemeSongLoad();

      //Lyric Bars
      ThemeLoadLyricBar(LyricBar, 'SingLyrics');
      ThemeLoadLyricBar(LyricBarDuetP1, 'SingLyricsDuetP1');
      ThemeLoadLyricBar(LyricBarDuetP2, 'SingLyricsDuetP2');


      // Sing
      ThemeLoadBasic(Sing, 'Sing');
      SectionList := GetSectionList('SingLyricColors');
      Sing.LyricUsePlayerColors := ReadBool(SectionList, 'UsePlayerColors', true);
      Sing.LyricActive := GetLyricColor(0);
      Sing.LyricActive.R := EnsureRange(ReadFloat(SectionList, 'ActiveRed', Sing.LyricActive.R), 0.0, 1.0);
      Sing.LyricActive.G := EnsureRange(ReadFloat(SectionList, 'ActiveGreen', Sing.LyricActive.G), 0.0, 1.0);
      Sing.LyricActive.B := EnsureRange(ReadFloat(SectionList, 'ActiveBlue', Sing.LyricActive.B), 0.0, 1.0);
      Sing.LyricCurrent := GetLyricGrayColor(8);
      Sing.LyricCurrent.R := EnsureRange(ReadFloat(SectionList, 'CurrentRed', Sing.LyricCurrent.R), 0.0, 1.0);
      Sing.LyricCurrent.G := EnsureRange(ReadFloat(SectionList, 'CurrentGreen', Sing.LyricCurrent.G), 0.0, 1.0);
      Sing.LyricCurrent.B := EnsureRange(ReadFloat(SectionList, 'CurrentBlue', Sing.LyricCurrent.B), 0.0, 1.0);
      Sing.LyricNext := GetLyricGrayColor(6);
      Sing.LyricNext.R := EnsureRange(ReadFloat(SectionList, 'NextRed', Sing.LyricNext.R), 0.0, 1.0);
      Sing.LyricNext.G := EnsureRange(ReadFloat(SectionList, 'NextGreen', Sing.LyricNext.G), 0.0, 1.0);
      Sing.LyricNext.B := EnsureRange(ReadFloat(SectionList, 'NextBlue', Sing.LyricNext.B), 0.0, 1.0);
      Sing.LyricOutlineActive := GetLyricOutlineColor(0);
      Sing.LyricOutlineActive.R := EnsureRange(ReadFloat(SectionList, 'OutlineActiveRed', Sing.LyricOutlineActive.R), 0.0, 1.0);
      Sing.LyricOutlineActive.G := EnsureRange(ReadFloat(SectionList, 'OutlineActiveGreen', Sing.LyricOutlineActive.G), 0.0, 1.0);
      Sing.LyricOutlineActive.B := EnsureRange(ReadFloat(SectionList, 'OutlineActiveBlue', Sing.LyricOutlineActive.B), 0.0, 1.0);
      Sing.LyricOutlineCurrent := GetLyricOutlineColor(0);
      Sing.LyricOutlineCurrent.R := EnsureRange(ReadFloat(SectionList, 'OutlineCurrentRed', Sing.LyricOutlineCurrent.R), 0.0, 1.0);
      Sing.LyricOutlineCurrent.G := EnsureRange(ReadFloat(SectionList, 'OutlineCurrentGreen', Sing.LyricOutlineCurrent.G), 0.0, 1.0);
      Sing.LyricOutlineCurrent.B := EnsureRange(ReadFloat(SectionList, 'OutlineCurrentBlue', Sing.LyricOutlineCurrent.B), 0.0, 1.0);
      Sing.LyricOutlineNext := GetLyricOutlineColor(0);
      Sing.LyricOutlineNext.R := EnsureRange(ReadFloat(SectionList, 'OutlineNextRed', Sing.LyricOutlineNext.R), 0.0, 1.0);
      Sing.LyricOutlineNext.G := EnsureRange(ReadFloat(SectionList, 'OutlineNextGreen', Sing.LyricOutlineNext.G), 0.0, 1.0);
      Sing.LyricOutlineNext.B := EnsureRange(ReadFloat(SectionList, 'OutlineNextBlue', Sing.LyricOutlineNext.B), 0.0, 1.0);
      Sing.FreestyleNoteAlpha := EnsureRange(ReadFloat(GetSectionList('Sing'), 'FreestyleNoteAlpha', 0.55), 0.0, 1.0);

      with RemoteRoomText do
      begin
        X := -10; Y := 6; W := 0; H := 24; Size := 20;
        Font := 0; Style := 0; Align := 2; Z := 1;
        ColR := 1; ColG := 1; ColB := 1; Reflection := false;
      end;
      if ResolveThemeFile('RemoteRoomText') <> nil then
        ThemeLoadText(RemoteRoomText, 'RemoteRoomText');
      SectionList := GetSectionList('RemoteRoomText');
      RemoteRoomVisible := ReadBool(SectionList, 'Visible', true);
      RemoteRoomAnchorRight := ReadBool(SectionList, 'AnchorRight', true);
      RemoteRoomAlpha := EnsureRange(ReadFloat(SectionList, 'Alpha', 1), 0.0, 1.0);
      LoadInputSourceBadges;


      //ThemeLoadStatics(Sing.StaticDuet, 'SingStaticDuet');

      // lyrics bar
      Sing.VoicePreviewAlpha := EnsureRange(ReadFloat(GetSectionList('Sing'), 'VoicePreviewAlpha', 0.5), 0.0, 1.0);
      Sing.VoiceLabel := Sing.InfoMessageText;
      with Sing.VoiceLabel do
      begin
        X := 0; Y := 0; W := 24; H := 18; Size := 14;
        Font := 0; Style := 0; ColR := 1; ColG := 1; ColB := 1;
      end;
      if ResolveThemeFile('SingVoiceLabel') <> nil then
        ThemeLoadText(Sing.VoiceLabel, 'SingVoiceLabel');
      SectionList := GetSectionList('SingVoiceLabel');
      Sing.VoiceLabelVisible := ReadBool(SectionList, 'Visible', true);
      Sing.VoiceLabelUseVoiceColor := ReadBool(SectionList, 'UseVoiceColor', true);
      Sing.VoiceLabelGutter := Max(0, ReadInteger(SectionList, 'Gutter', Sing.VoiceLabel.W));
      Sing.VoiceCellPadding := Max(0, ReadInteger(SectionList, 'CellPadding', 8));
  ThemeLoadStatic(Sing.StaticLyricsBar, 'SingLyricsBar');
      ThemeLoadStatic(Sing.StaticLyricsBarDuet, 'SingLyricsBarDuet');

      //TimeBar mod
      ThemeLoadStatic(Sing.StaticTimeBar, 'SingTimeBar');
      Sing.DefaultAvatarTex := ReadString(GetSectionList('Sing'), 'DefaultAvatarTex', '');
      Sing.HelperAbove := ReadBool(GetSectionList('Sing'), 'HelperAbove', false);
      Sing.LaneAccentWidth := EnsureRange(ReadInteger(GetSectionList('SingLanePanel'), 'AccentWidth', 0), 0, 12);
      Sing.HasHeader := ResolveThemeFile('SingPlayerHeader') <> nil;
      if Sing.HasHeader then ThemeLoadStatic(Sing.Header, 'SingPlayerHeader');
      SectionList := GetSectionList('SingScoreStyle');
      Sing.ScoreThemedText := ReadBool(SectionList, 'ThemedText', false);
      Sing.ScorePlayerColor := ReadBool(SectionList, 'PlayerColor', true);
      Sing.ScoreDigits := EnsureRange(ReadInteger(SectionList, 'Digits', 5), 0, 8);
      Sing.ScoreAlpha := EnsureRange(ReadFloat(SectionList, 'BackgroundAlpha', 1), 0.0, 1.0);
      Sing.PlainNotesUsePlayerColor := ReadBool(GetSectionList('Sing'), 'PlainNotesUsePlayerColor', true);
      Sing.GuideAlpha := EnsureRange(ReadFloat(GetSectionList('Sing'), 'GuideAlpha', 0.4), 0.0, 1.0);
      Sing.ProgressVoiceColors := ReadBool(GetSectionList('SingTimeProgress'), 'VoiceColors', true);
      Sing.TimeShowTitle := ReadBool(GetSectionList('SingTimeText'), 'ShowSongTitle', false);
      Sing.NoteScale := EnsureRange(ReadFloat(GetSectionList('Sing'), 'NoteScale', 1), 0.2, 2.0);
      ThemeLoadStaticColorRectangle(Sing.StaticTimeProgress, 'SingTimeProgress');
      ThemeLoadText(Sing.TextTimeLabelText, 'SingTimeLabelText');
      ThemeLoadText(Sing.TextTimeText, 'SingTimeText');
      //eoa TimeBar mod

      ThemeLoadText (Sing.InfoMessageText, 'SingInfoMessageText');
      ThemeLoadStatic (Sing.InfoMessageBG, 'SingInfoMessageBG');

      ThemeLoadSingPlayerStatics(Sing.PlayerTemplate, 'PlayerTemplate');
      Sing.HasLanePanel := ResolveThemeFile('SingLanePanel') <> nil;
      if Sing.HasLanePanel then ThemeLoadStatic(Sing.LanePanel, 'SingLanePanel');
      Sing.LanePanelPadding := EnsureRange(ReadInteger(GetSectionList('SingLanePanel'), 'Padding', 0), 0, 40);
      SectionList := GetSectionList('SingPlayerGrid');
      Sing.PlayerLayout.ColumnContainerLeft := ReadInteger(SectionList, 'LaneAreaX', 40);
      Sing.PlayerLayout.ColumnContainerTopReserved := ReadInteger(SectionList, 'LaneAreaY', 120);
      Sing.PlayerLayout.ColumnContainerTopNoLyrics := ReadInteger(SectionList, 'LaneAreaYNoLyrics',
        Sing.PlayerLayout.ColumnContainerTopReserved);
      Sing.PlayerLayout.ColumnContainerWidth := ReadInteger(SectionList, 'LaneAreaW', 750);
      Sing.PlayerLayout.LaneHeightReserved := ReadInteger(SectionList, 'LaneAreaHReserved', 335);
      Sing.PlayerLayout.LaneHeightNoLyrics := ReadInteger(SectionList, 'LaneAreaHNoLyrics', 395);
      Sing.PlayerLayout.ColumnGap := ReadInteger(SectionList, 'LaneColumnGap', 50);
      Sing.PlayerLayout.RowGap := ReadInteger(SectionList, 'LaneRowGap', 0);
      Sing.PlayerLayout.GridExtraLeft := ReadInteger(SectionList, 'LaneGridLeftInset', 20);
      Sing.PlayerLayout.BaseLineSpacing := ReadInteger(SectionList, 'LaneBaseLineSpacing', 15);
      Sing.PlayerLayout.GuideLineCount := ReadInteger(SectionList, 'LaneGuideLineCount', 9);
      Sing.PlayerLayout.RowAnchorGuideIndex := ReadInteger(SectionList, 'LaneRowAnchorGuideIndex', 7);
      Sing.PlayerLayout.WidgetScaleBaseWidth := ReadInteger(SectionList, 'WidgetScaleReferenceW', 300);
      Sing.PlayerLayout.WidgetScalePerPlayer := ReadFloat(SectionList, 'WidgetScalePerPlayer', 0.02);
      Sing.PlayerLayout.WidgetScaleMin := ReadFloat(SectionList, 'WidgetScaleMin', 0.82);

      Sing.PlayerLayout.ColumnContainerWidth := Max(1, Sing.PlayerLayout.ColumnContainerWidth);
      Sing.PlayerLayout.LaneHeightReserved := Max(1, Sing.PlayerLayout.LaneHeightReserved);
      Sing.PlayerLayout.LaneHeightNoLyrics := Max(1, Sing.PlayerLayout.LaneHeightNoLyrics);
      Sing.PlayerLayout.ColumnGap := Max(0, Sing.PlayerLayout.ColumnGap);
      Sing.PlayerLayout.RowGap := Max(0, Sing.PlayerLayout.RowGap);
      Sing.PlayerLayout.GridExtraLeft := Max(0, Sing.PlayerLayout.GridExtraLeft);
      Sing.PlayerLayout.BaseLineSpacing := Max(1, Sing.PlayerLayout.BaseLineSpacing);
      Sing.PlayerLayout.GuideLineCount := Max(2, Sing.PlayerLayout.GuideLineCount);
      Sing.PlayerLayout.RowAnchorGuideIndex := EnsureRange(Sing.PlayerLayout.RowAnchorGuideIndex,
        0, Sing.PlayerLayout.GuideLineCount - 1);
      Sing.PlayerLayout.WidgetScaleBaseWidth := Max(1, Sing.PlayerLayout.WidgetScaleBaseWidth);
      Sing.PlayerLayout.WidgetScalePerPlayer := Max(0.0, Sing.PlayerLayout.WidgetScalePerPlayer);
      Sing.PlayerLayout.WidgetScaleMin := EnsureRange(Sing.PlayerLayout.WidgetScaleMin, 0.1, 1.0);

      SectionList := GetSectionList('SingPlayerWidgetPlacement');
      Sing.PlayerWidgetLayout.DockTop := ReadBool(SectionList, 'DockTop', false);
      Sing.PlayerWidgetLayout.DockY := ReadInteger(SectionList, 'DockY', 28);
      Sing.PlayerWidgetLayout.DockW := Max(1, ReadInteger(SectionList, 'DockW', 138));
      Sing.PlayerWidgetLayout.MinFrameW := ReadInteger(SectionList, 'MinFrameW', 26);
      Sing.PlayerWidgetLayout.MinFrameH := ReadInteger(SectionList, 'MinFrameH', 26);
      Sing.PlayerWidgetLayout.MinScoreW := ReadInteger(SectionList, 'MinScoreW', 56);
      Sing.PlayerWidgetLayout.MinScoreH := ReadInteger(SectionList, 'MinScoreH', 18);
      Sing.PlayerWidgetLayout.HeaderOffsetTopBase := ReadInteger(SectionList, 'HeaderTopOffsetBase', 40);
      Sing.PlayerWidgetLayout.HeaderOffsetTopPerExtraRow := ReadInteger(SectionList,
        'HeaderTopOffsetPerExtraRow', 0);
      Sing.PlayerWidgetLayout.ReferenceX := ReadInteger(SectionList, 'ReferenceX', 20);
      Sing.PlayerWidgetLayout.ReferenceY := ReadInteger(SectionList, 'ReferenceY', 275);
      Sing.PlayerWidgetLayout.ReferenceW := Max(1, ReadInteger(SectionList, 'ReferenceW', 760));
      Sing.PlayerWidgetLayout.AvatarAnchorX := EnsureRange(
        ReadFloat(SectionList, 'AvatarAnchorX', 0.0), 0.0, 1.0);
      Sing.PlayerWidgetLayout.NameAnchorX := EnsureRange(
        ReadFloat(SectionList, 'NameAnchorX', 0.0), 0.0, 1.0);
      Sing.PlayerWidgetLayout.ScoreAnchorX := EnsureRange(
        ReadFloat(SectionList, 'ScoreAnchorX', 1.0), 0.0, 1.0);
      Sing.PlayerWidgetLayout.OscilloscopeAnchorX := EnsureRange(
        ReadFloat(SectionList, 'OscilloscopeAnchorX', 0.0), 0.0, 1.0);
      Sing.PlayerWidgetLayout.NameMinW := ReadInteger(SectionList, 'NameMinW', 24);
      Sing.PlayerWidgetLayout.NameMinH := ReadInteger(SectionList, 'NameMinH', 14);
      Sing.PlayerWidgetLayout.NameMinSize := ReadInteger(SectionList, 'NameMinSize', 10);
      Sing.PlayerWidgetLayout.ScoreWidthFraction := ReadFloat(SectionList, 'ScoreWidthFractionOfLane', 0.36);
      Sing.PlayerWidgetLayout.OscilloscopeMinW := ReadInteger(SectionList, 'OscilloscopeMinW', 40);
      Sing.PlayerWidgetLayout.OscilloscopeMinH := ReadInteger(SectionList, 'OscilloscopeMinH', 8);
      Sing.PlayerWidgetLayout.PopupYOffsetSolo := ReadInteger(SectionList, 'PopupYOffsetSolo', 65);
      Sing.PlayerWidgetLayout.PopupYOffsetDuet := ReadInteger(SectionList, 'PopupYOffsetDuet', 40);
      Sing.PlayerWidgetLayout.PopupFontSizeSolo := ReadInteger(SectionList, 'PopupFontSizeSolo', 18);
      Sing.PlayerWidgetLayout.PopupFontSizeDuet := ReadInteger(SectionList, 'PopupFontSizeDuet', 14);

      ThemeLoadStatic(Sing.StaticSongName, 'SingSongNameStatic');
      ThemeLoadText(Sing.TextSongName, 'SingSongNameText');
      SectionList := GetSectionList('SingPracticeLoop');
      with Sing do
      begin
        LoadColor(PracticeMarkerColor.R, PracticeMarkerColor.G, PracticeMarkerColor.B,
          ReadString(SectionList, 'MarkerColor', 'White'));
        LoadColor(PracticeRangeColor.R, PracticeRangeColor.G, PracticeRangeColor.B,
          ReadString(SectionList, 'RangeColor', 'White'));
        PracticeMarkerAlpha := EnsureRange(ReadFloat(SectionList, 'MarkerAlpha', 1), 0.0, 1.0);
        PracticeRangeAlpha := EnsureRange(ReadFloat(SectionList, 'RangeAlpha', 0.24), 0.0, 1.0);
        PracticeMarkerWidth := Max(1.0, ReadFloat(SectionList, 'MarkerWidth', 2));
      end;

      SectionList := GetSectionList('SingCountdown');
      // Countdown center uses the standard 800x600 theme reference coordinates.
      Sing.Countdown.X := ReadFloat(SectionList, 'X', 400);
      Sing.Countdown.Y := ReadFloat(SectionList, 'Y', 300);
      Sing.Countdown.Size := Max(1, ReadFloat(SectionList, 'Size', 300));
      Sing.Countdown.ColR := ReadFloat(SectionList, 'ColR', 0.15);
      Sing.Countdown.ColG := ReadFloat(SectionList, 'ColG', 0.30);
      Sing.Countdown.ColB := ReadFloat(SectionList, 'ColB', 0.6);
      Sing.Countdown.Alpha := EnsureRange(ReadFloat(SectionList, 'Alpha', 1), 0, 1);
      Sing.Countdown.Font := ReadInteger(SectionList, 'Font', 0);
      Sing.Countdown.Style := ReadInteger(SectionList, 'Style', ftBoldHighRes);

      //Line Bonus Texts
      Sing.LineBonusText[0] := Language.Translate('POPUP_AWFUL');
      Sing.LineBonusText[1] := Sing.LineBonusText[0];
      Sing.LineBonusText[2] := Language.Translate('POPUP_POOR');
      Sing.LineBonusText[3] := Language.Translate('POPUP_BAD');
      Sing.LineBonusText[4] := Language.Translate('POPUP_NOTBAD');
      Sing.LineBonusText[5] := Language.Translate('POPUP_GOOD');
      Sing.LineBonusText[6] := Language.Translate('POPUP_GREAT');
      Sing.LineBonusText[7] := Language.Translate('POPUP_AWESOME');
      Sing.LineBonusText[8] := Language.Translate('POPUP_PERFECT');

      //PausePopup
      ThemeLoadStatic(Sing.PausePopUp, 'PausePopUpStatic');

      // Score
      ThemeScoreLoadData;

      ThemeLoadHighScores;

      // Options
      ThemeLoadBasic(Options, 'Options');

      ThemeLoadButton(Options.ButtonGame,     'OptionsButtonGame');
      ThemeLoadButton(Options.ButtonGraphics, 'OptionsButtonGraphics');
      ThemeLoadButton(Options.ButtonSound,    'OptionsButtonSound');
      ThemeLoadButton(Options.ButtonInput,    'OptionsButtonInput');
      ThemeLoadButton(Options.ButtonLyrics,   'OptionsButtonLyrics');
      ThemeLoadButton(Options.ButtonThemes,   'OptionsButtonThemes');
      ThemeLoadButton(Options.ButtonRecord,   'OptionsButtonRecord');
      ThemeLoadButton(Options.ButtonAdvanced, 'OptionsButtonAdvanced');
      ThemeLoadButton(Options.ButtonNetwork,  'OptionsButtonNetwork');
      ThemeLoadButton(Options.ButtonWebcam,   'OptionsButtonWebcam');      ThemeLoadButton(Options.ButtonExit,     'OptionsButtonExit');

      // Note: always update the indexes constant on top of this unit when changing the order (see OPTIONS_DESC_INDEX_*)
      Options.Description[OPTIONS_DESC_INDEX_BACK] := Language.Translate('SING_OPTIONS_EXIT');
      Options.Description[OPTIONS_DESC_INDEX_GAME] := Language.Translate('SING_OPTIONS_GAME_DESC');
      Options.Description[OPTIONS_DESC_INDEX_GRAPHICS] := Language.Translate('SING_OPTIONS_GRAPHICS_DESC');
      Options.Description[OPTIONS_DESC_INDEX_SOUND] := Language.Translate('SING_OPTIONS_SOUND_DESC');
      Options.Description[OPTIONS_DESC_INDEX_INPUT] := Language.Translate('SING_OPTIONS_INPUT_DESC');
      Options.Description[OPTIONS_DESC_INDEX_LYRICS] := Language.Translate('SING_OPTIONS_LYRICS_DESC');
      Options.Description[OPTIONS_DESC_INDEX_THEMES] := Language.Translate('SING_OPTIONS_THEMES_DESC');
      Options.Description[OPTIONS_DESC_INDEX_RECORD] := Language.Translate('SING_OPTIONS_RECORD_DESC');
      Options.Description[OPTIONS_DESC_INDEX_ADVANCED] := Language.Translate('SING_OPTIONS_ADVANCED_DESC');
      Options.Description[OPTIONS_DESC_INDEX_NETWORK] := Language.Translate('SING_OPTIONS_NETWORK_DESC');
      Options.Description[OPTIONS_DESC_INDEX_WEBCAM] := Language.Translate('SING_OPTIONS_WEBCAM_DESC');

      ThemeLoadText(Options.TextDescription, 'OptionsTextDescription');
      Options.TextDescription.Text := Options.Description[OPTIONS_DESC_INDEX_GAME]; // Select default first menu button 'Game'

      ThemeLoadOptionsSub;
      ThemeLoadStatics(OptionsNetworkLegendStatic, 'OptionsNetworkLegendStatic');
      ThemeLoadTexts(OptionsNetworkLegendText, 'OptionsNetworkLegendText');

      // editor
      ThemeLoadBasic (EditSub,               'EditSub');
      SectionList := GetSectionList('EditSubInactiveVoice');
      EditSub.InactiveVoiceColor.R := EnsureRange(ReadFloat(SectionList, 'Red', 0.45), 0.0, 1.0);
      EditSub.InactiveVoiceColor.G := EnsureRange(ReadFloat(SectionList, 'Green', 0.45), 0.0, 1.0);
      EditSub.InactiveVoiceColor.B := EnsureRange(ReadFloat(SectionList, 'Blue', 0.45), 0.0, 1.0);
      EditSub.InactiveVoiceAlpha := EnsureRange(ReadFloat(SectionList, 'Alpha', 0.4), 0.0, 1.0);
      EditSub.VoiceFieldPadding := Max(0, ReadInteger(SectionList, 'FieldPadding', 4));
      ThemeLoadStatic(EditSub.BackgroundImage, 'EditSubBackgroundImage');
      ThemeLoadStatic(EditSub.HeaderBackground, 'EditSubHeaderBackground');
      ThemeLoadStatic(EditSub.CurrentNoteInfoBackground, 'EditSubCurrentNoteInfoBackground');
      ThemeLoadStatic(EditSub.VolumeSliderBackground, 'EditSubVolumeSliderBackground');
      ThemeLoadStatic(EditSub.NotesBackground, 'EditSubNotesBackground');
      ThemeLoadStatic(EditSub.P1InfoBarBackground, 'EditSubP1InfoBarBackground');
      ThemeLoadStatic(EditSub.P2InfoBarBackground, 'EditSubP2InfoBarBackground');
      ThemeLoadStatic(EditSub.SentenceBackground, 'EditSubSentenceBackground');
      // current position in editor
      ThemeLoadButton(EditSub.ButtonCurrentLine, 'EditSubButtonCurrentLine');
      ThemeLoadButton(EditSub.ButtonCurrentNote, 'EditSubButtonCurrentNote');
      ThemeLoadButton(EditSub.undo,        'EditSubBarStatic1');
      ThemeLoadButton(EditSub.previousseq, 'EditSubBarStatic2');
      ThemeLoadButton(EditSub.nextseq,     'EditSubBarStatic3');
      ThemeLoadButton(EditSub.freestyle,   'EditSubBarStatic4');
      ThemeLoadButton(EditSub.gold,        'EditSubBarStatic5');
      ThemeLoadButton(EditSub.PlayOnly,    'EditSubBarStatic6');
      ThemeLoadButton(EditSub.PlayWithNote,'EditSubBarStatic7');
      ThemeLoadButton(EditSub.PlayNote,    'EditSubBarStatic8');
      if Length(GetSectionList('EditSubMicrophone')) > 0 then
        ThemeLoadButton(EditSub.Microphone, 'EditSubMicrophone')
      else
      begin
        // Older themes still get a visible, keyboard-accessible control.
        EditSub.Microphone := EditSub.PlayNote;
        SetLength(EditSub.Microphone.Text, 0);
        EditSub.Microphone.Tex := 'SelectBG';
        EditSub.Microphone.X := 350;
        EditSub.Microphone.Y := 10;
        EditSub.Microphone.W := 220;
        EditSub.Microphone.H := 24;
        EditSub.Microphone.SelectW := EditSub.Microphone.W;
        EditSub.Microphone.SelectH := EditSub.Microphone.H;
        EditSub.Microphone.Visible := true;
      end;
      ThemeLoadSelectSlide(EditSub.SlideTitle, 'EditSubTitle');
      ThemeLoadSelectSlide(EditSub.SlideArtist, 'EditSubArtist');
      ThemeLoadSelectSlide(EditSub.SlideLanguage, 'EditSubLanguage');
      ThemeLoadSelectSlide(EditSub.SlideEdition, 'EditSubEdition');
      ThemeLoadSelectSlide(EditSub.SlideGenre, 'EditSubGenre');
      ThemeLoadSelectSlide(EditSub.SlideYear, 'EditSubYear');
      ThemeLoadSelectSlide(EditSub.SlideCreator, 'EditSubCreator');
      ThemeLoadSelectSlide(EditSub.SlideMP3, 'EditSubMP3');
      ThemeLoadSelectSlide(EditSub.SlideCover, 'EditSubSlideCover');
      ThemeLoadSelectSlide(EditSub.SlideBackground, 'EditSubSlideBackground');
      ThemeLoadSelectSlide(EditSub.SlideVideo, 'EditSubSlideVideo');
      ThemeLoadSelectSlide(EditSub.SlideBPM, 'EditSubBPM');
      ThemeLoadSelectSlide(EditSub.SlideGAP, 'EditSubGAP');
      ThemeLoadSelectSlide(EditSub.SlideStartTag, 'EditSubStartTag');
      ThemeLoadSelectSlide(EditSub.SlideEndTag, 'EditSubEndTag');
      ThemeLoadSelectSlide(EditSub.SlideMedleyStart, 'EditSubMedleyStart');
      ThemeLoadSelectSlide(EditSub.SlideMedleyEnd, 'EditSubMedleyEnd');
      ThemeLoadSelectSlide(EditSub.SlidePreviewStart, 'EditSubPreviewStart');
      ThemeLoadSelectSlide(EditSub.SlideRelative, 'EditSubRelative');
      ThemeLoadSelectSlide(EditSub.SlideStart, 'EditSubStart');
      ThemeLoadSelectSlide(EditSub.SlideDuration, 'EditSubDuration');
      ThemeLoadSelectSlide(EditSub.SlideTone, 'EditSubTone');
      ThemeLoadSelectSlide(EditSub.SlideLyric, 'EditSubLyric');
      ThemeLoadSelectSlide(EditSub.SelectVolAudio, 'EditSubSelectVolAudio');
      ThemeLoadSelectSlide(EditSub.SelectVolMidi, 'EditSubSelectVolMidi');
      ThemeLoadSelectSlide(EditSub.SelectVolClick, 'EditSubSelectVolClick');
      ThemeLoadSelectSlide(EditSub.SlideVideoGap, 'EditSubVideoGap');
      ThemeLoadText(EditSub.TextInfo, 'EditSubTextInfo');
      ThemeLoadText(EditSub.TextSentence, 'EditSubTextSentence');
      ThemeLoadText(EditSub.TextCurrentTone, 'EditSubTextCurrentTone');

      //error popup
      ThemeLoadBasic (ErrorPopup, 'ErrorPopup');
      ThemeLoadButton(ErrorPopup.Button1, 'ErrorPopupButton1');
      ThemeLoadText  (ErrorPopup.TextError,'ErrorPopupText');

      //check popup
      ThemeLoadBasic (CheckPopup, 'CheckPopup');
      ThemeLoadButton(CheckPopup.Button1, 'CheckPopupButton1');
      ThemeLoadButton(CheckPopup.Button2, 'CheckPopupButton2');
      ThemeLoadText(CheckPopup.TextCheck , 'CheckPopupText');

      Name.DelayText := CheckPopup.TextCheck;
      Name.DelayText.X := 400;
      Name.DelayText.Y := 65;
      Name.DelayText.Size := 25;
      // The modal draws over a dark scrim even in light themes.
      Name.DelayText.ColR := 1;
      Name.DelayText.ColG := 1;
      Name.DelayText.ColB := 1;
      if ResolveThemeFile('NameDelayText') <> nil then
        ThemeLoadText(Name.DelayText, 'NameDelayText', true);
      Name.DelayHint := Default(TThemeText);
      if ResolveThemeFile('NameDelayHint') <> nil then
      begin
        LoadColor(Name.DelayHint.ColR, Name.DelayHint.ColG, Name.DelayHint.ColB, 'White');
        ThemeLoadText(Name.DelayHint, 'NameDelayHint', true);
        Name.DelayHint.Text := Language.Translate('SLOT_DELAY_MEASURE_HINT');
      end;
      Name.DelayApplyButton := CheckPopup.Button1;
      with Name.DelayApplyButton do
      begin
        X := 180; Y := 500; W := 210; H := 36;
      end;
      Name.DelayCancelButton := CheckPopup.Button2;
      with Name.DelayCancelButton do
      begin
        X := 410; Y := 500; W := 210; H := 36;
      end;
      if ResolveThemeFile('NameDelayApplyButton') <> nil then
        ThemeLoadButton(Name.DelayApplyButton, 'NameDelayApplyButton');
      if ResolveThemeFile('NameDelayCancelButton') <> nil then
        ThemeLoadButton(Name.DelayCancelButton, 'NameDelayCancelButton');

      // insert user popup
      ThemeLoadBasic (InsertUserPopup, 'InsertUserPopup');
      ThemeLoadText  (InsertUserPopup.TextInsertUser , 'InsertUserPopupText');
      ThemeLoadButton(InsertUserPopup.ButtonUsername, 'InsertUserPopupButtonUsername');
      ThemeLoadButton(InsertUserPopup.ButtonPassword, 'InsertUserPopupButtonPassword');
      ThemeLoadButton(InsertUserPopup.Button1, 'InsertUserPopupButton1');
      ThemeLoadButton(InsertUserPopup.Button2, 'InsertUserPopupButton2');

      // send score popup
      ThemeLoadBasic (SendScorePopup, 'SendScorePopup');
      ThemeLoadSelectSlide(SendScorePopup.SelectSlide1, 'SendScorePopupSelectSlide1');
      ThemeLoadSelectSlide(SendScorePopup.SelectSlide2, 'SendScorePopupSelectSlide2');
      ThemeLoadSelectSlide(SendScorePopup.SelectSlide3, 'SendScorePopupSelectSlide3');
      ThemeLoadButton(SendScorePopup.ButtonUsername, 'SendScorePopupButtonUsername');
      ThemeLoadButton(SendScorePopup.ButtonPassword, 'SendScorePopupButtonPassword');
      ThemeLoadButton(SendScorePopup.Button1, 'SendScorePopupButton1');
      ThemeLoadButton(SendScorePopup.Button2, 'SendScorePopupButton2');

      // help popup
      ThemeLoadBasic (HelpPopup, 'HelpPopup');
      ThemeLoadButton(HelpPopup.Button1, 'HelpPopupButton1');
      ThemeLoadSelectSlide(HelpPopup.SelectVolAudio, 'HelpPopupSelectVolAudio');
      ThemeLoadSelectSlide(HelpPopup.SelectVolVocals, 'HelpPopupSelectVolVocals');
      ThemeLoadSelectSlide(HelpPopup.SelectVolSfx, 'HelpPopupSelectVolSfx');
      ThemeLoadSelectSlide(HelpPopup.SelectVolPreview, 'HelpPopupSelectVolPreview');

      // download score popup
      ThemeLoadBasic (ScoreDownloadPopup, 'ScoreDownloadPopup');
      ThemeLoadButton(ScoreDownloadPopup.Button1, 'ScoreDownloadPopupButton1');
      ThemeLoadText(ScoreDownloadPopup.TextSongScoreDownload , 'ScoreDownloadPopupSongText');
      ThemeLoadText(ScoreDownloadPopup.TextWebScoreDownload , 'ScoreDownloadPopupWebText');
      ThemeLoadStatic(ScoreDownloadPopup.DownloadProgressSong, 'ScoreDownloadPopupProgressSong');
      ThemeLoadStatic(ScoreDownloadPopup.DownloadProgressWeb, 'ScoreDownloadPopupProgressWeb');

      //Song Menu
      ThemeLoadBasic (SongMenu, 'SongMenu');
      ThemeLoadButton(SongMenu.Button1, 'SongMenuButton1');
      ThemeLoadButton(SongMenu.Button2, 'SongMenuButton2');
      ThemeLoadButton(SongMenu.Button3, 'SongMenuButton3');
      ThemeLoadButton(SongMenu.Button4, 'SongMenuButton4');
      ThemeLoadButton(SongMenu.Button5, 'SongMenuButton5');
      ThemeLoadSelectSlide(SongMenu.SelectSlide1, 'SongMenuSelectSlide1');
      ThemeLoadSelectSlide(SongMenu.SelectSlide2, 'SongMenuSelectSlide2');
      ThemeLoadSelectSlide(SongMenu.SelectSlide3, 'SongMenuSelectSlide3');

      ThemeLoadText(SongMenu.TextMenu, 'SongMenuTextMenu');

      //Song Jumpto
      ThemeLoadBasic (SongJumpto, 'SongJumpto');
      ThemeLoadButton(SongJumpto.ButtonSearchText, 'SongJumptoButtonSearchText');

      ThemeLoadSelectSlide(SongJumpto.SelectSlideType, 'SongJumptoSelectSlideType');
      ThemeLoadText(SongJumpto.TextFound, 'SongJumptoTextFound');
      LoadSongFilterLayout;
      LoadDuplicateSongLayout;
      ThemeLoadBasic(SongJumpto.Footer, 'SongJumptoFooter');
      //Translations
      SongJumpto.IType[0] := Language.Translate('SONG_JUMPTO_TYPE1');
      SongJumpto.IType[1] := Language.Translate('SONG_JUMPTO_TYPE2');
      SongJumpto.IType[2] := Language.Translate('SONG_JUMPTO_TYPE3');
      SongJumpto.IType[3] := Language.Translate('SONG_JUMPTO_TYPE4');
      SongJumpto.IType[4] := Language.Translate('SONG_JUMPTO_TYPE5');
      SongJumpto.IType[5] := Language.Translate('SONG_JUMPTO_TYPE6');
      SongJumpto.IType[6] := Language.Translate('SONG_JUMPTO_TYPE7');
      SongJumpto.IType[7] := Language.Translate('SONG_JUMPTO_TYPE8');
      SongJumpto.IType[8] := Language.Translate('SONG_JUMPTO_TYPE9');
      SongJumpto.IType[9] := Language.Translate('SONG_JUMPTO_TYPE10');
      SongJumpto.IType[10] := Language.Translate('SONG_JUMPTO_TYPE11');
      SongJumpto.IType[11] := Language.Translate('SONG_JUMPTO_TYPE_FOLDER');
      SongJumpto.SongsFound := Language.Translate('SONG_JUMPTO_SONGSFOUND');
      SongJumpto.NoSongsFound := Language.Translate('SONG_JUMPTO_NOSONGSFOUND');
      SongJumpto.CatText := Language.Translate('SONG_JUMPTO_CATTEXT');

      //Party Options
      ThemeLoadBasic(PartyOptions, 'PartyOptions');
      ThemeLoadSelectSlide(PartyOptions.SelectMode, 'PartyOptionsSelectMode');
      ThemeLoadSelectSlide(PartyOptions.SelectLevel, 'PartyOptionsSelectLevel');
      ThemeLoadSelectSlide(PartyOptions.SelectPlayList, 'PartyOptionsSelectPlayList');
      ThemeLoadSelectSlide(PartyOptions.SelectPlayList2, 'PartyOptionsSelectPlayList2');
      if ResolveThemeFile('PartyOptionsSelectHighscores') <> nil then
        ThemeLoadSelectSlide(PartyOptions.SelectHighscores, 'PartyOptionsSelectHighscores')
      else
      begin
        PartyOptions.SelectHighscores := PartyOptions.SelectMode;
        PartyOptions.SelectHighscores.Y := Max(PartyOptions.SelectPlayList2.Y,
          PartyOptions.SelectPlayList.Y) + PartyOptions.SelectMode.H + 15;
        PartyOptions.SelectHighscores.Text := Language.Translate('PARTY_HIGHSCORES');
      end;
      {ThemeLoadButton (ButtonNext, 'ButtonNext');
      ThemeLoadButton (ButtonPrev, 'ButtonPrev');}

      //Party Player
      ThemeLoadBasic(PartyPlayer, 'PartyPlayer');

      ThemeLoadSelectSlide(PartyPlayer.SelectTeams, 'PartyPlayerSelectTeams');
      ThemeLoadSelectSlide(PartyPlayer.SelectPlayers1, 'PartyPlayerSelectPlayers1');
      ThemeLoadSelectSlide(PartyPlayer.SelectPlayers2, 'PartyPlayerSelectPlayers2');
      ThemeLoadSelectSlide(PartyPlayer.SelectPlayers3, 'PartyPlayerSelectPlayers3');

      ThemeLoadButton(PartyPlayer.Team1Name, 'PartyPlayerTeam1Name');
      ThemeLoadButton(PartyPlayer.Player1Name, 'PartyPlayerPlayer1Name');
      ThemeLoadButton(PartyPlayer.Player2Name, 'PartyPlayerPlayer2Name');
      ThemeLoadButton(PartyPlayer.Player3Name, 'PartyPlayerPlayer3Name');
      ThemeLoadButton(PartyPlayer.Player4Name, 'PartyPlayerPlayer4Name');

      ThemeLoadButton(PartyPlayer.Team2Name, 'PartyPlayerTeam2Name');
      ThemeLoadButton(PartyPlayer.Player5Name, 'PartyPlayerPlayer5Name');
      ThemeLoadButton(PartyPlayer.Player6Name, 'PartyPlayerPlayer6Name');
      ThemeLoadButton(PartyPlayer.Player7Name, 'PartyPlayerPlayer7Name');
      ThemeLoadButton(PartyPlayer.Player8Name, 'PartyPlayerPlayer8Name');

      ThemeLoadButton(PartyPlayer.Team3Name, 'PartyPlayerTeam3Name');
      ThemeLoadButton(PartyPlayer.Player9Name, 'PartyPlayerPlayer9Name');
      ThemeLoadButton(PartyPlayer.Player10Name, 'PartyPlayerPlayer10Name');
      ThemeLoadButton(PartyPlayer.Player11Name, 'PartyPlayerPlayer11Name');
      ThemeLoadButton(PartyPlayer.Player12Name, 'PartyPlayerPlayer12Name');

      // Party Rounds
      ThemeLoadBasic(PartyRounds, 'PartyRounds');

      ThemeLoadSelectSlide(PartyRounds.SelectRoundCount, 'PartyRoundsSelectRoundCount');
      for I := 0 to High(PartyRounds.SelectRound) do
        ThemeLoadSelectSlide(PartyRounds.SelectRound[I], 'PartyRoundsSelectRound' + IntToStr(I + 1));

      {ThemeLoadButton(ButtonNext, 'PartyPlayerButtonNext');
      ThemeLoadButton(ButtonPrev, 'PartyPlayerButtonPrev');}

      //Party Tournament Player
      ThemeLoadBasic(PartyTournamentPlayer, 'PartyTournamentPlayer');

      ThemeLoadSelectSlide(PartyTournamentPlayer.SelectPlayers, 'PartyTournamentPlayerSelectPlayers');

      ThemeLoadButton(PartyTournamentPlayer.Player1Name, 'PartyTournamentPlayerPlayer1Name');
      ThemeLoadButton(PartyTournamentPlayer.Player2Name, 'PartyTournamentPlayerPlayer2Name');
      ThemeLoadButton(PartyTournamentPlayer.Player3Name, 'PartyTournamentPlayerPlayer3Name');
      ThemeLoadButton(PartyTournamentPlayer.Player4Name, 'PartyTournamentPlayerPlayer4Name');
      ThemeLoadButton(PartyTournamentPlayer.Player5Name, 'PartyTournamentPlayerPlayer5Name');
      ThemeLoadButton(PartyTournamentPlayer.Player6Name, 'PartyTournamentPlayerPlayer6Name');
      ThemeLoadButton(PartyTournamentPlayer.Player7Name, 'PartyTournamentPlayerPlayer7Name');
      ThemeLoadButton(PartyTournamentPlayer.Player8Name, 'PartyTournamentPlayerPlayer8Name');
      ThemeLoadButton(PartyTournamentPlayer.Player9Name, 'PartyTournamentPlayerPlayer9Name');
      ThemeLoadButton(PartyTournamentPlayer.Player10Name, 'PartyTournamentPlayerPlayer10Name');
      ThemeLoadButton(PartyTournamentPlayer.Player11Name, 'PartyTournamentPlayerPlayer11Name');
      ThemeLoadButton(PartyTournamentPlayer.Player12Name, 'PartyTournamentPlayerPlayer12Name');
      ThemeLoadButton(PartyTournamentPlayer.Player13Name, 'PartyTournamentPlayerPlayer13Name');
      ThemeLoadButton(PartyTournamentPlayer.Player14Name, 'PartyTournamentPlayerPlayer14Name');
      ThemeLoadButton(PartyTournamentPlayer.Player15Name, 'PartyTournamentPlayerPlayer15Name');
      ThemeLoadButton(PartyTournamentPlayer.Player16Name, 'PartyTournamentPlayerPlayer16Name');

      //Party Tournament Options
      ThemeLoadBasic(PartyTournamentOptions, 'PartyTournamentOptions');
      ThemeLoadSelectSlide(PartyTournamentOptions.SelectRoundsFinal, 'PartyTournamentOptionsSelectRoundsFinal');
      ThemeLoadSelectSlide(PartyTournamentOptions.SelectRounds2Final, 'PartyTournamentOptionsSelectRounds2Final');
      ThemeLoadSelectSlide(PartyTournamentOptions.SelectRounds4Final, 'PartyTournamentOptionsSelectRounds4Final');
      ThemeLoadSelectSlide(PartyTournamentOptions.SelectRounds8Final, 'PartyTournamentOptionsSelectRounds8Final');

      //Party Tournament Rounds

      ThemeLoadBasic(PartyTournamentRounds, 'PartyTournamentRounds');
      SectionList := GetSectionList('PartyTournamentRoundsBracket');
      with PartyTournamentRounds do
      begin
        LoadColor(BracketLineR, BracketLineG, BracketLineB,
          ReadString(SectionList, 'LineColor', 'White'));
        BracketLineAlpha := EnsureRange(ReadFloat(SectionList, 'LineAlpha', 0.4), 0.0, 1.0);
      end;

      for I := 0 to 1 do
      begin
        for J := 0 to 7 do
        begin
          ThemeLoadButton (PartyTournamentRounds.TextNamePlayer[I, J], 'PartyTournamentRoundsTextNameBlock' + IntToStr(I + 1) + 'Player' + IntToStr(J + 1));
        end;
      end;

      ThemeLoadText(PartyTournamentRounds.TextWinner, 'PartyTournamentRoundsWinner');
      ThemeLoadText(PartyTournamentRounds.TextResult, 'PartyTournamentRoundsResult');

      ThemeLoadText(PartyTournamentRounds.NextPlayers, 'PartyTournamentRoundsNextPlayers');

      //Party Tournament Win
      ThemeLoadBasic(PartyTournamentWin, 'PartyTournamentWin');

      ThemeLoadText (PartyTournamentWin.TextScorePlayer1,    'PartyTournamentWinTextScorePlayer1');
      ThemeLoadText (PartyTournamentWin.TextScorePlayer2,    'PartyTournamentWinTextScorePlayer2');

      ThemeLoadText (PartyTournamentWin.TextNamePlayer1,     'PartyTournamentWinTextNamePlayer1');
      ThemeLoadText (PartyTournamentWin.TextNamePlayer2,     'PartyTournamentWinTextNamePlayer2');

      ThemeLoadStatic (PartyTournamentWin.StaticBGPlayer1,   'PartyTournamentWinStaticBGPlayer1');
      ThemeLoadStatic (PartyTournamentWin.StaticBGPlayer2,   'PartyTournamentWinStaticBGPlayer2');

      // About
      ThemeLoadBasic(AboutMain, 'AboutMain');
      ThemeLoadButton(AboutMain.ButtonCredits, 'AboutMainButtonCredits');
      ThemeLoadButton(AboutMain.ButtonExit, 'AboutMainButtonExit');
      ThemeLoadText (AboutMain.TextOverview, 'AboutMainTextOverview');

      // Stats
      ThemeLoadBasic(StatMain, 'StatMain');

      ThemeLoadButton(StatMain.ButtonScores, 'StatMainButtonScores');
      ThemeLoadButton(StatMain.ButtonSingers, 'StatMainButtonSingers');
      ThemeLoadButton(StatMain.ButtonSongs, 'StatMainButtonSongs');
      ThemeLoadButton(StatMain.ButtonBands, 'StatMainButtonBands');
      ThemeLoadButton(StatMain.ButtonExit, 'StatMainButtonExit');

      ThemeLoadText (StatMain.TextOverview, 'StatMainTextOverview');
      if StatMain.TextOverview.H <= 0 then
        StatMain.TextOverview.H := Max(1, 520 - StatMain.TextOverview.Y);

      LoadStatMainRecentPeriods;


      ThemeLoadBasic(StatDetail, 'StatDetail');

      ThemeLoadText (StatDetail.TextDescription, 'StatDetailTextDescription');
      ThemeLoadText (StatDetail.TextPage, 'StatDetailTextPage');
      ThemeLoadStatic(StatDetail.StaticMinMedian, 'StatDetailStaticMinMedian');
      ThemeLoadText (StatDetail.TextMinMedian, 'StatDetailTextMinMedian');
      ThemeLoadText (StatDetail.TextHeader, 'StatDetailTextHeader');
      ThemeLoadTexts(StatDetail.TextList, 'StatDetailTextList');

      if Length(StatDetail.TextList) > 0 then
      begin
        StatDetail.ListX := StatDetail.TextList[0].X;
        StatDetail.ListY := StatDetail.TextList[0].Y;
        StatDetail.ListW := StatDetail.TextList[0].W;
        if StatDetail.ListW <= 0 then
          StatDetail.ListW := Max(1, StatDetail.TextPage.X - StatDetail.ListX);
        if ResolveThemeFile('StatDetailTextHeader') = nil then
        begin
          StatDetail.TextHeader := StatDetail.TextList[0];
          StatDetail.TextHeader.Size := 14;
          StatDetail.TextHeader.Style := ftBold;
          StatDetail.TextHeader.Y := StatDetail.TextPage.Y + 8;
          StatDetail.TextHeader.W := 0;
          StatDetail.TextHeader.H := 0;
          StatDetail.TextHeader.ColR := 0;
          StatDetail.TextHeader.ColG := 0;
          StatDetail.TextHeader.ColB := 0;
        end;
      end
      else
      begin
        StatDetail.ListX := 0;
        StatDetail.ListY := 0;
        StatDetail.ListW := 0;
      end;
      StatDetail.ListBottomY := StatDetail.ListY;

      // Standalone legacy themes need complete defaults before optional overrides.
      StatDetail.MinTextSize := 9.5;
      StatDetail.FontSizeRelaxed := 0.78;
      StatDetail.FontSizeDense := 1.10;
      StatDetail.FontSizeCurve := 2.0;
      StatDetail.LineHeight := 0.85;
      StatDetail.MinColumnGap := 0.70;
      StatDetail.ColumnPadding := 6;
      StatDetail.FallbackRowPitch := 18;
      StatDetail.MinEntries := 5;
      StatDetail.DefaultEntries := 20;
      StatDetail.MaxEntries := 30;
      StatDetail.PaddingRows := 2;
      StatDetail.FirstContentRow := 1;
      FillChar(StatDetail.BestScoresTable, SizeOf(StatDetail.BestScoresTable), 0);
      StatDetail.BestScoresTable.ColumnCount := 6;
      StatDetail.BestScoresTable.RightInset := 0;
      StatDetail.BestScoresTable.Column[0].AutoWidth := true;
      StatDetail.BestScoresTable.Column[0].GapBefore := 0.00;
      StatDetail.BestScoresTable.Column[0].Align := 2;
      StatDetail.BestScoresTable.Column[1].AutoWidth := true;
      StatDetail.BestScoresTable.Column[1].GapBefore := 0.01;
      StatDetail.BestScoresTable.Column[1].Align := 2;
      StatDetail.BestScoresTable.Column[1].CompactGap := true;
      StatDetail.BestScoresTable.Column[2].Width := 0.15;
      StatDetail.BestScoresTable.Column[2].GapBefore := 0.02;
      StatDetail.BestScoresTable.Column[2].Align := 0;
      StatDetail.BestScoresTable.Column[2].CompactGap := true;
      StatDetail.BestScoresTable.Column[3].AutoWidth := true;
      StatDetail.BestScoresTable.Column[3].GapBefore := 0.01;
      StatDetail.BestScoresTable.Column[3].Align := 0;
      StatDetail.BestScoresTable.Column[3].CompactGap := true;
      StatDetail.BestScoresTable.Column[4].AutoWidth := true;
      StatDetail.BestScoresTable.Column[4].GapBefore := 0.01;
      StatDetail.BestScoresTable.Column[4].Align := 0;
      StatDetail.BestScoresTable.Column[4].CompactGap := true;
      StatDetail.BestScoresTable.Column[5].Width := 0.395;
      StatDetail.BestScoresTable.Column[5].GapBefore := 0.01;
      StatDetail.BestScoresTable.Column[5].Align := 0;
      StatDetail.BestScoresTable.Column[5].CompactGap := true;
      StatDetail.BestScoresTable.Column[5].Flexible := true;
      FillChar(StatDetail.BestSingersTable, SizeOf(StatDetail.BestSingersTable), 0);
      StatDetail.BestSingersTable.ColumnCount := 4;
      StatDetail.BestSingersTable.RightInset := 0;
      StatDetail.BestSingersTable.Column[0].AutoWidth := true;
      StatDetail.BestSingersTable.Column[0].GapBefore := 0.00;
      StatDetail.BestSingersTable.Column[0].Align := 2;
      StatDetail.BestSingersTable.Column[1].Width := 0.48;
      StatDetail.BestSingersTable.Column[1].GapBefore := 0.02;
      StatDetail.BestSingersTable.Column[1].Align := 0;
      StatDetail.BestSingersTable.Column[1].CompactGap := true;
      StatDetail.BestSingersTable.Column[1].Flexible := true;
      StatDetail.BestSingersTable.Column[2].AutoWidth := true;
      StatDetail.BestSingersTable.Column[2].GapBefore := 0.04;
      StatDetail.BestSingersTable.Column[2].Align := 2;
      StatDetail.BestSingersTable.Column[2].CompactGap := true;
      StatDetail.BestSingersTable.Column[3].AutoWidth := true;
      StatDetail.BestSingersTable.Column[3].GapBefore := 0.04;
      StatDetail.BestSingersTable.Column[3].Align := 2;
      StatDetail.BestSingersTable.Column[3].CompactGap := true;
      FillChar(StatDetail.PopularTable, SizeOf(StatDetail.PopularTable), 0);
      StatDetail.PopularTable.ColumnCount := 4;
      StatDetail.PopularTable.RightInset := 0;
      StatDetail.PopularTable.Column[0].AutoWidth := true;
      StatDetail.PopularTable.Column[0].GapBefore := 0.00;
      StatDetail.PopularTable.Column[0].Align := 2;
      StatDetail.PopularTable.Column[1].Width := 0.54;
      StatDetail.PopularTable.Column[1].GapBefore := 0.02;
      StatDetail.PopularTable.Column[1].Align := 0;
      StatDetail.PopularTable.Column[1].CompactGap := true;
      StatDetail.PopularTable.Column[1].Flexible := true;
      StatDetail.PopularTable.Column[2].AutoWidth := true;
      StatDetail.PopularTable.Column[2].GapBefore := 0.02;
      StatDetail.PopularTable.Column[2].Align := 2;
      StatDetail.PopularTable.Column[2].CompactGap := true;
      StatDetail.PopularTable.Column[3].AutoWidth := true;
      StatDetail.PopularTable.Column[3].GapBefore := 0.04;
      StatDetail.PopularTable.Column[3].Align := 2;
      StatDetail.PopularTable.Column[3].CompactGap := true;

      SectionList := GetSectionList('StatDetailListArea');
      StatDetail.ListX := ReadInteger(SectionList, 'X', StatDetail.ListX);
      StatDetail.ListY := ReadInteger(SectionList, 'Y', StatDetail.ListY);
      StatDetail.ListW := ReadInteger(SectionList, 'W', StatDetail.ListW);
      StatDetail.ListBottomY := ReadInteger(SectionList, 'BottomY', StatDetail.ListBottomY);
      StatDetail.ListHeaderY := ReadInteger(SectionList, 'HeaderY', StatDetail.TextHeader.Y);
      StatDetail.MinTextSize := ReadFloat(SectionList, 'MinTextSize', StatDetail.MinTextSize);
      StatDetail.FontSizeRelaxed := ReadFloat(SectionList, 'FontSizeRelaxed', StatDetail.FontSizeRelaxed);
      StatDetail.FontSizeDense := ReadFloat(SectionList, 'FontSizeDense', StatDetail.FontSizeDense);
      StatDetail.FontSizeCurve := ReadFloat(SectionList, 'FontSizeCurve', StatDetail.FontSizeCurve);
      StatDetail.LineHeight := ReadFloat(SectionList, 'LineHeight', StatDetail.LineHeight);
      StatDetail.MinColumnGap := ReadFloat(SectionList, 'MinColumnGap', StatDetail.MinColumnGap);
      StatDetail.ColumnPadding := ReadFloat(SectionList, 'ColumnPadding', StatDetail.ColumnPadding);
      StatDetail.TwoColumnMinEntries := Max(2, ReadInteger(SectionList, 'TwoColumnMinEntries', 20));
      StatDetail.TableColumnGap := Max(0, ReadFloat(SectionList, 'TableColumnGap', 64));
      // Pagination belongs below the table, rather than reserving its right side.
      StatDetail.TextPage.X := ReadInteger(SectionList, 'PageX', StatDetail.ListX + StatDetail.ListW);
      StatDetail.TextPage.Y := ReadInteger(SectionList, 'PageY', StatDetail.ListBottomY + 2);
      StatDetail.TextPage.Size := ReadInteger(SectionList, 'PageSize', 12);
      StatDetail.TextPage.Align := 2;
      StatDetail.FallbackRowPitch := ReadFloat(SectionList, 'FallbackRowPitch', StatDetail.FallbackRowPitch);
      StatDetail.MinEntries := ReadInteger(SectionList, 'MinEntries', StatDetail.MinEntries);
      StatDetail.DefaultEntries := ReadInteger(SectionList, 'DefaultEntries', StatDetail.DefaultEntries);
      StatDetail.MaxEntries := ReadInteger(SectionList, 'MaxEntries', StatDetail.MaxEntries);
      if (StatDetail.MinEntries < 1) then
        StatDetail.MinEntries := 1;
      if (StatDetail.MaxEntries < StatDetail.MinEntries) then
        StatDetail.MaxEntries := StatDetail.MinEntries;
      StatDetail.DefaultEntries := EnsureRange(StatDetail.DefaultEntries,
          StatDetail.MinEntries, StatDetail.MaxEntries);
      StatDetail.PaddingRows := ReadInteger(SectionList, 'PaddingRows', StatDetail.PaddingRows);
      StatDetail.FirstContentRow := ReadInteger(SectionList, 'FirstContentRow', StatDetail.FirstContentRow);

      LoadStatDetailTable(StatDetail.BestScoresTable, 'StatDetailBestScoresTable');
      LoadStatDetailTable(StatDetail.BestSingersTable, 'StatDetailBestSingersTable');
      LoadStatDetailTable(StatDetail.PopularTable, 'StatDetailPopularTable');

      //Translate Texts
      StatDetail.Description[0] := Language.Translate('STAT_DESC_SCORES');
      StatDetail.Description[1] := Language.Translate('STAT_DESC_SINGERS');
      StatDetail.Description[2] := Language.Translate('STAT_DESC_SONGS');
      StatDetail.Description[3] := Language.Translate('STAT_DESC_BANDS');


      StatDetail.PageStr := Language.Translate('STAT_PAGE');

      //Playlist Translations
      Playlist.CatText := Language.Translate('PLAYLIST_CATTEXT');

      //Level Translations
      //Fill ILevel
      ILevel[0] := Language.Translate('SING_EASY');
      ILevel[1] := Language.Translate('SING_MEDIUM');
      ILevel[2] := Language.Translate('SING_HARD');

      //Mode Translations
      //Fill IMode
      IMode[0] := Language.Translate('PARTY_MODE_CLASSIC');
      IMode[1] := Language.Translate('PARTY_MODE_CLASSIC_FREE');
      IMode[2] := Language.Translate('PARTY_MODE_TOURNAMENT');
    end;

  CloseFile;
  end;
end;


// Return the the theme file that contains the desired section
function TTheme.ResolveThemeFile(SectionName: string): TMemIniFile; inline;
var
  I: integer;
begin
  if ThemeIni.SectionExists(SectionName) then
  begin
    Result := ThemeIni;
    Exit;
  end;

  for I := Low(BaseThemeInis) to High(BaseThemeInis) do
  begin
    if BaseThemeInis[I].SectionExists(SectionName) then
    begin
      Result := BaseThemeInis[I];
      Exit;
    end;
  end;

  Result := nil;
end;

// Determine if the section exists in the theme or in the base theme
// If it exists, determine whethere it is enabled. This allows the user
// to opt out of optional texts/statics in derived themes
function TTheme.SectionExists(const Name: string; var Enabled: boolean): boolean;
var
  IniFile: TMemIniFile;
begin
  IniFile := ResolveThemeFile(Name);
  Result := IniFile <> nil;
  if Result then
    Enabled := IniFile.ReadBool(Name, 'Enabled', true);
end;

function TTheme.GetSectionList(const Name: string): TThemeSectionList;
var
  IniFile: TMemIniFile;
  I, J, StartBase: integer;
  NextSection: string;
begin
  Result := nil;
  IniFile := ResolveThemeFile(Name);
  if IniFile = nil then
    Exit;

  SetLength(Result, 1);
  I := 0;
  Result[I].Name := Name;
  Result[I].IniFile := IniFile;

  while (Length(Result) < MAX_INHERITANCE) do
  begin
    NextSection := Result[I].IniFile.ReadString(Result[I].Name, 'Inherits', '');
    if (NextSection = '') then
      Break;
    if Pos('base:', LowerCase(NextSection)) = 1 then
    begin
      Delete(NextSection, 1, 5);
      StartBase := 0;
      for J := Low(BaseThemeInis) to High(BaseThemeInis) do
        if BaseThemeInis[J] = Result[I].IniFile then StartBase := J + 1;
      IniFile := nil;
      for J := StartBase to High(BaseThemeInis) do
        if BaseThemeInis[J].SectionExists(NextSection) then
        begin
          IniFile := BaseThemeInis[J];
          Break;
        end;
    end
    else
      IniFile := ResolveThemeFile(NextSection);
    if IniFile = nil then
    begin
      Log.LogError('Inherited section "' + NextSection + '" not found (from section "' + Result[I].Name + '")', 'TTheme.GetSectionList');
      Break;
    end;
    Inc(I, 1);
    SetLength(Result, I + 1);
    Result[I].Name := NextSection;
    Result[I].IniFile := IniFile;
  end;
end;

function TTheme.ReadString(const Sections: TThemeSectionList; const Key: string; const DefaultValue: string): string;
var
  I: integer;
begin
  for I := Low(Sections) to High(Sections) do
  begin
    Result := Sections[I].IniFile.ReadString(Sections[I].Name, Key, '');
    if (Result <> '') then
      Exit;
  end;
  Result := DefaultValue;
end;

function TTheme.ReadInteger(const Sections: TThemeSectionList; const Key: string; DefaultValue: integer): integer;
var
  I: integer;
  S: string;
begin
  for I := Low(Sections) to High(Sections) do
  begin
    S := Sections[I].IniFile.ReadString(Sections[I].Name, Key, '');
    if (S <> '') then
    begin
      Result := StrToIntDef(S, DefaultValue);
      Exit;
    end;
  end;
  Result := DefaultValue;
end;

function TTheme.ReadBool(const Sections: TThemeSectionList; const Key: string; DefaultValue: boolean): boolean;
var
  I: integer;
  S: string;
begin
  for I := Low(Sections) to High(Sections) do
  begin
    S := Sections[I].IniFile.ReadString(Sections[I].Name, Key, '');
    if (S <> '') then
    begin
      Result := StrToBoolDef(S, DefaultValue);
      Exit;
    end;
  end;
  Result := DefaultValue;
end;

function TTheme.ReadFloat(const Sections: TThemeSectionList; const Key: string; DefaultValue: real): real;
var
  I: integer;
  S: string;
begin
  for I := Low(Sections) to High(Sections) do
  begin
    S := Sections[I].IniFile.ReadString(Sections[I].Name, Key, '');
    if (S <> '') then
    begin
      Result := StrToFloatDef(S, DefaultValue);
      Exit;
    end;
  end;
  Result := DefaultValue;
end;

constructor TThemeSongJumpTo.Create;
begin
  inherited Create;
  Footer := TThemeBasic.Create;
end;

destructor TThemeSongJumpTo.Destroy;
begin
  Footer.Free;
  inherited;
end;

procedure TTheme.LoadInputSourceBadges;
var Defaults: TInputSourceBadgeTheme;
  procedure Load(var Badge: TInputSourceBadgeTheme; const Section: string);
  var Sections: TThemeSectionList; Corner: string;
  begin
    Sections := GetSectionList(Section);
    Badge.Visible := ReadBool(Sections, 'Visible', Badge.Visible);
    Badge.Size := EnsureRange(ReadFloat(Sections, 'Size', Badge.Size), 4.0, 48.0);
    Badge.Inset := EnsureRange(ReadFloat(Sections, 'Inset', Badge.Inset), 0.0, 48.0);
    Badge.Alpha := EnsureRange(ReadFloat(Sections, 'Alpha', Badge.Alpha), 0.0, 1.0);
    Corner := LowerCase(ReadString(Sections, 'Corner', ''));
    if Corner = 'topleft' then Badge.Corner := 0;
    if Corner = 'topright' then Badge.Corner := 1;
    if Corner = 'bottomleft' then Badge.Corner := 2;
    if Corner = 'bottomright' then Badge.Corner := 3;
    Badge.Color.R := EnsureRange(ReadFloat(Sections, 'Red', Badge.Color.R), 0.0, 1.0);
    Badge.Color.G := EnsureRange(ReadFloat(Sections, 'Green', Badge.Color.G), 0.0, 1.0);
    Badge.Color.B := EnsureRange(ReadFloat(Sections, 'Blue', Badge.Color.B), 0.0, 1.0);
    Badge.ServerColor.R := EnsureRange(ReadFloat(Sections, 'ServerRed', Badge.ServerColor.R), 0.0, 1.0);
    Badge.ServerColor.G := EnsureRange(ReadFloat(Sections, 'ServerGreen', Badge.ServerColor.G), 0.0, 1.0);
    Badge.ServerColor.B := EnsureRange(ReadFloat(Sections, 'ServerBlue', Badge.ServerColor.B), 0.0, 1.0);
    Badge.ConflictColor.R := EnsureRange(ReadFloat(Sections, 'ConflictRed', Badge.ConflictColor.R), 0.0, 1.0);
    Badge.ConflictColor.G := EnsureRange(ReadFloat(Sections, 'ConflictGreen', Badge.ConflictColor.G), 0.0, 1.0);
    Badge.ConflictColor.B := EnsureRange(ReadFloat(Sections, 'ConflictBlue', Badge.ConflictColor.B), 0.0, 1.0);
    Badge.LocalTexture := ReadString(Sections, 'LocalTexture', Badge.LocalTexture);
    Badge.DirectTexture := ReadString(Sections, 'DirectTexture', Badge.DirectTexture);
    Badge.ServerTexture := ReadString(Sections, 'ServerTexture', Badge.ServerTexture);
    Badge.ConflictTexture := ReadString(Sections, 'ConflictTexture', Badge.ConflictTexture);
  end;
begin
  Defaults.Visible := true; Defaults.Size := 16; Defaults.Inset := 3;
  Defaults.Corner := 1; Defaults.Alpha := 1;
  Defaults.Color.R := 1; Defaults.Color.G := 1; Defaults.Color.B := 1;
  Defaults.ServerColor.R := 1; Defaults.ServerColor.G := 0.77; Defaults.ServerColor.B := 0.2;
  Defaults.ConflictColor.R := 1; Defaults.ConflictColor.G := 0.63; Defaults.ConflictColor.B := 0.13;
  Defaults.LocalTexture := ''; Defaults.DirectTexture := ''; Defaults.ServerTexture := '';
  Defaults.ConflictTexture := '';
  InputSourceBadges[0] := Defaults;
  InputSourceBadges[0].Corner := 3;
  Load(InputSourceBadges[0], 'InputSourceBadge');
  Load(InputSourceBadges[0], 'NameInputSourceBadge');
  Load(Defaults, 'InputSourceBadge');
  InputSourceBadges[1] := Defaults; Load(InputSourceBadges[1], 'SingInputSourceBadge');
  InputSourceBadges[2] := Defaults; Load(InputSourceBadges[2], 'ScoreInputSourceBadge');
end;

procedure TTheme.LoadDuplicateSongLayout;
var I: integer; Sections: TThemeSectionList; X, Y, W, H, Gap, RowSpace: integer;
  LabelStyle: TThemeText;
begin
  Sections := GetSectionList('DuplicateSongs');
  X := ReadInteger(Sections, 'X', 80);
  Y := ReadInteger(Sections, 'Y', 130);
  W := ReadInteger(Sections, 'W', 640);
  H := ReadInteger(Sections, 'H', 360);
  Gap := ReadInteger(Sections, 'ColumnGap', 24);
  RowSpace := ReadInteger(Sections, 'RowSpacing', 88);
  if Length(ErrorPopup.Statics) > 0 then DuplicateSongs.Panel := ErrorPopup.Statics[0]
  else if Length(SongJumpto.Statics) > 0 then DuplicateSongs.Panel := SongJumpto.Statics[0];
  DuplicateSongs.Panel.Reflection := false;
  DuplicateSongs.Panel.X := X; DuplicateSongs.Panel.Y := Y;
  DuplicateSongs.Panel.W := W; DuplicateSongs.Panel.H := H;
  DuplicateSongs.Panel.Z := 0.95;
  DuplicateSongs.Heading := SongJumpto.TextFound;
  DuplicateSongs.Heading.X := X + 24; DuplicateSongs.Heading.Y := Y + 18;
  DuplicateSongs.Heading.W := W - 48; DuplicateSongs.Heading.H := 32;
  DuplicateSongs.Heading.Align := 0; DuplicateSongs.Heading.Size := 34;
  DuplicateSongs.Heading.Z := 0.97;
  LabelStyle := DuplicateSongs.Heading; LabelStyle.Size := 24;
  for I := 0 to 1 do
  begin
    DuplicateSongs.Labels[I] := LabelStyle;
    DuplicateSongs.Labels[I].X := X + 24 + I * ((W - 48 + Gap) div 2);
    DuplicateSongs.Labels[I].Y := Y + 66;
    DuplicateSongs.Labels[I].W := (W - 48 - Gap) div 2;
    DuplicateSongs.Paths[I] := LabelStyle;
    DuplicateSongs.Paths[I].X := X + 24;
    DuplicateSongs.Paths[I].Y := Y + 126 + I * RowSpace;
    DuplicateSongs.Paths[I].W := W - 48;
    DuplicateSongs.Paths[I].Size := 17;
  end;
  for I := 0 to 3 do
  begin
    DuplicateSongs.Inputs[I] := ErrorPopup.Button1;
    DuplicateSongs.Inputs[I].Text := Copy(SongJumpto.ButtonSearchText.Text);
    DuplicateSongs.Inputs[I].X := DuplicateSongs.Labels[I mod 2].X;
    DuplicateSongs.Inputs[I].Y := Y + 92 + (I div 2) * RowSpace;
    DuplicateSongs.Inputs[I].W := (W - 48 - Gap) div 2;
    DuplicateSongs.Inputs[I].H := 34;
    DuplicateSongs.Inputs[I].SelectW := DuplicateSongs.Inputs[I].W;
    DuplicateSongs.Inputs[I].SelectH := 34;
    DuplicateSongs.Inputs[I].Z := 0.97;
    DuplicateSongs.Inputs[I].Reflection := false;
    DuplicateSongs.Inputs[I].Fade := false;
    DuplicateSongs.Inputs[I].FadeText := false;
    DuplicateSongs.Inputs[I].Text[0].X := 8;
    DuplicateSongs.Inputs[I].Text[0].Y := 2;
    DuplicateSongs.Inputs[I].Text[0].W := DuplicateSongs.Inputs[I].W - 16;
    DuplicateSongs.Inputs[I].Text[0].Size := 26;
    DuplicateSongs.Inputs[I].Text[0].Align := 0;
    DuplicateSongs.Inputs[I].Text[0].Z := 0.98;
    if Length(GetSectionList('DuplicateSongsInput' + IntToStr(I + 1))) > 0 then
      ThemeLoadButton(DuplicateSongs.Inputs[I], 'DuplicateSongsInput' + IntToStr(I + 1));
  end;
  for I := 0 to 1 do
  begin
    DuplicateSongs.Actions[I] := DuplicateSongs.Inputs[I];
    DuplicateSongs.Actions[I].Text := Copy(DuplicateSongs.Inputs[I].Text);
    DuplicateSongs.Actions[I].Y := Y + 92 + 2 * RowSpace;
    DuplicateSongs.Actions[I].Text[0].Align := 1;
    DuplicateSongs.Actions[I].Text[0].X := DuplicateSongs.Actions[I].W div 2;
    DuplicateSongs.Actions[I].Text[0].Size := 24;
    if Length(GetSectionList('DuplicateSongsAction' + IntToStr(I + 1))) > 0 then
      ThemeLoadButton(DuplicateSongs.Actions[I], 'DuplicateSongsAction' + IntToStr(I + 1));
  end;
  DuplicateSongs.Hint := LabelStyle;
  DuplicateSongs.Hint.X := X + 24; DuplicateSongs.Hint.Y := Y + H - 34;
  DuplicateSongs.Hint.W := W - 48; DuplicateSongs.Hint.Size := 16;
  if Length(GetSectionList('DuplicateSongsPanel')) > 0 then ThemeLoadStatic(DuplicateSongs.Panel, 'DuplicateSongsPanel');
  if Length(GetSectionList('DuplicateSongsHeading')) > 0 then ThemeLoadText(DuplicateSongs.Heading, 'DuplicateSongsHeading');
  if Length(GetSectionList('DuplicateSongsHint')) > 0 then ThemeLoadText(DuplicateSongs.Hint, 'DuplicateSongsHint');
  for I := 0 to 1 do
  begin
    if Length(GetSectionList('DuplicateSongsLabel' + IntToStr(I + 1))) > 0 then
      ThemeLoadText(DuplicateSongs.Labels[I], 'DuplicateSongsLabel' + IntToStr(I + 1));
    if Length(GetSectionList('DuplicateSongsPath' + IntToStr(I + 1))) > 0 then
      ThemeLoadText(DuplicateSongs.Paths[I], 'DuplicateSongsPath' + IntToStr(I + 1));
  end;

end;

procedure TTheme.LoadSongFilterLayout;
const ActionNames: array[0..3] of string = ('Add', 'Clear', 'Done', 'Lock');
var Sections: TThemeSectionList; I, BottomY: integer; Legacy: boolean;
  procedure EnsureText(var B: TThemeButton; Size: integer);
  begin
    if Length(B.Text) <> 0 then Exit;
    SetLength(B.Text, 1);
    B.Text[0] := SongJumpto.TextFound;
    B.Text[0].X := 4;
    B.Text[0].Y := 1;
    B.Text[0].W := B.W - 8;
    B.Text[0].H := B.H;
    B.Text[0].Size := Size;
    B.Text[0].Align := 0;
    B.Text[0].Text := '';
  end;
begin
  Sections := GetSectionList('SongJumptoFocusOutline');
  SongJumpto.FocusColor.R := EnsureRange(ReadFloat(Sections, 'Red', 0.5), 0.0, 1.0);
  SongJumpto.FocusColor.G := EnsureRange(ReadFloat(Sections, 'Green', 0.85), 0.0, 1.0);
  SongJumpto.FocusColor.B := EnsureRange(ReadFloat(Sections, 'Blue', 1), 0.0, 1.0);
  SongJumpto.FocusAlpha := EnsureRange(ReadFloat(Sections, 'Alpha', 1), 0.0, 1.0);
  SongJumpto.FocusWidth := Max(0, ReadFloat(Sections, 'Width', 1.5));
  SongJumpto.CustomLockIcons := (ResolveThemeFile('SongJumptoLockedIcon') <> nil) and
    (ResolveThemeFile('SongJumptoUnlockedIcon') <> nil);
  if SongJumpto.CustomLockIcons then
  begin
    ThemeLoadStatic(SongJumpto.LockedIcon, 'SongJumptoLockedIcon');
    ThemeLoadStatic(SongJumpto.UnlockedIcon, 'SongJumptoUnlockedIcon');
  end;
  if Length(SongJumpto.Statics) > 0 then
    SongJumpto.SuggestionPanel := SongJumpto.Statics[0];
  if ResolveThemeFile('SongJumptoSuggestionPanel') <> nil then
    ThemeLoadStatic(SongJumpto.SuggestionPanel, 'SongJumptoSuggestionPanel');
  SongJumpto.SuggestionButton := SongJumpto.ButtonSearchText;
  if ResolveThemeFile('SongJumptoSuggestionButton') <> nil then
    ThemeLoadButton(SongJumpto.SuggestionButton, 'SongJumptoSuggestionButton');
  EnsureText(SongJumpto.SuggestionButton, 24);
  Sections := GetSectionList('SongJumptoSuggestions');
  SongJumpto.SuggestionWidth := Max(80, ReadInteger(Sections, 'Width', 220));
  SongJumpto.SuggestionRowHeight := Max(20, ReadInteger(Sections, 'RowHeight', 30));
  SongJumpto.SuggestionMargin := Max(0, ReadInteger(Sections, 'Margin', 16));
  SongJumpto.SuggestionGap := Max(0, ReadInteger(Sections, 'Gap', 8));
  Sections := GetSectionList('SongJumptoFilters');
  Legacy := Length(Sections) = 0;
  SongJumpto.RowSpacing := Max(1, ReadInteger(Sections, 'RowSpacing', 78));
  SongJumpto.AutoHeightStatic := Max(0, ReadInteger(Sections, 'AutoHeightStatic', 0));
  SongJumpto.CenterVertical := ReadBool(Sections, 'CenterVertical', false);
  BottomY := SongJumpto.SelectSlideType.Y + 3 * SongJumpto.RowSpacing;
  // Existing themes remain usable until they define the stacked layout.
  if Legacy then
  begin
    with SongJumpto.ButtonSearchText do
    begin
      Y := SongJumpto.SelectSlideType.Y + 28;
      H := 38; W := W - 30; SelectW := W; SelectH := H; Fade := false;
    end;
    SongJumpto.TextFound.Y := BottomY;
    for I := 0 to High(SongJumpto.Statics) do
      with SongJumpto.Statics[I] do
        if (Y <= SongJumpto.SelectSlideType.Y) and
           (Y + H >= SongJumpto.SelectSlideType.Y) then H := BottomY + 156 - Y;
  end;
  EnsureText(SongJumpto.ButtonSearchText, 24);
  SongJumpto.ButtonRemove := SongJumpto.ButtonSearchText;
  with SongJumpto.ButtonRemove do
  begin
    Text := Copy(Text);
    X := X + W + 2; W := 28; SelectW := W; Tex := '';
    Text[0].Text := 'x';
  end;
  if ResolveThemeFile('SongJumptoButtonRemove') <> nil then
    ThemeLoadButton(SongJumpto.ButtonRemove, 'SongJumptoButtonRemove');
  EnsureText(SongJumpto.ButtonRemove, 24);
  for I := 0 to 3 do
  begin
    SongJumpto.FilterActions[I] := SongJumpto.ButtonSearchText;
    with SongJumpto.FilterActions[I] do
    begin
      Text := Copy(Text);
      Y := BottomY + 28 + I * 30; H := 28; W := W + 30;
      SelectW := W; SelectH := H; Tex := ''; Fade := false;
      Text[0].Size := 20;
    end;
    if ResolveThemeFile('SongJumptoButton' + ActionNames[I]) <> nil then
      ThemeLoadButton(SongJumpto.FilterActions[I], 'SongJumptoButton' + ActionNames[I]);
    EnsureText(SongJumpto.FilterActions[I], 20);
  end;
  SongJumpto.FilterActions[0] := SongJumpto.FilterActions[3];
  SongJumpto.FilterActions[0].Text := Copy(SongJumpto.FilterActions[3].Text);
  Dec(SongJumpto.FilterActions[0].X, SongJumpto.FilterActions[3].W + 8);
  if ResolveThemeFile('SongJumptoButtonPin') <> nil then
    ThemeLoadButton(SongJumpto.FilterActions[0], 'SongJumptoButtonPin');
  EnsureText(SongJumpto.FilterActions[0], 20);

end;

procedure TTheme.LoadStatMainRecentPeriods;
var
  PeriodIndex: integer;
  Period: TThemeStatMainRecentPeriod;
  SectionList: TThemeSectionList;
begin
  SetLength(StatMain.RecentPeriod, 0);
  PeriodIndex := 1;

  repeat
    SectionList := GetSectionList('StatMainRecentPeriod' + IntToStr(PeriodIndex));
    if (Length(SectionList) = 0) then
      Break;

    Period.TitleTextID := ReadString(SectionList, 'Text', '');
    Period.Days := ReadInteger(SectionList, 'Days', 0);
    SetLength(StatMain.RecentPeriod, Length(StatMain.RecentPeriod) + 1);
    StatMain.RecentPeriod[High(StatMain.RecentPeriod)] := Period;
    Inc(PeriodIndex);
  until false;
end;

procedure TTheme.LoadStatDetailColumn(var Column: TThemeStatDetailColumn; const SectionName: string);
var
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(SectionName);

  Column.Width := ReadFloat(SectionList, 'Width', Column.Width);
  Column.GapBefore := ReadFloat(SectionList, 'GapBefore', Column.GapBefore);
  Column.Align := ReadInteger(SectionList, 'Align', Column.Align);
  Column.AutoWidth := ReadBool(SectionList, 'AutoWidth', Column.AutoWidth);
  Column.CompactGap := ReadBool(SectionList, 'CompactGap', Column.CompactGap);
  Column.Flexible := ReadBool(SectionList, 'Flexible', Column.Flexible);
end;

procedure TTheme.LoadStatDetailTable(var Table: TThemeStatDetailTable; const SectionName: string);
var
  ColumnIndex: integer;
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(SectionName);

  Table.ColumnCount := ReadInteger(SectionList, 'ColumnCount', Table.ColumnCount);
  Table.RightInset := ReadFloat(SectionList, 'RightInset', Table.RightInset);

  for ColumnIndex := Low(Table.Column) to High(Table.Column) do
    LoadStatDetailColumn(Table.Column[ColumnIndex],
        SectionName + 'Column' + IntToStr(ColumnIndex + 1));
end;

procedure TTheme.ThemeLoadBasic(Theme: TThemeBasic; const Name: string);
begin
  ThemeLoadBackground(Theme.Background, Name);
  ThemeLoadTexts(Theme.Text, Name + 'Text');
  ThemeLoadStatics(Theme.Statics, Name + 'Static');
  ThemeLoadButtonCollections(Theme.ButtonCollection, Name + 'ButtonCollection');

  LastThemeBasic := Theme;
end;

procedure TTheme.ThemeLoadOptionsSub;
var
  IniFile: TMemIniFile;
begin
  ThemeLoadBasic(OptionsSub, 'OptionsSub');
  ThemeLoadPosition(OptionsSub.Area, 'OptionsSubArea');
  IniFile := ResolveThemeFile('OptionsSubArea');
  OptionsSub.WidgetVSpacing := IniFile.ReadInteger('OptionsSubArea', 'WidgetVSpacing', 1);
  OptionsSub.ButtonBackVSpacing := IniFile.ReadInteger('OptionsSubArea', 'ButtonBackVSpacing', 1);
  IniFile := ResolveThemeFile('OptionsSubScrollBar');
  OptionsSub.ScrollBar.HSpacing := IniFile.ReadInteger('OptionsSubScrollBar', 'HSpacing', -1);
  OptionsSub.ScrollBar.W := IniFile.ReadInteger('OptionsSubScrollBar', 'W', -1);
  LoadColor(OptionsSub.ScrollBar.ColR, OptionsSub.ScrollBar.ColG,  OptionsSub.ScrollBar.ColB, IniFile.ReadString('OptionsSubScrollBar', 'Color', ''));
  LoadColor(OptionsSub.ScrollBar.HColR, OptionsSub.ScrollBar.HColG,  OptionsSub.ScrollBar.HColB, IniFile.ReadString('OptionsSubScrollBar', 'HColor', ''));
  LoadColor(OptionsSub.ScrollBar.CColR, OptionsSub.ScrollBar.CColG,  OptionsSub.ScrollBar.CColB, IniFile.ReadString('OptionsSubScrollBar', 'CColor', ''));
  ThemeLoadSelectSlide(OptionsSub.SelectS, 'OptionsSubSelectSlide');
  OptionsSub.SelectS.showArrows := true;
  OptionsSub.SelectS.oneItemOnly := true;
  ThemeLoadText(OptionsSub.TextDescription, 'OptionsSubTextDescription');
  ThemeLoadtext(OptionsSub.TextWhereAmI, 'OptionsSubTextWhereAmI');
  ThemeLoadButton(OptionsSub.Button, 'OptionsSubButton');
  ThemeLoadButton(OptionsSub.ButtonBack, 'OptionsSubButtonExit');
  ThemeLoadStatics(OptionsSub.LegendStatic, 'OptionsSubLegendStatic');
  ThemeLoadTexts(OptionsSub.LegendText, 'OptionsSubLegendText');
end;

procedure TTheme.ThemeLoadBackground(var ThemeBackground: TThemeBackground; const Name: string);
var
  BGType: string;
  I: TBackgroundType;
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name + 'Background');
  BGType := LowerCase(ReadString(SectionList, 'Type', 'auto'));

  ThemeBackground.BGType := bgtAuto;
  for I := Low(BGT_Names) to High(BGT_Names) do
  begin
    if (BGT_Names[I] = BGType) then
    begin
      ThemeBackground.BGType := I;
      Break;
    end;
  end;
  ThemeBackground.Tex     := ReadString(SectionList, 'Tex', '');
  ThemeBackground.Color.R := ReadFloat(SectionList, 'ColR', 1);
  ThemeBackground.Color.G := ReadFloat(SectionList, 'ColG', 1);
  ThemeBackground.Color.B := ReadFloat(SectionList, 'ColB', 1);
  ThemeBackground.Alpha   := ReadFloat(SectionList, 'Alpha', 1);
  ThemeBackground.Motion  := EnsureRange(ReadFloat(SectionList, 'Motion', 0), 0, 10);
end;

procedure TTheme.ThemeLoadMainPreviews;
const
  Roles: array[0..5] of string = ('Sing', 'Party', 'Statistics', 'Settings', 'About', 'Exit');
var
  I: integer;
  Sections: TThemeSectionList;
begin
  Sections := GetSectionList('MainPreview');
  Main.DynamicDescription := ReadBool(GetSectionList('Main'), 'DynamicDescription', true);
  Main.PreviewFadeTime := EnsureRange(ReadFloat(Sections, 'FadeTime', 0), 0, 5);
  Main.PreviewSlideX := ReadFloat(Sections, 'SlideX', 0);
  for I := 0 to High(Roles) do
  begin
    SetLength(Main.Preview[I], 0);
    ThemeLoadStatics(Main.Preview[I], 'MainPreview' + Roles[I] + 'Static');
  end;
end;

procedure TTheme.ThemeLoadMainButtons;
const
  Sections: array[0..3] of string = (
    'MainButtonSing', 'MainButtonParty', 'MainButtonStatistics', 'MainButtonSettings');
var
  I: integer;
begin
  for I := 0 to High(Main.Buttons) do
  begin
    if ResolveThemeFile(Sections[I]) <> nil then
      ThemeLoadButton(Main.Buttons[I], Sections[I])
    else
    begin
      ThemeLoadButton(Main.Buttons[I], 'MainButtonSolo');
      Main.Buttons[I].X := 95 + 155 * I;
      Main.Buttons[I].Fade := false;
      Main.Buttons[I].FadeText := false;
    end;
    Main.Buttons[I].Parent := 0;
  end;
  ThemeLoadButton(Main.ButtonAbout, 'MainButtonAbout');
  ThemeLoadButton(Main.ButtonExit, 'MainButtonExit');
end;

procedure TTheme.ThemeLoadHighScoreList(var List: TThemeHighScoreList; const Name: string);
var
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name);
  List.ColumnGap := Max(0, ReadFloat(SectionList, 'ColumnGap', 64));
  List.TwoColumnMinEntries := Max(2, ReadInteger(SectionList, 'TwoColumnMinEntries', 14));
  List.BottomY := ReadInteger(SectionList, 'BottomY', 390);
  List.MinTextSize := ReadInteger(SectionList, 'MinTextSize', 18);
  List.DefaultEntries := EnsureRange(ReadInteger(SectionList, 'DefaultEntries', 5), 5, 30);
  List.MaxEntries := EnsureRange(ReadInteger(SectionList, 'MaxEntries', 30), List.DefaultEntries, 30);
end;

procedure TTheme.ThemeLoadHighScores;
  function SectionName(const CurrentName, LegacyName: string): string;
  begin
    if ResolveThemeFile(CurrentName) <> nil then
      Result := CurrentName
    else
      Result := LegacyName;
  end;
begin
  if ResolveThemeFile('HighScoresBackground') <> nil then
    ThemeLoadBasic(HighScores, 'HighScores')
  else
    ThemeLoadBasic(HighScores, 'Top5');
  ThemeLoadText(HighScores.TextTitle,            SectionName('HighScoresTextTitle', 'Top5Text1'));
  ThemeLoadText(HighScores.TextWhereAmI,         SectionName('HighScoresTextWhereAmI', 'Top5Text2'));
  ThemeLoadText(HighScores.TextArtistTitle,      SectionName('HighScoresTextArtistTitle', 'Top5TextArtistTitle'));
  ThemeLoadText(HighScores.TextDifficultyLabel,  SectionName('HighScoresTextDifficultyLabel', 'Top5Text4'));
  ThemeLoadText(HighScores.TextDifficulty,       SectionName('HighScoresTextDifficulty', 'Top5TextLevel'));
  ThemeLoadText(HighScores.TextContinue,         SectionName('HighScoresTextContinue', 'Top5Text3'));
  ThemeLoadText(HighScores.TextNavigate,         SectionName('HighScoresTextNavigate', 'Top5Text5'));
  ThemeLoadHighScoreList(HighScores.List,        'HighScoresListArea');
  ThemeLoadStatic(HighScores.RowNumberStatic,    SectionName('HighScoresRowNumberStatic', 'Top5StaticNumber1'));
  ThemeLoadText(HighScores.RowNumberText,        SectionName('HighScoresRowNumberText', 'Top5TextNumber1'));
  ThemeLoadText(HighScores.RowNameText,          SectionName('HighScoresRowNameText', 'Top5TextName1'));
  ThemeLoadText(HighScores.RowScoreText,         SectionName('HighScoresRowScoreText', 'Top5TextScore1'));
  ThemeLoadText(HighScores.RowDateText,          SectionName('HighScoresRowDateText', 'Top5TextDate1'));
  HighScores.RowDifficultyText := HighScores.RowNameText;
  HighScores.RowDifficultyText.Text := Language.Translate('STAT_DETAIL_HEADER_DIFFICULTY');
  if ResolveThemeFile('HighScoresRowDifficultyText') <> nil then
    ThemeLoadText(HighScores.RowDifficultyText, 'HighScoresRowDifficultyText');
  // Legacy themes supplied five fixed rows instead of a reusable row template.
  if (ResolveThemeFile('HighScoresListArea') = nil) and
     (ResolveThemeFile('Top5TextName5') <> nil) then
    HighScores.List.BottomY := Max(HighScores.List.BottomY,
      ReadInteger(GetSectionList('Top5TextName5'), 'Y', 390) + HighScores.RowNameText.Size);
  // A missing or invalid row template must not cause division by zero at startup.
  HighScores.RowNameText.Size := Max(1, HighScores.RowNameText.Size);
  if HighScores.TextTitle.Text = 'SING_TOP_5_CHARTS' then
    HighScores.TextTitle.Text := Language.Translate('SING_HIGH_SCORES_TITLE');
end;

procedure TTheme.ThemeLoadText(var ThemeText: TThemeText; const Name: string; KeepStyle: boolean);
var
  C: integer;
  SectionList: TThemeSectionList;
  Defaults: TThemeText;
  FontFile: string;
begin
  Defaults := Default(TThemeText);
  Defaults.Style := ftRegular;
  if KeepStyle then Defaults := ThemeText;
  SectionList := GetSectionList(Name);
  ThemeText.X     := ReadInteger(SectionList, 'X', Defaults.X);
  ThemeText.Y     := ReadInteger(SectionList, 'Y', Defaults.Y);
  ThemeText.W     := ReadInteger(SectionList, 'W', 0);
  ThemeText.EllipsisWidth := ReadInteger(SectionList, 'EllipsisWidth', 0);
  ThemeText.H     := ReadInteger(SectionList, 'H', 0);

  ThemeText.Z     := ReadFloat(SectionList, 'Z', 0);

  ThemeText.ColR  := ReadFloat(SectionList, 'ColR', Defaults.ColR);
  ThemeText.ColG  := ReadFloat(SectionList, 'ColG', Defaults.ColG);
  ThemeText.ColB  := ReadFloat(SectionList, 'ColB', Defaults.ColB);

  ThemeText.Font  := ReadInteger(SectionList, 'Font', Defaults.Font);
  FontFile := ReadString(SectionList, 'FontFile', '');
  if (FontFile = '') and KeepStyle and (ReadString(SectionList, 'Font', '') = '') then
    ThemeText.FontFile := Defaults.FontFile
  else
    ThemeText.FontFile := ResolveThemeAsset(Path(FontFile));
  ThemeText.Style := ReadInteger(SectionList, 'Style', Defaults.Style);
  ThemeText.Size  := ReadInteger(SectionList, 'Size', Defaults.Size);
  ThemeText.Align := ReadInteger(SectionList, 'Align', 0);

  ThemeText.Text  := Language.Translate(ReadString(SectionList, 'Text', ''));
  ThemeText.Color := ReadString(SectionList, 'Color', '');
  ThemeText.DColor := ReadString(SectionList, 'DColor', '');
  ThemeText.FocusColors := ReadBool(SectionList, 'FocusColors', false);

  //Reflection
  ThemeText.Reflection         := ReadBool(SectionList, 'Reflection', ThemeText.Reflection);
  ThemeText.Reflectionspacing  := ReadFloat(SectionList, 'ReflectionSpacing', ThemeText.Reflectionspacing);

  C := ColorExists(ThemeText.Color);
  if C >= 0 then
  begin
    ThemeText.ColR := Color[C].RGB.R;
    ThemeText.ColG := Color[C].RGB.G;
    ThemeText.ColB := Color[C].RGB.B;
  end;

  C := ColorExists(ThemeText.DColor);
  if C >= 0 then
  begin
    ThemeText.DColR := Color[C].RGB.R;
    ThemeText.DColG := Color[C].RGB.G;
    ThemeText.DColB := Color[C].RGB.B;
  end;

  if not ReadBool(SectionList, 'Enabled', true) then
  begin
    ThemeText.Text := '';
    ThemeText.Size := 0;
  end;
  ThemeText.ScaleMode := ParseScaleMode(ReadString(SectionList, 'ScaleMode', ''), lsUniform);
end;

procedure TTheme.ThemeLoadTexts(var ThemeText: AThemeText; const Name: string);
var
  T: integer;
  Enabled: boolean;
begin
  T := 1;
  while SectionExists(Name + IntToStr(T), Enabled) do
  begin
    if (Enabled) then
    begin
      SetLength(ThemeText, T);
      ThemeLoadText(ThemeText[T-1], Name + IntToStr(T));
    end;
    Inc(T);
  end;
end;

procedure TTheme.ThemeLoadOptionalStatic(var ThemeStatic: TThemeStatic; const Name: string);
begin
  if ResolveThemeFile(Name) <> nil then
  begin
    ThemeLoadStatic(ThemeStatic, Name);
  end;
end;

procedure TTheme.ThemeLoadStatic(var ThemeStatic: TThemeStatic; const Name: string);
var
  C: integer;
  SectionList: TThemeSectionList;
  ScaleValue: string;
  TexLower: string;
begin
  SectionList := GetSectionList(Name);
  if (Length(SectionList)) = 0 then
  begin
    Log.LogWarn('Required theme section ' + Name + ' does not exist.', 'TTheme.ThemeLoadStatic');
    Exit;
  end;

  ThemeStatic.Tex := ReadString(SectionList, 'Tex', '');
  ThemeStatic.KeyCap := ReadString(KeycapSections, ThemeStatic.Tex, '');
  {$IFDEF DARWIN}
  if SameText(ThemeStatic.Tex, 'ButtonAlt') and (ThemeStatic.KeyCap <> '') then
    ThemeStatic.KeyCap := ReadString(KeycapSections, 'ButtonAltMac', ThemeStatic.KeyCap);
  {$ENDIF}
  ThemeStatic.X := ReadInteger(SectionList, 'X', 0);
  ThemeStatic.Y := ReadInteger(SectionList, 'Y', 0);
  ThemeStatic.Z := ReadFloat  (SectionList, 'Z', 0);
  ThemeStatic.W := ReadInteger(SectionList, 'W', 0);
  ThemeStatic.H := ReadInteger(SectionList, 'H', 0);
  ThemeStatic.Alpha := ReadFloat(SectionList, 'Alpha', 1);
  ThemeStatic.CornerRadius := EnsureRange(ReadFloat(SectionList, 'CornerRadius', 0), 0.0, 0.5);
  ThemeStatic.Typ   := ParseTextureType(ReadString(SectionList, 'Type', ''), TEXTURE_TYPE_PLAIN);
  ThemeStatic.Color := ReadString(SectionList, 'Color', '');
  ThemeStatic.TexX1 := ReadFloat(SectionList, 'TexX1', 0);
  ThemeStatic.TexY1 := ReadFloat(SectionList, 'TexY1', 0);
  ThemeStatic.TexX2 := ReadFloat(SectionList, 'TexX2', 1);
  ThemeStatic.TexY2 := ReadFloat(SectionList, 'TexY2', 1);
  ThemeStatic.Reflection         := ReadBool(SectionList, 'Reflection', false);
  ThemeStatic.Reflectionspacing  := ReadFloat(SectionList, 'ReflectionSpacing', 15);
  ScaleValue := ReadString(SectionList, 'ScaleMode', '');
  if ScaleValue = '' then
  begin
    TexLower := LowerCase(ThemeStatic.Tex);
    if (Pos('icon', TexLower) > 0) or (Pos('logo', TexLower) > 0) or (Pos('symbol', TexLower) > 0) or
       (Pos('mic', TexLower) > 0) or (Pos('star', TexLower) > 0) then
      ThemeStatic.ScaleMode := lsUniform
    else
      ThemeStatic.ScaleMode := lsStretch;
  end
  else
    ThemeStatic.ScaleMode := ParseScaleMode(ScaleValue, lsStretch);
  if (ThemeStatic.KeyCap <> '') and (ThemeStatic.W > 0) and (ThemeStatic.H > 0) then
  begin
    ThemeStatic.Color := ReadString(SectionList, 'KeycapColor',
      ReadString(KeycapSections, 'Color', ''));
    ThemeStatic.ColR := 0.08;
    ThemeStatic.ColG := 0.12;
    ThemeStatic.ColB := 0.18;
    ThemeStatic.Typ := TEXTURE_TYPE_PLAIN;
  end;
  C := ColorExists(ThemeStatic.Color);
  if C >= 0 then
  begin
    ThemeStatic.ColR := Color[C].RGB.R;
    ThemeStatic.ColG := Color[C].RGB.G;
    ThemeStatic.ColB := Color[C].RGB.B;
  end;

end;

procedure TTheme.ThemeLoadOptionalStaticRectangle(var ThemeStaticRectangle: TThemeStaticRectangle; const Name: string);
begin
  if ResolveThemeFile(Name) <> nil then
  begin
    ThemeLoadStaticRectangle(ThemeStaticRectangle, Name);
  end;
end;

procedure TTheme.ThemeLoadStaticRectangle(var ThemeStaticRectangle: TThemeStaticRectangle; const Name: string);
var
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name);
  if Length(SectionList) = 0 then
    Log.LogError('Required theme section ' + Name + ' (rectangle) does not exist.', 'TTheme.ThemeLoadStaticRectangle');

  ThemeStaticRectangle.X := ReadInteger(SectionList, 'X', 0);
  ThemeStaticRectangle.Y := ReadInteger(SectionList, 'Y', 0);
  ThemeStaticRectangle.Z := ReadFloat  (SectionList, 'Z', 0);
  ThemeStaticRectangle.W := ReadInteger(SectionList, 'W', 0);
  ThemeStaticRectangle.H := ReadInteger(SectionList, 'H', 0);
  ThemeStaticRectangle.CornerRadius := EnsureRange(ReadFloat(SectionList, 'CornerRadius', 0), 0.0, 0.5);
  ThemeStaticRectangle.ScaleMode := ParseScaleMode(ReadString(SectionList, 'ScaleMode', ''), lsUniform);
end;

procedure TTheme.ThemeLoadStaticAlphaRectangle(var static: TThemeStaticAlphaRectangle; const Name: string);
var
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name);
  if Length(SectionList) = 0 then
    Log.LogWarn('Required theme section ' + Name + ' (alpha rectangle) does not exist.', 'TTheme.ThemeLoadStaticAlphaRectangle');

  static.X := ReadInteger(SectionList, 'X', 0);
  static.Y := ReadInteger(SectionList, 'Y', 0);
  static.Z := ReadFloat  (SectionList, 'Z', 0);
  static.W := ReadInteger(SectionList, 'W', 0);
  static.H := ReadInteger(SectionList, 'H', 0);
  static.Alpha := ReadFloat(SectionList, 'Alpha', 1);
  static.CornerRadius := EnsureRange(ReadFloat(SectionList, 'CornerRadius', 0), 0.0, 0.5);
  static.ScaleMode := ParseScaleMode(ReadString(SectionList, 'ScaleMode', ''), lsUniform);
end;

procedure TTheme.ThemeLoadStaticColorRectangle(var ThemeStaticColorRectangle: TThemeStaticColorRectangle; const Name: string);
var
  C: integer;
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name);
  if Length(SectionList) = 0 then
    Log.LogWarn('Required theme section ' + Name + '(color rectangle) does not exist.', 'TTheme.ThemeStaticColorRectangle');

    ThemeStaticColorRectangle.X := ReadInteger(SectionList, 'X', 0);
    ThemeStaticColorRectangle.Y := ReadInteger(SectionList, 'Y', 0);
    ThemeStaticColorRectangle.Z := ReadFloat  (SectionList, 'Z', 0);
    ThemeStaticColorRectangle.W := ReadInteger(SectionList, 'W', 0);
    ThemeStaticColorRectangle.H := ReadInteger(SectionList, 'H', 0);
    ThemeStaticColorRectangle.ScaleMode := ParseScaleMode(ReadString(SectionList, 'ScaleMode', ''), lsUniform);
    ThemeStaticColorRectangle.Color := ReadString(SectionList, 'Color', '');

  C := ColorExists(ThemeStaticColorRectangle.Color);
  if C >= 0 then
  begin
    ThemeStaticColorRectangle.ColR := Color[C].RGB.R;
    ThemeStaticColorRectangle.ColG := Color[C].RGB.G;
    ThemeStaticColorRectangle.ColB := Color[C].RGB.B;
  end;
end;

procedure TTheme.ThemeLoadStatics(var ThemeStatic: AThemeStatic; const Name: string);
var
  S: integer;
  Enabled: boolean;
begin
  S := 1;
  while SectionExists(Name + IntToStr(S), Enabled) do
  begin
    if Enabled then
    begin
      SetLength(ThemeStatic, S);
      ThemeLoadStatic(ThemeStatic[S-1], Name + IntToStr(S));
    end;
    Inc(S);
  end;
end;

//Button Collection Mod
procedure TTheme.ThemeLoadButtonCollection(var Collection: TThemeButtonCollection; const Name: string);
var
  T: integer;
  SectionList: TThemeSectionList;
begin
  //Load Collection Style
  ThemeLoadButton(Collection.Style, Name);

  //Load Other Attributes
  SectionList := GetSectionList(Name);
  T := ReadInteger(SectionList, 'FirstChild', 0);
  if (T > 0) And (T < 256) then
    Collection.FirstChild := T
  else
    Collection.FirstChild := 0;
end;

procedure TTheme.ThemeLoadButtonCollections(var Collections: AThemeButtonCollection; const Name: string);
var
  I: integer;
begin
  I := 1;
  while ResolveThemeFile(Name + IntToStr(I)) <> nil do
  begin
    SetLength(Collections, I);
    ThemeLoadButtonCollection(Collections[I-1], Name + IntToStr(I));
    Inc(I);
  end;
end;
//End Button Collection Mod

procedure TTheme.ThemeLoadButton(var ThemeButton: TThemeButton; const Name: string; Collections: PAThemeButtonCollection);
var
  C:    integer;
  TLen: integer;
  T:    integer;
  TextCount: integer;
  Enabled: boolean;
  Collections2: PAThemeButtonCollection;
  SectionList: TThemeSectionList;
begin
  ThemeButton.FocusWidth := 0;
  if SectionExists(Name, Enabled) and (not Enabled) then
  begin
    SetLength(ThemeButton.Text, 0);
    ThemeButton.Visible := False;
    ThemeButton.Parent := 0;
    Exit;
  end;

  SectionList := GetSectionList(Name);
  if Length(SectionList) = 0 then
  begin
    ThemeButton.Visible := False;
    exit;
  end;

  ThemeButton.Tex := ReadString(SectionList, 'Tex', '');
  ThemeButton.X := ReadInteger (SectionList, 'X', 0);
  ThemeButton.Y := ReadInteger (SectionList, 'Y', 0);
  ThemeButton.Z := ReadFloat   (SectionList, 'Z', 0);
  ThemeButton.W := ReadInteger (SectionList, 'W', 0);
  ThemeButton.H := ReadInteger (SectionList, 'H', 0);
  ThemeButton.ScaleMode := ParseScaleMode(ReadString(SectionList, 'ScaleMode', ''), lsStretch);
  ThemeButton.Typ := ParseTextureType(ReadString(SectionList, 'Type', ''), TEXTURE_TYPE_PLAIN);

  //Reflection Mod
  ThemeButton.Reflection := ReadBool(SectionList, 'Reflection', false);
  ThemeButton.ReflectionSpacing := ReadFloat(SectionList, 'ReflectionSpacing', 15);

  ThemeButton.ColR := ReadFloat(SectionList, 'ColR', 1);
  ThemeButton.ColG := ReadFloat(SectionList, 'ColG', 1);
  ThemeButton.ColB := ReadFloat(SectionList, 'ColB', 1);
  ThemeButton.Int :=  ReadFloat(SectionList, 'Int', 1);
  ThemeButton.Alpha := EnsureRange(ReadFloat(SectionList, 'Alpha',
    DefaultButtonAlpha), 0.0, 1.0);
  ThemeButton.HasDAlpha := ReadString(SectionList, 'DAlpha', '') <> '';
  ThemeButton.DAlpha := EnsureRange(ReadFloat(SectionList, 'DAlpha', ThemeButton.Alpha), 0.0, 1.0);
  ThemeButton.DColR := ReadFloat(SectionList, 'DColR', 1);
  ThemeButton.DColG := ReadFloat(SectionList, 'DColG', 1);
  ThemeButton.DColB := ReadFloat(SectionList, 'DColB', 1);
  ThemeButton.DInt :=  ReadFloat(SectionList, 'DInt', 1);

  ThemeButton.Color := ReadString(SectionList, 'Color', '');
  ThemeButton.DColor := ReadString(SectionList, 'DColor', '');

  ThemeButton.Visible := ReadBool(SectionList, 'Visible', true);

  //Fade Mod
  ThemeButton.SelectH := ReadInteger(SectionList, 'SelectH', ThemeButton.H);
  ThemeButton.SelectW := ReadInteger(SectionList, 'SelectW', ThemeButton.W);

  ThemeButton.DeSelectReflectionspacing := ReadFloat(SectionList, 'DeSelectReflectionSpacing', ThemeButton.Reflectionspacing);

  ThemeButton.Fade := ReadBool(SectionList, 'Fade', false);
  ThemeButton.FadeText := ReadBool(SectionList, 'FadeText', false);


  ThemeButton.FadeTex := ReadString(SectionList, 'FadeTex', '');
  ThemeButton.FadeTexPos:= ReadInteger(SectionList, 'FadeTexPos', 0);

  //Button Collection Mod
  T := ReadInteger(SectionList, 'Parent', 0);

  // Set Color
  C := ColorExists(ThemeButton.Color);
  if C >= 0 then
  begin
    ThemeButton.ColR := Color[C].RGB.R;
    ThemeButton.ColG := Color[C].RGB.G;
    ThemeButton.ColB := Color[C].RGB.B;
  end;
  C := ColorExists(ThemeButton.DColor);
  if C >= 0 then
  begin
    ThemeButton.DColR := Color[C].RGB.R;
    ThemeButton.DColG := Color[C].RGB.G;
    ThemeButton.DColB := Color[C].RGB.B;
  end;

  ThemeButton.FocusWidth := Max(0, ReadFloat(SectionList, 'FocusWidth', 0));
  ThemeButton.FocusInset := ReadFloat(SectionList, 'FocusInset', 0);
  ThemeButton.FocusRadius := Max(0, ReadFloat(SectionList, 'FocusRadius', 0));
  ThemeButton.FocusDuration := EnsureRange(ReadInteger(SectionList, 'FocusDuration', 0), 0, 2000);
  ThemeButton.FocusAlpha := EnsureRange(ReadFloat(SectionList, 'FocusAlpha', 1), 0.0, 1.0);
  ThemeButton.FocusColR := ThemeButton.ColR;
  ThemeButton.FocusColG := ThemeButton.ColG;
  ThemeButton.FocusColB := ThemeButton.ColB;
  C := ColorExists(ReadString(SectionList, 'FocusColor', ''));
  if C >= 0 then
  begin
    ThemeButton.FocusColR := Color[C].RGB.R;
    ThemeButton.FocusColG := Color[C].RGB.G;
    ThemeButton.FocusColB := Color[C].RGB.B;
  end;

  //Set Collections to Last Basic Collections if no valid Value
  if (Collections = nil) then
    Collections2 := @LastThemeBasic.ButtonCollection
  else
    Collections2 := Collections;
  //Test for valid Value
  if (Collections2 <> nil) AND (T > 0) AND (T <= Length(Collections2^)) then
  begin
    Inc(Collections2^[T-1].ChildCount);
    ThemeButton.Parent := T;
  end
  else
    ThemeButton.Parent := 0;

  if (ThemeButton.FadeTexPos > 4) Or (ThemeButton.FadeTexPos < 0) then
    ThemeButton.FadeTexPos := 0;

  //Read ButtonTexts
  TLen := ReadInteger(SectionList, 'Texts', 0);
  TextCount := 0;
  SetLength(ThemeButton.Text, 0);
  for T := 1 to TLen do
  begin
    if SectionExists(Name + 'Text' + IntToStr(T), Enabled) and Enabled then
    begin
      SetLength(ThemeButton.Text, TextCount + 1);
      ThemeLoadText(ThemeButton.Text[TextCount], Name + 'Text' + IntToStr(T));
      Inc(TextCount);
    end;
  end;
end;

procedure TTheme.ThemeLoadSelectSlide(var ThemeSelectS: TThemeSelectSlide; const Name: string);
var
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name);
  if Length(SectionList) = 0 then
  begin
    Log.LogWarn('Required theme section ' + Name + ' (selectslide) does not exist.', 'TTheme.ThemeLoadSelectSlide');
  end;
  ThemeSelectS.Text := Language.Translate(ReadString(SectionList, 'Text', ''));
  if ReadBool(SectionList, 'EmptyText', false) then ThemeSelectS.Text := '';

  ThemeSelectS.Tex := ReadString(SectionList, 'Tex', '');
  ThemeSelectS.Typ := ParseTextureType(ReadString(SectionList, 'Type', ''), TEXTURE_TYPE_PLAIN);
  ThemeSelectS.TexSBG := ReadString(SectionList, 'TexSBG', '');
  ThemeSelectS.TypSBG := ParseTextureType(ReadString(SectionList, 'TypeSBG', ''), TEXTURE_TYPE_PLAIN);

  ThemeSelectS.X := ReadInteger(SectionList, 'X', 0);
  ThemeSelectS.Y := ReadInteger(SectionList, 'Y', 0);
  ThemeSelectS.W := ReadInteger(SectionList, 'W', 0);
  ThemeSelectS.H := ReadInteger(SectionList, 'H', 0);

  ThemeSelectS.Z := ReadFloat(SectionList, 'Z', 0);

  ThemeSelectS.TextSize := ReadInteger(SectionList, 'TextSize', 30);
  ThemeSelectS.ArrowW := ReadInteger(SectionList, 'ArrowW', 0);
  ThemeSelectS.ArrowH := ReadInteger(SectionList, 'ArrowH', 0);

  ThemeSelectS.SkipX := ReadInteger(SectionList, 'SkipX', 0);

  ThemeSelectS.SBGW := ReadInteger(SectionList, 'SBGW', 400);

  LoadColor(ThemeSelectS.ColR, ThemeSelectS.ColG,  ThemeSelectS.ColB, ReadString(SectionList, 'Color', ''));
  ThemeSelectS.Int :=  ReadFloat(SectionList, 'Int', 1);
  LoadColor(ThemeSelectS.DColR, ThemeSelectS.DColG,  ThemeSelectS.DColB, ReadString(SectionList, 'DColor', ''));
  ThemeSelectS.DInt :=  ReadFloat(SectionList, 'DInt', 1);

  LoadColor(ThemeSelectS.TColR, ThemeSelectS.TColG,  ThemeSelectS.TColB, ReadString(SectionList, 'TColor', ''));
  ThemeSelectS.TInt :=  ReadFloat(SectionList, 'TInt', 1);
  LoadColor(ThemeSelectS.TDColR, ThemeSelectS.TDColG,  ThemeSelectS.TDColB, ReadString(SectionList, 'TDColor', ''));
  ThemeSelectS.TDInt :=  ReadFloat(SectionList, 'TDInt', 1);

  LoadColor(ThemeSelectS.SBGColR, ThemeSelectS.SBGColG,  ThemeSelectS.SBGColB, ReadString(SectionList, 'SBGColor', ''));
  ThemeSelectS.SBGInt :=  ReadFloat(SectionList, 'SBGInt', 1);
  LoadColor(ThemeSelectS.SBGDColR, ThemeSelectS.SBGDColG,  ThemeSelectS.SBGDColB, ReadString(SectionList, 'SBGDColor', ''));
  ThemeSelectS.SBGDInt :=  ReadFloat(SectionList, 'SBGDInt', 1);

  LoadColor(ThemeSelectS.STColR, ThemeSelectS.STColG,  ThemeSelectS.STColB, ReadString(SectionList, 'STColor', ''));
  ThemeSelectS.STInt :=  ReadFloat(SectionList, 'STInt', 1);
  LoadColor(ThemeSelectS.STDColR, ThemeSelectS.STDColG,  ThemeSelectS.STDColB, ReadString(SectionList, 'STDColor', ''));
  ThemeSelectS.STDInt :=  ReadFloat(SectionList, 'STDInt', 1);

  ThemeSelectS.showArrows := ReadBool(SectionList, 'ShowArrows', false);
  ThemeSelectS.oneItemOnly := ReadBool(SectionList, 'OneItemOnly', false);
  ThemeSelectS.UseInactiveValueColor := ReadBool(SectionList, 'UseInactiveValueColor', false);
end;

procedure TTheme.ThemeLoadEqualizer(var ThemeEqualizer: TThemeEqualizer; const Name: string);
var
  I: integer;
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name);
  ThemeEqualizer.Visible := ReadBool(SectionList, 'Visible', false);
  ThemeEqualizer.Direction := ReadBool(SectionList, 'Direction', false);
  ThemeEqualizer.Alpha := ReadInteger(SectionList, 'Alpha', 1);
  ThemeEqualizer.Space := ReadInteger(SectionList, 'Space', 1);
  ThemeEqualizer.X := ReadInteger(SectionList, 'X', 0);
  ThemeEqualizer.Y := ReadInteger(SectionList, 'Y', 0);
  ThemeEqualizer.Z := ReadInteger(SectionList, 'Z', 1);
  ThemeEqualizer.W := ReadInteger(SectionList, 'PieceW', 8);
  ThemeEqualizer.H := ReadInteger(SectionList, 'PieceH', 8);
  ThemeEqualizer.Bands := ReadInteger(SectionList, 'Bands', 5);
  ThemeEqualizer.Length := ReadInteger(SectionList, 'Length', 12);
  ThemeEqualizer.Reflection := ReadBool(SectionList, 'Reflection', false);
  ThemeEqualizer.ReflectionSpacing := ReadFloat(SectionList, 'ReflectionSpacing', 15);

  //Color
  I := ColorExists(ReadString(SectionList, 'Color', 'Black'));
  if I >= 0 then
  begin
    ThemeEqualizer.ColR := Color[I].RGB.R;
    ThemeEqualizer.ColG := Color[I].RGB.G;
    ThemeEqualizer.ColB := Color[I].RGB.B;
  end
  else
  begin
    ThemeEqualizer.ColR := 0;
    ThemeEqualizer.ColG := 0;
    ThemeEqualizer.ColB := 0;
  end;
end;

procedure TTheme.ThemeLoadPosition(var ThemePosition: TThemePosition; const Name: string);
var
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name);
  if Length(SectionList) = 0 then
  begin
    Log.LogWarn('Required theme section ' + Name + '(position) does not exist.', 'TTheme.ThemeLoadPosition');
  end;
  ThemePosition.X := ReadInteger(SectionList, 'X', 0);
  ThemePosition.Y := ReadInteger(SectionList, 'Y', 0);
  ThemePosition.H := ReadInteger(SectionList, 'H', 0);
  ThemePosition.W := ReadInteger(SectionList, 'W', 0);
  ThemePosition.ScaleMode := ParseScaleMode(ReadString(SectionList, 'ScaleMode', ''), lsStretch);
end;

procedure TTheme.ThemeLoadLyricBar(var LyricBar: TThemeLyricBar; const Name: string);
var
  SectionList: TThemeSectionList;
begin
  SectionList := GetSectionList(Name + 'UpperBar');
  LyricBar.UpperX := ReadInteger(SectionList, 'X', 0);
  LyricBar.UpperW := ReadInteger(SectionList, 'W', 0);
  LyricBar.UpperY := ReadInteger(SectionList, 'Y', 0);
  LyricBar.UpperH := ReadInteger(SectionList, 'H', 0);
  LyricBar.IndicatorYOffset := ReadInteger(SectionList, 'IndicatorYOffset', 0);

  SectionList := GetSectionList(Name + 'LowerBar');
  LyricBar.LowerX := ReadInteger(SectionList, 'X', 0);
  LyricBar.LowerW := ReadInteger(SectionList, 'W', 0);
  LyricBar.LowerY := ReadInteger(SectionList, 'Y', 0);
  LyricBar.LowerH := ReadInteger(SectionList, 'H', 0);
end;

procedure TTheme.ThemeLoadSingPlayerStatics(var ThemeSingPlayer: TThemeSingPlayer; const Name: string);
begin
  ThemeSingPlayer.NameEnabled := false;
  if SectionExists('Sing' + Name + 'Text', ThemeSingPlayer.NameEnabled) and ThemeSingPlayer.NameEnabled then
    ThemeLoadText(ThemeSingPlayer.Name, 'Sing' + Name + 'Text');
  ThemeLoadText(ThemeSingPlayer.Score, 'Sing' + Name + 'TextScore');
  ThemeLoadPosition(ThemeSingPlayer.ScoreBackground, 'Sing' + Name + 'Static2');
  ThemeLoadStatic(ThemeSingPlayer.AvatarFrame, 'Sing' + Name + 'Static');
  ThemeLoadStaticAlphaRectangle(ThemeSingPlayer.Avatar, 'Sing' + Name + 'Avatar');
  ThemeLoadPosition(ThemeSingPlayer.SingBar, 'Sing' + Name + 'SingBar');
  ThemeLoadPosition(ThemeSingPlayer.Oscilloscope, 'Sing' + Name + 'Oscilloscope');
end;

procedure TTheme.LoadColors;
var
  SL, Names: TStringList;
  I, J: integer;
  Sections: TThemeSectionList;
  C:      integer;
  S:      string;
begin
  SL := TStringList.Create;
  Sections := GetSectionList('Colors');
  Names := TStringList.Create;
  try
    for I := Low(Sections) to High(Sections) do
    begin
      Names.Clear;
      Sections[I].IniFile.ReadSection(Sections[I].Name, Names);
      for J := 0 to Names.Count - 1 do
        if not SameText(Names[J], 'Inherits') and (SL.IndexOf(Names[J]) < 0) then
          SL.Add(Names[J]);
    end;
  finally
    Names.Free;
  end;

  // normal colors
  SetLength(Color, SL.Count);
  for C := 0 to SL.Count-1 do
  begin
    Color[C].Name := SL.Strings[C];

    S := ReadString(Sections, SL.Strings[C], '');

    Color[C].RGB.R := StrToInt(Copy(S, 1, Pos(' ' , S)-1))/255;
    Delete(S, 1, Pos(' ', S));

    Color[C].RGB.G := StrToInt(Copy(S, 1, Pos(' ' , S)-1))/255;
    Delete(S, 1, Pos(' ', S));

    Color[C].RGB.B := StrToInt(S)/255;
  end;

  // skin color
  SetLength(Color, SL.Count + 3);
  C := SL.Count;
  Color[C].Name := 'ColorDark';
  Color[C].RGB := GetSystemColor(Skin.Color);  //Ini.Color);

  C := C+1;
  Color[C].Name := 'ColorLight';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  C := C+1;
  Color[C].Name := 'ColorLightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  LastC := C;

  // players colors
  SetLength(Color, Length(Color)+18);

  LoadPlayersColors;

  SL.Free;

end;

procedure LoadPlayersColors;
var
  C:      integer;
begin

  C := LastC;

  // P1
  C := C+1;
  Color[C].Name := 'P1Dark';
  Color[C].RGB := GetPlayerColor(Ini.PlayerColor[0]);

  C := C+1;
  Color[C].Name := 'P1Light';
  Color[C].RGB := GetPlayerLightColor(Ini.PlayerColor[0]);

  C := C+1;
  Color[C].Name := 'P1Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  // P2
  C := C+1;
  Color[C].Name := 'P2Dark';
  Color[C].RGB := GetPlayerColor(Ini.PlayerColor[1]);

  C := C+1;
  Color[C].Name := 'P2Light';
  Color[C].RGB := GetPlayerLightColor(Ini.PlayerColor[1]);

  C := C+1;
  Color[C].Name := 'P2Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  // P3
  C := C+1;
  Color[C].Name := 'P3Dark';
  Color[C].RGB := GetPlayerColor(Ini.PlayerColor[2]);

  C := C+1;
  Color[C].Name := 'P3Light';
  Color[C].RGB := GetPlayerLightColor(Ini.PlayerColor[2]);

  C := C+1;
  Color[C].Name := 'P3Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  // P4
  C := C+1;
  Color[C].Name := 'P4Dark';
  Color[C].RGB := GetPlayerColor(Ini.PlayerColor[3]);

  C := C+1;
  Color[C].Name := 'P4Light';
  Color[C].RGB := GetPlayerLightColor(Ini.PlayerColor[3]);

  C := C+1;
  Color[C].Name := 'P4Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  // P5
  C := C+1;
  Color[C].Name := 'P5Dark';
  Color[C].RGB := GetPlayerColor(Ini.PlayerColor[4]);

  C := C+1;
  Color[C].Name := 'P5Light';
  Color[C].RGB := GetPlayerLightColor(Ini.PlayerColor[4]);

  C := C+1;
  Color[C].Name := 'P5Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  // P6
  C := C+1;
  Color[C].Name := 'P6Dark';
  Color[C].RGB := GetPlayerColor(Ini.PlayerColor[5]);

  C := C+1;
  Color[C].Name := 'P6Light';
  Color[C].RGB := GetPlayerLightColor(Ini.PlayerColor[5]);

  C := C+1;
  Color[C].Name := 'P6Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

end;

procedure LoadTeamsColors;
var
  C:      integer;
begin

  C := LastC;

  // P1
  C := C+1;
  Color[C].Name := 'P1Dark';
  Color[C].RGB := GetPlayerColor(Ini.TeamColor[0]);

  C := C+1;
  Color[C].Name := 'P1Light';
  Color[C].RGB := GetPlayerLightColor(Ini.TeamColor[0]);

  C := C+1;
  Color[C].Name := 'P1Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  // P2
  C := C+1;
  Color[C].Name := 'P2Dark';
  Color[C].RGB := GetPlayerColor(Ini.TeamColor[1]);

  C := C+1;
  Color[C].Name := 'P2Light';
  Color[C].RGB := GetPlayerLightColor(Ini.TeamColor[1]);

  C := C+1;
  Color[C].Name := 'P2Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

  // P3
  C := C+1;
  Color[C].Name := 'P3Dark';
  Color[C].RGB := GetPlayerColor(Ini.TeamColor[2]);

  C := C+1;
  Color[C].Name := 'P3Light';
  Color[C].RGB := GetPlayerLightColor(Ini.TeamColor[2]);

  C := C+1;
  Color[C].Name := 'P3Lightest';
  Color[C].RGB := ColorSqrt(Color[C-1].RGB);

end;

function ColorExists(Name: string): integer;
var
  C: integer;
begin
  Result := -1;
  for C := 0 to High(Color) do
    if SameText(Color[C].Name, Name) then
      Result := C;
end;

procedure LoadColor(var R, G, B: real; ColorName: string);
var
  C: integer;
begin
  C := ColorExists(ColorName);
  if C >= 0 then
  begin
    R := Color[C].RGB.R;
    G := Color[C].RGB.G;
    B := Color[C].RGB.B;
  end;
end;

function GetSystemColor(Color: integer): TRGB;
begin
  case Color of
    0:  begin
          // blue
          Result.R := 71/255;
          Result.G := 175/255;
          Result.B := 247/255;
        end;
    1:  begin
          // green
          Result.R := 63/255;
          Result.G := 191/255;
          Result.B := 63/255;
        end;
    2:  begin
          // pink
          Result.R := 255/255;
{          Result.G := 63/255;
          Result.B := 192/255;}
          Result.G := 175/255;
          Result.B := 247/255;
        end;
    3:  begin
          // red
          Result.R := 247/255;
          Result.G := 71/255;
          Result.B := 71/255;
        end;
        //'Violet', 'Orange', 'Yellow', 'Brown', 'Black'
        //New Theme-Color Patch
    4:  begin
          // violet
          Result.R := 212/255;
          Result.G := 71/255;
          Result.B := 247/255;
        end;
    5:  begin
          // orange
          Result.R := 247/255;
          Result.G := 144/255;
          Result.B := 71/255;
        end;
    6:  begin
          // yellow
          Result.R := 230/255;
          Result.G := 230/255;
          Result.B := 95/255;
        end;
    7:  begin
          // brown
          Result.R := 192/255;
          Result.G := 127/255;
          Result.B := 31/255;
        end;
    8:  begin
          // black
          Result.R := 0;
          Result.G := 0;
          Result.B := 0;
        end;
    9:  begin
          // teal
          Result.R := 24/255;
          Result.G := 84/255;
          Result.B := 77/255;
        end;
    else
        begin
          // blue
          Result.R := 71/255;
          Result.G := 175/255;
          Result.B := 247/255;
        end;
    //New Theme-Color Patch End

    end;
end;

function BlendColors(const LeftColor, RightColor: TRGB): TRGB;
begin
  Result.R := (LeftColor.R + RightColor.R) / 2;
  Result.G := (LeftColor.G + RightColor.G) / 2;
  Result.B := (LeftColor.B + RightColor.B) / 2;
end;

function GetBasePlayerColor(Color: integer): TRGB;
begin
  case (Color) of
    1://blue
    begin
      Result.R := 5/255;
      Result.G := 153/255;
      Result.B := 204/255;
    end;
    2: //red
    begin
      Result.R := 230/255;
      Result.G := 0;
      Result.B := 0;
    end;
    3: //green
    begin
      Result.R := 0;
      Result.G := 190/255;
      Result.B := 0;
    end;
    4: //yellow
    begin
      Result.R := 255/255;
      Result.G := 255/255;
      Result.B := 0;
    end;
    5: //orange
    begin
      Result.R := 255/255;
      Result.G := 127/255;
      Result.B := 0;
    end;
    6: //pink
    begin
      Result.R := 255/255;
      Result.G := 110/255;
      Result.B := 180/255;
    end;
    7: //purple
    begin
      Result.R := 175/255;
      Result.G := 0;
      Result.B := 210/255;
    end;
    8: //gold
    begin
      Result.R := 218/255;
      Result.G := 165/255;
      Result.B := 32/255;
    end;
    9: //gray
    begin
      Result.R := 150/255;
      Result.G := 150/255;
      Result.B := 150/255;
    end;
    10: //dark blue
    begin
      Result.R := 0;
      Result.G := 0;
      Result.B := 220/255;
    end;
    11: //sky
    begin
      Result.R := 0;
      Result.G := 110/255;
      Result.B := 210/255;
    end;
    12: //cyan
    begin
      Result.R := 0/255;
      Result.G := 215/255;
      Result.B := 215/255;
    end;
    13: //flame
    begin
      Result.R := 210/255;
      Result.G := 70/255;
      Result.B := 0/255;
    end;
    14: //orchid
    begin
      Result.R := 210/255;
      Result.G := 0;
      Result.B := 210/255;
    end;
    15: //harlequin
    begin
      Result.R := 110/255;
      Result.G := 210/255;
      Result.B := 0;
    end;
    16: //lime
    begin
      Result.R := 160/255;
      Result.G := 210/255;
      Result.B := 0;
    end;
    else
    begin
      Result.R := 5/255;
      Result.G := 153/255;
      Result.B := 204/255;
    end;
  end;
end;

function GetPlayerColor(Color: integer): TRGB;
var
  LeftColor: integer;
  RightColor: integer;
begin
  if TryGetMixedPlayerColorPair(Color, LeftColor, RightColor) then
    Result := BlendColors(GetBasePlayerColor(LeftColor), GetBasePlayerColor(RightColor))
  else
    Result := GetBasePlayerColor(Color);
end;

function GetBasePlayerLightColor(Color: integer): TRGB;
begin
  case (Color) of
    1://blue
    begin
      Result.R := 145/255;
      Result.G := 215/255;
      Result.B := 240/255;
    end;
    2: //red
    begin
      Result.R := 245/255;
      Result.G := 162/255;
      Result.B := 162/255;
    end;
    3: //green
    begin
      Result.R := 152/255;
      Result.G := 250/255;
      Result.B := 153/255;
    end;
    4: //yellow
    begin
      Result.R := 255/255;
      Result.G := 246/255;
      Result.B := 143/255;
    end;
    5: //orange
    begin
      Result.R := 255/255;
      Result.G := 204/255;
      Result.B := 156/255;
    end;
    6: //pink
    begin
      Result.R := 255/255;
      Result.G := 192/255;
      Result.B := 205/255;
    end;
    7: //violet
    begin
      Result.R := 240/255;
      Result.G := 170/255;
      Result.B := 255/255;
    end;
    8: //gold
    begin
      Result.R := 255/255;
      Result.G := 214/255;
      Result.B := 118/255;
    end;
    9: //gray
    begin
      Result.R := 220/255;
      Result.G := 220/255;
      Result.B := 220/255;
    end;
    10: //dark blue
    begin
      Result.R := 90/255;
      Result.G := 90/255;
      Result.B := 255/255;
    end;
    11: //sky
    begin
      Result.R := 80/255;
      Result.G := 160/255;
      Result.B := 235/255;
    end;
    12: //cyan
    begin
      Result.R := 150/255;
      Result.G := 230/255;
      Result.B := 230/255;
    end;
    13: //flame
    begin
      Result.R := 230/255;
      Result.G := 130/255;
      Result.B := 80/255;
    end;
    14: //orchid
    begin
      Result.R := 230/255;
      Result.G := 100/255;
      Result.B := 230/255;
    end;
    15: //harlequin
    begin
      Result.R := 160/255;
      Result.G := 230/255;
      Result.B := 90/255;
    end;
    16: //lime
    begin
      Result.R := 190/255;
      Result.G := 230/255;
      Result.B := 100/255;
    end;
    else
    begin
      Result.R := 145/255;
      Result.G := 215/255;
      Result.B := 240/255;
    end;
  end;
end;

function GetPlayerLightColor(Color: integer): TRGB;
var
  LeftColor: integer;
  RightColor: integer;
begin
  if TryGetMixedPlayerColorPair(Color, LeftColor, RightColor) then
    Result := BlendColors(GetBasePlayerLightColor(LeftColor), GetBasePlayerLightColor(RightColor))
  else
    Result := GetBasePlayerLightColor(Color);
end;

function ColorSqrt(RGB: TRGB): TRGB;
begin
  Result.R := sqrt(RGB.R);
  Result.G := sqrt(RGB.G);
  Result.B := sqrt(RGB.B);
end;


function GetLyricColor(Color: integer): TRGB;
begin
  case Color of
    0:  begin
          // blue
          Result.R := 0;
          Result.G := 150/255;
          Result.B := 255/255;
        end;
    1:  begin
          // green
          Result.R := 63/255;
          Result.G := 191/255;
          Result.B := 63/255;
        end;
    2:  begin
          // pink
          Result.R := 255/255;
          Result.G := 63/255;
          Result.B := 192/255;{
          Result.G := 175/255;
          Result.B := 247/255; }
        end;
    3:  begin
          // red
          Result.R := 220/255;
          Result.G := 0;
          Result.B := 0;
        end;
        //'Violet', 'Orange', 'Yellow', 'Brown', 'Black'
        //New Theme-Color Patch
    4:  begin
          // violet
          Result.R := 180/255;
          Result.G := 63/255;
          Result.B := 230/255;
        end;
    5:  begin
          // orange
          Result.R := 255/255;
          Result.G := 144/255;
          Result.B := 0;
        end;
    6:  begin
          // yellow
          Result.R := 255/255;
          Result.G := 255/255;
          Result.B := 0;
        end;
    7:  begin
          // brown
          Result.R := 192/255;
          Result.G := 127/255;
          Result.B := 31/255;
        end;
    8:  begin
          // black
          Result.R := 0;
          Result.G := 0;
          Result.B := 0;
        end;
        //New Theme-Color Patch End
        // daniel20 colors
    9:  //Turquoise
        begin
          Result.R := 0/255;
          Result.G := 255/255;
          Result.B := 230/255;
        end;
    10: //Salmon
        begin
          Result.R := 255/255;
          Result.G := 127/255;
          Result.B := 102/255;
        end;
    11: //GreenYellow
        begin
          Result.R := 153/255;
          Result.G := 255/255;
          Result.B := 102/255;
        end;
    12: //Lavender
        begin
          Result.R := 204/255;
          Result.G := 204/255;
          Result.B := 255/255;
        end;
    13: //Beige
        begin
          Result.R := 255/255;
          Result.G := 230/255;
          Result.B := 204/255;
        end;
    14: //Teal
        begin
          Result.R := 51/255;
          Result.G := 153/255;
          Result.B := 153/255;
        end;
    15: //Orchid
        begin
          Result.R := 153/255;
          Result.G := 0;
          Result.B := 204/255;
        end;
    16: //SteelBlue
        begin
          Result.R := 51/255;
          Result.G := 102/255;
          Result.B := 153/255;
        end;
    17: //Plum
        begin
          Result.R := 255/255;
          Result.G := 153/255;
          Result.B := 255/255;
        end;
    18: //Chocolate
        begin
          Result.R := 138/255;
          Result.G := 92/255;
          Result.B := 46/255;
        end;
    19: //Gold
        begin
          Result.R := 255/255;
          Result.G := 204/255;
          Result.B := 51/255;
        end;
    else begin
          // blue
          Result.R := 0;
          Result.G := 150/255;
          Result.B := 255/255;
        end;
    end;
end;

function GetLyricGrayColor(Color: integer): TRGB;
begin
  case Color of
    0:  begin
          // black
          Result.R := 0;
          Result.G := 0;
          Result.B := 0;
        end;
    1:  begin
          // gray +3
          Result.R := 32/255;
          Result.G := 32/255;
          Result.B := 32/255;
        end;
    2:  begin
          // gray +2
          Result.R := 64/255;
          Result.G := 64/255;
          Result.B := 64/255;
        end;
    3:  begin
          // gray +1
          Result.R := 96/255;
          Result.G := 96/255;
          Result.B := 96/255;
        end;
    4:  begin
          // gray
          Result.R := 128/255;
          Result.G := 128/255;
          Result.B := 128/255;
        end;
    5:  begin
          // gray -1
          Result.R := 160/255;
          Result.G := 160/255;
          Result.B := 160/255;
        end;
    6:  begin
          // gray -2
          Result.R := 192/255;
          Result.G := 192/255;
          Result.B := 192/255;
        end;
    7:  begin
          // gray -3
          Result.R := 214/255;
          Result.G := 214/255;
          Result.B := 214/255;
        end;
    8:  begin
          // white
          Result.R := 1;
          Result.G := 1;
          Result.B := 1;
        end;
    else
        begin
          // black
          Result.R := 0;
          Result.G := 0;
          Result.B := 0;
        end;

    end;
end;

function GetLyricOutlineColor(Color: integer): TRGB;
begin
  case Color of
    0:  begin
          // black
          Result.R := 0;
          Result.G := 0;
          Result.B := 0;
        end;
    1:  begin
          // white
          Result.R := 1;
          Result.G := 1;
          Result.B := 1;
        end;
  end;
end;

function GetLyricBarColor(Color: integer): TRGB;
begin
  Result := GetPlayerColor(Color);
end;

procedure TTheme.ThemePartyLoad;
var
  SectionList: TThemeSectionList;
  I: integer;
  Section: string;
  RoundPointsFile: TMemIniFile;
begin
  OpenFile(Ini.Theme);

  //Party Screens:
  //Party NewRound
  ThemeLoadBasic(PartyNewRound, 'PartyNewRound');

  ThemeLoadText (PartyNewRound.TextRound1, 'PartyNewRoundTextRound1');
  ThemeLoadText (PartyNewRound.TextRound2, 'PartyNewRoundTextRound2');
  ThemeLoadText (PartyNewRound.TextRound3, 'PartyNewRoundTextRound3');
  ThemeLoadText (PartyNewRound.TextRound4, 'PartyNewRoundTextRound4');
  ThemeLoadText (PartyNewRound.TextRound5, 'PartyNewRoundTextRound5');
  ThemeLoadText (PartyNewRound.TextRound6, 'PartyNewRoundTextRound6');
  ThemeLoadText (PartyNewRound.TextRound7, 'PartyNewRoundTextRound7');
  ThemeLoadText (PartyNewRound.TextWinner1, 'PartyNewRoundTextWinner1');
  ThemeLoadText (PartyNewRound.TextWinner2, 'PartyNewRoundTextWinner2');
  ThemeLoadText (PartyNewRound.TextWinner3, 'PartyNewRoundTextWinner3');
  ThemeLoadText (PartyNewRound.TextWinner4, 'PartyNewRoundTextWinner4');
  ThemeLoadText (PartyNewRound.TextWinner5, 'PartyNewRoundTextWinner5');
  ThemeLoadText (PartyNewRound.TextWinner6, 'PartyNewRoundTextWinner6');
  ThemeLoadText (PartyNewRound.TextWinner7, 'PartyNewRoundTextWinner7');
  ThemeLoadText (PartyNewRound.TextNextRound, 'PartyNewRoundTextNextRound');
  ThemeLoadText (PartyNewRound.TextNextRoundNo, 'PartyNewRoundTextNextRoundNo');
  ThemeLoadText (PartyNewRound.TextNextPlayer1, 'PartyNewRoundTextNextPlayer1');
  ThemeLoadText (PartyNewRound.TextNextPlayer2, 'PartyNewRoundTextNextPlayer2');
  ThemeLoadText (PartyNewRound.TextNextPlayer3, 'PartyNewRoundTextNextPlayer3');

  ThemeLoadStatic (PartyNewRound.StaticRound1, 'PartyNewRoundStaticRound1');
  ThemeLoadStatic (PartyNewRound.StaticRound2, 'PartyNewRoundStaticRound2');
  ThemeLoadStatic (PartyNewRound.StaticRound3, 'PartyNewRoundStaticRound3');
  ThemeLoadStatic (PartyNewRound.StaticRound4, 'PartyNewRoundStaticRound4');
  ThemeLoadStatic (PartyNewRound.StaticRound5, 'PartyNewRoundStaticRound5');
  ThemeLoadStatic (PartyNewRound.StaticRound6, 'PartyNewRoundStaticRound6');
  ThemeLoadStatic (PartyNewRound.StaticRound7, 'PartyNewRoundStaticRound7');

  ThemeLoadText (PartyNewRound.TextScoreTeam1, 'PartyNewRoundTextScoreTeam1');
  ThemeLoadText (PartyNewRound.TextScoreTeam2, 'PartyNewRoundTextScoreTeam2');
  ThemeLoadText (PartyNewRound.TextScoreTeam3, 'PartyNewRoundTextScoreTeam3');
  ThemeLoadText (PartyNewRound.TextNameTeam1, 'PartyNewRoundTextNameTeam1');
  ThemeLoadText (PartyNewRound.TextNameTeam2, 'PartyNewRoundTextNameTeam2');
  ThemeLoadText (PartyNewRound.TextNameTeam3, 'PartyNewRoundTextNameTeam3');

  ThemeLoadText (PartyNewRound.TextTeam1Players, 'PartyNewRoundTextTeam1Players');
  ThemeLoadText (PartyNewRound.TextTeam2Players, 'PartyNewRoundTextTeam2Players');
  ThemeLoadText (PartyNewRound.TextTeam3Players, 'PartyNewRoundTextTeam3Players');

  ThemeLoadStatic (PartyNewRound.StaticTeam1, 'PartyNewRoundStaticTeam1');
  ThemeLoadStatic (PartyNewRound.StaticTeam2, 'PartyNewRoundStaticTeam2');
  ThemeLoadStatic (PartyNewRound.StaticTeam3, 'PartyNewRoundStaticTeam3');
  ThemeLoadStatic (PartyNewRound.StaticNextPlayer1, 'PartyNewRoundStaticNextPlayer1');
  ThemeLoadStatic (PartyNewRound.StaticNextPlayer2, 'PartyNewRoundStaticNextPlayer2');
  ThemeLoadStatic (PartyNewRound.StaticNextPlayer3, 'PartyNewRoundStaticNextPlayer3');

  //Party Score
  ThemeLoadBasic(PartyScore, 'PartyScore');
  for I := 0 to High(PartyScore.RoundPoints) do
  begin
    PartyScore.RoundPointsEnabled[I] := false;
    Section := 'PartyScoreRoundPointsTeam' + IntToStr(I + 1);
    RoundPointsFile := ResolveThemeFile(Section);
    if RoundPointsFile = nil then Continue;
    // Inherited label positions belong to the layout that defines the score row.
    if (RoundPointsFile <> ThemeIni) and
       (RoundPointsFile <> ResolveThemeFile('PartyScoreTextScoreTeam' + IntToStr(I + 1))) then Continue;
    PartyScore.RoundPointsEnabled[I] := RoundPointsFile.ReadBool(Section, 'Enabled', true);
    if PartyScore.RoundPointsEnabled[I] then
      ThemeLoadText(PartyScore.RoundPoints[I], Section);
  end;

  ThemeLoadText (PartyScore.TextScoreTeam1, 'PartyScoreTextScoreTeam1');
  ThemeLoadText (PartyScore.TextScoreTeam2, 'PartyScoreTextScoreTeam2');
  ThemeLoadText (PartyScore.TextScoreTeam3, 'PartyScoreTextScoreTeam3');
  ThemeLoadText (PartyScore.TextNameTeam1, 'PartyScoreTextNameTeam1');
  ThemeLoadText (PartyScore.TextNameTeam2, 'PartyScoreTextNameTeam2');
  ThemeLoadText (PartyScore.TextNameTeam3, 'PartyScoreTextNameTeam3');

  ThemeLoadStatic (PartyScore.StaticTeam1, 'PartyScoreStaticTeam1');
  ThemeLoadStatic (PartyScore.StaticTeam1BG, 'PartyScoreStaticTeam1BG');
  ThemeLoadStatic (PartyScore.StaticTeam1Deco, 'PartyScoreStaticTeam1Deco');
  ThemeLoadStatic (PartyScore.StaticTeam2, 'PartyScoreStaticTeam2');
  ThemeLoadStatic (PartyScore.StaticTeam2BG, 'PartyScoreStaticTeam2BG');
  ThemeLoadStatic (PartyScore.StaticTeam2Deco, 'PartyScoreStaticTeam2Deco');
  ThemeLoadStatic (PartyScore.StaticTeam3, 'PartyScoreStaticTeam3');
  ThemeLoadStatic (PartyScore.StaticTeam3BG, 'PartyScoreStaticTeam3BG');
  ThemeLoadStatic (PartyScore.StaticTeam3Deco, 'PartyScoreStaticTeam3Deco');

  //Load Party Score DecoTextures Object
  SectionList := GetSectionList('PartyScoreDecoTextures');
  PartyScore.DecoTextures.ChangeTextures := ReadBool(SectionList, 'ChangeTextures', false);
  PartyScore.DecoTextures.FirstTexture   :=  ReadString(SectionList,  'FirstTexture', '');
  PartyScore.DecoTextures.FirstTyp       :=  ParseTextureType(ReadString(SectionList, 'FirstTyp', ''), TEXTURE_TYPE_COLORIZED);
  PartyScore.DecoTextures.FirstColor     :=  ReadString(SectionList,  'FirstColor', 'Black');

  PartyScore.DecoTextures.SecondTexture  :=  ReadString(SectionList,  'SecondTexture', '');
  PartyScore.DecoTextures.SecondTyp      :=  ParseTextureType(ReadString(SectionList, 'SecondTyp', ''), TEXTURE_TYPE_COLORIZED);
  PartyScore.DecoTextures.SecondColor    :=  ReadString(SectionList,  'SecondColor', 'Black');

  PartyScore.DecoTextures.ThirdTexture   :=  ReadString(SectionList,  'ThirdTexture', '');
  PartyScore.DecoTextures.ThirdTyp       :=  ParseTextureType(ReadString(SectionList, 'ThirdTyp', ''), TEXTURE_TYPE_COLORIZED);
  PartyScore.DecoTextures.ThirdColor     :=  ReadString(SectionList,  'ThirdColor', 'Black');

  ThemeLoadText (PartyScore.TextWinner, 'PartyScoreTextWinner');

  //Party Win
  ThemeLoadBasic(PartyWin, 'PartyWin');

  ThemeLoadText (PartyWin.TextScoreTeam1,    'PartyWinTextScoreTeam1');
  ThemeLoadText (PartyWin.TextScoreTeam2,    'PartyWinTextScoreTeam2');
  ThemeLoadText (PartyWin.TextScoreTeam3,    'PartyWinTextScoreTeam3');
  ThemeLoadText (PartyWin.TextNameTeam1,     'PartyWinTextNameTeam1');
  ThemeLoadText (PartyWin.TextNameTeam2,     'PartyWinTextNameTeam2');
  ThemeLoadText (PartyWin.TextNameTeam3,     'PartyWinTextNameTeam3');

  ThemeLoadStatic (PartyWin.StaticTeam1,     'PartyWinStaticTeam1');
  ThemeLoadStatic (PartyWin.StaticTeam1BG,   'PartyWinStaticTeam1BG');
  ThemeLoadStatic (PartyWin.StaticTeam1Deco, 'PartyWinStaticTeam1Deco');
  ThemeLoadStatic (PartyWin.StaticTeam2,     'PartyWinStaticTeam2');
  ThemeLoadStatic (PartyWin.StaticTeam2BG,   'PartyWinStaticTeam2BG');
  ThemeLoadStatic (PartyWin.StaticTeam2Deco, 'PartyWinStaticTeam2Deco');
  ThemeLoadStatic (PartyWin.StaticTeam3,     'PartyWinStaticTeam3');
  ThemeLoadStatic (PartyWin.StaticTeam3BG,   'PartyWinStaticTeam3BG');
  ThemeLoadStatic (PartyWin.StaticTeam3Deco, 'PartyWinStaticTeam3Deco');

  ThemeLoadText (PartyWin.TextWinner,        'PartyWinTextWinner');

  CloseFile;
end;

procedure TTheme.ThemeScoreLoadData(PlayerCount: integer);
var
  I: integer;
  ScreenCount: integer;
  LayoutPlayerCount: integer;
  LayoutPlayerIndex: integer;
  SectionList: TThemeSectionList;
  BaseTemplate: TScoreSlotThemeTemplate;
  BaseBounds: TPlayerSlotRect;
  LayoutBounds: TPlayerSlotRect;
begin
  // Score
  Score.Free;
  Score := TThemeScore.Create;
  ThemeLoadBasic(Score, 'Score');

  ThemeLoadText(Score.TextArtist, 'ScoreTextArtist');
  ThemeLoadText(Score.TextTitle, 'ScoreTextTitle');
  ThemeLoadText(Score.TextArtistTitle, 'ScoreTextArtistTitle');
  SectionList := GetSectionList('ScorePlayerSlotArea');
  if Length(SectionList) = 0 then
    SectionList := GetSectionList('ScorePlayerLayout');
  Score.PlayerLayoutArea.X := ReadInteger(SectionList, 'AreaX', ReadInteger(SectionList, 'X', 20));
  Score.PlayerLayoutArea.Y := ReadInteger(SectionList, 'AreaY', ReadInteger(SectionList, 'Y', 110));
  Score.PlayerLayoutArea.W := ReadInteger(SectionList, 'AreaW', ReadInteger(SectionList, 'W', 760));
  Score.PlayerLayoutArea.H := ReadInteger(SectionList, 'AreaH', ReadInteger(SectionList, 'H', 420));
  Score.PlayerLayoutExtraColsBias := ReadInteger(SectionList, 'ExtraColsBias', 0);
  Score.HorizontalBars := ReadBool(SectionList, 'HorizontalBars', false);

  for I := 1 to UIni.IMaxPlayerCount do
  begin
    SetLength(Score.PlayerStatic[I], 0);
    SetLength(Score.PlayerTexts[I], 0);
    Score.TextName[I] := Default(TThemeText);
    Score.TextScore[I] := Default(TThemeText);
    Score.AvatarStatic[I] := Default(TThemeStatic);
    Score.TextNotes[I] := Default(TThemeText);
    Score.TextNotesScore[I] := Default(TThemeText);
    Score.TextLineBonus[I] := Default(TThemeText);
    Score.TextLineBonusScore[I] := Default(TThemeText);
    Score.TextGoldenNotes[I] := Default(TThemeText);
    Score.TextGoldenNotesScore[I] := Default(TThemeText);
    Score.TextTotal[I] := Default(TThemeText);
    Score.TextTotalScore[I] := Default(TThemeText);
    Score.StaticBoxLightest[I] := Default(TThemeStatic);
    Score.StaticBoxLight[I] := Default(TThemeStatic);
    Score.StaticBoxDark[I] := Default(TThemeStatic);
    Score.StaticRatings[I] := Default(TThemeStatic);
    Score.StaticBackLevel[I] := Default(TThemeStatic);
    Score.StaticBackLevelRound[I] := Default(TThemeStatic);
    Score.StaticLevel[I] := Default(TThemeStatic);
    Score.StaticLevelRound[I] := Default(TThemeStatic);
  end;

  BaseTemplate := Default(TScoreSlotThemeTemplate);
  ThemeLoadStatics(BaseTemplate.PlayerStatic,      'ScorePlayerTemplateStatic');
  ThemeLoadTexts(BaseTemplate.PlayerTexts,         'ScorePlayerTemplateText');
  ThemeLoadStatic(BaseTemplate.AvatarStatic,       'ScorePlayerTemplateAvatar');
  ThemeLoadText(BaseTemplate.TextName,             'ScorePlayerTemplateTextName');
  ThemeLoadText(BaseTemplate.TextScore,            'ScorePlayerTemplateTextScore');
  ThemeLoadText(BaseTemplate.TextNotes,            'ScorePlayerTemplateTextNotes');
  ThemeLoadText(BaseTemplate.TextNotesScore,       'ScorePlayerTemplateTextNotesScore');
  ThemeLoadText(BaseTemplate.TextLineBonus,        'ScorePlayerTemplateTextLineBonus');
  ThemeLoadText(BaseTemplate.TextLineBonusScore,   'ScorePlayerTemplateTextLineBonusScore');
  ThemeLoadText(BaseTemplate.TextGoldenNotes,      'ScorePlayerTemplateTextGoldenNotes');
  ThemeLoadText(BaseTemplate.TextGoldenNotesScore, 'ScorePlayerTemplateTextGoldenNotesScore');
  ThemeLoadText(BaseTemplate.TextTotal,            'ScorePlayerTemplateTextTotal');
  ThemeLoadText(BaseTemplate.TextTotalScore,       'ScorePlayerTemplateTextTotalScore');
  ThemeLoadStatic(BaseTemplate.StaticBoxLightest,  'ScorePlayerTemplateStaticBoxLightest');
  ThemeLoadStatic(BaseTemplate.StaticBoxLight,     'ScorePlayerTemplateStaticBoxLight');
  ThemeLoadStatic(BaseTemplate.StaticBoxDark,      'ScorePlayerTemplateStaticBoxDark');
  ThemeLoadStatic(BaseTemplate.StaticBackLevel,    'ScorePlayerTemplateStaticBackLevel');
  ThemeLoadStatic(BaseTemplate.StaticBackLevelRound, 'ScorePlayerTemplateStaticBackLevelRound');
  ThemeLoadStatic(BaseTemplate.StaticLevel,        'ScorePlayerTemplateStaticLevel');
  ThemeLoadStatic(BaseTemplate.StaticLevelRound,   'ScorePlayerTemplateStaticLevelRound');
  ThemeLoadStatic(BaseTemplate.StaticRatings,      'ScorePlayerTemplateStaticRatingPicture');
  for I := 1 to High(Score.ButtonSend) do
    ThemeLoadButton(Score.ButtonSend[I], 'ScoreButtonSend' + IntToStr(I));
  ThemeLoadStatic(Score.StaticNavigate, 'ScoreStaticNavigate');
  ThemeLoadText(Score.TextNavigate, 'ScoreTextNavigate');

  BaseBounds := GetScoreTemplateBounds(BaseTemplate);

  if PlayerCount < 0 then
    PlayerCount := UIni.IPlayersVals[Ini.Players];
  Score.LayoutPlayers := PlayerCount;
  ScreenCount := Max(1, Screens);
  Score.LayoutScreens := ScreenCount;
  LayoutPlayerCount := GetScreenPlayerCount(PlayerCount, ScreenCount, 1);
  LayoutBounds := GetThemePlayerScoreLayoutBounds(BaseBounds, Score.PlayerLayoutArea, LayoutPlayerCount);
  for LayoutPlayerIndex := 0 to LayoutPlayerCount - 1 do
    AssignScoreThemeSlot(Score, BaseTemplate, BaseBounds, LayoutBounds, LayoutPlayerCount, LayoutPlayerIndex, LayoutPlayerIndex + 1);
end;

procedure TTheme.ThemeScoreLoad(PlayerCount: integer);
begin
  OpenFile(Ini.Theme);
  ThemeScoreLoadData(PlayerCount);
  CloseFile;
end;

procedure TTheme.ThemeSongLoad;
var
  I, C: integer;
  prefix, FooterColor, ConfigurationColor: string;
  Enabled: boolean;
  SectionList: TThemeSectionList;
begin
  case (TSongMenuMode(Ini.SongMenu)) of
    smRoulette: prefix := 'Roulette';
    smChessboard: prefix := 'Chessboard';
    else prefix := 'List';
  end;

  // Song
  ThemeLoadBasic(Song, 'Song' + prefix);

  ThemeLoadText(Song.TextArtist, 'Song' + prefix + 'TextArtist');
  ThemeLoadText(Song.TextTitle, 'Song' + prefix + 'TextTitle');
  ThemeLoadText(Song.TextNumber, 'Song' + prefix + 'TextNumber');
  ThemeLoadText(Song.TextYear, 'Song' + prefix + 'TextYear');

  Song.SearchPanel := Default(TThemeStatic);
  with Song.SearchPanel do
  begin
    X := 335; Y := 20; W := 320; H := 26; Z := 0.97;
    ColR := 0.02; ColG := 0.03; ColB := 0.06; Alpha := 0.7;
    ScaleMode := lsStretch;
  end;
  if SectionExists('SongSearchPanel', Enabled) then
    ThemeLoadStatic(Song.SearchPanel, 'SongSearchPanel');
  Song.SearchText := Song.TextYear;
  with Song.SearchText do
  begin
    X := Song.SearchPanel.X + 8; Y := Song.SearchPanel.Y + 4;
    W := Song.SearchPanel.W - 16; H := Song.SearchPanel.H - 4;
    Z := 0.98; Size := 22; Align := 0; Reflection := false;
    ColR := 1; ColG := 1; ColB := 1; ScaleMode := lsStretch;
  end;
  if SectionExists('SongSearchText', Enabled) then
    ThemeLoadText(Song.SearchText, 'SongSearchText');
  SectionList := GetSectionList('SongModernFooter');
  FooterColor := ReadString(SectionList, 'Color', '');
  ConfigurationColor := ReadString(SectionList, 'ConfigurationColor', '');
  SetLength(Song.ModernFooter, 5);
  for I := 0 to High(Song.ModernFooter) do
  begin
    Song.ModernFooter[I] := Song.SearchText;
    with Song.ModernFooter[I] do
    begin
      Y := 547; H := 25; Size := 21; W := 125;
      ColR := 0; ColG := 0; ColB := 0;
      case I of
        0: begin X := 15; W := 215; ColR := 1; ColG := 1; ColB := 1;
          Text := Language.Translate('SONG_KEY_CONFIGURATION'); end;
        1: begin X := 268; Text := Language.Translate('SONG_KEY_TYPE_SEARCH'); end;
        2: begin X := 400; Text := Language.Translate('SONG_KEY_FILTERS'); end;
        3: begin X := 532; Text := Language.Translate('SONG_KEY_MENU'); end;
        4: begin X := 664; Text := Language.Translate('SONG_KEY_PLAYLIST'); end;
      end;
      if I = 0 then
        LoadColor(ColR, ColG, ColB, ConfigurationColor)
      else
        LoadColor(ColR, ColG, ColB, FooterColor);
    end;
  end;
  if SectionExists('SongModernFooterText1', Enabled) then
    ThemeLoadTexts(Song.ModernFooter, 'SongModernFooterText');

  Song.TextConfiguration := Song.TextYear;
  with Song.TextConfiguration do
  begin
    X := 50; Y := 548; W := 195; H := 24; Size := 20; Align := 0;
    Z := 0.95; ColR := 1; ColG := 1; ColB := 1;
    Text := Language.Translate('SING_CONFIGURATION');
    Reflection := true; ReflectionSpacing := 13;
  end;
  if SectionExists('Song' + prefix + 'TextConfiguration', Enabled) then
    ThemeLoadText(Song.TextConfiguration, 'Song' + prefix + 'TextConfiguration');
  Song.StaticContinuousStatus := Song.VideoIcon;
  with Song.StaticContinuousStatus do
  begin
    X := 210; Y := 545; W := 32; H := 30; Z := 0.96;
    Tex := 'icon_song_continuous'; Typ := TEXTURE_TYPE_TRANSPARENT;
    TexX1 := 0; TexY1 := 0; TexX2 := 1; TexY2 := 1;
    ColR := 1; ColG := 1; ColB := 1; Alpha := 1;
    Reflection := true; ReflectionSpacing := 2;
  end;
  if SectionExists('Song' + prefix + 'StaticContinuousStatus', Enabled) then
    ThemeLoadStatic(Song.StaticContinuousStatus, 'Song' + prefix + 'StaticContinuousStatus');
  Song.StaticContinuousKey := Song.VideoIcon;
  with Song.StaticContinuousKey do
  begin
    X := 15; Y := 545; W := 32; H := 30; Z := 0.95;
    Tex := 'ButtonC'; Typ := TEXTURE_TYPE_TRANSPARENT;
    ScaleMode := lsUniform;
    TexX1 := 0; TexY1 := 0; TexX2 := 1; TexY2 := 1;
    ColR := 1; ColG := 1; ColB := 1; Alpha := 1;
    Reflection := true; ReflectionSpacing := 2;
  end;
  if SectionExists('Song' + prefix + 'StaticContinuousKey', Enabled) then
    ThemeLoadStatic(Song.StaticContinuousKey, 'Song' + prefix + 'StaticContinuousKey');


  // medley playlist
  SectionList := GetSectionList('Song' + prefix + 'TextMedleyMax');
  Song.TextMedleyMax := ReadInteger(SectionList, 'N', 4);

  SetLength(Song.TextArtistMedley, Song.TextMedleyMax);
  SetLength(Song.TextTitleMedley, Song.TextMedleyMax);
  SetLength(Song.TextNumberMedley, Song.TextMedleyMax);
  SetLength(Song.StaticMedley, Song.TextMedleyMax);

  for I := 0 to Song.TextMedleyMax - 1 do
  begin
    ThemeLoadText(Song.TextArtistMedley[I], 'Song' + prefix + 'TextMedleyArtist' + IntToStr(I + 1));
    ThemeLoadText(Song.TextTitleMedley[I], 'Song' + prefix + 'TextMedleyTitle' + IntToStr(I + 1));
    ThemeLoadText(Song.TextNumberMedley[I], 'Song' + prefix + 'TextMedleyNumber' + IntToStr(I + 1));
    ThemeLoadStatic(Song.StaticMedley[I], 'Song' + prefix + 'StaticMedley' + IntToStr(I + 1));
  end;

  //Video Icon Mod
  ThemeLoadStatic(Song.VideoIcon, 'Song' + prefix + 'VideoIcon');

  //Duet Icon
  ThemeLoadStatic(Song.DuetIcon, 'Song' + prefix + 'DuetIcon');

  //Show Cat in TopLeft Mod
  ThemeLoadStatic(Song.StaticCat, 'Song' + prefix + 'StaticCat');
  ThemeLoadText(Song.TextCat, 'Song' + prefix + 'TextCat');


  //Load Cover Pos and Size from Theme Mod
  SectionList := GetSectionList('Song' + prefix + 'Cover');
  Song.Cover.X := ReadInteger(SectionList, 'X', 300);
  Song.Cover.Y := ReadInteger(SectionList, 'Y', 190);
  Song.Cover.W := ReadInteger(SectionList, 'W', 300);
  Song.Cover.H := ReadInteger(SectionList, 'H', 200);
  Song.Cover.SelectX := ReadInteger(SectionList, 'SelectX', Song.Cover.X);
  Song.Cover.SelectY := ReadInteger(SectionList, 'SelectY', Song.Cover.Y);
  Song.Cover.SelectW := ReadInteger(SectionList, 'SelectW', Song.Cover.W);
  Song.Cover.SelectH := ReadInteger(SectionList, 'SelectH', Song.Cover.H);
  Song.Cover.SelectReflection := ReadBool(SectionList, 'SelectReflection', false);
  Song.Cover.SelectReflectionSpacing := ReadInteger(SectionList, 'SelectReflectionSpacing', 0);

  Song.HasListRowCover := (TSongMenuMode(Ini.SongMenu) = smList) and
    (ResolveThemeFile('SongListRowCover') <> nil);
  if Song.HasListRowCover then
    ThemeLoadStatic(Song.ListRowCover, 'SongListRowCover');
  Song.HasListSelectedText[0] := (TSongMenuMode(Ini.SongMenu) = smList) and
    (ResolveThemeFile('SongListSelectedTitle') <> nil);
  Song.HasListSelectedText[1] := (TSongMenuMode(Ini.SongMenu) = smList) and
    (ResolveThemeFile('SongListSelectedArtist') <> nil);
  Song.HasListSelectedText[2] := (TSongMenuMode(Ini.SongMenu) = smList) and
    (ResolveThemeFile('SongListSelectedYear') <> nil);
  if Song.HasListSelectedText[0] then ThemeLoadText(Song.ListSelectedText[0], 'SongListSelectedTitle');
  if Song.HasListSelectedText[1] then ThemeLoadText(Song.ListSelectedText[1], 'SongListSelectedArtist');
  if Song.HasListSelectedText[2] then ThemeLoadText(Song.ListSelectedText[2], 'SongListSelectedYear');

  // Song menu modes: 0 - roulette, 1 - chessboard, 2 - list

  if (TSongMenuMode(Ini.SongMenu) = smChessboard) then
  begin
    Song.Cover.Rows := ReadInteger(SectionList, 'Rows', 4);
    Song.Cover.Cols := ReadInteger(SectionList, 'Cols', 4);
    Song.Cover.Padding := ReadInteger(SectionList, 'Padding', 0);
    Song.Cover.ZoomThumbW := ReadInteger(SectionList, 'ZoomThumbW', 120);
    Song.Cover.ZoomThumbH := ReadInteger(SectionList, 'ZoomThumbH', 120);
    Song.Cover.ZoomThumbStyle := ReadInteger(SectionList, 'ZoomThumbStyle', 0);
    Song.Cover.Tex := ReadString(SectionList,  'Text', '');
  end;


  if (TSongMenuMode(Ini.SongMenu) = smList) then
  begin
    Song.Cover.Padding := ReadInteger(SectionList, 'Padding', 4);

    SectionList := GetSectionList('Song' + prefix + 'SelectSong');
    Song.ListCover.Rows := ReadInteger(SectionList, 'Rows', 5);
    Song.ListCover.X := ReadInteger(SectionList, 'X', 300);
    Song.ListCover.Y := ReadInteger(SectionList, 'Y', 120);
    Song.ListCover.W := ReadInteger(SectionList, 'W', 325);
    Song.ListCover.H := ReadInteger(SectionList, 'H', 200);
    Song.ListCover.Z := ReadInteger(SectionList, 'Z', 1);
    Song.ListCover.Reflection := ReadBool(SectionList, 'Reflection', false);
    Song.ListCover.ReflectionSpacing := ReadInteger(SectionList, 'ReflectionSpacing', 0);
    Song.ListCover.Padding := ReadInteger(SectionList, 'Padding', 4);

    Song.ListCover.Typ   := ParseTextureType(ReadString(SectionList, 'Type', ''), TEXTURE_TYPE_PLAIN);
    Song.ListCover.Tex := ReadString(SectionList, 'Tex', '');
    Song.ListCover.DTex := ReadString(SectionList, 'DTex', '');

    Song.ListCover.Color := ReadString(SectionList, 'Color', '');

    C := ColorExists(Song.ListCover.Color);
    if C >= 0 then
    begin
      Song.ListCover.ColR := Color[C].RGB.R;
      Song.ListCover.ColG := Color[C].RGB.G;
      Song.ListCover.ColB := Color[C].RGB.B;
    end;

    Song.ListCover.DColor := ReadString(SectionList, 'DColor', '');

    C := ColorExists(Song.ListCover.DColor);
    if C >= 0 then
    begin
      Song.ListCover.DColR := Color[C].RGB.R;
      Song.ListCover.DColG := Color[C].RGB.G;
      Song.ListCover.DColB := Color[C].RGB.B;
    end;

  end;

  //  Song.Cover.Style := ThemeIni.ReadInteger('SongCover', 'Style', 4);
  SectionList := GetSectionList('Song' + prefix + 'Cover');
  Song.Cover.Reflections := ReadBool(SectionList, 'Reflections', false);
  Song.Cover.CornerRadius := EnsureRange(ReadFloat(SectionList, 'CornerRadius', 0), 0.0, 0.5);
  Song.Cover.ScaleMode := ParseScaleMode(ReadString(SectionList, 'ScaleMode', ''), lsCrop);
  //Load Cover Pos and Size from Theme Mod End

  ThemeLoadEqualizer(Song.Equalizer, 'Song' + prefix + 'Equalizer');

  //Screen Song Scores
  ThemeLoadText(Song.TextScore, 'Song' + prefix + 'TextScore');
  ThemeLoadText(Song.TextMaxScore, 'Song' + prefix + 'TextMaxScore');
  ThemeLoadText(Song.TextMediaScore, 'Song' + prefix + 'TextMediaScore');
  ThemeLoadText(Song.TextMaxScore2, 'Song' + prefix + 'TextMaxScore2');
  ThemeLoadText(Song.TextMediaScore2, 'Song' + prefix + 'TextMediaScore2');
  ThemeLoadText(Song.TextScoreUser, 'Song' + prefix + 'TextScoreUser');
  ThemeLoadText(Song.TextMaxScoreLocal, 'Song' + prefix + 'TextMaxScoreLocal');
  ThemeLoadText(Song.TextMediaScoreLocal, 'Song' + prefix + 'TextMediaScoreLocal');
  ThemeLoadText(Song.TextScoreUserLocal, 'Song' + prefix + 'TextScoreUserLocal');

  //Party and Non Party specific Statics and Texts
  ThemeLoadStatics (Song.StaticParty, 'Song' + prefix + 'StaticParty');
  ThemeLoadTexts (Song.TextParty, 'Song' + prefix + 'TextParty');

  ThemeLoadStatics (Song.StaticNonParty, 'Song' + prefix + 'StaticNonParty');
  ThemeLoadTexts (Song.TextNonParty, 'Song' + prefix + 'TextNonParty');

  // Duet Singers
  ThemeLoadStatic (Song.Static2PlayersDuetSingerP1, 'Song' + prefix + 'Static2PlayersDuetSingerP1');
  ThemeLoadText (Song.Text2PlayersDuetSingerP1, 'Song' + prefix + 'Text2PlayersDuetSingerP1');
  SectionList := GetSectionList('Song' + prefix + 'DuetSingerArea');
  Song.DuetSingerArea.X := ReadInteger(SectionList, 'X', Song.Static2PlayersDuetSingerP1.X);
  Song.DuetSingerArea.Y := ReadInteger(SectionList, 'Y', Song.Static2PlayersDuetSingerP1.Y);
  Song.DuetSingerArea.W := ReadInteger(SectionList, 'W', Song.Static2PlayersDuetSingerP1.W);
  Song.DuetSingerArea.H := ReadInteger(SectionList, 'H', Song.Static2PlayersDuetSingerP1.H);
  Song.VoiceTileWidth := Max(1, ReadInteger(SectionList, 'TileWidth', Round(Song.Static2PlayersDuetSingerP1.W * 1.36)));
  Song.VoiceTileHeight := Max(1, ReadInteger(SectionList, 'TileHeight', Song.Static2PlayersDuetSingerP1.H));
  Song.VoiceTileGap := Max(0, ReadInteger(SectionList, 'TileGap', 4));
  Song.VoiceTextPaddingX := Max(0, ReadInteger(SectionList, 'TextPaddingX', 3));
  Song.VoiceTextPaddingY := Max(0, ReadInteger(SectionList, 'TextPaddingY', 2));

  //Party Mode
  ThemeLoadStatic(Song.StaticTeam1Joker1, 'Song' + prefix + 'StaticTeam1Joker1');
  ThemeLoadStatic(Song.StaticTeam1Joker2, 'Song' + prefix + 'StaticTeam1Joker2');
  ThemeLoadStatic(Song.StaticTeam1Joker3, 'Song' + prefix + 'StaticTeam1Joker3');
  ThemeLoadStatic(Song.StaticTeam1Joker4, 'Song' + prefix + 'StaticTeam1Joker4');
  ThemeLoadStatic(Song.StaticTeam1Joker5, 'Song' + prefix + 'StaticTeam1Joker5');

  ThemeLoadStatic(Song.StaticTeam2Joker1, 'Song' + prefix + 'StaticTeam2Joker1');
  ThemeLoadStatic(Song.StaticTeam2Joker2, 'Song' + prefix + 'StaticTeam2Joker2');
  ThemeLoadStatic(Song.StaticTeam2Joker3, 'Song' + prefix + 'StaticTeam2Joker3');
  ThemeLoadStatic(Song.StaticTeam2Joker4, 'Song' + prefix + 'StaticTeam2Joker4');
  ThemeLoadStatic(Song.StaticTeam2Joker5, 'Song' + prefix + 'StaticTeam2Joker5');

  ThemeLoadStatic(Song.StaticTeam3Joker1, 'Song' + prefix + 'StaticTeam3Joker1');
  ThemeLoadStatic(Song.StaticTeam3Joker2, 'Song' + prefix + 'StaticTeam3Joker2');
  ThemeLoadStatic(Song.StaticTeam3Joker3, 'Song' + prefix + 'StaticTeam3Joker3');
  ThemeLoadStatic(Song.StaticTeam3Joker4, 'Song' + prefix + 'StaticTeam3Joker4');
  ThemeLoadStatic(Song.StaticTeam3Joker5, 'Song' + prefix + 'StaticTeam3Joker5');


  ThemeLoadText (Song.InfoMessageText, 'Song' + prefix + 'InfoMessageText');
  ThemeLoadStatic (Song.InfoMessageBG, 'Song' + prefix + 'InfoMessageBG');
end;

procedure TTheme.ThemeSongReload;
begin
  OpenFile(Ini.Theme);
  ThemeSongLoad;
  CloseFile;
end;

procedure TTheme.CreateThemeObjects();
begin
  freeandnil(Loading);
  Loading := TThemeLoading.Create;

  freeandnil(Main);
  Main := TThemeMain.Create;

  freeandnil(Name);
  Name := TThemeName.Create;

  freeandnil(Song);
  Song := TThemeSong.Create;

  freeandnil(Sing);
  Sing := TThemeSing.Create;

  freeandnil(AboutMain);
  AboutMain := TThemeAboutMain.Create;

  freeandnil(Score);
  Score := TThemeScore.Create;

  freeandnil(HighScores);
  HighScores := TThemeHighScores.Create;

  freeandnil(Options);
  Options := TThemeOptions.Create;

  freeandnil(OptionsSub);
  OptionsSub := TThemeOptionsSub.Create;


  freeandnil(EditSub);
  EditSub := TThemeEditSub.Create;

  freeandnil(ErrorPopup);
  ErrorPopup := TThemeError.Create;

  freeandnil(CheckPopup);
  CheckPopup := TThemeCheck.Create;

  freeandnil(HelpPopup);
  HelpPopup := TThemeHelp.Create;

  freeandnil(InsertUserPopup);
  InsertUserPopup := TThemeInsertUser.Create;

  freeandnil(SendScorePopup);
  SendScorePopup := TThemeSendScore.Create;

  freeandnil(ScoreDownloadPopup);
  ScoreDownloadPopup := TThemeScoreDownload.Create;

  freeandnil(SongMenu);
  SongMenu := TThemeSongMenu.Create;

  freeandnil(SongJumpto);
  SongJumpto := TThemeSongJumpto.Create;

  //Party Screens
  freeandnil(PartyNewRound);
  PartyNewRound := TThemePartyNewRound.Create;

  freeandnil(PartyWin);
  PartyWin := TThemePartyWin.Create;

  freeandnil(PartyScore);
  PartyScore := TThemePartyScore.Create;

  freeandnil(PartyOptions);
  PartyOptions := TThemePartyOptions.Create;

  freeandnil(PartyPlayer);
  PartyPlayer := TThemePartyPlayer.Create;

  //Stats Screens:
  freeandnil(StatMain);
  StatMain := TThemeStatMain.Create;

  freeandnil(StatDetail);
  StatDetail := TThemeStatDetail.Create;

 end;

end.
