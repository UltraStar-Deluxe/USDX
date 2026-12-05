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
 * $URL: https://ultrastardx.svn.sourceforge.net/svnroot/ultrastardx/trunk/src/base/UGraphic.pas $
 * $Id: UGraphic.pas 2339 2010-05-05 07:22:17Z canni0 $
 *}

unit UGraphic;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UDisplayRoles,
  sdl2,
  UText,
  UConfig,
  UCommon,
  ULog,
  UIni,
  SysUtils,
  UImage,
  UCatCovers,
  USongs,
  UAvatars,
  UMusic,
  URenderer,
  UScale,
  UScreenLoading,
  UScreenMain,
  UScreenName,
  UScreenOptions,
  UScreenOptionsGame,
  UScreenOptionsGraphics,
  UScreenOptionsSound,
  UScreenOptionsInput,
  UScreenOptionsLyrics,
  UScreenOptionsThemes,
  UScreenOptionsRecord,
  UScreenOptionsAdvanced,
  UScreenOptionsNetwork,
  UScreenOptionsWebcam,
  UScreenSong,
  UScreenContinuousPlayback,
  UScreenSingController,
  UScreenScore,
  UScreenHighScores,
  UScreenEditSub,
  UScreenAbout,
  USkins,
  UScreenSongMenu,
  UScreenSongJumpto,
  {Party Screens}
  UScreenPartyNewRound,
  UScreenPartyScore,
  UScreenPartyOptions,
  UScreenPartyWin,
  UScreenPartyPlayer,
  UScreenPartyRounds,
  UScreenPartyTournamentRounds,
  UScreenPartyTournamentPlayer,
  UScreenPartyTournamentOptions,
  UScreenPartyTournamentWin,
  {Stats Screens}
  UScreenStatMain,
  UScreenStatDetail,
  {Popup for errors, etc.}
  UScreenPopup;

type
  TRecR = record
    Top:    real;
    Left:   real;
    Right:  real;
    Bottom: real;
  end;

const
  Mode_Windowed = 0;
  Mode_Borderless = 1;
  Mode_Fullscreen = 2;

type
  FullscreenModes = integer;


var
  Screen:         PSDL_Window;
  Mutex:          PSDL_Mutex;

  CurrentWindowMode:      FullscreenModes;

  RenderW:    integer;
  RenderH:    integer;
  ScreenW:    integer;
  ScreenH:    integer;
  Screens:    integer;
  ScreenAct:  integer;
  InputScreen: integer = 1;
  PixelW: single; // Width of a screen pixel on the 800x600 grid
  PixelH: single; // Height of a screen pixel on the 800x600 grid
  VertexW: single; // Width of an 800x600 vertex unit in screen pixels
  VertexH: single; // Height of an 800x600 vertex unit in screen pixels

  ScreenLoading:      TScreenLoading;
  ScreenMain:         TScreenMain;
  ScreenName:         TScreenName;
  ScreenSong:         TScreenSong;
  ScreenContinuousPlayback: TScreenContinuousPlayback;
  ScreenSing:         TScreenSingController;

  ScreenScore:        TScreenScore;
  ScreenHighScores:   TScreenHighScores;
  ScreenOptions:          TScreenOptions;
  ScreenOptionsGame:      TScreenOptionsGame;
  ScreenOptionsGraphics:  TScreenOptionsGraphics;
  ScreenOptionsSound:     TScreenOptionsSound;
  ScreenOptionsInput:     TScreenOptionsInput;
  ScreenOptionsLyrics:    TScreenOptionsLyrics;
  ScreenOptionsThemes:    TScreenOptionsThemes;
  ScreenOptionsRecord:    TScreenOptionsRecord;
  ScreenOptionsAdvanced:  TScreenOptionsAdvanced;
  ScreenOptionsNetwork:   TScreenOptionsNetwork;
  ScreenOptionsWebcam:    TScreenOptionsWebcam;
  ScreenEditSub:      TScreenEditSub;
  ScreenAbout:        TScreenAbout;

  ScreenSongMenu:     TScreenSongMenu;
  ScreenSongJumpto:     TScreenSongJumpto;

  //Party Screens
  //ScreenSingModi:         TScreenSingModi;
  ScreenPartyNewRound:    TScreenPartyNewRound;
  ScreenPartyScore:       TScreenPartyScore;
  ScreenPartyWin:         TScreenPartyWin;
  ScreenPartyOptions:     TScreenPartyOptions;
  ScreenPartyPlayer:      TScreenPartyPlayer;
  ScreenPartyRounds:      TScreenPartyRounds;

  // Tournament
  ScreenPartyTournamentRounds:   TScreenPartyTournamentRounds;
  ScreenPartyTournamentPlayer:   TScreenPartyTournamentPlayer;
  ScreenPartyTournamentOptions:  TScreenPartyTournamentOptions;
  ScreenPartyTournamentWin:      TScreenPartyTournamentWin;

  //StatsScreens
  ScreenStatMain:         TScreenStatMain;
  ScreenStatDetail:       TScreenStatDetail;

  //popup mod
  ScreenPopupCheck: TScreenPopupCheck;
  ScreenPopupError: TScreenPopupError;
  ScreenPopupInfo:  TScreenPopupInfo;
  ScreenPopupInsertUser: TScreenPopupInsertUser;
  ScreenPopupSendScore:  TScreenPopupSendScore;
  ScreenPopupScoreDownload: TScreenPopupScoreDownload;

  //popup help system
  ScreenPopupHelp:  TScreenPopupHelp;

  //Notes
  Tex_Left:        array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_note_left
  Tex_Mid:         array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_note_mid
  Tex_Right:       array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_note_right

  Tex_plain_Left:  array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_notebg_left
  Tex_plain_Mid:   array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_notebg_mid
  Tex_plain_Right: array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_notebg_right

  Tex_BG_Left:     array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_noteglow_left
  Tex_BG_Mid:      array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_noteglow_mid
  Tex_BG_Right:    array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_noteglow_right

  Tex_Left_Rap:        array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_note_left
  Tex_Mid_Rap:         array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_note_mid
  Tex_Right_Rap:       array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_note_right

  Tex_plain_Left_Rap:  array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_notebg_left
  Tex_plain_Mid_Rap:   array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_notebg_mid
  Tex_plain_Right_Rap: array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_notebg_right

  Tex_BG_Left_Rap:     array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_noteglow_left
  Tex_BG_Mid_Rap:      array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_noteglow_mid
  Tex_BG_Right_Rap:    array[1..UIni.IMaxPlayerCount] of TTexture;   //rename to tex_noteglow_right

  // Inversions of first player colors used to mark selected note in editor
  Tex_Left_Inv: TTexture;
  Tex_Mid_Inv: TTexture;
  Tex_Right_Inv: TTexture;
  Tex_Left_Rap_Inv: TTexture;
  Tex_Mid_Rap_Inv: TTexture;
  Tex_Right_Rap_Inv: TTexture;

  Tex_Note_Star:  TTexture;
  Tex_Note_Perfect_Star: TTexture;


  Tex_Ball:       TTexture;
  Tex_Lyric_Help_Bar: TTexture;
  FullScreen:     boolean;

  Tex_TimeProgress: TTexture;
  
  //Sing Bar Mod
  Tex_SingBar_Back:  TTexture;
  Tex_SingBar_Bar:  TTexture;
  //end Singbar Mod

  //PhrasenBonus - Line Bonus Mod
  Tex_SingLineBonusBack: array[0..8] of TTexture;
  //End PhrasenBonus - Line Bonus Mod

  //ScoreBG Texs
  Tex_ScoreBG: array [0..UIni.IMaxPlayerCount-1] of TTexture;

  //Score Screen Textures

    Tex_Score_Ratings               : array [0..7] of TTexture;  //stores all possible rating result images

  // arrows for SelectSlide
    Tex_SelectS_ArrowL:  TTexture;
    Tex_SelectS_ArrowR:  TTexture;

  // textures for software mouse cursor
    Tex_Cursor_Unpressed: TTexture;
    Tex_Cursor_Pressed:   TTexture;

const
  Skin_FontR = 0;
  Skin_FontG = 0;
  Skin_FontB = 0;

  Skin_P1_LinesR = 0.5;  // 0.6 0.6 1
  Skin_P1_LinesG = 0.5;
  Skin_P1_LinesB = 0.5;

  Skin_P1_NotesB = 250;
  Skin_P2_NotesB = 430; // 430 / 300

procedure Initialize3D (Title: string);
procedure Finalize3D;

procedure LoadTextures;
procedure LoadSingScreenTextures(ForceReload: boolean = false);
procedure UnloadSingScreenTextures;
procedure InitializeScreen;
procedure LoadLoadingScreen;
procedure LoadScreens(Title: string);
procedure UnloadScreens;

procedure UpdateResolution;
procedure UpdateVideoMode;

procedure SetVideoMode(Mode: FullscreenModes);
function SwitchVideoMode(Mode: FullscreenModes): FullscreenModes;
function HasWindowState(Flag: integer): boolean;

// events
procedure OnWindowResized;
procedure UpdateDisplayWindows;
procedure CheckDisplayWindows;
procedure CloseDisplayWindow(WindowID: UInt32);
procedure PresentDisplayView;
function DisplayWindowActive(View: TDisplayRole): boolean;
function ActivateDisplayView(View: integer): boolean;
function DisplayViewForWindow(WindowID: UInt32): integer;
function MapMouseToDisplay(WindowID: UInt32; var X, Y: integer): boolean;
procedure CalculateScreenMetrics();
procedure RestorePrimaryDisplayMetrics;


implementation


uses
  UInputSource,
  ULanguage,
  Classes,
  Math,
  UDisplay,
  UCommandLine,
  UPath,
  UPathUtils,
  UMenuBackgroundVideo,
  UThemes;

type
  TDisplayOutput = record
    Window: PSDL_Window;
    Role: TDisplayRole;
  end;
  TDisplayOutputs = array of TDisplayOutput;

var
  SingScreenTexturesLoaded: boolean = false;
  DisplayOutputs: TDisplayOutputs;
  ViewOutput: array[TDisplayRole] of integer;
  MirrorFrames: array[TDisplayRole] of TTexture;
  DisplayContext: TSDL_GLContext;
  ConnectedDisplays: integer;
  PendingDisplayCount: integer = -1;
  DisplayChangeStarted: UInt32;
  WindowedW, WindowedH: integer;
  PrimaryVSync: integer;
  WindowTitle: string;

procedure LoadFontTextures;
begin
  Log.LogStatus('Building Fonts', 'LoadTextures');
  BuildFonts;
end;

procedure UnloadFontTextures;
begin
  Log.LogStatus('Kill Fonts', 'UnloadFontTextures');
  KillFonts;
end;

procedure LoadTextures;

var
  P:       integer;
  R, G, B: real;
  Col:     integer;
begin
  Log.LogStatus('Loading Textures', 'LoadTextures');

  Log.LogStatus('Loading Textures - A', 'LoadTextures');

  Tex_Note_Perfect_Star := Renderer.LoadTexture(Skin.GetTextureFileName('NotePerfectStar'), TEXTURE_TYPE_TRANSPARENT, 0);
  Tex_Note_Star         := Renderer.LoadTexture(Skin.GetTextureFileName('NoteStar') ,       TEXTURE_TYPE_TRANSPARENT, $FFFFFF);
  Tex_Ball              := Renderer.LoadTexture(Skin.GetTextureFileName('Ball'),            TEXTURE_TYPE_TRANSPARENT, $FF00FF);
  Tex_Lyric_Help_Bar    := Renderer.LoadTexture(Skin.GetTextureFileName('LyricHelpBar'),    TEXTURE_TYPE_TRANSPARENT, 0);

  Tex_SelectS_ArrowL    := Renderer.LoadTexture(Skin.GetTextureFileName('Select_ArrowLeft'),    TEXTURE_TYPE_TRANSPARENT, 0);
  Tex_SelectS_ArrowR    := Renderer.LoadTexture(Skin.GetTextureFileName('Select_ArrowRight'),    TEXTURE_TYPE_TRANSPARENT, 0);

  Tex_Cursor_Unpressed  := Renderer.LoadTexture(Skin.GetTextureFileName('Cursor'), TEXTURE_TYPE_TRANSPARENT, 0);

  if (Skin.GetTextureFileName('Cursor_Pressed').IsSet) then
    Tex_Cursor_Pressed    := Renderer.LoadTexture(Skin.GetTextureFileName('Cursor_Pressed'), TEXTURE_TYPE_TRANSPARENT, 0)
  else
    Tex_Cursor_Pressed := nil;

  //TimeBar mod
  Tex_TimeProgress := Renderer.LoadTexture(Skin.GetTextureFileName('TimeBar'));
  //eoa TimeBar mod

  //SingBar Mod
  Tex_SingBar_Back  := Renderer.LoadTexture(Skin.GetTextureFileName('SingBarBack'),  TEXTURE_TYPE_PLAIN, 0);
  Tex_SingBar_Bar   := Renderer.LoadTexture(Skin.GetTextureFileName('SingBarBar'),   TEXTURE_TYPE_PLAIN, 0);
  //end Singbar Mod

  Log.LogStatus('Loading Textures - B', 'LoadTextures');

  //Line Bonus PopUp
  for P := 0 to 8 do
    begin
      Case P of
        0: begin
          R := 1;
          G := 0;
          B := 0;
        end;
        1..3: begin
          R := 1;
          G := (P * 0.25);
          B := 0;
        end;
        4: begin
          R := 1;
          G := 1;
          B := 0;
        end;
        5..7: begin
          R := 1-((P-4)*0.25);
          G := 1;
          B := 0;
        end;
        8: begin
          R := 0;
          G := 1;
          B := 0;
        end;
        else begin
          R := 1;
          G := 0;
          B := 0;
        end;

      End;

      Col := $10000 * Round(R*255) + $100 * Round(G*255) + Round(B*255);
      Tex_SingLineBonusBack[P] :=  Renderer.LoadTexture(Skin.GetTextureFileName('LineBonusBack'), TEXTURE_TYPE_COLORIZED, Col);
    end;

    Log.LogStatus('Loading Textures - C', 'LoadTextures');

    //## rating pictures that show a picture according to your rate ##
    for P := 0 to 7 do begin
      Tex_Score_Ratings[P] := Renderer.LoadTexture(Skin.GetTextureFileName('Rating_'+IntToStr(P)), TEXTURE_TYPE_TRANSPARENT, 0);
  end;

  Log.LogStatus('Loading Textures - Done', 'LoadTextures');
end;

procedure UnloadSingScreenTextures;
var
  I: integer;
begin
  for I := 1 to UIni.IMaxPlayerCount do
  begin
    FreeAndNil(Tex_Left[I]);
    FreeAndNil(Tex_Mid[I]);
    FreeAndNil(Tex_Right[I]);
    FreeAndNil(Tex_plain_Left[I]);
    FreeAndNil(Tex_plain_Mid[I]);
    FreeAndNil(Tex_plain_Right[I]);
    FreeAndNil(Tex_BG_Left[I]);
    FreeAndNil(Tex_BG_Mid[I]);
    FreeAndNil(Tex_BG_Right[I]);
    FreeAndNil(Tex_Left_Rap[I]);
    FreeAndNil(Tex_Mid_Rap[I]);
    FreeAndNil(Tex_Right_Rap[I]);
    FreeAndNil(Tex_plain_Left_Rap[I]);
    FreeAndNil(Tex_plain_Mid_Rap[I]);
    FreeAndNil(Tex_plain_Right_Rap[I]);
    FreeAndNil(Tex_BG_Left_Rap[I]);
    FreeAndNil(Tex_BG_Mid_Rap[I]);
    FreeAndNil(Tex_BG_Right_Rap[I]);
    FreeAndNil(Tex_ScoreBG[I - 1]);
  end;

  FreeAndNil(Tex_Left_Inv);
  FreeAndNil(Tex_Mid_Inv);
  FreeAndNil(Tex_Right_Inv);
  FreeAndNil(Tex_Left_Rap_Inv);
  FreeAndNil(Tex_Mid_Rap_Inv);
  FreeAndNil(Tex_Right_Rap_Inv);
  SingScreenTexturesLoaded := false;
end;

procedure LoadSingScreenTextures(ForceReload: boolean);
var
  I: integer;
  Col: TRGB;
  Color: cardinal;
  PlainType: TTextureType;
  PlainColor: cardinal;
begin
  if ForceReload then
    UnloadSingScreenTextures
  else if SingScreenTexturesLoaded then
    Exit;

  for I := 1 to UIni.IMaxPlayerCount do
  begin
    Col := GetPlayerColor(Ini.SingColor[I - 1]);
    Color := (Trunc(255 * Col.R) shl 16) or
             (Trunc(255 * Col.G) shl  8) or
              Trunc(255 * Col.B);

    Tex_Left[I]         := Renderer.LoadTexture(Skin.GetTextureFileName('GrayLeft'),  TEXTURE_TYPE_COLORIZED, Color);
    Tex_Mid[I]          := Renderer.LoadTexture(Skin.GetTextureFileName('GrayMid'),   TEXTURE_TYPE_COLORIZED, Color);
    Tex_Right[I]        := Renderer.LoadTexture(Skin.GetTextureFileName('GrayRight'), TEXTURE_TYPE_COLORIZED, Color);

    PlainType := TEXTURE_TYPE_COLORIZED;
    PlainColor := Color;
    if not Theme.Sing.PlainNotesUsePlayerColor then
    begin
      PlainType := TEXTURE_TYPE_TRANSPARENT;
      PlainColor := 0;
    end;
    Tex_plain_Left[I]   := Renderer.LoadTexture(Skin.GetTextureFileName('NotePlainLeft'),  PlainType, PlainColor);
    Tex_plain_Mid[I]    := Renderer.LoadTexture(Skin.GetTextureFileName('NotePlainMid'),   PlainType, PlainColor);
    Tex_plain_Right[I]  := Renderer.LoadTexture(Skin.GetTextureFileName('NotePlainRight'), PlainType, PlainColor);

    Tex_BG_Left[I]      := Renderer.LoadTexture(Skin.GetTextureFileName('NoteBGLeft'),  TEXTURE_TYPE_COLORIZED, Color);
    Tex_BG_Mid[I]       := Renderer.LoadTexture(Skin.GetTextureFileName('NoteBGMid'),   TEXTURE_TYPE_COLORIZED, Color);
    Tex_BG_Right[I]     := Renderer.LoadTexture(Skin.GetTextureFileName('NoteBGRight'), TEXTURE_TYPE_COLORIZED, Color);

    Tex_Left_Rap[I]         := Renderer.LoadTexture(Skin.GetTextureFileName('GrayLeftRap'),  TEXTURE_TYPE_COLORIZED, Color);
    Tex_Mid_Rap[I]          := Renderer.LoadTexture(Skin.GetTextureFileName('GrayMidRap'),   TEXTURE_TYPE_COLORIZED, Color);
    Tex_Right_Rap[I]        := Renderer.LoadTexture(Skin.GetTextureFileName('GrayRightRap'), TEXTURE_TYPE_COLORIZED, Color);

    Tex_plain_Left_Rap[I]   := Renderer.LoadTexture(Skin.GetTextureFileName('NotePlainLeftRap'),  TEXTURE_TYPE_COLORIZED, Color);
    Tex_plain_Mid_Rap[I]    := Renderer.LoadTexture(Skin.GetTextureFileName('NotePlainMidRap'),   TEXTURE_TYPE_COLORIZED, Color);
    Tex_plain_Right_Rap[I]  := Renderer.LoadTexture(Skin.GetTextureFileName('NotePlainRightRap'), TEXTURE_TYPE_COLORIZED, Color);

    Tex_BG_Left_Rap[I]      := Renderer.LoadTexture(Skin.GetTextureFileName('NoteBGLeftRap'),  TEXTURE_TYPE_COLORIZED, Color);
    Tex_BG_Mid_Rap[I]       := Renderer.LoadTexture(Skin.GetTextureFileName('NoteBGMidRap'),   TEXTURE_TYPE_COLORIZED, Color);
    Tex_BG_Right_Rap[I]     := Renderer.LoadTexture(Skin.GetTextureFileName('NoteBGRightRap'), TEXTURE_TYPE_COLORIZED, Color);

    if Theme.Sing.ScorePlayerColor then
      Tex_ScoreBG[I - 1] := Renderer.LoadTexture(Skin.GetTextureFileName('ScoreBG'), TEXTURE_TYPE_COLORIZED, Color)
    else
      Tex_ScoreBG[I - 1] := Renderer.LoadTexture(Skin.GetTextureFileName('ScoreBG'), TEXTURE_TYPE_TRANSPARENT, 0);
  end;

  Col := GetPlayerColor(Ini.SingColor[0]);
  Color := (Trunc(255 * (1 - Col.R)) shl 16) or
           (Trunc(255 * (1 - Col.G)) shl  8) or
            Trunc(255 * (1 - Col.B));

  Tex_Left_Inv := Renderer.LoadTexture(Skin.GetTextureFileName('GrayLeft'), TEXTURE_TYPE_COLORIZED, Color);
  Tex_Mid_Inv := Renderer.LoadTexture(Skin.GetTextureFileName('GrayMid'), TEXTURE_TYPE_COLORIZED, Color);
  Tex_Right_Inv := Renderer.LoadTexture(Skin.GetTextureFileName('GrayRight'), TEXTURE_TYPE_COLORIZED, Color);
  Tex_Left_Rap_Inv := Renderer.LoadTexture(Skin.GetTextureFileName('GrayLeftRap'), TEXTURE_TYPE_COLORIZED, Color);
  Tex_Mid_Rap_Inv := Renderer.LoadTexture(Skin.GetTextureFileName('GrayMidRap'), TEXTURE_TYPE_COLORIZED, Color);
  Tex_Right_Rap_Inv := Renderer.LoadTexture(Skin.GetTextureFileName('GrayRightRap'), TEXTURE_TYPE_COLORIZED, Color);
  SingScreenTexturesLoaded := true;
end;

const
  WINDOW_ICON = 'icons/usce-icon.png';

procedure Initialize3D (Title: string);
var
  Icon: PSDL_Surface;
begin
  Log.LogStatus('SDL_Init', 'UGraphic.Initialize3D');
  if ( SDL_InitSubSystem(SDL_INIT_VIDEO) = -1 ) then
  begin
    Log.LogCritical('SDL_Init Failed', 'UGraphic.Initialize3D');
  end;
  PreInitRenderer;
  InitializeScreen;
  InitRenderer;
  Renderer.Blend := true;
  Renderer.DepthTest := true;
  Renderer.SetOrthographicProjection(0, RenderW, RenderH, 0, -1, 100);
  Renderer.VSync := true;

  DisplayContext := SDL_GL_GetCurrentContext;
  PrimaryVSync := SDL_GL_GetSwapInterval;
  SDL_ShowWindow(Screen);
  WindowTitle := Title;
  Icon := LoadImage(ResourcesPath.Append(WINDOW_ICON));
  if Icon <> nil then
  begin
    SDL_SetWindowIcon(Screen, Icon);
    SDL_FreeSurface(Icon);
  end;

  UpdateDisplayWindows;

  { workaround for buggy Intel 3D driver on Linux }
  //SDL_putenv('texture_tiling=false');  //ToDo: on linux, check if this is still necessary with SDL 2

  SDL_SetWindowTitle(Screen, PChar(Title + ' - Initializing screen'));


  SDL_SetWindowTitle(Screen, PChar(Title + ' - Initializing texturizer'));

  //LoadTextures;
  SDL_SetWindowTitle(Screen, PChar(Title + ' - Initializing video modules'));
  // Note: do not initialize video modules earlier. They might depend on some
  // SDL video functions or OpenGL extensions initialized in InitializeScreen()
  InitializeVideo();

  SDL_SetWindowTitle(Screen, PChar(Title + ' - Initializing 3D'));
  Log.LogStatus('TDisplay.Create', 'UGraphic.Initialize3D');
  Display := TDisplay.Create;
  //Display.SetCursor;

  SDL_SetWindowTitle(Screen, PChar(Title + ' - Loading font textures'));
  Log.LogStatus('Loading Font Textures', 'UGraphic.Initialize3D');
  LoadFontTextures();

  // Show the Loading Screen
  SDL_SetWindowTitle(Screen, PChar(Title + ' - Loading first screen'));
  Log.LogStatus('Loading Loading Screen', 'UGraphic.Initialize3D');
  LoadLoadingScreen;

  // Category Covers
  SDL_SetWindowTitle(Screen, PChar(Title + ' - Loading and checking songs'));
  Log.LogStatus('Loading and checking songs', 'UGraphic.Initialize3D');
  Log.LogStatus('Creating Category Covers Array', 'Initialization');
  CatCovers:= TCatCovers.Create;

  // Avatars
  Log.LogStatus('Loading Avatars', 'Initialization');
  Avatars := TAvatarManager.Create;

  // Songs
  Log.LogStatus('Creating Song Array', 'Initialization');
  Songs := TSongs.Create;

  Log.LogStatus('Creating 2nd Song Array', 'Initialization');
  CatSongs := TCatSongs.Create;

  SDL_SetWindowTitle(Screen, PChar(Title + ' - Loading textures'));
  Log.LogStatus(' Loading Textures', 'UGraphic.Initialize3D');
  LoadTextures;

  // this would be run in the loadingthread
  SDL_SetWindowTitle(Screen, PChar(Title + ' - Loading screens'));
  Log.LogStatus(' Loading Screens', 'UGraphic.Initialize3D');
  LoadScreens(Title);

  SDL_SetWindowTitle(Screen, PChar(Title));
  Display.CurrentScreen^.FadeTo( @ScreenMain );

  // work around to force a good screen initialization on MacOS
  {$IFDEF MACOS}
  UpdateVideoMode();
  {$IFEND}

  Log.BenchmarkEnd(2);
  Log.LogBenchmark('--> Loading Screens', 2);

  Log.LogStatus('Finish', 'Initialize3D');
end;

procedure DestroyAuxiliaryWindows; forward;

procedure Finalize3D;
var
  Role: TDisplayRole;
begin
  UnloadScreens;
  UnloadFontTextures;
  ReleaseInputSourceBadges;
  DestroyAuxiliaryWindows;
  for Role := drPlayer1 to drVideo do MirrorFrames[Role].Free;
  Renderer.Free;
  SDL_QuitSubSystem(SDL_INIT_VIDEO);
end;

function DisplayPosition(Index: integer): integer;
begin
  Result := SDL_WINDOWPOS_CENTERED_MASK or Index;
end;

procedure ReadDrawableSize(Window: PSDL_Window);
begin
  SDL_GL_GetDrawableSize(Window, @ScreenW, @ScreenH);
  ScreenW := Max(1, ScreenW);
  ScreenH := Max(1, ScreenH);
  CalculateScreenMetrics;
end;

procedure InitializeScreen;
var
  W, H, Position, DisplayIndex: integer;
  Resolution: string;
  Roles: TDisplayRoles;
  Names: TDisplayNames;
begin
  Screens := 1;
  ScreenAct := 1;
  CurrentWindowMode := Mode_Windowed;
  if (Params.ScreenMode = scmFullscreen) or
     ((Params.ScreenMode <> scmWindowed) and (Ini.FullScreen = 1)) then
    CurrentWindowMode := Mode_Fullscreen
  else if (Params.ScreenMode <> scmWindowed) and (Ini.FullScreen = 2) then
    CurrentWindowMode := Mode_Borderless;

  if not ParseResolutionString(Params.CustomResolution, W, H) and
     not (Ini.GetResolution(Params.Resolution, Resolution) and
          ParseResolutionString(Resolution, W, H)) then
    Ini.GetResolution(W, H);
  WindowedW := W;
  WindowedH := H;

  RenderW := 800;
  RenderH := 600;
  if Theme <> nil then
  begin
    RenderW := Theme.LayoutScreenW;
    RenderH := Theme.LayoutScreenH;
  end;

  Names := GetDisplayNames;
  if Length(Names) = 0 then SetLength(Names, 1);
  Roles := Ini.GetDisplayAssignments(Names);
  DisplayIndex := DisplayForRole(Roles, drPlayer1);
  Position := DisplayPosition(DisplayIndex);
  Screen := SDL_CreateWindow('UltraStar Community Edition loading...',
    Position, Position, W, H, SDL_WINDOW_OPENGL or SDL_WINDOW_RESIZABLE or
    SDL_WINDOW_HIDDEN or SDL_WINDOW_ALLOW_HIGHDPI);
  if Screen = nil then
    Log.LogCritical('Creating window failed: ' + StrPas(SDL_GetError), 'InitializeScreen')
  else
  begin
    FillChar(ViewOutput, SizeOf(ViewOutput), $FF);
    SetLength(DisplayOutputs, Length(Roles));
    DisplayOutputs[DisplayIndex].Window := Screen;
    DisplayOutputs[DisplayIndex].Role := drPlayer1;
    ViewOutput[drPlayer1] := DisplayIndex;
    ReadDrawableSize(Screen);
  end;
end;

function HasWindowState(Flag: integer): boolean;
begin
  Result := SDL_GetWindowFlags(Screen) and Flag <> 0;
end;

function FullscreenDisplayMode(DisplayIndex: integer; Primary: boolean;
  out Mode: TSDL_DisplayMode): boolean;
var
  Requested: TSDL_DisplayMode;
begin
  Requested := Default(TSDL_DisplayMode);
  if Primary then Ini.GetResolutionFullscreen(Requested.w, Requested.h)
  else if SDL_GetDesktopDisplayMode(DisplayIndex, @Requested) <> 0 then Exit(false);
  Result := SDL_GetClosestDisplayMode(DisplayIndex, @Requested, @Mode) <> nil;
end;

function ExclusiveModeChanges(Window: PSDL_Window; const Mode: TSDL_DisplayMode): boolean;
var
  Applied: TSDL_DisplayMode;
begin
  Result := (SDL_GetWindowFlags(Window) and SDL_WINDOW_FULLSCREEN_DESKTOP = SDL_WINDOW_FULLSCREEN) and
    ((SDL_GetWindowDisplayMode(Window, @Applied) <> 0) or
     (Applied.w <> Mode.w) or (Applied.h <> Mode.h) or
     (Applied.refresh_rate <> Mode.refresh_rate) or (Applied.format <> Mode.format));
end;

procedure SetWindowMode(Window: PSDL_Window; DisplayIndex: integer; Mode: FullscreenModes; Primary: boolean);
var
  Closest: TSDL_DisplayMode;
  Flags: UInt32;
begin
  Flags := 0;
  if Mode = Mode_Borderless then Flags := SDL_WINDOW_FULLSCREEN_DESKTOP
  else if Mode = Mode_Fullscreen then
  begin
    Flags := SDL_WINDOW_FULLSCREEN_DESKTOP;
    if FullscreenDisplayMode(DisplayIndex, Primary, Closest) then
    begin
      // Re-enter exclusive mode so SDL resizes the native window as well as the monitor.
      if ExclusiveModeChanges(Window, Closest) and (SDL_SetWindowFullscreen(Window, 0) <> 0) then
      begin
        Log.LogWarn('Unable to leave fullscreen to resize: ' + StrPas(SDL_GetError), 'SetWindowMode');
        Exit;
      end;
      if SDL_SetWindowDisplayMode(Window, @Closest) = 0 then Flags := SDL_WINDOW_FULLSCREEN;
    end;
  end;
  if (Flags <> 0) and (SDL_GetWindowFlags(Window) and SDL_WINDOW_FULLSCREEN = 0) then
    SDL_SetWindowPosition(Window, DisplayPosition(DisplayIndex), DisplayPosition(DisplayIndex));
  if SDL_SetWindowFullscreen(Window, Flags) <> 0 then
    Log.LogWarn('Unable to change fullscreen mode: ' + StrPas(SDL_GetError), 'SetWindowMode');
end;

function DisplayWindowActive(View: TDisplayRole): boolean;
begin
  Result := ViewOutput[View] >= 0;
end;

function ActivateDisplayOutput(Index: integer): boolean;
var
  Window: PSDL_Window;
begin
  Result := (Index >= 0) and (Index <= High(DisplayOutputs));
  if not Result then Exit;
  Window := DisplayOutputs[Index].Window;
  if Window = nil then Exit(false);
  if SDL_GL_GetCurrentWindow <> Window then
  begin
    Result := SDL_GL_MakeCurrent(Window, DisplayContext) = 0;
    if not Result then
    begin
      Log.LogWarn('Cannot switch to display ' + IntToStr(Index + 1) + ': ' +
        StrPas(SDL_GetError), 'ActivateDisplayOutput');
      Exit;
    end;
    // Only the main window waits for vblank.
    if Window = Screen then SDL_GL_SetSwapInterval(PrimaryVSync)
    else SDL_GL_SetSwapInterval(0);
  end;
  ScreenAct := Ord(DisplayOutputs[Index].Role);
  ReadDrawableSize(Window);
end;

function ActivateDisplayView(View: integer): boolean;
begin
  Result := ActivateDisplayOutput(ViewOutput[TDisplayRole(View)]);
end;

procedure PresentDisplayView;
var
  Role: TDisplayRole;
  I, Source, FirstMirror, Width, Height: integer;
  Frame: TTexture;
  Blend, Depth, Scissor: boolean;
begin
  Role := TDisplayRole(ScreenAct);
  Source := ViewOutput[Role];
  I := Source + 1;
  while (I <= High(DisplayOutputs)) and (DisplayOutputs[I].Role <> Role) do Inc(I);
  if I > High(DisplayOutputs) then
  begin
    Renderer.SwapBuffers;
    Exit;
  end;

  FirstMirror := I;
  // Copy a completed view once. Mirroring must not run the game's draw callbacks again.
  Width := ScreenW;
  Height := ScreenH;
  Frame := MirrorFrames[Role];
  if (Frame = nil) or (Frame.W <> Width) or (Frame.H <> Height) then
  begin
    FreeAndNil(MirrorFrames[Role]);
    MirrorFrames[Role] := Renderer.CreateTexture(nil, PATH_NONE, Width, Height, TEXTURE_TYPE_PLAIN, false);
    Frame := MirrorFrames[Role];
  end;
  Frame.CopyFrameBuffer(0, 0, Width, Height);
  Renderer.SwapBuffers;

  Blend := Renderer.Blend;
  Depth := Renderer.DepthTest;
  Scissor := Renderer.ScissorTest;
  try
    for I := FirstMirror to High(DisplayOutputs) do
    begin
      if DisplayOutputs[I].Role <> Role then Continue;
      if not ActivateDisplayOutput(I) then Continue;
      Renderer.SetViewPort(0, 0, ScreenW, ScreenH);
      Renderer.Blend := false;
      Renderer.DepthTest := false;
      Renderer.ScissorTest := false;
      Frame.W := RenderW;
      Frame.H := RenderH;
      Frame.TexX1 := 0;
      Frame.TexX2 := 1;
      Frame.TexY1 := 1;
      Frame.TexY2 := 0;
      Renderer.DrawTexture(Frame);
      Renderer.SwapBuffers;
    end;
  finally
    Frame.W := Width;
    Frame.H := Height;
    if ActivateDisplayOutput(Source) then Renderer.SetViewPort(0, 0, ScreenW, ScreenH);
    Renderer.Blend := Blend;
    Renderer.DepthTest := Depth;
    Renderer.ScissorTest := Scissor;
  end;
end;

procedure IndexDisplayViews;
var
  Roles: TDisplayRoles;
  I: integer;
  Role: TDisplayRole;
begin
  SetLength(Roles, Length(DisplayOutputs));
  for I := 0 to High(DisplayOutputs) do
    if DisplayOutputs[I].Window <> nil then Roles[I] := DisplayOutputs[I].Role;
  NormalizeRoles(Roles);

  FillChar(ViewOutput, SizeOf(ViewOutput), $FF);
  Screens := 0;
  for I := 0 to High(DisplayOutputs) do
  begin
    if DisplayOutputs[I].Window = nil then Continue;
    Role := Roles[I];
    DisplayOutputs[I].Role := Role;
    if ViewOutput[Role] < 0 then
    begin
      ViewOutput[Role] := I;
      if Role in [drPlayer1..drPlayer4] then Inc(Screens);
    end;
  end;
  Screen := DisplayOutputs[ViewOutput[drPlayer1]].Window;
end;

procedure DestroyAuxiliaryWindows;
var
  I: integer;
begin
  ActivateDisplayView(1);
  for I := 0 to High(DisplayOutputs) do
    if (DisplayOutputs[I].Window <> nil) and (DisplayOutputs[I].Window <> Screen) then
    begin
      SDL_DestroyWindow(DisplayOutputs[I].Window);
      DisplayOutputs[I] := Default(TDisplayOutput);
    end;
  Screens := 1;
  InputScreen := 1;
  for I := Ord(drPlayer2) to Ord(drVideo) do ViewOutput[TDisplayRole(I)] := -1;
end;

function DisplayOutputForWindow(WindowID: UInt32): integer;
var
  I: integer;
begin
  if WindowID = 0 then Exit(ViewOutput[drPlayer1]);
  for I := 0 to High(DisplayOutputs) do
    if (DisplayOutputs[I].Window <> nil) and
       (SDL_GetWindowID(DisplayOutputs[I].Window) = WindowID) then Exit(I);
  Result := -1;
end;

function TakeWindowOnDisplay(var Outputs: TDisplayOutputs; DisplayIndex: integer): PSDL_Window;
var
  I: integer;
begin
  for I := 0 to High(Outputs) do
    if (Outputs[I].Window <> nil) and
       (SDL_GetWindowDisplayIndex(Outputs[I].Window) = DisplayIndex) then
    begin
      Result := Outputs[I].Window;
      Outputs[I].Window := nil;
      Exit;
    end;
  Result := nil;
end;

procedure CloseDisplayWindow(WindowID: UInt32);
var
  I: integer;
begin
  I := DisplayOutputForWindow(WindowID);
  if (I < 0) or (DisplayOutputs[I].Window = Screen) then Exit;
  SDL_DestroyWindow(DisplayOutputs[I].Window);
  DisplayOutputs[I] := Default(TDisplayOutput);
  IndexDisplayViews;
  InputScreen := 1;
end;

procedure UpdateDisplayWindows;
var
  Roles: TDisplayRoles;
  Names: TDisplayNames;
  Role: TDisplayRole;
  Previous: TDisplayOutputs;
  OldMain, Window: PSDL_Window;
  I, J, Primary, Position, OldMainDisplay: integer;
  Icon: PSDL_Surface;
  Title: UTF8String;
begin
  Names := GetDisplayNames;
  ConnectedDisplays := Length(Names);
  if ConnectedDisplays = 0 then SetLength(Names, 1);
  PendingDisplayCount := -1;
  Roles := Ini.GetDisplayAssignments(Names);
  Primary := DisplayForRole(Roles, drPlayer1);
  if Length(Roles) - CountDisplayRole(Roles, drUnused) > 1 then
    SDL_SetHint(SDL_HINT_VIDEO_MINIMIZE_ON_FOCUS_LOSS, '0')
  else
    SDL_SetHint(SDL_HINT_VIDEO_MINIMIZE_ON_FOCUS_LOSS, nil);
  OldMain := Screen;
  OldMainDisplay := SDL_GetWindowDisplayIndex(OldMain);
  Previous := DisplayOutputs;
  DisplayOutputs := nil;
  SetLength(DisplayOutputs, Length(Roles));
  Icon := LoadImage(ResourcesPath.Append(WINDOW_ICON));
  for I := 0 to High(Roles) do
  begin
    Role := Roles[I];
    if Role = drUnused then Continue;
    Window := TakeWindowOnDisplay(Previous, I);
    if Window = nil then
    begin
      Position := DisplayPosition(I);
      Window := SDL_CreateWindow(PChar(WindowTitle), Position, Position, WindowedW, WindowedH,
        SDL_WINDOW_OPENGL or SDL_WINDOW_RESIZABLE or SDL_WINDOW_HIDDEN or SDL_WINDOW_ALLOW_HIGHDPI);
      if Window <> nil then
      begin
        if Icon <> nil then SDL_SetWindowIcon(Window, Icon);
        SDL_ShowWindow(Window);
        if CurrentWindowMode <> Mode_Windowed then
          SetWindowMode(Window, I, CurrentWindowMode, I = Primary);
        if SDL_GL_MakeCurrent(Window, DisplayContext) <> 0 then
        begin
          Log.LogWarn('Cannot render on display ' + IntToStr(I + 1) + ': ' +
            StrPas(SDL_GetError), 'UpdateDisplayWindows');
          SDL_DestroyWindow(Window);
          Window := nil;
        end;
      end
      else
        Log.LogWarn('Cannot open display ' + IntToStr(I + 1) + ': ' +
          StrPas(SDL_GetError), 'UpdateDisplayWindows');
    end
    else if (Window = OldMain) and (I <> Primary) and (CurrentWindowMode = Mode_Fullscreen) then
      SetWindowMode(Window, I, Mode_Fullscreen, false);
    if Window = nil then Continue;
    DisplayOutputs[I].Window := Window;
    DisplayOutputs[I].Role := Role;
  end;
  if Icon <> nil then SDL_FreeSurface(Icon);

  // Keep the main window usable when its requested replacement cannot open.
  if DisplayOutputs[Primary].Window = nil then
  begin
    I := 0;
    while (I <= High(DisplayOutputs)) and (DisplayOutputs[I].Window <> OldMain) do Inc(I);
    if I > High(DisplayOutputs) then
    begin
      I := EnsureRange(OldMainDisplay, 0, High(DisplayOutputs));
      if DisplayOutputs[I].Window = nil then
      begin
        DisplayOutputs[I].Window := OldMain;
        for J := 0 to High(Previous) do
          if Previous[J].Window = OldMain then Previous[J].Window := nil;
      end;
    end;
    DisplayOutputs[I].Role := drPlayer1;
  end;
  IndexDisplayViews;

  for I := 0 to High(DisplayOutputs) do
  begin
    Window := DisplayOutputs[I].Window;
    if Window = nil then Continue;
    Role := DisplayOutputs[I].Role;
    Title := WindowTitle;
    if Role = drLyrics then Title := Title + ' - ' + Language.Translate('SING_OPTIONS_DISPLAY_LYRICS')
    else if Role = drVideo then Title := Title + ' - ' + Language.Translate('SING_OPTIONS_DISPLAY_VIDEO')
    else if Role > drPlayer1 then Title := Title + ' (' + IntToStr(Ord(Role)) + ')';
    if I <> ViewOutput[Role] then Title := Title + ' - ' + Language.Translate('SING_OPTIONS_DISPLAY_MIRROR');
    SDL_SetWindowTitle(Window, PChar(Title));
  end;
  ActivateDisplayView(1);
  for I := 0 to High(Previous) do
    if Previous[I].Window <> nil then SDL_DestroyWindow(Previous[I].Window);
  if (CurrentWindowMode <> Mode_Windowed) and
     ((Screen <> OldMain) or not HasWindowState(SDL_WINDOW_FULLSCREEN)) then
    SetWindowMode(Screen, ViewOutput[drPlayer1], CurrentWindowMode, true);
  InputScreen := 1;
  SDL_RaiseWindow(Screen);
  OnWindowResized;
end;

procedure CheckDisplayWindows;
var
  Count, Index: integer;
begin
  Count := SDL_GetNumVideoDisplays;
  if Count >= ConnectedDisplays then
  begin
    PendingDisplayCount := -1;
    ConnectedDisplays := Count;
    Exit;
  end;

  // Exclusive mode changes can temporarily remove an output from SDL's list.
  if PendingDisplayCount <> Count then
  begin
    PendingDisplayCount := Count;
    DisplayChangeStarted := SDL_GetTicks;
    Exit;
  end;
  if SDL_GetTicks - DisplayChangeStarted < 1500 then Exit;

  DestroyAuxiliaryWindows;
  Index := ViewOutput[drPlayer1];
  DisplayOutputs[Index] := Default(TDisplayOutput);
  SetLength(DisplayOutputs, Max(1, Count));
  Index := EnsureRange(SDL_GetWindowDisplayIndex(Screen), 0, High(DisplayOutputs));
  DisplayOutputs[Index].Window := Screen;
  DisplayOutputs[Index].Role := drPlayer1;
  ViewOutput[drPlayer1] := Index;
  ConnectedDisplays := Count;
  PendingDisplayCount := -1;
end;

function DisplayViewForWindow(WindowID: UInt32): integer;
var
  Index: integer;
begin
  Index := DisplayOutputForWindow(WindowID);
  if Index < 0 then Exit(0);
  Result := Ord(DisplayOutputs[Index].Role);
end;

function MapMouseToDisplay(WindowID: UInt32; var X, Y: integer): boolean;
var
  Index, View, W, H: integer;
begin
  Index := DisplayOutputForWindow(WindowID);
  if Index < 0 then Exit(false);
  View := Ord(DisplayOutputs[Index].Role);
  Result := (View > 0) and (View <= Screens);
  if not Result then Exit;
  InputScreen := View;
  SDL_GetWindowSize(DisplayOutputs[Index].Window, @W, @H);
  if View <> 1 then ReadDrawableSize(DisplayOutputs[ViewOutput[TDisplayRole(View)]].Window);
  X := Round(X * (ScreenW / Max(1, W)));
  Y := Round(Y * (ScreenH / Max(1, H)));
end;

procedure UpdateResolution;
var
  W, H, I, Primary: integer;
  Desired: TSDL_DisplayMode;
  RepositionAuxiliary: boolean;
begin
  if CurrentWindowMode = Mode_Windowed then
  begin
    Ini.GetResolution(W, H);
    WindowedW := W;
    WindowedH := H;
    for I := 0 to High(DisplayOutputs) do
      if DisplayOutputs[I].Window <> nil then SDL_SetWindowSize(DisplayOutputs[I].Window, W, H);
  end
  else if CurrentWindowMode = Mode_Fullscreen then
  begin
    Primary := ViewOutput[drPlayer1];
    RepositionAuxiliary := FullscreenDisplayMode(Primary, true, Desired) and
      ExclusiveModeChanges(Screen, Desired);
    if RepositionAuxiliary then
      // A monitor mode change can shift the desktop coordinates of adjacent outputs.
      // Release their fullscreen windows before SDL recalculates its display bounds.
      for I := 0 to High(DisplayOutputs) do
        if (I <> Primary) and (DisplayOutputs[I].Window <> nil) then
          SetWindowMode(DisplayOutputs[I].Window, I, Mode_Windowed, false);
    SetWindowMode(Screen, Primary, CurrentWindowMode, true);
    if RepositionAuxiliary then
    begin
      SDL_PumpEvents;
      for I := 0 to High(DisplayOutputs) do
        if (I <> Primary) and (DisplayOutputs[I].Window <> nil) then
          SetWindowMode(DisplayOutputs[I].Window, I, CurrentWindowMode, false);
      SDL_RaiseWindow(Screen);
    end;
    OnWindowResized;
  end;
end;

procedure UpdateVideoMode;
begin
  case Ini.FullScreen of
    1: SetVideoMode(Mode_Fullscreen);
    2: SetVideoMode(Mode_Borderless);
    else SetVideoMode(Mode_Windowed);
  end;
end;

procedure SetVideoMode(Mode: FullscreenModes);
var
  I: integer;
begin
  if Mode = CurrentWindowMode then Exit;
  if CurrentWindowMode = Mode_Windowed then
    SDL_GetWindowSize(Screen, @WindowedW, @WindowedH);
  CurrentWindowMode := Mode;
  for I := 0 to High(DisplayOutputs) do
    if DisplayOutputs[I].Window <> nil then
      SetWindowMode(DisplayOutputs[I].Window, I, Mode, I = ViewOutput[drPlayer1]);
  if Mode = Mode_Windowed then SDL_SetWindowSize(Screen, WindowedW, WindowedH);
  OnWindowResized;
end;

function SwitchVideoMode(Mode: FullscreenModes): FullscreenModes;
begin
  if CurrentWindowMode = Mode_Windowed then
  begin
    if Mode = Mode_Fullscreen then
      Ini.SelectDesktopFullscreenResolution(ViewOutput[drPlayer1]);
    SetVideoMode(Mode);
  end
  else SetVideoMode(Mode_Windowed);
  Result := CurrentWindowMode;
end;

procedure RestorePrimaryDisplayMetrics;
begin
  ReadDrawableSize(Screen);
end;

procedure OnWindowResized;
begin
  RestorePrimaryDisplayMetrics;
  if Assigned(Display) then Display.OnWindowResized;
end;

procedure CalculateScreenMetrics;
begin
  PixelW := RenderW / ScreenW;
  PixelH := RenderH / ScreenH;
  VertexW := ScreenW / RenderW;
  VertexH := ScreenH / RenderH;
  UpdateUIScaleState(RenderW, RenderH, ScreenW, ScreenH);
end;

procedure LoadLoadingScreen;
begin
  ScreenLoading := TScreenLoading.Create;
  ScreenLoading.OnShow;
  Display.CurrentScreen := @ScreenLoading;
  Display.Draw;
end;

procedure LoadScreens(Title: string);
  procedure SetLoadingTitle(const Value: string);
  const
    MaxLoadingStatusLength = 25;
  var
    Event: TSDL_Event;
    LoadingStatus: string;
  begin
    SDL_SetWindowTitle(Screen, PChar(Title + ' - ' + Value));
    Log.LogDebug(Value, 'UGraphic.LoadScreens');
    if Assigned(ScreenLoading) then
    begin
      LoadingStatus := Value;
      if Length(LoadingStatus) > MaxLoadingStatusLength then
        LoadingStatus := Copy(LoadingStatus, 1, MaxLoadingStatusLength - 3) + '...';
      ScreenLoading.SetStatus(LoadingStatus);
    end;
    while SDL_PollEvent(@Event) <> 0 do
      ;
  end;

begin
  // Theme/language reloads must retain the executable-aware startup title.
  if Log.Title <> '' then Title := Log.Title;
  SetLoadingTitle('Loading ScreenMain & ScreenName');
  ScreenMain :=             TScreenMain.Create;
  ScreenName :=             TScreenName.Create;
  SetLoadingTitle('Loading ScreenSong');
  ScreenSong :=             TScreenSong.Create;
  ScreenContinuousPlayback := TScreenContinuousPlayback.Create;
  SetLoadingTitle('Loading ScreenSongMenu');

  ScreenSongMenu :=             TScreenSongMenu.Create;
  ScreenHighScores :=       TScreenHighScores.Create;
  SetLoadingTitle('Loading ScreenOptions & ScreenOptionsGame');
  ScreenOptions :=          TScreenOptions.Create;
  ScreenOptionsGame :=      TScreenOptionsGame.Create;
  SetLoadingTitle('Loading ScreenOptionsGraphics & ScreenOptionsSound & ScreenOptionsInput');
  ScreenOptionsGraphics  :=  TScreenOptionsGraphics.Create;
  ScreenOptionsSound    :=     TScreenOptionsSound.Create;
  ScreenOptionsInput    :=     TScreenOptionsInput.Create;
  SetLoadingTitle('Loading ScreenOptionsLyrics & ScreenOptionsThemes');
  ScreenOptionsLyrics   :=    TScreenOptionsLyrics.Create;
  ScreenOptionsThemes   :=    TScreenOptionsThemes.Create;
  SetLoadingTitle('Loading ScreenOptionsRecord & ScreenOptionsAdvanced');
  ScreenOptionsRecord   :=    TScreenOptionsRecord.Create;
  SetLoadingTitle('Loading ScreenOptionsAdvanced');
  ScreenOptionsAdvanced :=    TScreenOptionsAdvanced.Create;
  SetLoadingTitle('Loading ScreenOptionsNetwork');
  ScreenOptionsNetwork :=    TScreenOptionsNetwork.Create;
  SetLoadingTitle('Loading ScreenOptionsWebCam');
  ScreenOptionsWebcam  :=    TScreenOptionsWebcam.Create;
  SetLoadingTitle('Loading ScreenEditSub');
  ScreenEditSub :=          TScreenEditSub.Create;
  SetLoadingTitle('Loading ScreenAbout');
  ScreenAbout :=             TScreenAbout.Create;
  Log.BenchmarkEnd(3); Log.LogBenchmark('====> Screen About', 3); Log.BenchmarkStart(3);
  //ScreenSingModi :=         TScreenSingModi.Create;
  //Log.BenchmarkEnd(3); Log.LogBenchmark('====> Screen Sing with Modi support', 3); Log.BenchmarkStart(3);
  ScreenSongJumpto :=         TScreenSongJumpto.Create;
  SetLoadingTitle('Loading ScreenPopupCheck & ScreenPopupError & ScreenPopupHelp');
  ScreenPopupCheck := TScreenPopupCheck.Create;
  ScreenPopupError := TScreenPopupError.Create;
  ScreenPopupHelp  := TScreenPopupHelp.Create;
  SetLoadingTitle('Loading ScreenPopupInfo & ScreenScoreX & ScreenPartyNewRound');
  ScreenPopupInfo := TScreenPopupInfo.Create;
  ScreenPopupInsertUser := TScreenPopupInsertUser.Create;
  ScreenPopupSendScore := TScreenPopupSendScore.Create;
  ScreenPopupScoreDownload := TScreenPopupScoreDownload.Create;
  ScreenPartyNewRound :=    TScreenPartyNewRound.Create;
  SetLoadingTitle('Loading ScreenPartyScore & ScreenPartyWin');
  ScreenPartyScore :=       TScreenPartyScore.Create;
  ScreenPartyWin :=         TScreenPartyWin.Create;
  SetLoadingTitle('Loading ScreenPartyOptions & ScreenPartyPlayer');
  ScreenPartyOptions :=     TScreenPartyOptions.Create;
  ScreenPartyPlayer :=      TScreenPartyPlayer.Create;
  SetLoadingTitle('Loading ScreenPartyRounds & ScreenTournamentX & ScreenStatMain');
  ScreenPartyRounds :=      TScreenPartyRounds.Create;
  ScreenPartyTournamentRounds :=      TScreenPartyTournamentRounds.Create;
  ScreenPartyTournamentPlayer :=      TScreenPartyTournamentPlayer.Create;
  ScreenPartyTournamentOptions :=      TScreenPartyTournamentOptions.Create;
  ScreenPartyTournamentWin :=      TScreenPartyTournamentWin.Create;
  ScreenStatMain :=         TScreenStatMain.Create;
  SetLoadingTitle('Loading ScreenStatDetail');
  ScreenStatDetail :=       TScreenStatDetail.Create;
  SDL_SetWindowTitle(Screen, PChar(Title));
end;

procedure UnloadScreens;
begin
  // Release cached video textures while the renderer and GL context still exist.
  ClearMenuVideoCache(true);
  FreeAndNil(ScreenMain);
  FreeAndNil(ScreenName);
  FreeAndNil(ScreenContinuousPlayback);
  FreeAndNil(ScreenSong);
  //ScreenSing.Free;
  FreeAndNil(ScreenScore);
  FreeAndNil(ScreenOptions);
  FreeAndNil(ScreenOptionsGame);
  FreeAndNil(ScreenOptionsGraphics);
  FreeAndNil(ScreenOptionsSound);
  FreeAndNil(ScreenOptionsInput);
  FreeAndNil(ScreenOptionsLyrics);
  FreeAndNil(ScreenOptionsThemes);
  FreeAndNil(ScreenOptionsRecord);
  FreeAndNil(ScreenOptionsAdvanced);
  FreeAndNil(ScreenOptionsNetwork);
  FreeAndNil(ScreenOptionsWebcam);
  FreeAndNil(ScreenEditSub);
  FreeAndNil(ScreenHighScores);
  FreeAndNil(ScreenAbout);
  //ScreenSingModi.Free;
  FreeAndNil(ScreenSongMenu);
  FreeAndNil(ScreenSongJumpto);
  FreeAndNil(ScreenPopupCheck);
  FreeAndNil(ScreenPopupError);
  FreeAndNil(ScreenPopupInfo);
  FreeAndNil(ScreenPopupInsertUser);
  FreeAndNil(ScreenPopupSendScore);
  FreeAndNil(ScreenPopupScoreDownload);
  FreeAndNil(ScreenPartyNewRound);
  FreeAndNil(ScreenPartyScore);
  FreeAndNil(ScreenPartyWin);
  FreeAndNil(ScreenPartyOptions);
  FreeAndNil(ScreenPartyPlayer);
  FreeAndNil(ScreenPartyRounds);
  FreeAndNil(ScreenPartyTournamentRounds);
  FreeAndNil(ScreenPartyTournamentPlayer);
  FreeAndNil(ScreenPartyTournamentOptions);
  FreeAndNil(ScreenPartyTournamentWin);
  FreeAndNil(ScreenStatMain);
  FreeAndNil(ScreenStatDetail);
  UnloadSingScreenTextures;
end;

end.
