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
 *}

{ The surfaces that the program draws itself.

  Every picture that a skin can set in [Textures] has a name, for example "Button" or
  "LyricBar". If the skin sets no picture for a name, the program draws the element on
  the graphics card as defined in this table: glass with blur, round corners, light
  edges, shadows. A skin can still replace every element with its own picture.

  A theme switches this on with "Renderer=Material" in its section [Theme].
  Themes without this line look the same as before. }

unit UMaterial;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UPath;

type
  TMaterialKind = (
    mkPlain,      // ordinary picture
    mkGlass,     // glass panel
    mkPicture,   // picture with round corners and light edge
    mkNote,      // open note
    mkSung,      // sung note
    mkGlow,      // soft glow
    mkBackdrop,  // picture as a large blurred background
    mkHidden     // not drawn
  );

  TMaterial = record
    Kind:   TMaterialKind;
    Radius: single;   // corner radius on the 600 raster, below 0: semicircle
    Bevel:  single;   // width of the light edge, below 0: striped (rap)
    Blur:   single;   // blur of the background, 0..6
    Gloss:  single;   // gloss, 0..1
    Shadow: single;   // width of the shadow, 0 = none
    Glow:   single;   // own glow, 0..1
    Alpha:  single;   // opacity, multiplied with that of the element
  end;

const
  NO_MATERIAL: TMaterial = (Kind: mkPlain; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1);
  MAT_COVER:   TMaterial = (Kind: mkPicture; Radius: 14; Bevel: 9; Blur: 0; Gloss: 0.55; Shadow: 20; Glow: 0; Alpha: 1);
  MAT_THUMB:   TMaterial = (Kind: mkPicture; Radius: 7; Bevel: 4; Blur: 0; Gloss: 0.4; Shadow: 8; Glow: 0; Alpha: 1);
  MAT_FACE:    TMaterial = (Kind: mkPicture; Radius: -1; Bevel: 6; Blur: 0; Gloss: 0.5; Shadow: 12; Glow: 0; Alpha: 1);
  MAT_PICTURE: TMaterial = (Kind: mkPicture; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 26; Glow: 0; Alpha: 1);
  MAT_BACKDROP: TMaterial = (Kind: mkBackdrop; Radius: 0; Bevel: 0; Blur: 0.09; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1);
  MAT_LANE:    TMaterial = (Kind: mkGlass; Radius: 20; Bevel: 12; Blur: 3.2; Gloss: 0.5; Shadow: 18; Glow: 0; Alpha: 1);

var
  // true if the selected theme uses the surfaces drawn by the program
  MaterialsActive: boolean = false;

  // Light colors of the stage, a skin can set them in the section [Light]:
  // Color1=255 148 56 to Color4
  LightColors: array[0..3, 0..2] of single;

const
  // incandescent, petrol, ember, turquoise
  HOUSE_LIGHT: array[0..3, 0..2] of single = ((1.00, 0.58, 0.22), (0.10, 0.45, 0.62), (0.95, 0.30, 0.16), (0.25, 0.68, 0.80));

{ Finds the surface for a picture name of the skin }
function FindMaterial(const Name: string; out Mat: TMaterial): boolean;

{ Marks picture names without a file on their way from the skin to the renderer }
function MaterialPath(const Name: string): IPath;
function MaterialOfPath(const Path: IPath; out Mat: TMaterial): boolean;

implementation

uses
  SysUtils;

const
  PREFIX = 'material-';

type
  TEntry = record
    Name: string;
    Mat:  TMaterial;
  end;

const
  TABLE: array[0..115] of TEntry = (
    (Name: 'Button'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 9; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'ButtonF'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 9; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'Kachel'; Mat: (Kind: mkGlass; Radius: 20; Bevel: 14; Blur: 4; Gloss: 0.9; Shadow: 24; Glow: 0; Alpha: 1)),
    (Name: 'KSingen'; Mat: (Kind: mkGlass; Radius: 20; Bevel: 14; Blur: 4; Gloss: 0.9; Shadow: 24; Glow: 0; Alpha: 1)),
    (Name: 'KParty'; Mat: (Kind: mkGlass; Radius: 20; Bevel: 14; Blur: 4; Gloss: 0.9; Shadow: 24; Glow: 0; Alpha: 1)),
    (Name: 'KJukebox'; Mat: (Kind: mkGlass; Radius: 20; Bevel: 14; Blur: 4; Gloss: 0.9; Shadow: 24; Glow: 0; Alpha: 1)),
    (Name: 'MainBar'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'SelectBG'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'SongSelection1'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 11; Blur: 4.4; Gloss: 0.8; Shadow: 20; Glow: 0; Alpha: 1)),
    (Name: 'SongSelection1W'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 11; Blur: 4.4; Gloss: 0.8; Shadow: 20; Glow: 0; Alpha: 1)),
    (Name: 'SongSelection2'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 11; Blur: 4.4; Gloss: 0.8; Shadow: 20; Glow: 0; Alpha: 1)),
    (Name: 'SongSelection2W'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 11; Blur: 4.4; Gloss: 0.8; Shadow: 20; Glow: 0; Alpha: 1)),
    (Name: 'SongSelection3'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 11; Blur: 4.4; Gloss: 0.8; Shadow: 20; Glow: 0; Alpha: 1)),
    (Name: 'SongSelection4'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 11; Blur: 4.4; Gloss: 0.8; Shadow: 20; Glow: 0; Alpha: 1)),
    (Name: 'SongSelection5'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 11; Blur: 4.4; Gloss: 0.8; Shadow: 20; Glow: 0; Alpha: 1)),
    (Name: 'Leiste1'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'Leiste2'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'LyricBar'; Mat: (Kind: mkGlass; Radius: 20; Bevel: 12; Blur: 4.6; Gloss: 0.6; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'LyricBarDuet'; Mat: (Kind: mkGlass; Radius: 20; Bevel: 12; Blur: 4.6; Gloss: 0.6; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'SongName'; Mat: (Kind: mkGlass; Radius: 20; Bevel: 12; Blur: 4.6; Gloss: 0.6; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'TimeBar1'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 5; Blur: 4; Gloss: 0.6; Shadow: 6; Glow: 0; Alpha: 1)),
    (Name: 'JukeboxTimeBar1'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 5; Blur: 4; Gloss: 0.6; Shadow: 6; Glow: 0; Alpha: 1)),
    (Name: 'TimeBar'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 3; Blur: 0; Gloss: 0.9; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'JukeboxTimeBar'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 3; Blur: 0; Gloss: 0.9; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'ScoreBG'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 3; Gloss: 0.9; Shadow: 10; Glow: 0.85; Alpha: 1)),
    (Name: 'SingBarBack'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 4; Blur: 3; Gloss: 0.6; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'SingBarBar'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 4; Blur: 0; Gloss: 0.9; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'ProgressBar'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 4; Blur: 0; Gloss: 0.9; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'SingBarFront'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'LineBonusBack'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 9; Blur: 3; Gloss: 1; Shadow: 16; Glow: 0.75; Alpha: 1)),
    (Name: 'SongDuetSinger'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 10; Glow: 0.35; Alpha: 1)),
    (Name: 'SongDuetSinger2'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 10; Glow: 0.35; Alpha: 1)),
    (Name: 'SongDuetSinger3'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 10; Glow: 0.35; Alpha: 1)),
    (Name: 'LyricHelpBar'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 7; Blur: 1; Gloss: 1; Shadow: 14; Glow: 1; Alpha: 1)),
    (Name: 'P'; Mat: (Kind: mkGlass; Radius: 9; Bevel: 6; Blur: 3; Gloss: 0.7; Shadow: 8; Glow: 0.4; Alpha: 1)),
    (Name: 'PlayerNumberBox'; Mat: (Kind: mkGlass; Radius: 9; Bevel: 6; Blur: 3; Gloss: 0.7; Shadow: 8; Glow: 0.4; Alpha: 1)),
    (Name: 'PlayerNumberBoxW'; Mat: (Kind: mkGlass; Radius: 9; Bevel: 6; Blur: 3; Gloss: 0.7; Shadow: 8; Glow: 0.4; Alpha: 1)),
    (Name: 'AvatarFrame'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.9; Shadow: 14; Glow: 0.25; Alpha: 1)),
    (Name: 'AvatarFrame2'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.9; Shadow: 14; Glow: 0.25; Alpha: 1)),
    (Name: 'SelectFrame'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.9; Shadow: 14; Glow: 0.25; Alpha: 1)),
    (Name: 'ScoreBox'; Mat: (Kind: mkGlass; Radius: 18; Bevel: 12; Blur: 4.4; Gloss: 0.7; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'ScoreGlassBox'; Mat: (Kind: mkGlass; Radius: 18; Bevel: 12; Blur: 4.4; Gloss: 0.7; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'StatMainBG2'; Mat: (Kind: mkGlass; Radius: 18; Bevel: 12; Blur: 4.4; Gloss: 0.7; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'StatMainBG2W'; Mat: (Kind: mkGlass; Radius: 18; Bevel: 12; Blur: 4.4; Gloss: 0.7; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'StatDetailBG1'; Mat: (Kind: mkGlass; Radius: 18; Bevel: 12; Blur: 4.4; Gloss: 0.7; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'StatDetailBG1W'; Mat: (Kind: mkGlass; Radius: 18; Bevel: 12; Blur: 4.4; Gloss: 0.7; Shadow: 18; Glow: 0; Alpha: 1)),
    (Name: 'ScoreLevel'; Mat: (Kind: mkGlass; Radius: 5; Bevel: 6; Blur: 1; Gloss: 1; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'ScoreLevel_Dark'; Mat: (Kind: mkGlass; Radius: 5; Bevel: 6; Blur: 1; Gloss: 1; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'ScoreLevel_Light'; Mat: (Kind: mkGlass; Radius: 5; Bevel: 6; Blur: 1; Gloss: 1; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'ScoreLevel_Lightest'; Mat: (Kind: mkGlass; Radius: 5; Bevel: 6; Blur: 1; Gloss: 1; Shadow: 0; Glow: 1; Alpha: 1)),
    (Name: 'ScoreLevelRound'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'ScoreLevel_Dark_Round'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'ScoreLevel_Light_Round'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'ScoreLevel_Lightest_Round'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'ScoreEndCap'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'ScoreLine'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'ScoreBar_box_lightest'; Mat: (Kind: mkGlass; Radius: 4; Bevel: 4; Blur: 1; Gloss: 1; Shadow: 4; Glow: 1; Alpha: 1)),
    (Name: 'ScoreBar_box_light'; Mat: (Kind: mkGlass; Radius: 4; Bevel: 4; Blur: 1; Gloss: 1; Shadow: 4; Glow: 1; Alpha: 1)),
    (Name: 'ScoreBar_box_dark'; Mat: (Kind: mkGlass; Radius: 4; Bevel: 4; Blur: 1; Gloss: 1; Shadow: 4; Glow: 1; Alpha: 1)),
    (Name: 'ButtonSendScore'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'PopUpBG'; Mat: (Kind: mkGlass; Radius: 22; Bevel: 14; Blur: 5; Gloss: 0.8; Shadow: 34; Glow: 0; Alpha: 1)),
    (Name: 'interface_dialog_background'; Mat: (Kind: mkGlass; Radius: 22; Bevel: 14; Blur: 5; Gloss: 0.8; Shadow: 34; Glow: 0; Alpha: 1)),
    (Name: 'interface_dialog_background2'; Mat: (Kind: mkGlass; Radius: 22; Bevel: 14; Blur: 5; Gloss: 0.8; Shadow: 34; Glow: 0; Alpha: 1)),
    (Name: 'interface_dialog_backgroundtop'; Mat: (Kind: mkGlass; Radius: 22; Bevel: 14; Blur: 5; Gloss: 0.8; Shadow: 34; Glow: 0; Alpha: 1)),
    (Name: 'interface_dialog_backgroundtop2'; Mat: (Kind: mkGlass; Radius: 22; Bevel: 14; Blur: 5; Gloss: 0.8; Shadow: 34; Glow: 0; Alpha: 1)),
    (Name: 'SongMenuBG'; Mat: (Kind: mkGlass; Radius: 22; Bevel: 14; Blur: 5; Gloss: 0.8; Shadow: 34; Glow: 0; Alpha: 1)),
    (Name: 'JumpToBG'; Mat: (Kind: mkGlass; Radius: 22; Bevel: 14; Blur: 5; Gloss: 0.8; Shadow: 34; Glow: 0; Alpha: 1)),
    (Name: 'PopUpFG'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'StatMainBG1'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'StatMainBG1W'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'StatMainBG3'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'StatMainBG3W'; Mat: (Kind: mkHidden; Radius: 0; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'SongMenuSelectBG'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 8; Glow: 0; Alpha: 1)),
    (Name: 'interface_selectbg_search'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 8; Glow: 0; Alpha: 1)),
    (Name: 'SongMessage'; Mat: (Kind: mkGlass; Radius: -1; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 8; Glow: 0; Alpha: 1)),
    (Name: 'PartyPlayerButton'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyTeamButton1'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyTeamButton2'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyTeamButton3'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyTeamButton4'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyTeamButton5'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.8; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG1'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG1W'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG2'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG2W'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG3'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG3W'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG4'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyRoundBG4W'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyScoreBG1'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyScoreBG1W'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyScoreBG2'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyScoreBG2W'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'PartyPlayerSelectBG'; Mat: (Kind: mkGlass; Radius: 12; Bevel: 8; Blur: 4; Gloss: 0.7; Shadow: 12; Glow: 0; Alpha: 1)),
    (Name: 'JukeboxSongListBackground'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 10; Blur: 4.4; Gloss: 0.7; Shadow: 16; Glow: 0; Alpha: 1)),
    (Name: 'JukeboxSongOptionsBackground'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 10; Blur: 4.4; Gloss: 0.7; Shadow: 16; Glow: 0; Alpha: 1)),
    (Name: 'JukeboxCurrentSongBackground'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 10; Blur: 4.4; Gloss: 0.7; Shadow: 16; Glow: 0; Alpha: 1)),
    (Name: 'JukeboxSongMenuTimeBar'; Mat: (Kind: mkGlass; Radius: 16; Bevel: 10; Blur: 4.4; Gloss: 0.7; Shadow: 16; Glow: 0; Alpha: 1)),
    (Name: 'GrayLeft'; Mat: (Kind: mkSung; Radius: -1; Bevel: 8; Blur: 2; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'GrayMid'; Mat: (Kind: mkSung; Radius: -1; Bevel: 8; Blur: 2; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'GrayRight'; Mat: (Kind: mkSung; Radius: -1; Bevel: 8; Blur: 2; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'GrayLeftRap'; Mat: (Kind: mkSung; Radius: -1; Bevel: -8; Blur: 2; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'GrayMidRap'; Mat: (Kind: mkSung; Radius: -1; Bevel: -8; Blur: 2; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'GrayRightRap'; Mat: (Kind: mkSung; Radius: -1; Bevel: -8; Blur: 2; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'NotePlainLeft'; Mat: (Kind: mkNote; Radius: -1; Bevel: 8; Blur: 2.5; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'NotePlainMid'; Mat: (Kind: mkNote; Radius: -1; Bevel: 8; Blur: 2.5; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'NotePlainRight'; Mat: (Kind: mkNote; Radius: -1; Bevel: 8; Blur: 2.5; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'NotePlainLeftRap'; Mat: (Kind: mkNote; Radius: -1; Bevel: -8; Blur: 2.5; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'NotePlainMidRap'; Mat: (Kind: mkNote; Radius: -1; Bevel: -8; Blur: 2.5; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'NotePlainRightRap'; Mat: (Kind: mkNote; Radius: -1; Bevel: -8; Blur: 2.5; Gloss: 1; Shadow: 0; Glow: 0; Alpha: 1)),
    (Name: 'NoteBGLeft'; Mat: (Kind: mkGlow; Radius: -1; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'NoteBGMid'; Mat: (Kind: mkGlow; Radius: -1; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'NoteBGRight'; Mat: (Kind: mkGlow; Radius: -1; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'NoteBGLeftRap'; Mat: (Kind: mkGlow; Radius: -1; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'NoteBGMidRap'; Mat: (Kind: mkGlow; Radius: -1; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 10; Glow: 0; Alpha: 1)),
    (Name: 'NoteBGRightRap'; Mat: (Kind: mkGlow; Radius: -1; Bevel: 0; Blur: 0; Gloss: 0; Shadow: 10; Glow: 0; Alpha: 1))
  );

function FindMaterial(const Name: string; out Mat: TMaterial): boolean;
var
  I: integer;
begin
  for I := Low(TABLE) to High(TABLE) do
    if CompareText(TABLE[I].Name, Name) = 0 then
    begin
      Mat := TABLE[I].Mat;
      Exit(true);
    end;
  Mat := NO_MATERIAL;
  Result := false;
end;

function MaterialPath(const Name: string): IPath;
begin
  Result := Path(PREFIX + Name);
end;

function MaterialOfPath(const Path: IPath; out Mat: TMaterial): boolean;
var
  S: string;
begin
  Mat := NO_MATERIAL;
  Result := false;
  if (Path = nil) or Path.IsUnset then
    Exit;
  S := Path.ToNative;
  if Copy(S, 1, Length(PREFIX)) = PREFIX then
    Result := FindMaterial(Copy(S, Length(PREFIX) + 1, Length(S)), Mat);
end;

initialization
  Move(HOUSE_LIGHT, LightColors, SizeOf(LightColors));

end.
