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
 * $URL: https://ultrastardx.svn.sourceforge.net/svnroot/ultrastardx/trunk/src/screens/UScreenName.pas $
 * $Id: UScreenName.pas 1939 2009-11-09 00:27:55Z s_alexander $
 *}

unit UScreenName;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UCommon,
  UAvatars,
  UDisplay,
  UFiles,
  UIni,
  UMenu,
  UMusic,
  UNote,
  UScreenScore,
  UScreenSingController,
  UScreenHighScores,
  UThemes,
  UPath,
  URenderer,
  SysUtils,
  sdl2,
  md5;

const
  TemplateCount = 12;   // F1..F12
  TemplateTop   = 304;  // position of the template list (800x600 raster)
  TemplateRow   = 38;
  TemplateLeftX = 14;
  TemplateRightX = 662;
  TemplateW     = 126;

type
  TNameMode = (nmCards, nmFaces, nmCamera, nmEdit);
  TNameHit = record
    K, I: integer;
    X1, Y1, X2, Y2: single;
  end;

  TScreenName = class(TMenu)
    private
      PlayersCount:  cardinal;
      PlayerAvatar:  cardinal;
      PlayerName:    cardinal;
      PlayerColor:   cardinal;
      PlayerSelect:  cardinal;
      PlayerSelectLevel: cardinal;

      CountIndex:   integer;
      PlayerIndex:  integer;
      ColorIndex:   integer;
      LevelIndex:   integer;

      PlayerAvatarIID: integer; // interaction ID

      AvatarCurrent: real;
      AvatarTarget:  integer;

      NumVisibleAvatars:      integer;
      DistanceVisibleAvatars: integer;

      isScrolling: boolean;   // true if avatar flow is about to move

      PlayerCurrent:       array [0..UIni.IMaxPlayerCount-1] of integer;
      PlayerCurrentText:   array [0..UIni.IMaxPlayerCount-1] of integer;
      PlayerCurrentAvatar: array [0..UIni.IMaxPlayerCount-1] of integer;

      PlayerNames:   array [0..UIni.IMaxPlayerCount-1] of UTF8String;
      PlayerAvatars: array [0..UIni.IMaxPlayerCount-1] of integer;
      PlayerLevel:   array [0..UIni.IMaxPlayerCount-1] of integer;

      APlayerColor: array of integer;

      PlayerAvatarButton: array of integer;

      // list of the templates F1..F12, left and right of the avatars
      TemplateStatic: array [0..TemplateCount-1] of integer;
      TemplateText:   array [0..TemplateCount-1] of integer;

      TemplateShown:  array [0..TemplateCount-1] of integer; // avatar currently shown, -1 = none yet

      procedure ApplyTemplate(Index: integer);
      procedure StoreTemplate(Index: integer);
      procedure RefreshTemplates;

    private // modern view, see UScreenName_Modern.inc
      Mode:       TNameMode;
      Row, Col:   integer;
      FreshName:  boolean;
      FaceSel:    integer;
      ShowTick:   cardinal;
      CameraTick: cardinal;
      ShotTick:   cardinal;
      FlashTick:  cardinal;
      ShotDone:   boolean;
      ShotData:   array of byte;
      ShotW, ShotH, ShotStride: integer;
      Hits:       array of TNameHit;
      Lift, CardX: array [0..UIni.IMaxPlayerCount-1] of single;
      ActLit:     array [0..5] of single;
      FavLit:     array of single;
      FavFirst:   integer;   // first visible place of the player list
      FavShift:   single;    // the same, sliding
      FavHover:   integer;   // place below the mouse, -1 = none

      // add and edit players
      Editing:    boolean;
      EditIndex:  integer;   // place in the player list, -1 = new player
      EditPlace:  integer;   // wanted place, 0..11 = F1..F12
      EditAvatar: integer;
      EditFocus:  integer;
      EditSure:   boolean;
      EditName:   UTF8String;
      EditLit:    array [0..6] of single;


      function FaceTexture(Avatar: integer): TTexture;
      procedure Hit(Kind, Index: integer; X, Y, W, H: single);
      procedure ModernShow;
      procedure SetRow(NewRow: integer);
      procedure StepRow(Delta: integer);
      procedure StepLevel(Index, Delta: integer);
      procedure SetFace(Avatar: integer);
      procedure Celebrate(Index: integer);
      procedure AddFace(const FileName: IPath);
      procedure OpenCamera;
      procedure CloseCamera;
      procedure DoAction(Action: integer);
      procedure UseTemplate(Index: integer);

      // player list: places 0..11 are the templates F1..F12, any number may follow
      function BookCount: integer;
      function BookName(Index: integer): UTF8String;
      function BookAvatar(Index: integer): integer;
      function BookFind(const Name: UTF8String): integer;
      procedure BookSet(Index: integer; const Name, Avatar: UTF8String);
      function BookFree: integer;
      function WhoName: UTF8String;
      function WhoColor: TRGB;
      procedure Focus;
      procedure OpenEdit(Index, Place: integer);
      procedure CloseEdit;
      procedure SaveEdit;
      procedure DeleteEdit;
      procedure EditKey(PressedKey: cardinal; CharCode: UCS4Char);
      procedure DrawEdit;
      function ModernKey(PressedKey: cardinal; CharCode: UCS4Char): boolean;
      function ModernMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
      procedure DrawCards(Age: single);
      procedure DrawActions(Age: single);
      procedure DrawFavorites(Age: single);
      procedure DrawFaces;
      procedure DrawCamera;
      function DrawModern: boolean;

    public
      procedure TakeFile(const FileName: IPath);
      { Face of a player from the player list, nil if unknown }
      function FaceOf(const Name: UTF8String): TTexture;

    public
      Goto_SingScreen: boolean; //If true then next Screen in SingScreen
      
      constructor Create; override;
      function ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; out SuppressKey: boolean): boolean; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean; override;
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;

      procedure OnShow; override;
      function Draw: boolean; override;

      procedure SetAvatarScroll;
      procedure SelectNext;
      procedure SelectPrev;

      procedure PlayerColorButton(K: integer);
      function NoRepeatColors(ColorP: integer; Interaction: integer; Pos: integer):integer;
      procedure RefreshPlayers();
      procedure RefreshProfile();
      procedure RefreshColor();

      procedure ChangeSelectPlayerPosition(Player: integer);

      procedure GenerateAvatars();
      procedure SetPlayerAvatar(Player: integer);
      procedure LoadPlayersFromIni(LoadAvatars: boolean = true);

      // a phone brings name and avatar for a position (see UUsdxPhone)
      procedure HandySpieler(Player: integer; const PName, AvatarMD5: UTF8String);
      function HandyAnzahl(): integer; // number of players currently selected
      procedure HandyStand(Player: integer; out PName, AvatarMD5: UTF8String); // who stands on a card at the moment
  end;

var
  Num: array[0..UIni.IMaxPlayerCount-1]of integer;

const
  ID='ID_010';   //for help system

implementation

uses

  UGraphic,
  UHandyAnzeige,
  UUsdxPhone,
  UHelp,
  ULanguage,
  ULog,
  UMain,
  UMenuButton,
  UMaterial,
  UPaint,
  UPhoto,
  UStage,
  UWebcam,
  USkins,
  USongs,
  UTime,
  UUnicodeUtils,
  Math;

{$I UScreenName_Modern.inc}

function TScreenName.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  I: integer;
  Btn: integer;
begin
  Result := true;

  if MaterialsActive then
  begin
    X := Round((X / (ScreenW / Screens)) * RenderW);
    if (X > RenderW) then
      X := X - RenderW;
    Exit(ModernMouse(MouseButton, BtnDown, X, Round((Y / ScreenH) * RenderH)));
  end;

  inherited ParseMouse(MouseButton, BtnDown, X, Y);
  SetTextInput(Button[PlayerName].Selected);

  // transfer mousecords to the 800x600 raster we use to draw
  X := Round((X / (ScreenW / Screens)) * RenderW);
  if (X > RenderW) then
    X := X - RenderW;
  Y := Round((Y / ScreenH) * RenderH);

  if (BtnDown) then
  begin
     //if RightMbESC is set, send ESC keypress
    if RightMbESC and (MouseButton = SDL_BUTTON_RIGHT) then
      Result:=ParseInput(SDLK_ESCAPE, 0, true);

    //scrolling avatars with mousewheel
    if (MouseButton = SDL_BUTTON_WHEELDOWN) then
    begin
      if (Interaction = PlayerAvatarIID) then
        ParseInput(SDLK_RIGHT, 0, true);
    end
    else if (MouseButton = SDL_BUTTON_WHEELUP) then
    begin
      if (Interaction = PlayerAvatarIID) then
        ParseInput(SDLK_LEFT, 0, true);
    end
    else
    begin
      // click avatars
      // 1st left
      Btn := AvatarTarget - 2;
      if (Btn < 0) then
        Btn := High(AvatarsList);

      if InRegion(X, Y, Button[PlayerAvatarButton[Btn]].GetMouseOverArea) then
      begin
        Interaction := 2;

        ParseInput(SDLK_LEFT, 0, true);
        ParseInput(SDLK_LEFT, 0, true);
      end;

      // 2nd left
      Btn := AvatarTarget - 1;
      if (Btn < 0) then
        Btn := High(AvatarsList);

      if InRegion(X, Y, Button[PlayerAvatarButton[Btn]].GetMouseOverArea) then
      begin
        Interaction := 2;

        ParseInput(SDLK_LEFT, 0, true);
      end;

      // 1st right
      Btn := AvatarTarget + 1;
      if (Btn > High(AvatarsList)) then
        Btn := 0;

      if InRegion(X, Y, Button[PlayerAvatarButton[Btn]].GetMouseOverArea) then
      begin
        Interaction := 2;

        ParseInput(SDLK_RIGHT, 0, true);
      end;

      // 2nd right
      Btn := AvatarTarget + 2;
      if (Btn > High(AvatarsList)) then
        Btn := 0;

      if InRegion(X, Y, Button[PlayerAvatarButton[Btn]].GetMouseOverArea) then
      begin
        Interaction := 2;

        ParseInput(SDLK_RIGHT, 0, true);
        ParseInput(SDLK_RIGHT, 0, true);
      end;

      // click on a template (F1..F12)
      if (MouseButton = SDL_BUTTON_LEFT) then
        for I := 0 to TemplateCount-1 do
          if (Text[TemplateText[I]].Visible) and
             (X >= TemplateLeftX + (I div 6) * (TemplateRightX - TemplateLeftX)) and
             (X <= TemplateLeftX + (I div 6) * (TemplateRightX - TemplateLeftX) + TemplateW) and
             (Y >= TemplateTop + (I mod 6) * TemplateRow) and
             (Y < TemplateTop + (I mod 6 + 1) * TemplateRow) then
          begin
            ApplyTemplate(I);
            Exit;
          end;

      // click for change player profile
      for I := 0 to 5 do
      begin
        if Statics[PlayerCurrent[I]].Visible and InRegion(X, Y, Statics[PlayerCurrent[I]].GetMouseOverArea) then
        begin
          PlayerIndex := I;

          RefreshProfile();

          isScrolling := true;
          AvatarTarget := PlayerAvatars[PlayerIndex];
        end;
      end;
    end;
  end;
end;

function TScreenName.ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; out SuppressKey: boolean): boolean;
begin
  Result := inherited;
  // only suppress special keys for now
  case PressedKey of
    // Templates for Names Mod
    SDLK_F1, SDLK_F2, SDLK_F3, SDLK_F4, SDLK_F5, SDLK_F6, SDLK_F7, SDLK_F8, SDLK_F9, SDLK_F10, SDLK_F11, SDLK_F12:
     // templates work on the whole screen, not only while the name is selected
     SuppressKey := true;
  end;
end;

function TScreenName.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean): boolean;
  var
    I, J: integer;
    SDL_ModState: word;

  procedure HandleNameTemplate(const index: integer);
  begin
    // Shift (or Alt, legacy key combination) saves, otherwise the template is applied
    if (SDL_ModState = KMOD_LSHIFT) or (SDL_ModState = KMOD_RSHIFT) or (SDL_ModState = KMOD_LALT) then
      StoreTemplate(index)
    else
      ApplyTemplate(index);
  end;

begin
  Result := true;
  if (PressedDown) then
  begin // Key Down

    if MaterialsActive then
    begin
      if ModernKey(PressedKey, CharCode) then
        Exit;
      Interaction := 0;
    end;

    SDL_ModState := SDL_GetModState and (KMOD_LSHIFT + KMOD_RSHIFT
    + LCTRL_MODIFIER + RCTRL_MODIFIER + KMOD_LALT  + KMOD_RALT);

    if (not Button[PlayerName].Selected) and not MaterialsActive then
    begin
      // check normal keys
      case PressedKey of
        SDLK_Q:
          begin
            Result := false;
            Exit;
          end;
      end;
    end
    else if (Interaction = 3) and (IsPrintableChar(CharCode)) then
    begin
      // pass printable chars to button
      Button[PlayerName].Text[0].Text := Button[PlayerName].Text[0].Text +
                                          UCS4ToUTF8String(CharCode);

      PlayerNames[PlayerIndex] := Button[PlayerName].Text[0].Text;
      Exit;
    end;

    // check special keys
    case PressedKey of

      // Templates for Names Mod
      SDLK_F1: HandleNameTemplate(0);
      SDLK_F2: HandleNameTemplate(1);
      SDLK_F3: HandleNameTemplate(2);
      SDLK_F4: HandleNameTemplate(3);
      SDLK_F5: HandleNameTemplate(4);
      SDLK_F6: HandleNameTemplate(5);
      SDLK_F7: HandleNameTemplate(6);
      SDLK_F8: HandleNameTemplate(7);
      SDLK_F9: HandleNameTemplate(8);
      SDLK_F10: HandleNameTemplate(9);
      SDLK_F11: HandleNameTemplate(10);
      SDLK_F12: HandleNameTemplate(11);

      SDLK_BACKSPACE:
        begin
          if (Interaction = 3) then
          begin
            Button[PlayerName].Text[0].DeleteLastLetter();
            PlayerNames[PlayerIndex] := Button[PlayerName].Text[0].Text;
          end
          else
            ParseInput(SDLK_ESCAPE, CharCode, PressedDown);
        end;

      SDLK_TAB:
        begin
          ScreenPopupHelp.ShowPopup();
        end;

      SDLK_ESCAPE :
        begin
          StopTextInput;
          Ini.SaveNames;
          AudioPlayback.PlaySound(SoundLib.Back);
          if GoTo_SingScreen then
            FadeTo(@ScreenSong)
          else
            FadeTo(@ScreenMain);
        end;

      SDLK_RETURN:
        begin
          StopTextInput;
          Ini.Players := CountIndex;

          for I := 1 to UIni.IPlayersVals[CountIndex] do
          begin
            // TODO: is it really necessary for this screen to duplicate all these Ini. arrays?
            Ini.Name[I-1] := PlayerNames[I-1];
            Ini.PlayerColor[I-1] := Num[I-1];
            Ini.SingColor[I-1] := Num[I-1];
            Ini.PlayerLevel[I-1] := PlayerLevel[I-1];

            Ini.PlayerAvatar[I-1] := AvatarsMD5[PlayerAvatars[I-1]];
          end;

          // the avatar a player leaves this screen with becomes the avatar of his template
          for I := 0 to TemplateCount-1 do
            for J := 1 to UIni.IPlayersVals[CountIndex] do
              if (Ini.Name[J-1] <> '') and (Ini.NameTemplate[I] = Ini.Name[J-1]) then
                Ini.NameTemplateAvatar[I] := Ini.PlayerAvatar[J-1];
          for I := 0 to High(Ini.MorePlayers) do
            for J := 1 to UIni.IPlayersVals[CountIndex] do
              if (Ini.Name[J-1] <> '') and (Ini.MorePlayers[I].Name = Ini.Name[J-1]) then
                Ini.MorePlayers[I].Avatar := Ini.PlayerAvatar[J-1];
          Ini.SaveNameTemplates;
          UsdxPhone.ListenAendern;

          LoadPlayersFromIni;

          Ini.SaveNumberOfPlayers;
          Ini.SaveNames;
          Ini.SavePlayerColors;
          Ini.SavePlayerAvatars;
          Ini.SavePlayerLevels;

          LoadPlayersColors;
          Theme.ThemeScoreLoad;

          // Reload ScreenSing and ScreenScore because of player colors
          // TODO: do this better  REALLY NECESSARY?
          ScreenScore.Free;
          ScreenSing.Free;

          ScreenScore := TScreenScore.Create;
          ScreenSing  := TScreenSingController.Create;
          ScreenSing.BackgroundAspectCorrection := VIDEO_FIT[Ini.VideoFit];
          //

          AudioPlayback.PlaySound(SoundLib.Start);

          if GoTo_SingScreen then
          begin
            // if we've been in the player screen, we need to show the warning again
            ScreenSing.CheckPlayerConfigOnNextSong := true;
            FadeTo(@ScreenSing);
            GoTo_SingScreen := false;
          end
          else
          begin
            FadeTo(ScreenSongFolder.Prepare(@ScreenSong));
            GoTo_SingScreen := false;
          end;
        end;

      // Up and Down could be done at the same time,
      // but I don't want to declare variables inside
      // functions like this one, called so many times
      SDLK_DOWN:
      begin
        InteractNext;
        SetTextInput(Button[PlayerName].Selected);
      end;

      SDLK_UP:
      begin
        InteractPrev;
        SetTextInput(Button[PlayerName].Selected);
      end;

      SDLK_RIGHT:
        begin
          AudioPlayback.PlaySound(SoundLib.Change);

          if (Interaction in [0, 4, 5]) then
            InteractInc;

          if (Interaction = 0) then
            RefreshPlayers();

          if (Interaction = 1) then
          begin //TODO: adapt this to new playersize
              if (PlayerIndex < UIni.IPlayersVals[CountIndex]-1) then
            begin
              PlayerIndex := PlayerIndex + 1;

              RefreshProfile();

              isScrolling := true;
              AvatarTarget := PlayerAvatars[PlayerIndex];
            end;
          end;

          if (Interaction = 2) then
          begin
            SelectNext;
            SetAvatarScroll;
            PlayerAvatars[PlayerIndex] := AvatarTarget;
            SetPlayerAvatar(PlayerIndex);
          end;

          if (Interaction = 4) then
          begin
            RefreshColor();
            SelectsS[PlayerColor].SetSelect(true);
          end;

          if (Interaction = 5) then
          begin
            PlayerLevel[PlayerIndex] := LevelIndex;
          end;

        end;
      SDLK_LEFT:
        begin
          AudioPlayback.PlaySound(SoundLib.Change);

          if (Interaction in [0, 4, 5]) then
            InteractDec;

          if (Interaction = 0) then
            RefreshPlayers();

          if (Interaction = 1) then
          begin
            if (PlayerIndex > 0) then
            begin
              PlayerIndex := PlayerIndex - 1;

              RefreshProfile();

              isScrolling := true;
              AvatarTarget := PlayerAvatars[PlayerIndex];
            end;
          end;

          if (Interaction = 2) then
          begin
            SelectPrev;
            SetAvatarScroll;
            PlayerAvatars[PlayerIndex] := AvatarTarget;
            SetPlayerAvatar(PlayerIndex);
          end;

          if (Interaction = 4) then
          begin
            RefreshColor();
            SelectsS[PlayerColor].SetSelect(true);
          end;

          if (Interaction = 5) then
          begin
            PlayerLevel[PlayerIndex] := LevelIndex;
          end;
        end;

    end;
  end;
end;

procedure TScreenName.GenerateAvatars();
var
  I: integer;
  Avatar: TAvatar;
begin

  SetLength(PlayerAvatarButton, Length(AvatarsList) + 1);

  // 1st no-avatar dummy
  for I := 1 to UIni.IMaxPlayerCount do
  begin
    NoAvatarTexture[I] := Renderer.GetTexture(Skin.GetTextureFileName('NoAvatar_P' + IntToStr(I)), TEXTURE_TYPE_TRANSPARENT, $FFFFFF);
  end;

  // create no-avatar
  PlayerAvatarButton[0] := AddButton(Theme.Name.PlayerAvatar);
  Button[PlayerAvatarButton[0]].Texture.Free;
  Button[PlayerAvatarButton[0]].Texture := NoAvatarTexture[1].Clone;
  Button[PlayerAvatarButton[0]].Selectable := false;
  Button[PlayerAvatarButton[0]].Selected := false;
  Button[PlayerAvatarButton[0]].Visible := false;

  // create avatars buttons
  for I := 1 to High(AvatarsList) do
  begin
    // create avatar
    PlayerAvatarButton[I] := AddButton(Theme.Name.PlayerAvatar);

    // load avatar directly from its file
    Avatar := Avatars.AddAvatar(AvatarsList[I]);

    if (Avatar <> nil) then
    begin
      Button[PlayerAvatarButton[I]].Texture.Free;
      Button[PlayerAvatarButton[I]].Texture := Avatar.GetTexture();
      Button[PlayerAvatarButton[I]].Selectable := false;
      Button[PlayerAvatarButton[I]].Selected := false;
      Button[PlayerAvatarButton[I]].Visible := false;
    end;

    Avatar.Free;
  end;

end;

procedure TScreenName.ChangeSelectPlayerPosition(Player: integer);
begin
  Button[PlayerSelect].X := Theme.Name.PlayerSelect[Player].X + Theme.Name.PlayerSelectCurrent.X;
end;

procedure TScreenName.RefreshPlayers();
var
  Count, I: integer;
  DesCol: TRGB;
begin

  Count := UIni.IPlayersVals[CountIndex];

  while (PlayerIndex > Count-1) do
    PlayerIndex := PlayerIndex - 1;

  // Player Colors
  for I := Count-1 downto 0 do
  begin
    if (Ini.PlayerColor[I] > 0) then
      Num[I] := NoRepeatColors(Ini.PlayerColor[I], I, 1)
    else
      Num[I] := NoRepeatColors(1, I, 1);

    DesCol := GetPlayerColor(Num[I]);

    Statics[PlayerCurrent[I]].Texture.ColR := DesCol.R;
    Statics[PlayerCurrent[I]].Texture.ColG := DesCol.G;
    Statics[PlayerCurrent[I]].Texture.ColB := DesCol.B;
  end;

  for I := 0 to UIni.IMaxPlayerCount-1 do
  begin
    Statics[PlayerCurrent[I]].Visible := I < Count;
    Text[PlayerCurrentText[I]].Visible := I < Count;
    Statics[PlayerCurrentAvatar[I]].Visible := I < Count;
  end;

  // list players
  for I := 0 to Count -1 do
  begin
    Text[PlayerCurrentText[I]].Text := PlayerNames[I];
    SetPlayerAvatar(I);
  end;

  RefreshProfile();

  AvatarTarget := PlayerAvatars[PlayerIndex];
  AvatarCurrent := AvatarTarget;

end;

procedure TScreenName.RefreshProfile();
var
  ITmp: array of UTF8String;
  Count, Max, I, J, Index: integer;
  Used: boolean;
begin
  // no-avatar for current player
  Button[PlayerAvatarButton[0]].Texture.Free;
  Button[PlayerAvatarButton[0]].Texture := NoAvatarTexture[PlayerIndex + 1].Clone();

  Button[PlayerName].Text[0].Text := PlayerNames[PlayerIndex];

  SelectsS[PlayerSelectLevel].SetSelectOpt(PlayerLevel[PlayerIndex]);

  Count := UIni.IPlayersVals[CountIndex];

  ChangeSelectPlayerPosition(PlayerIndex);

  PlayerColorButton(Num[PlayerIndex]);

  Max := Length(IPlayerColorTranslated) - Count + 1;
  SetLength(ITmp, Max);

  APlayerColor := nil;
  SetLength(APlayerColor, Max);

  Index := 0;
  for I := 0 to High(IPlayerColorTranslated) do      //for every color
  begin
    Used := false;

    for J := 0 to Count -1 do      //for every active player
    begin
      if (Num[J] - 1 = I) and (J <> PlayerIndex) then   //check if color is already used for not current player
      begin
        Used := true;
        break;
      end;
    end;

    if not (Used) then
    begin
      ITmp[Index] := IPlayerColorTranslated[I];
      APlayerColor[Index] := I + 1;
      Index := Index + 1;
    end;
  end;

  UpdateSelectSlideOptions(PlayerColor, ITmp, ColorIndex);

  for I := 0 to High(APlayerColor) do
  begin
    if (Num[PlayerIndex] = APlayerColor[I]) then
    begin
      SelectsS[PlayerColor].SetSelectOpt(I);
      break;
    end;
  end;

end;

procedure TScreenName.RefreshColor();
begin

  PlayerColorButton(APlayerColor[ColorIndex]);

end;

function TScreenName.NoRepeatColors(ColorP:integer; Interaction:integer; Pos:integer):integer;
var
  Z, Count:integer;
begin
  Count := UIni.IPlayersVals[CountIndex];

  if (ColorP > Length(IPlayerColorTranslated)) then
    ColorP := NoRepeatColors(1, Interaction, Pos);

  if (ColorP <= 0) then
    ColorP := NoRepeatColors(High(IPlayerColorTranslated), Interaction, Pos);

  for Z := Count -1 downto 0 do
  begin
    if (Num[Z] = ColorP) and (Z <> Interaction) then
      ColorP := NoRepeatColors(ColorP + Pos, Interaction, Pos)
  end;

  Result := ColorP;

end;

procedure TScreenName.PlayerColorButton(K: integer);
var
  Col, DesCol: TRGB;
begin

  Col := GetPlayerLightColor(K);

  Button[PlayerName].SelectColR:= Col.R;
  Button[PlayerName].SelectColG:= Col.G;
  Button[PlayerName].SelectColB:= Col.B;

  Button[PlayerAvatar].SelectColR:= Col.R;
  Button[PlayerAvatar].SelectColG:= Col.G;
  Button[PlayerAvatar].SelectColB:= Col.B;

  SelectsS[PlayerColor].SBGColR:= Col.R;
  SelectsS[PlayerColor].SBGColG:= Col.G;
  SelectsS[PlayerColor].SBGColB:= Col.B;

  SelectsS[PlayerSelectLevel].SBGColR:= Col.R;
  SelectsS[PlayerSelectLevel].SBGColG:= Col.G;
  SelectsS[PlayerSelectLevel].SBGColB:= Col.B;

  DesCol := GetPlayerColor(K);

  Statics[PlayerCurrent[PlayerIndex]].Texture.ColR := DesCol.R;
  Statics[PlayerCurrent[PlayerIndex]].Texture.ColG := DesCol.G;
  Statics[PlayerCurrent[PlayerIndex]].Texture.ColB := DesCol.B;

  Button[PlayerName].DeselectColR:= DesCol.R;
  Button[PlayerName].DeselectColG:= DesCol.G;
  Button[PlayerName].DeselectColB:= DesCol.B;

  Button[PlayerAvatar].DeselectColR:= DesCol.R;
  Button[PlayerAvatar].DeselectColG:= DesCol.G;
  Button[PlayerAvatar].DeselectColB:= DesCol.B;

  SelectsS[PlayerColor].SBGDColR := DesCol.R;
  SelectsS[PlayerColor].SBGDColG:= DesCol.G;
  SelectsS[PlayerColor].SBGDColB:= DesCol.B;

  SelectsS[PlayerSelectLevel].SBGDColR := DesCol.R;
  SelectsS[PlayerSelectLevel].SBGDColG:= DesCol.G;
  SelectsS[PlayerSelectLevel].SBGDColB:= DesCol.B;

  Button[PlayerAvatarButton[0]].Texture.ColR := DesCol.R;
  Button[PlayerAvatarButton[0]].Texture.ColG := DesCol.G;
  Button[PlayerAvatarButton[0]].Texture.ColB := DesCol.B;

  if (PlayerAvatars[PlayerIndex] = 0) then
  begin
    Statics[PlayerCurrentAvatar[PlayerIndex]].Texture.ColR := DesCol.R;
    Statics[PlayerCurrentAvatar[PlayerIndex]].Texture.ColG := DesCol.G;
    Statics[PlayerCurrentAvatar[PlayerIndex]].Texture.ColB := DesCol.B;
  end;

  SelectsS[PlayerColor].SetSelect(false);
  SelectsS[PlayerSelectLevel].SetSelect(false);
  Button[PlayerName].SetSelect(false);
  Button[PlayerAvatar].SetSelect(false);

  Num[PlayerIndex] := K;
  Ini.PlayerColor[PlayerIndex] := K;
end;

constructor TScreenName.Create;
var
  I: integer;
begin
  inherited Create;

  LoadFromTheme(Theme.Name);

  Theme.Name.SelectPlayersCount.oneItemOnly := true;
  Theme.Name.SelectPlayersCount.showArrows := true;
  PlayersCount := AddSelectSlide(Theme.Name.SelectPlayersCount, CountIndex, IPlayers);

  for I := 0 to UIni.IMaxPlayerCount -1 do
  begin
    PlayerCurrentAvatar[I] := AddStaticRectangle(Theme.Name.PlayerSelectAvatar[I]);
    PlayerCurrent[I] := AddStatic(Theme.Name.PlayerSelect[I]);
    PlayerCurrentText[I] := AddText(Theme.Name.PlayerSelectText[I]);
  end;

  PlayerSelect := AddButton(Theme.Name.PlayerSelectCurrent);

  PlayerAvatar := AddButton(Theme.Name.PlayerButtonAvatar);
  PlayerAvatarIID := High(Interactions);

  PlayerName := AddButton(Theme.Name.PlayerButtonName);
  Button[PlayerName].Text[0].Writable := true;

  Theme.Name.SelectPlayerColor.oneItemOnly := true;
  Theme.Name.SelectPlayerColor.showArrows := true;
  PlayerColor := AddSelectSlide(Theme.Name.SelectPlayerColor, ColorIndex, IPlayerColorTranslated);

  Theme.Name.SelectPlayerLevel.oneItemOnly := true;
  Theme.Name.SelectPlayerLevel.showArrows := true;
  PlayerSelectLevel := AddSelectSlide(Theme.Name.SelectPlayerLevel, LevelIndex, IDifficultyTranslated);

  isScrolling := false;

  GenerateAvatars();

  for I := 0 to TemplateCount-1 do
  begin
    TemplateStatic[I] := AddStatic(
      TemplateLeftX + (I div 6) * (TemplateRightX - TemplateLeftX), TemplateTop + (I mod 6) * TemplateRow,
      24, 32, PATH_NONE);
    TemplateText[I] := AddText(
      TemplateLeftX + (I div 6) * (TemplateRightX - TemplateLeftX) + 30, TemplateTop + (I mod 6) * TemplateRow + 6,
      0, 0, 18, 1, 1, 1, '');
    TemplateShown[I] := -1;
  end;

  NumVisibleAvatars := Theme.Name.PlayerScrollAvatar.NumAvatars;
  DistanceVisibleAvatars := Theme.Name.PlayerScrollAvatar.DistanceAvatars;

  Interaction := 0;
end;

procedure TScreenName.SetPlayerAvatar(Player: integer);
var
  Col: TRGB;
begin

  if (PlayerAvatars[Player] = 0) then
  begin
    Statics[PlayerCurrentAvatar[Player]].Texture.Free;
    Statics[PlayerCurrentAvatar[Player]].Texture := NoAvatarTexture[Player + 1].Clone;

    Col := GetPlayerColor(Num[Player]);

    Statics[PlayerCurrentAvatar[Player]].Texture.ColR := Col.R;
    Statics[PlayerCurrentAvatar[Player]].Texture.ColG := Col.G;
    Statics[PlayerCurrentAvatar[Player]].Texture.ColB := Col.B;
  end
  else
  begin
    Statics[PlayerCurrentAvatar[Player]].Texture.Free;
    Statics[PlayerCurrentAvatar[Player]].Texture := Button[PlayerAvatarButton[PlayerAvatars[Player]]].Texture.Clone;
  end;

  Statics[PlayerCurrentAvatar[Player]].Texture.X := Theme.Name.PlayerSelectAvatar[Player].X;
  Statics[PlayerCurrentAvatar[Player]].Texture.Y := Theme.Name.PlayerSelectAvatar[Player].Y;
  Statics[PlayerCurrentAvatar[Player]].Texture.W := Theme.Name.PlayerSelectAvatar[Player].W;
  Statics[PlayerCurrentAvatar[Player]].Texture.H := Theme.Name.PlayerSelectAvatar[Player].H;
  Statics[PlayerCurrentAvatar[Player]].Texture.Z := Theme.Name.PlayerSelectAvatar[Player].Z;

  Statics[PlayerCurrentAvatar[Player]].Texture.Int := 1;

end;

// sets up Player and the avatar textures from the player settings in Ini
// Puts name and avatar of a template on the current player. The color stays with
// the position (= microphone), the other players are left alone.
procedure TScreenName.ApplyTemplate(Index: integer);
var
  I, Count, OldAvatar, NewAvatar: integer;
  OldName: UTF8String;
begin
  if (BookName(Index) = '') then
    Exit;

  Count     := UIni.IPlayersVals[CountIndex];
  OldName   := PlayerNames[PlayerIndex];
  OldAvatar := PlayerAvatars[PlayerIndex];
  NewAvatar := BookAvatar(Index);

  // already chosen for someone else: both change places
  for I := 0 to Count-1 do
    if (I <> PlayerIndex) and (PlayerNames[I] = BookName(Index)) then
    begin
      NewAvatar        := PlayerAvatars[I];
      PlayerNames[I]   := OldName;
      PlayerAvatars[I] := OldAvatar;
      Text[PlayerCurrentText[I]].Text := OldName;
      SetPlayerAvatar(I);
      break;
    end;

  PlayerNames[PlayerIndex]   := BookName(Index);
  PlayerAvatars[PlayerIndex] := NewAvatar;
  Text[PlayerCurrentText[PlayerIndex]].Text := PlayerNames[PlayerIndex];
  SetPlayerAvatar(PlayerIndex);

  RefreshProfile();
  AvatarTarget := PlayerAvatars[PlayerIndex];
  isScrolling  := true;
  AudioPlayback.PlaySound(SoundLib.Change);
end;

// Saves name and avatar of the current player as template
procedure TScreenName.StoreTemplate(Index: integer);
begin
  Ini.NameTemplate[Index]       := PlayerNames[PlayerIndex];
  Ini.NameTemplateAvatar[Index] := AvatarsMD5[PlayerAvatars[PlayerIndex]];
  Ini.SaveNameTemplates;
  UsdxPhone.ListenAendern;
  AudioPlayback.PlaySound(SoundLib.Option);
end;

// Shows avatar, key and name of all templates; chosen ones in the color of their player
procedure TScreenName.RefreshTemplates;
var
  I, J, Avatar: integer;
  X, Y: real;
  Col: TRGB;
  Tex: integer;
begin
  for I := 0 to TemplateCount-1 do
  begin
    Text[TemplateText[I]].Visible     := (Ini.NameTemplate[I] <> '');
    Statics[TemplateStatic[I]].Visible := Text[TemplateText[I]].Visible;
    if not Text[TemplateText[I]].Visible then
      Continue;

    Avatar := GetArrayIndex(AvatarsMD5, Ini.NameTemplateAvatar[I]);
    if (Avatar < 0) then
      Avatar := 0;

    Col.R := 0.86; Col.G := 0.88; Col.B := 0.92;
    for J := 0 to UIni.IPlayersVals[CountIndex]-1 do
      if (PlayerNames[J] = Ini.NameTemplate[I]) then
      begin
        Col := GetPlayerLightColor(Num[J]);
        // a face just chosen but not saved yet is shown as well
        Avatar := PlayerAvatars[J];
      end;

    Text[TemplateText[I]].Text := 'F' + IntToStr(I+1) + '  ' + Ini.NameTemplate[I];
    Text[TemplateText[I]].ColR := Col.R;
    Text[TemplateText[I]].ColG := Col.G;
    Text[TemplateText[I]].ColB := Col.B;

    if (TemplateShown[I] <> Avatar) then
    begin
      X := TemplateLeftX + (I div 6) * (TemplateRightX - TemplateLeftX);
      Y := TemplateTop + (I mod 6) * TemplateRow;
      Tex := TemplateStatic[I];
      Statics[Tex].Texture.Free;
      if (Avatar = 0) then
        Statics[Tex].Texture := NoAvatarTexture[1].Clone
      else
        Statics[Tex].Texture := Button[PlayerAvatarButton[Avatar]].Texture.Clone;
      Statics[Tex].Texture.X := X;
      Statics[Tex].Texture.Y := Y;
      Statics[Tex].Texture.W := 24;
      Statics[Tex].Texture.H := 32;
      Statics[Tex].Texture.Z := 0.9;
      Statics[Tex].Texture.Int := 1;
      TemplateShown[I] := Avatar;
    end;
    if (Avatar = 0) then
    begin
      Statics[TemplateStatic[I]].Texture.ColR := Col.R;
      Statics[TemplateStatic[I]].Texture.ColG := Col.G;
      Statics[TemplateStatic[I]].Texture.ColB := Col.B;
    end;
  end;
end;

function TScreenName.HandyAnzahl(): integer;
begin
  Result := UIni.IPlayersVals[CountIndex];
end;

procedure TScreenName.HandyStand(Player: integer; out PName, AvatarMD5: UTF8String);
begin
  PName := PlayerNames[Player];
  AvatarMD5 := Ini.PlayerAvatar[Player];
  if (PlayerAvatars[Player] > 0) and (PlayerAvatars[Player] <= High(AvatarsMD5)) then
    AvatarMD5 := AvatarsMD5[PlayerAvatars[Player]];
end;

procedure TScreenName.HandySpieler(Player: integer; const PName, AvatarMD5: UTF8String);
begin
  // the number of players is set here on the PC only, a phone never changes it
  if (Player >= UIni.IPlayersVals[CountIndex]) then
    Exit;
  PlayerNames[Player] := PName;
  PlayerAvatars[Player] := Max(0, GetArrayIndex(AvatarsMD5, AvatarMD5));
  // stays also if this screen is left with Escape, the phone keeps its place then
  Ini.Name[Player] := PName;
  Ini.PlayerAvatar[Player] := AvatarMD5;
  Ini.SaveNames;
  Ini.SavePlayerAvatars;
  RefreshPlayers();
  isScrolling := true;
end;

procedure TScreenName.LoadPlayersFromIni(LoadAvatars: boolean);
var
  I:           integer;
  AvatarIndex: integer;
  Col:         TRGB;
begin
  PlayersPlay := UIni.IPlayersVals[Ini.Players];
  SetLength(Player, PlayersPlay);

  for I := 0 to PlayersPlay - 1 do
  begin
    Player[I].Name := Ini.Name[I];
    Player[I].Level := Ini.PlayerLevel[I];

    if not LoadAvatars then
      Continue;

    AvatarIndex := GetArrayIndex(AvatarsMD5, Ini.PlayerAvatar[I]);
    if (AvatarIndex > 0) then
    begin
      Button[PlayerAvatarButton[AvatarIndex]].Texture.Int := 1;
      AvatarPlayerTextures[I+1] := Button[PlayerAvatarButton[AvatarIndex]].Texture.Clone();
    end
    else
    begin
      AvatarPlayerTextures[I+1] := NoAvatarTexture[I+1];

      Col := GetPlayerColor(Ini.PlayerColor[I]);

      AvatarPlayerTextures[I+1].ColR := Col.R;
      AvatarPlayerTextures[I+1].ColG := Col.G;
      AvatarPlayerTextures[I+1].ColB := Col.B;
    end;
    if MaterialsActive then
      AvatarPlayerTextures[I+1].Mat := MAT_FACE;
  end;
end;

procedure TScreenName.OnShow;
var
  I: integer;
begin
  inherited;

  Ini.ReloadNames;
  CountIndex := Ini.Players;

  for I := 0 to UIni.IMaxPlayerCount-1 do
  begin
    PlayerNames[I] := Ini.Name[I];
    PlayerLevel[I] := Ini.PlayerLevel[I];
    PlayerAvatars[I] := GetArrayIndex(AvatarsMD5, Ini.PlayerAvatar[I]);
    // if it is -1 then the current saved md5 does not exist anymore (file has changed or was deleted entirely)
    // setting it to 0 just resets it to the colorized default avatar
    if (PlayerAvatars[I] = -1) then
    begin
      PlayerAvatars[I] := 0;
    end;
  end;

  AvatarTarget := PlayerAvatars[PlayerIndex];
  AvatarCurrent := AvatarTarget;

  RefreshPlayers;

  // list players
  for I := 1 to PlayersPlay do
  begin
    Text[PlayerCurrentText[I - 1]].Text := Ini.Name[I - 1];
    SetPlayerAvatar(I - 1);
  end;

  PlayerColorButton(Num[PlayerIndex]);

  SelectsS[PlayersCount].SetSelectOpt(CountIndex);

  Button[PlayerName].Text[0].Text := PlayerNames[PlayerIndex];

  isScrolling := false;

  Interaction := 0;

  if MaterialsActive then
    ModernShow;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenName');
end;

procedure TScreenName.SetAvatarScroll;
var
  B:        integer;
  Angle:    real;
  Pos:      real;
  VS:       integer;
  Padding:  real;
  X:        real;
  Factor:   real;
begin

  VS := Length(AvatarsList);

  case NumVisibleAvatars of
    1: begin
        Factor := 0;
       end;
    3: begin
        Factor := 1;
       end;
    5: begin
        Factor := 1.5;
       end;
   end;

  // Update positions of all avatars
  for B := PlayerAvatarButton[0] to PlayerAvatarButton[High(AvatarsList)] do
  begin
    Button[B].Visible := true; // adjust visibility

    // Pos is the distance to the centered avatar in the range [-VS/2..+VS/2]
    Pos := (B - PlayerAvatarButton[0] - AvatarCurrent);
    if (Pos < -VS/2) then
      Pos := Pos + VS
    else if (Pos > VS/2) then
      Pos := Pos - VS;

    // Avoid overlapping of the front avatars.
    // Use an alternate position for the others.
    if (Abs(Pos) < (NumVisibleAvatars/2)) then
    begin
      if (NumVisibleAvatars > 1) then
      begin
        Angle := Pi * (Pos / Min(VS, NumVisibleAvatars)); // Range: (-1/4*Pi .. +1/4*Pi)

        Button[B].H := Abs(Theme.Name.PlayerAvatar.H * cos(Angle*0.8));
        Button[B].W := Abs(Theme.Name.PlayerAvatar.W * cos(Angle*0.8));

        //Button[B].Reflectionspacing := 15 * Button[B].H/Theme.Song.Cover.H;
        Button[B].DeSelectReflectionspacing := 15 * Button[B].H/Theme.Name.PlayerAvatar.H;

        Padding := (Button[B].W - Theme.Name.PlayerAvatar.W)/2;
        X := Sin(Angle*1.3) * 0.9;

        Button[B].X := Theme.Name.PlayerAvatar.X + (Theme.Name.PlayerAvatar.W * Factor + DistanceVisibleAvatars) * X - Padding;
        Button[B].Y := (Theme.Name.PlayerAvatar.Y  + (Theme.Name.PlayerAvatar.H - Abs(Theme.Name.PlayerAvatar.H * cos(Angle))) * 0.5);
        Button[B].Z := 0.95 - Abs(Pos) * 0.01;

        Button[B].Reflection := true;
        Button[B].Reflectionspacing := 2;

        if (B <> PlayerAvatarButton[PlayerAvatars[PlayerIndex]]) then
        begin
          Button[B].Texture.Int := 0.7;
        end
        else
        begin
          Button[B].Texture.Int := 1;
        end;
      end
      else
      begin
        Button[B].X := Theme.Name.PlayerAvatar.X;
        Button[B].Y := Theme.Name.PlayerAvatar.Y;

        AvatarCurrent := AvatarTarget;
        
        isScrolling := false;
      end

    end
    else
    begin
      Button[B].Visible := false;
    end;

  end;

end;

procedure TScreenName.SelectNext;
var
  VS:   integer;
begin

  VS := Length(AvatarsList);

  if VS > 0 then
  begin

    if (not isScrolling) and (VS > 0) then
    begin
      isScrolling := true;
    end;

    AvatarTarget := AvatarTarget + 1;

    // try to keep all at the beginning
    if AvatarTarget > VS-1 then
    begin
      AvatarTarget := AvatarTarget - VS;
      AvatarCurrent := AvatarCurrent - VS;
    end;
  end;

end;

procedure TScreenName.SelectPrev;
var
  VS:   integer;
begin

  VS := Length(AvatarsList);

  if VS > 0 then
  begin
    if (not isScrolling) and (VS > 0) then
    begin
      isScrolling := true;
    end;

    AvatarTarget := AvatarTarget - 1;

    // try to keep all at the beginning
    if AvatarTarget < 0 then
    begin
      AvatarTarget := AvatarTarget + VS;
      AvatarCurrent := AvatarCurrent + VS;
    end;
  end;

end;

function TScreenName.Draw: boolean;
var
  dx: real;
  dt: real;
  I: integer;
begin
  if MaterialsActive then
    Exit(DrawModern);

  //inherited Draw;
  //heres a little Hack, that causes the Statics
  //are Drawn after the Buttons because of some Blending Problems.
  //This should cause no Problems because all Buttons on this screen
  //Has Z Position.
  DrawBG;

  if Ini.ReloadNames then
  begin
    OnShow;
  end;

  if isScrolling then
  begin
    dx := AvatarTarget - AvatarCurrent;
    dt := TimeSkip * 7;

    if dt > 1 then
      dt := 1;

    AvatarCurrent := AvatarCurrent + dx*dt;

    if SameValue(AvatarCurrent, AvatarTarget, 0.002) and (Length(AvatarsList) > 0) then
    begin
      isScrolling := false;
      AvatarCurrent := AvatarTarget;
    end;
  end;

  SetAvatarScroll;
  RefreshTemplates;

  // set current name = name in list
  Text[PlayerCurrentText[PlayerIndex]].Text := Button[PlayerName].Text[0].Text;

  //Instead of Draw FG Procedure:
  //We draw Buttons for our own
  for I := 0 to High(Button) do
    Button[I].Draw;

  // SelectsS
  for I := 0 to High(SelectsS) do
    SelectsS[I].Draw;

  // Statics
  for I := 0 to High(Statics) do
    Statics[I].Draw;

  // and texts
  for I := 0 to High(Text) do
    Text[I].Draw;

  Result := true;
end;

end.
