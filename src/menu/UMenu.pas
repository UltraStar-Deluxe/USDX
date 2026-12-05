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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/menu/UMenu.pas $
 * $Id: UMenu.pas 3103 2014-11-22 23:21:19Z k-m_schindler $
 *}

unit UMenu;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  SysUtils,
  Math,
  sdl2,
  UPath,
  UMenuBackground,
  UMenuButton,
  UMenuButtonCollection,
  UMenuInteract,
  UMenuSelectSlide,
  UMenuStatic,
  UMenuText,
  UMenuWidget,
  UMusic,
  URenderer,
  UThemes;

type
{  Int16 = SmallInt;}
  TMenuScrollBarState = (sbsDefault, sbsHovered, sbsClicked);

  TMenuScrollBar = class
    private
      PosX, PosY, PosYMax, PosYInit, Width, Height: real;
      ColR, ColG, ColB: real;
      HColR, HColG, HColB: real;
      CColR, CColG, CColB: real;

    public
      State: TMenuScrollBarState;

      constructor Create(const ThemeScrollBar: TThemeScrollBar; PosXInit: real; PosYInit: real; ScrollBarH: real; PosYMax: real);
      procedure Draw();
      function Move(Offset: real): real;
      function GetMouseOverArea: TMouseOverRect;
      property X: real read PosX;
      property Y: real read PosY write PosY;
      property YInit: real read PosYInit;
      property W: real read Width;
      property H: real read Height;
  end;

  PMenu = ^TMenu;
  TMenu = class
    protected

      Interactions:     array of TInteract;
      SelInteraction:   integer;

      ButtonPos:        integer;
      Button:           array of TButton;

      SelectsS:         array of TSelectSlide;
      ButtonCollection: array of TButtonCollection;
      Widgets: array of IMenuWidget;
      Scrollable: boolean;
      ScrollArea: TMouseOverRect;
      ScrollBar: TMenuScrollBar;

      ScrollRatio: real; // Ratio of total height of all widgets to the scroll area height
      Scrolling: boolean; // Whether the user is clicking the scrollbar
      ScrollYInit: real; // Y coordinate of the mouse when the user first clicked the scrollbar
      ScrollYPrev: real; // Y coordinate of the mouse on the last call to ParseInput
      ScrollMouseYMax, ScrollMouseYMin: real; // Y coordinates of the mouse between which the menu should scroll

      procedure InitScrollBar;
      procedure ResetScroll();

    public
      Background:       TMenuBackground;
      Text:        array of TText;
      Statics:     array of TStatic;
      StaticsList: array of TStatic;
      mX:         integer; // mouse X
      mY:         integer; // mouse Y

      Fade:       integer; // fade type
      ShowFinish: boolean; // true if there is no fade
      RightMbESC: boolean; // true to simulate ESC keypress when RMB is pressed

      destructor Destroy; override;
      constructor Create; overload; virtual;
      //constructor Create(Back: string); overload; virtual; // Back is a JPG resource name for background
      //constructor Create(Back: string; W, H: integer); overload; virtual; // W and H are the number of overlaps

      // interaction
      procedure AddInteraction(Typ, Num: integer);
      procedure SetInteraction(Num: integer); virtual;
      property Interaction: integer read SelInteraction write SetInteraction;

      // procedure load bg, texts, statics and button collections from themebasic
      procedure LoadFromTheme(const ThemeBasic: TThemeBasic);

      procedure PrepareButtonCollections(const Collections: AThemeButtonCollection);
      procedure AddButtonCollection(const ThemeCollection: TThemeButtonCollection; const Num: byte);

      // background
      procedure AddBackground(ThemedSettings: TThemeBackground);
      procedure TakeBackgroundFrom(Previous: TMenu);

      // static
      function AddStatic(ThemeStatic: TThemeStatic): integer; overload;
      function AddStaticRectangle(static: TThemeStaticRectangle): integer;
      function AddStaticAlphaRectangle(static: TThemeStaticAlphaRectangle): integer;
      function AddStaticColorRectangle(static: TThemeStaticColorRectangle): integer;
      function AddStaticPosition(static: TThemePosition): integer;
      function AddStatic(X, Y, W, H: real; const TexName: IPath): integer; overload;
      function AddStatic(X, Y, W, H: real; const TexName: IPath; Typ: TTextureType): integer; overload;
      function AddStatic(X, Y, W, H: real; ColR, ColG, ColB: real; const TexName: IPath; Typ: TTextureType): integer; overload;
      function AddStatic(X, Y, W, H, Z: real; ColR, ColG, ColB: real; const TexName: IPath; Typ: TTextureType): integer; overload;
      function AddStatic(X, Y, W, H: real; ColR, ColG, ColB: real; const TexName: IPath; Typ: TTextureType; Color: integer): integer; overload;
      function AddStatic(X, Y, W, H, Z: real; ColR, ColG, ColB: real; const TexName: IPath; Typ: TTextureType; Color: integer): integer; overload;
      function AddStatic(X, Y, W, H, Z: real; ColR, ColG, ColB: real; TexX1, TexY1, TexX2, TexY2: real; Alpha: real; const TexName: IPath; Typ: TTextureType; Color: integer; Reflection: boolean; ReflectionSpacing: real): integer; overload;

      // list
      function AddListItem(X, Y, W, H, Z: real; ColR, ColG, ColB: real; DColR, DColG, DColB: real; const TexName: IPath; const DTexName: IPath; Typ: TTextureType; Reflection: boolean; ReflectionSpacing: real): integer;

      // text
      function AddText(ThemeText: TThemeText): integer; overload;
      function AddKeyHint(ThemeText: TThemeText): integer;
      function AddText(X, Y: real; const Text_: UTF8String): integer; overload;
      function AddText(X, Y: real; Font, Style: integer; Size, ColR, ColG, ColB: real; const Text: UTF8String): integer; overload;
      function AddText(X, Y, W, H: real; Font, Style: integer; Size, ColR, ColG, ColB: real; Align: integer; const Text_: UTF8String; Reflection_: boolean; ReflectionSpacing_: real; Z : real; Writable: boolean): integer; overload;

      // button
      function HandleNameSuggestionKey(Key: cardinal): boolean;
      procedure SetButtonLength(Length: cardinal); //Function that Set Length of Button Array in one Step instead of register new Memory for every Button
      function AddButton(ThemeButton: TThemeButton): integer; overload;
      function AddButton(X, Y, W, H: real; const TexName: IPath): integer; overload;
      function AddButton(X, Y, W, H: real; const TexName: IPath; Typ: TTextureType; Reflection: boolean): integer; overload;
      function AddButton(X, Y, W, H, ColR, ColG, ColB, Int, DColR, DColG, DColB, DInt: real; const TexName: IPath; Typ: TTextureType; Reflection: boolean; ReflectionSpacing, DeSelectReflectionSpacing: real): integer; overload;
      procedure AddButtonText(AddX, AddY: real; const AddText: UTF8String); overload;
      procedure AddButtonText(AddX, AddY: real; ColR, ColG, ColB: real; const AddText: UTF8String); overload;
      procedure AddButtonText(AddX, AddY: real; ColR, ColG, ColB: real; Font, Style: integer; Size: integer; Align: integer; const AddText: UTF8String); overload;
      procedure AddButtonText(CustomButton: TButton; AddX, AddY: real; ColR, ColG, ColB: real; Font, Style: integer; Size: integer; Align: integer; const AddText: UTF8String); overload;

      // select slide
      function AddSelectSlide(ThemeSelectS: TThemeSelectSlide; var Data: integer; const Values: array of UTF8String): integer; overload;
      function AddSelectSlide(X, Y, W, H, SkipX, SBGW, ColR, ColG, ColB, Int, DColR, DColG, DColB, DInt,
        TColR, TColG, TColB, TInt, TDColR, TDColG, TDColB, TDInt,
        SBGColR, SBGColG, SBGColB, SBGInt, SBGDColR, SBGDColG, SBGDColB, SBGDInt,
        STColR, STColG, STColB, STInt, STDColR, STDColG, STDColB, STDInt: real;
        const TexName: IPath; Typ: TTextureType; const SBGName: IPath; SBGTyp: TTextureType;
        const Caption: UTF8String; var Data: integer): integer; overload;
      procedure AddSelectSlideOption(const AddText: UTF8String); overload;
      procedure AddSelectSlideOption(SelectNo: cardinal; const AddText: UTF8String); overload;
      procedure UpdateSelectSlideOptions(SelectNum: integer; const Values: array of UTF8String; var Data: integer);

//      function AddWidget(X, Y : UInt16; WidgetSrc : PSDL_Surface): Int16;
//      procedure ClearWidgets(MinNumber : Int16);
      procedure FadeTo(Screen: PMenu); overload;
      procedure FadeTo(Screen: PMenu; aSound: TAudioPlaybackStream); overload;
      //popup hack
      procedure CheckFadeTo(Screen: PMenu; Msg: UTF8String);

      function DrawBG: boolean; virtual;
      function DrawFG: boolean; virtual;
      function Draw: boolean; virtual;
      function ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown : boolean; out SuppressKey: boolean): boolean; virtual;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown : boolean; Repeated : boolean = false): boolean; virtual;
      function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; virtual;
      function InRegion(X, Y: real; A: TMouseOverRect): boolean;
      function InRegionX(X: real; A: TMouseOverRect): boolean;
      function InteractionContainsPoint(Index: integer; X, Y: real): boolean;
      function GetInteractionZ(Index: integer): real;
      function GetInteractionDrawOrder(Index: integer): integer;
      function InteractAt(X, Y: real): integer;
      function GetCollectionZ(Index: integer): real;
      function CollectionAt(X, Y: real): integer;
      procedure OnShow; virtual;
      procedure OnShowFinish; virtual;
      procedure OnHide; virtual;

      procedure OnWindowResized(); virtual;

      function IsSelectable(Int: cardinal): boolean;

      procedure InteractNext; virtual;
      procedure InteractPrev; virtual;
      procedure InteractInc; virtual;
      procedure InteractDec; virtual;
      procedure InteractNextRow; virtual; // this is for the options screen, so button down makes sense
      procedure InteractPrevRow; virtual; // this is for the options screen, so button up makes sense
      procedure UpdateScrollPosition();
      procedure ScrollMenu(Offset: real);
      procedure ScrollMenuInc(ScrollAmount: real);
      function InteractionIsScrollable(): boolean;
  end;

TOptionsMenu = class(TMenu)
  protected
    YNextWidget: integer; // Y coordinate of the next settings widget in the menu
    Description: AnsiString;
    WhereAmI:    AnsiString;
    procedure Load;
    procedure LoadWidgets; virtual; abstract;
    procedure LoadLegend; virtual;
    function AddSelectSlide(const Text: UTF8String; var Data: integer; const Values: array of UTF8String): integer; overload;
    function AddButton(const Text: UTF8String): integer; overload;
    procedure AddSection(const Text: UTF8String);

  public
    destructor Destroy; override;
    constructor Create; overload; override;
    function DrawFG: boolean; override;
end;

function RGBFloatToInt(R, G, B: double): cardinal;

const
  MENU_MDOWN = 8;
  MENU_MUP   = 0;

  pmMove    = 1;
  pmClick   = 2;
  pmUnClick = 3;

  iButton           = 0; // interaction type
  iText             = 2;
  iSelectS          = 3;
  iBCollectionChild = 5;

//  fBlack = 0; // fade type
//  fWhite = 1;

implementation

uses
  UCommon,
  ULibraryLockdown,
  ULockdownUI,
  UDisplay,
  UGraphic,
  ULanguage,
  ULog,
  UMain,
  USkins,
  UTime,
  //Background types
  UMenuBackgroundNone,
  UMenuBackgroundColor,
  UMenuBackgroundTexture,
  UMenuBackgroundVideo,
  UMenuBackgroundFade;

destructor TMenu.Destroy;
var
  I: integer;
begin
  for I := 0 to High(Button) do
    Button[I].Free;
  for I := 0 to High(ButtonCollection) do
    ButtonCollection[I].Free;
  for I := 0 to High(SelectsS) do
    SelectsS[I].Free;
  for I := 0 to High(Text) do
    Text[I].Free;
  for I := 0 to High(Statics) do
    Statics[I].Free;

  Background.Free;
  ScrollBar.Free;

  //Log.LogError('Unloaded Succesful: ' + ClassName);
  inherited;
end;

constructor TMenu.Create;
begin
  inherited;

  Fade := 0;//fWhite;

  SetLength(Statics, 0);
  SetLength(Button, 0);

  //Set ButtonPos to Autoset Length
  ButtonPos := -1;
  SelInteraction := -1;

  Background := nil;

  RightMbESC := true;
end;

function RGBFloatToInt(R, G, B: double): cardinal;
begin
  Result := (Trunc(255 * R) shl 16) or
            (Trunc(255 * G) shl  8) or
             Trunc(255 * B);
end;

procedure TMenu.AddInteraction(Typ, Num: integer);
var
  IntNum: integer;
begin
  IntNum := Length(Interactions);
  SetLength(Interactions, IntNum+1);
  Interactions[IntNum].Typ := Typ;
  Interactions[IntNum].Num := Num;
  Interaction := 0;
end;

function TMenu.HandleNameSuggestionKey(Key: cardinal): boolean;
var B: integer;
begin
  Result := false;
  if (Interaction < 0) or (Interaction > High(Interactions)) or
    (Interactions[Interaction].Typ <> iButton) then Exit;
  B := Interactions[Interaction].Num;
  if (B < 0) or (B > High(Button)) or (Length(Button[B].Text) = 0) then Exit;
  if Key = SDLK_ESCAPE then Result := Button[B].Text[0].CancelNameSuggestion
  else if Key = SDLK_RETURN then Result := Button[B].Text[0].AcceptNameSuggestion;
end;

procedure TMenu.SetInteraction(Num: integer);
var
  OldNum, OldTyp: integer;
  NewNum, NewTyp: integer;
begin
  if (Num = SelInteraction) and (Num >= 0) and (Num <= High(Interactions)) and
    (Interactions[Num].Typ = iButton) then
  begin
    OldNum := Interactions[Num].Num;
    if (OldNum >= 0) and (OldNum <= High(Button)) and Button[OldNum].Selected and
      (Length(Button[OldNum].Text) > 0) and Button[OldNum].Text[0].NameEntryField then Exit;
  end;
  // set inactive
  if(Interaction > -1) then
  begin
  OldNum := Interactions[Interaction].Num;
  OldTyp := Interactions[Interaction].Typ;
  end;
  if(Num > -1) then
  begin
    NewNum := Interactions[Num].Num;
    NewTyp := Interactions[Num].Typ;
  end;
  if(Interaction > -1) then
  begin
    case OldTyp of
      iButton:  Button[OldNum].Selected := false;
      iText:    Text[OldNum].Selected := false;
      iSelectS: SelectsS[OldNum].Selected := false;
      //Button Collection Mod
      iBCollectionChild:
        begin
          Button[OldNum].Selected := false;

          // deselect collection if next button is not from collection
          if (NewTyp <> iButton) or (Button[NewNum].Parent <> Button[OldNum].Parent) then
            ButtonCollection[Button[OldNum].Parent-1].Selected := false;
        end;
    end;
  end;
  SelInteraction := Num;
  if(Num = -1) then exit;
  // set active
  case NewTyp of
    iButton:  Button[NewNum].Selected := true;
    iText:    Text[NewNum].Selected := true;
    iSelectS: SelectsS[NewNum].Selected := true;

    //Button Collection Mod
    iBCollectionChild:
      begin
        Button[NewNum].Selected := true;
        ButtonCollection[Button[NewNum].Parent-1].Selected := true;
      end;
  end;
end;

//----------------------
//LoadFromTheme - Load BG, Texts, Statics and
//Button Collections from ThemeBasic
//----------------------
procedure TMenu.LoadFromTheme(const ThemeBasic: TThemeBasic);
var
  I: integer;
begin
  //Add Button Collections (Set Button CollectionsLength)
  //Button Collections are Created when the first ChildButton is Created
  PrepareButtonCollections(ThemeBasic.ButtonCollection);

  //Add Background
  AddBackground(ThemeBasic.Background);

  //Add Statics and Texts
  for I := 0 to High(ThemeBasic.Statics) do
    AddStatic(ThemeBasic.Statics[I]);

  for I := 0 to High(ThemeBasic.Text) do
    AddText(ThemeBasic.Text[I]);
end;

procedure TMenu.AddBackground(ThemedSettings: TThemeBackground);
  var
    FileExt: string;

  function IsInArray(const Piece: string; const A: array of string): boolean;
  var
    I: integer;
  begin
    Result := false;
  
    for I := 0 to High(A) do
      if (A[I] = Piece) then
      begin
        Result := true;
        Exit;
      end;
  end;

  function TryBGCreate(Typ: cMenuBackground): boolean;
  begin
    Result := true;

    try
      Background := Typ.Create(ThemedSettings);
    except
      on E: EMenuBackgroundError do
      begin //Background failes to create
        Freeandnil(Background);
        Result := false;
      end;
    end;
  end;

begin
  FreeAndNil(Background);

  case ThemedSettings.BGType of
    bgtAuto: begin //Automaticly choose one out of BGT_Texture, BGT_Video or BGT_Color

      if (Length(ThemedSettings.Tex) > 0) then
      begin

        //At first some intelligent try to decide which BG to load
        FileExt := LowerCase(Skin.GetTextureFileName(ThemedSettings.Tex).GetExtension.ToUTF8);

        if IsInArray(FileExt, SUPPORTED_EXTS_BACKGROUNDTEXTURE) then
        begin
          TryBGCreate(TMenuBackgroundTexture)
        end
        else if IsInArray(FileExt, SUPPORTED_EXTS_BACKGROUNDVIDEO) then
          TryBGCreate(TMenuBackgroundVideo);

        //If the intelligent method don't succeed
        //do it by trial and error
        if (Background = nil) then
        begin
          //Try Textured Bg
          if not TryBGCreate(TMenuBackgroundTexture) then
            TryBgCreate(TMenuBackgroundVideo); //Try Video BG

          //Color is fallback if Background = nil
        end;
      end;
    end;

    bgtColor: begin
      try
        Background := TMenuBackgroundColor.Create(ThemedSettings);
      except
        on E: EMenuBackgroundError do
        begin
          Log.LogError(E.Message);
          freeandnil(Background);
        end;
      end;
    end;

    bgtTexture: begin
      try
        Background := TMenuBackgroundTexture.Create(ThemedSettings);
      except
        on E: EMenuBackgroundError do
        begin
          Log.LogError(E.Message);
          freeandnil(Background);
        end;
      end;
    end;

    bgtVideo: begin
      try
        Background := TMenuBackgroundVideo.Create(ThemedSettings);
      except
        on E: EMenuBackgroundError do
        begin
          Log.LogError(E.Message);
          freeandnil(Background);
        end;
      end;
    end;

    bgtNone: begin
      try
        Background := TMenuBackgroundNone.Create(ThemedSettings);
      except
        on E: EMenuBackgroundError do
        begin
          Log.LogError(E.Message);
          freeandnil(Background);
        end;
      end;
    end;

    bgtFade: begin
      try
        Background := TMenuBackgroundFade.Create(ThemedSettings);
      except
        on E: EMenuBackgroundError do
        begin
          Log.LogError(E.Message);
          freeandnil(Background);
        end;
      end;
    end;
  end;

  //Fallback to None Background or Colored Background
  if (Background = nil) then
  begin
    if (ThemedSettings.BGType = bgtColor) then
      Background := TMenuBackgroundNone.Create(ThemedSettings)
    else
      Background := TMenuBackgroundColor.Create(ThemedSettings)
  end;
end;

//----------------------
//PrepareButtonCollections:
//Add Button Collections (Set Button CollectionsLength)
//----------------------
procedure TMenu.PrepareButtonCollections(const Collections: AThemeButtonCollection);
var
  I: integer;
begin
  SetLength(ButtonCollection, Length(Collections));
  for I := 0 to High(ButtonCollection) do
    AddButtonCollection(Collections[I], I);
end;

//----------------------
//AddButtonCollection:
//Create a Button Collection;
//----------------------
procedure TMenu.AddButtonCollection(const ThemeCollection: TThemeButtonCollection; const Num: byte);
var
  BT, BTLen:         integer;
  TempCol, TempDCol: cardinal;

begin
  if (Num > High(ButtonCollection)) then
    exit;

  TempCol := 0;

  // colorize hack
  if (ThemeCollection.Style.Typ = TEXTURE_TYPE_COLORIZED) then
  begin
    TempCol  := RGBFloatToInt(ThemeCollection.Style.ColR, ThemeCollection.Style.ColG, ThemeCollection.Style.ColB);
    TempDCol := RGBFloatToInt(ThemeCollection.Style.DColR, ThemeCollection.Style.DColG, ThemeCollection.Style.DColB);
    // give encoded color to GetTexture()
    ButtonCollection[Num] := TButtonCollection.Create(
      Renderer.GetTexture(Skin.GetTextureFileName(ThemeCollection.Style.Tex), TEXTURE_TYPE_COLORIZED, TempCol),
      Renderer.GetTexture(Skin.GetTextureFileName(ThemeCollection.Style.Tex), TEXTURE_TYPE_COLORIZED, TempDCol));
  end
  else
  begin
    ButtonCollection[Num] := TButtonCollection.Create(Renderer.GetTexture(
      Skin.GetTextureFileName(ThemeCollection.Style.Tex), ThemeCollection.Style.Typ));
  end;

  //Set Parent menu
  ButtonCollection[Num].ScreenButton := @Self.Button;

  //Set Attributes
  ButtonCollection[Num].FirstChild := ThemeCollection.FirstChild;
  ButtonCollection[Num].CountChilds := ThemeCollection.ChildCount;
  ButtonCollection[Num].Parent := Num + 1;

  //Set Style
  ButtonCollection[Num].X := ThemeCollection.Style.X;
  ButtonCollection[Num].Y := ThemeCollection.Style.Y;
  ButtonCollection[Num].W := ThemeCollection.Style.W;
  ButtonCollection[Num].H := ThemeCollection.Style.H;
  if (ThemeCollection.Style.Typ <> TEXTURE_TYPE_COLORIZED) then
  begin
    ButtonCollection[Num].SelectColR := ThemeCollection.Style.ColR;
    ButtonCollection[Num].SelectColG := ThemeCollection.Style.ColG;
    ButtonCollection[Num].SelectColB := ThemeCollection.Style.ColB;
    ButtonCollection[Num].DeselectColR := ThemeCollection.Style.DColR;
    ButtonCollection[Num].DeselectColG := ThemeCollection.Style.DColG;
    ButtonCollection[Num].DeselectColB := ThemeCollection.Style.DColB;
  end;
  ButtonCollection[Num].SelectInt := ThemeCollection.Style.Int;
  ButtonCollection[Num].DeselectInt := ThemeCollection.Style.DInt;
  ButtonCollection[Num].Texture.TexX1 := 0;
  ButtonCollection[Num].Texture.TexY1 := 0;
  ButtonCollection[Num].Texture.TexX2 := 1;
  ButtonCollection[Num].Texture.TexY2 := 1;
  ButtonCollection[Num].BackgroundAlpha := ThemeCollection.Style.Alpha;
  ButtonCollection[Num].Texture.Alpha := ThemeCollection.Style.Alpha;
  ButtonCollection[Num].DeSelectTexture.Alpha := ThemeCollection.Style.Alpha;
  ButtonCollection[Num].Texture.ScaleMode := ThemeCollection.Style.ScaleMode;
  ButtonCollection[Num].DeSelectTexture.ScaleMode := ThemeCollection.Style.ScaleMode;
  ButtonCollection[Num].SetSelect(false);

  ButtonCollection[Num].Reflection := ThemeCollection.Style.Reflection;
  ButtonCollection[Num].Reflectionspacing := ThemeCollection.Style.ReflectionSpacing;
  ButtonCollection[Num].DeSelectReflectionspacing := ThemeCollection.Style.DeSelectReflectionSpacing;

  ButtonCollection[Num].Z := ThemeCollection.Style.Z;
  ButtonCollection[Num].ConfigureFocus(ThemeCollection.Style.FocusWidth,
    ThemeCollection.Style.FocusInset, ThemeCollection.Style.FocusRadius,
    ThemeCollection.Style.FocusColR, ThemeCollection.Style.FocusColG,
    ThemeCollection.Style.FocusColB, ThemeCollection.Style.FocusAlpha,
    ThemeCollection.Style.FocusDuration);


  //Some Things from ButtonFading
  ButtonCollection[Num].SelectH := ThemeCollection.Style.SelectH;
  ButtonCollection[Num].SelectW := ThemeCollection.Style.SelectW;

  ButtonCollection[Num].Fade := ThemeCollection.Style.Fade;
  ButtonCollection[Num].FadeText := ThemeCollection.Style.FadeText;
  if (ThemeCollection.Style.Typ = TEXTURE_TYPE_COLORIZED) then
  begin
    ButtonCollection[Num].FadeTex := Renderer.GetTexture(
      Skin.GetTextureFileName(ThemeCollection.Style.FadeTex), TEXTURE_TYPE_COLORIZED, TempCol)
  end
  else
  begin
    ButtonCollection[Num].FadeTex := Renderer.GetTexture(
      Skin.GetTextureFileName(ThemeCollection.Style.FadeTex), ThemeCollection.Style.Typ);
  end;
  ButtonCollection[Num].FadeTexPos := ThemeCollection.Style.FadeTexPos;
  if (ButtonCollection[Num].FadeTex <> nil) then
    ButtonCollection[Num].FadeTex.ScaleMode := ThemeCollection.Style.ScaleMode;

  BTLen := Length(ThemeCollection.Style.Text);
  for BT := 0 to BTLen-1 do
  begin
      AddButtonText(ButtonCollection[Num], ThemeCollection.Style.Text[BT].X, ThemeCollection.Style.Text[BT].Y,
        ThemeCollection.Style.Text[BT].ColR, ThemeCollection.Style.Text[BT].ColG, ThemeCollection.Style.Text[BT].ColB,
        ThemeCollection.Style.Text[BT].Font, ThemeCollection.Style.Text[BT].Style, ThemeCollection.Style.Text[BT].Size,
        ThemeCollection.Style.Text[BT].Align, ThemeCollection.Style.Text[BT].Text);
  end;
end;

function TMenu.AddStatic(ThemeStatic: TThemeStatic): integer;
var TexturePath: IPath;
begin
  if (ThemeStatic.KeyCap <> '') and (ThemeStatic.W > 0) and (ThemeStatic.H > 0) then
    TexturePath := PATH_NONE
  else
  begin
    ThemeStatic.KeyCap := '';
    TexturePath := Skin.GetTextureFileName(ThemeStatic.Tex);
  end;
  Result := AddStatic(ThemeStatic.X, ThemeStatic.Y, ThemeStatic.W, ThemeStatic.H, ThemeStatic.Z,
    ThemeStatic.ColR, ThemeStatic.ColG, ThemeStatic.ColB,
    ThemeStatic.TexX1, ThemeStatic.TexY1, ThemeStatic.TexX2, ThemeStatic.TexY2, ThemeStatic.Alpha,
    TexturePath, ThemeStatic.Typ, $FFFFFF, ThemeStatic.Reflection, ThemeStatic.Reflectionspacing);
  if Result >= 0 then
  begin
    Statics[Result].KeyCap := ThemeStatic.KeyCap;
    Statics[Result].Texture.ScaleMode := ThemeStatic.ScaleMode;
    Statics[Result].Texture.CornerRadius := ThemeStatic.CornerRadius;
  end;
end;

function TMenu.AddStaticPosition(static: TThemePosition): integer;
begin
  Result := AddStatic(
    static.X,
    static.Y,
    static.W,
    static.H,
    PATH_NONE
  );
  if (Result >= 0) then
  begin
    Statics[Result].Texture.ScaleMode := static.ScaleMode;
  end;
end;

function TMenu.AddStaticRectangle(static: TThemeStaticRectangle): integer;
begin
  Result := AddStatic(
    static.X,
    static.Y,
    static.W,
    static.H,
    PATH_NONE
  );
  if Result >= 0 then
  begin
    Statics[Result].Texture.Z := static.Z;
    Statics[Result].Texture.CornerRadius := static.CornerRadius;
    Statics[Result].Texture.ScaleMode := static.ScaleMode;
  end;
end;

function TMenu.AddStaticAlphaRectangle(static: TThemeStaticAlphaRectangle): integer;
begin
  Result := AddStatic(
    static.X,
    static.Y,
    static.W,
    static.H,
    static.Z,
    // Color R G B
    0, 0, 0,
    // TexX/Y
    0, 0, 0, 0,
    static.Alpha,
    PATH_NONE,
    TEXTURE_TYPE_PLAIN,
    // Color
    1,
    // Reflection, reflection spacing
    false, 0
  );
  if Result >= 0 then
  begin
    Statics[Result].Texture.CornerRadius := static.CornerRadius;
    Statics[Result].Texture.ScaleMode := static.ScaleMode;
  end;
end;

function TMenu.AddStaticColorRectangle(static: TThemeStaticColorRectangle): integer;
begin
  Result := AddStatic(
    static.X,
    static.Y,
    static.W,
    static.H,
    static.Z,
    static.ColR,
    static.ColG,
    static.ColB,
    PATH_NONE,
    TEXTURE_TYPE_PLAIN
  );
end;

function TMenu.AddStatic(X, Y, W, H: real; const TexName: IPath): integer;
begin
  Result := AddStatic(X, Y, W, H, TexName, TEXTURE_TYPE_PLAIN);
end;

function TMenu.AddStatic(X, Y, W, H: real;
       ColR, ColG, ColB: real;
			 const TexName: IPath;
			 Typ: TTextureType): integer;
begin
  Result := AddStatic(X, Y, W, H, ColR, ColG, ColB, TexName, Typ, $FFFFFF);
end;

function TMenu.AddStatic(X, Y, W, H, Z: real;
       ColR, ColG, ColB: real;
			 const TexName: IPath;
			 Typ: TTextureType): integer;
begin
  Result := AddStatic(X, Y, W, H, Z, ColR, ColG, ColB, TexName, Typ, $FFFFFF);
end;

function TMenu.AddStatic(X, Y, W, H: real;
       const TexName: IPath;
			 Typ: TTextureType): integer;
var
  StatNum: integer;
begin
  // adds static
  StatNum := Length(Statics);
  SetLength(Statics, StatNum + 1);
  Statics[StatNum] := TStatic.Create(Renderer.GetTexture(TexName, Typ, $FF00FF)); // new skin

  // configures static
  Statics[StatNum].Texture.X := X;
  Statics[StatNum].Texture.Y := Y;
  Statics[StatNum].Texture.W := W;
  Statics[StatNum].Texture.H := H;
  Statics[StatNum].Visible := true;
  Result := StatNum;
end;

function TMenu.AddStatic(X, Y, W, H: real;
                         ColR, ColG, ColB: real;
			 const TexName: IPath;
			 Typ: TTextureType;
			 Color: integer): integer;
begin
  Result := AddStatic(X, Y, W, H, 0, ColR, ColG, ColB, TexName, Typ, Color);
end;

function TMenu.AddStatic(X, Y, W, H, Z: real;
                         ColR, ColG, ColB: real;
			 const TexName: IPath;
			 Typ: TTextureType;
			 Color: integer): integer;
begin
  Result := AddStatic(X, Y, W, H, Z, ColR, ColG, ColB, 0, 0, 1, 1, 1, TexName, Typ, Color, false, 0);
end;

function TMenu.AddStatic(X, Y, W, H, Z: real;
                         ColR, ColG, ColB: real;
			 TexX1, TexY1, TexX2, TexY2: real; Alpha: real;
			 const TexName: IPath;
			 Typ: TTextureType;
			 Color: integer;
			 Reflection: boolean;
			 ReflectionSpacing: real): integer;
var
  StatNum: integer;
begin
  // adds static
  StatNum := Length(Statics);
  SetLength(Statics, StatNum + 1);

  // colorize hack
  if (Typ = TEXTURE_TYPE_COLORIZED) then
  begin
    // give encoded color to GetTexture()
    Statics[StatNum] := TStatic.Create(Renderer.GetTexture(TexName, Typ, RGBFloatToInt(ColR, ColG, ColB)));
  end
  else
  begin
    Statics[StatNum] := TStatic.Create(Renderer.GetTexture(TexName, Typ, Color)); // new skin
  end;

  // configures static
  Statics[StatNum].Texture.X := X;
  Statics[StatNum].Texture.Y := Y;

  //Set height and width via sprite size if omitted
  if(H = 0) then
    Statics[StatNum].Texture.H := Statics[StatNum].Texture.H
  else
    Statics[StatNum].Texture.H := H;

  if(W = 0) then
    Statics[StatNum].Texture.W := Statics[StatNum].Texture.W
  else
    Statics[StatNum].Texture.W := W;

  Statics[StatNum].Texture.Z := Z;
  if (Typ <> TEXTURE_TYPE_COLORIZED) then
  begin
    Statics[StatNum].Texture.ColR := ColR;
    Statics[StatNum].Texture.ColG := ColG;
    Statics[StatNum].Texture.ColB := ColB;
  end;
  Statics[StatNum].Texture.TexX1 := TexX1;
  Statics[StatNum].Texture.TexY1 := TexY1;
  Statics[StatNum].Texture.TexX2 := TexX2;
  Statics[StatNum].Texture.TexY2 := TexY2;
  Statics[StatNum].Texture.Alpha := Alpha;
  Statics[StatNum].Visible := true;

  //ReflectionMod
  Statics[StatNum].Reflection := Reflection;
  Statics[StatNum].ReflectionSpacing := ReflectionSpacing;

  Result := StatNum;
end;

function TMenu.AddListItem(X, Y, W, H, Z: real;
       ColR, ColG, ColB: real;
       DColR, DColG, DColB: real;
			 const TexName: IPath;
			 const DTexName: IPath;
			 Typ: TTextureType;
			 Reflection: boolean;
			 ReflectionSpacing: real): integer;
var
  StatNum: integer;
begin
  // adds static
  StatNum := Length(StaticsList);
  SetLength(StaticsList, StatNum + 1);

  StaticsList[StatNum] := TStatic.Create(Renderer.GetTexture(TexName, Typ, RGBFloatToInt(ColR, ColG, ColB)));
  StaticsList[StatNum].TextureSelect := Renderer.GetTexture(TexName, Typ, RGBFloatToInt(ColR, ColG, ColB));
  StaticsList[StatNum].TextureDeselect := Renderer.GetTexture(DTexName, Typ, RGBFloatToInt(DColR, DColG, DColB));

  // configures static
  StaticsList[StatNum].Texture.X := X;
  StaticsList[StatNum].TextureSelect.X := X;
  StaticsList[StatNum].TextureDeselect.X := X;
  StaticsList[StatNum].Texture.Y := Y;
  StaticsList[StatNum].TextureSelect.Y := Y;
  StaticsList[StatNum].TextureDeSelect.Y := Y;

  //Set height and width via sprite size if omitted
  if(H = 0) then
  begin
    StaticsList[StatNum].Texture.H := StaticsList[StatNum].Texture.H;
    StaticsList[StatNum].TextureSelect.H := StaticsList[StatNum].Texture.H;
    StaticsList[StatNum].TextureDeSelect.H := StaticsList[StatNum].Texture.H;
  end
  else
  begin
    StaticsList[StatNum].Texture.H := H;
    StaticsList[StatNum].TextureSelect.H := H;
    StaticsList[StatNum].TextureDeSelect.H := H;
  end;

  if(W = 0) then
  begin
    StaticsList[StatNum].Texture.W := StaticsList[StatNum].Texture.W;
    StaticsList[StatNum].TextureSelect.W := StaticsList[StatNum].Texture.W;
    StaticsList[StatNum].TextureDeSelect.W := StaticsList[StatNum].Texture.W;
  end
  else
  begin
    StaticsList[StatNum].Texture.W := W;
    StaticsList[StatNum].TextureSelect.W := W;
    StaticsList[StatNum].TextureDeselect.W := W;
  end;

  StaticsList[StatNum].Texture.Z := Z;
  StaticsList[StatNum].TextureSelect.Z := Z;
  StaticsList[StatNum].TextureDeSelect.Z := Z;

  if (Typ <> TEXTURE_TYPE_COLORIZED) then
  begin
    StaticsList[StatNum].Texture.ColR := ColR;
    StaticsList[StatNum].Texture.ColG := ColG;
    StaticsList[StatNum].Texture.ColB := ColB;

    StaticsList[StatNum].TextureSelect.ColR := ColR;
    StaticsList[StatNum].TextureSelect.ColG := ColG;
    StaticsList[StatNum].TextureSelect.ColB := ColB;

    StaticsList[StatNum].TextureDeSelect.ColR := ColR;
    StaticsList[StatNum].TextureDeSelect.ColG := ColG;
    StaticsList[StatNum].TextureDeSelect.ColB := ColB;
  end;

  StaticsList[StatNum].Visible := true;

  //ReflectionMod
  StaticsList[StatNum].Reflection := Reflection;
  StaticsList[StatNum].ReflectionSpacing := ReflectionSpacing;

  Result := StatNum;
end;

function TMenu.AddKeyHint(ThemeText: TThemeText): integer;
begin
  Result := AddText(ThemeText);
  // Rich text is opt-in for trusted theme/language hints, not song metadata.
  Text[Result].InlineMarkup := true;
  Text[Result].KeyHintRowHeight := ThemeText.H;
  Text[Result].Text := ThemeText.Text;
end;

function TMenu.AddText(ThemeText: TThemeText): integer;
begin
  Result := AddText(ThemeText.X, ThemeText.Y, ThemeText.W, ThemeText.H, ThemeText.Font, ThemeText.Style, ThemeText.Size,
    ThemeText.ColR, ThemeText.ColG, ThemeText.ColB, ThemeText.Align, ThemeText.Text, ThemeText.Reflection, ThemeText.ReflectionSpacing, ThemeText.Z, ThemeText.Writable);
  Text[Result].FontFile := ThemeText.FontFile;
  if (ThemeText.FontFile <> nil) and ThemeText.FontFile.IsSet then Text[Result].Text := ThemeText.Text;
end;

function TMenu.AddText(X, Y: real; const Text_: UTF8String): integer;
var
  TextNum: integer;
begin
  // adds text
  TextNum := Length(Text);
  SetLength(Text, TextNum + 1);
  Text[TextNum] := TText.Create(X, Y, Text_);
  Result := TextNum;
end;

function TMenu.AddText(X, Y: real;
                      Font, Style: integer;
                      Size, ColR, ColG, ColB: real;
                      const Text: UTF8String): integer;
begin
  Result := AddText(X, Y, 0, 0, Font, Style, Size, ColR, ColG, ColB, 0, Text, false, 0, 0, false);
end;

function TMenu.AddText(X, Y, W, H: real;
                       Font, Style: integer;
                       Size, ColR, ColG, ColB: real;
                       Align: integer;
                       const Text_: UTF8String;
                       Reflection_: boolean;
                       ReflectionSpacing_: real;
                       Z : real;
                       Writable: boolean): integer;
var
  TextNum: integer;
begin
  // adds text
  TextNum := Length(Text);
  SetLength(Text, TextNum + 1);
  Text[TextNum] := TText.Create(X, Y, W, H, Font, Style, Size, ColR, ColG, ColB, Align, Text_, Reflection_, ReflectionSpacing_, Z, Writable);
  Result := TextNum;
end;

//Function that Set Length of Button boolean in one Step instead of register new Memory for every Button
procedure TMenu.SetButtonLength(Length: cardinal);
begin
  if (ButtonPos = -1) and (Length > 0) then
  begin
    //Set Length of Button
    SetLength(Button, Length);

    //Set ButtonPos to start with 0
    ButtonPos := 0;
  end;
end;

// Method to add a button in our TMenu. It returns the assigned ButtonNumber
function TMenu.AddButton(ThemeButton: TThemeButton): integer;
var
  BT:    integer;
  BTLen: integer;
begin
  Result := AddButton(ThemeButton.X, ThemeButton.Y, ThemeButton.W, ThemeButton.H,
    ThemeButton.ColR, ThemeButton.ColG, ThemeButton.ColB, ThemeButton.Int,
    ThemeButton.DColR, ThemeButton.DColG, ThemeButton.DColB, ThemeButton.DInt,
    Skin.GetTextureFileName(ThemeButton.Tex), ThemeButton.Typ,
    ThemeButton.Reflection, ThemeButton.Reflectionspacing, ThemeButton.DeSelectReflectionspacing);

  Button[Result].HasDeselectAlpha := ThemeButton.HasDAlpha;
  Button[Result].DeselectAlpha := ThemeButton.DAlpha;
  Button[Result].BackgroundAlpha := ThemeButton.Alpha;
  Button[Result].Texture.Alpha := ThemeButton.Alpha;
  Button[Result].DeSelectTexture.Alpha := ThemeButton.Alpha;
  Button[Result].Texture.ScaleMode := ThemeButton.ScaleMode;
  Button[Result].DeSelectTexture.ScaleMode := ThemeButton.ScaleMode;

  Button[Result].Z := ThemeButton.Z;
  Button[Result].ConfigureFocus(ThemeButton.FocusWidth, ThemeButton.FocusInset,
    ThemeButton.FocusRadius, ThemeButton.FocusColR, ThemeButton.FocusColG,
    ThemeButton.FocusColB, ThemeButton.FocusAlpha, ThemeButton.FocusDuration);


  //Button Visibility
  Button[Result].Visible := ThemeButton.Visible;

  //Some Things from ButtonFading
  Button[Result].SelectH := ThemeButton.SelectH;
  Button[Result].SelectW := ThemeButton.SelectW;

  Button[Result].Fade := ThemeButton.Fade;
  Button[Result].FadeText := ThemeButton.FadeText;
  if ThemeButton.Fade then
  begin
    if (ThemeButton.Typ = TEXTURE_TYPE_COLORIZED) then
    begin
      Button[Result].FadeTex := Renderer.GetTexture(
        Skin.GetTextureFileName(ThemeButton.FadeTex), TEXTURE_TYPE_COLORIZED,
        RGBFloatToInt(ThemeButton.ColR, ThemeButton.ColG, ThemeButton.ColB));
    end
    else
    begin
      Button[Result].FadeTex := Renderer.GetTexture(
        Skin.GetTextureFileName(ThemeButton.FadeTex), ThemeButton.Typ);
    end;
  end;

  if (Button[Result].FadeTex <> nil) then
    Button[Result].FadeTex.ScaleMode := ThemeButton.ScaleMode;

  Button[Result].FadeTexPos := ThemeButton.FadeTexPos;

  BTLen := Length(ThemeButton.Text);
  SetLength(Button[Result].TextColors, BTLen);
  for BT := 0 to BTLen-1 do
  begin
    AddButtonText(ThemeButton.Text[BT].X, ThemeButton.Text[BT].Y,
      ThemeButton.Text[BT].ColR, ThemeButton.Text[BT].ColG, ThemeButton.Text[BT].ColB,
      ThemeButton.Text[BT].Font, ThemeButton.Text[BT].Style, ThemeButton.Text[BT].Size,
      ThemeButton.Text[BT].Align, ThemeButton.Text[BT].Text);
    with Button[Result].TextColors[BT] do
    begin
      Enabled := ThemeButton.Text[BT].FocusColors;
      R := ThemeButton.Text[BT].ColR; G := ThemeButton.Text[BT].ColG; B := ThemeButton.Text[BT].ColB;
      DR := ThemeButton.Text[BT].DColR; DG := ThemeButton.Text[BT].DColG; DB := ThemeButton.Text[BT].DColB;
    end;
    if ThemeButton.Text[BT].FocusColors and not Button[Result].Selected then
    begin
      Button[Result].Text[BT].ColR := ThemeButton.Text[BT].DColR;
      Button[Result].Text[BT].ColG := ThemeButton.Text[BT].DColG;
      Button[Result].Text[BT].ColB := ThemeButton.Text[BT].DColB;
    end;
    Button[Result].Text[BT].FontFile := ThemeButton.Text[BT].FontFile;
    if (ThemeButton.Text[BT].FontFile <> nil) and ThemeButton.Text[BT].FontFile.IsSet then
      Button[Result].Text[BT].Text := ThemeButton.Text[BT].Text;
  end;

  // button collection mod
  if (ThemeButton.Parent <> 0) then
  begin
    // if collection exists then change interaction to child button
    if (@ButtonCollection[ThemeButton.Parent-1] <> nil) then
    begin
      Interactions[High(Interactions)].Typ := iBCollectionChild;
      Button[Result].Visible := false;

      for BT := 0 to BTLen-1 do
        Button[Result].Text[BT].Alpha := 0;

      Button[Result].Parent := ThemeButton.Parent;
      if (ButtonCollection[ThemeButton.Parent-1].Fade) then
        Button[Result].Texture.Alpha := 0;
    end;
  end;
end;

function TMenu.AddButton(X, Y, W, H: real; const TexName: IPath): integer;
begin
  Result := AddButton(X, Y, W, H, TexName, TEXTURE_TYPE_PLAIN, false);
end;

function TMenu.AddButton(X, Y, W, H: real; const TexName: IPath; Typ: TTextureType; Reflection: boolean): integer;
begin
  Result := AddButton(X, Y, W, H, 1, 1, 1, 1, 1, 1, 1, 0.5, TexName, TEXTURE_TYPE_PLAIN, Reflection, 15, 15);
end;

function TMenu.AddButton(X, Y, W, H, ColR, ColG, ColB, Int, DColR, DColG, DColB, DInt: real;
                         const TexName: IPath;
			 Typ: TTextureType;
                         Reflection: boolean;
			 ReflectionSpacing, DeSelectReflectionSpacing: real): integer;
begin
  // adds button
  //SetLength is used once to reduce Memory usement
  if (ButtonPos <> -1) then
  begin
    Result := ButtonPos;
    Inc(ButtonPos)
  end
  else //Old Method -> Reserve new Memory for every Button
  begin
    Result := Length(Button);
    SetLength(Button, Result + 1);
  end;

  // colorize hack
  if (Typ = TEXTURE_TYPE_COLORIZED) then
  begin
    // give encoded color to GetTexture()
    Button[Result] := TButton.Create(Renderer.GetTexture(TexName, Typ, RGBFloatToInt(ColR, ColG, ColB)),
                                     Renderer.GetTexture(TexName, Typ, RGBFloatToInt(DColR, DColG, DColB)));
  end
  else
  begin
    Button[Result] := TButton.Create(Renderer.GetTexture(TexName, Typ));
  end;

  // configures button
  Button[Result].X := X;
  Button[Result].Y := Y;
  Button[Result].YInit := Y;
  Button[Result].W := W;
  Button[Result].H := H;
  if (Typ <> TEXTURE_TYPE_COLORIZED) then
  begin
    Button[Result].SelectColR := ColR;
    Button[Result].SelectColG := ColG;
    Button[Result].SelectColB := ColB;
    Button[Result].DeselectColR := DColR;
    Button[Result].DeselectColG := DColG;
    Button[Result].DeselectColB := DColB;
  end;
  Button[Result].SelectInt := Int;
  Button[Result].DeselectInt := DInt;
  Button[Result].Texture.TexX1 := 0;
  Button[Result].Texture.TexY1 := 0;
  Button[Result].Texture.TexX2 := 1;
  Button[Result].Texture.TexY2 := 1;
  Button[Result].SetSelect(false);

  Button[Result].Reflection := Reflection;
  Button[Result].Reflectionspacing := ReflectionSpacing;
  Button[Result].DeSelectReflectionspacing := DeSelectReflectionSpacing;

  // button collection mod
  Button[Result].Parent := 0;

  // adds interaction
  AddInteraction(iButton, Result);
  Interaction := 0;
end;

// method to draw our tmenu and all his child buttons
function TMenu.DrawBG: boolean;
begin
  Background.Draw;
  Result := true;
end;

function TMenu.DrawFG: boolean;
var
  J: integer;
begin
  // Draw all ButtonCollections
  for J := 0 to High(ButtonCollection) do
    ButtonCollection[J].Draw;

  // We don't forget about newly implemented static for nice skin ...
  for J := 0 to High(Statics) do
    Statics[J].Draw;

  // ... and slightly implemented menutext unit
  for J := 0 to High(Text) do
    Text[J].Draw;

  // Second, we draw all of our buttons
  for J := 0 to High(Button) do
    Button[J].Draw;

  for J := 0 to High(SelectsS) do
    SelectsS[J].Draw;

  Result := true;
end;

procedure TMenu.InitScrollBar;
var
  MaxY2, ScrollBarH: real;
  J: integer;
begin
  MaxY2 := 0.0;
  for J := Low(Widgets) to High(Widgets) do
    MaxY2 := Max(MaxY2, Widgets[J].Y + Widgets[J].H);
  ScrollRatio := (MaxY2 - ScrollArea.Y) / ScrollArea.H;
  ScrollBarH := ScrollArea.H / ScrollRatio;
  if (ScrollBarH > ScrollArea.H) then
    ScrollBarH := ScrollArea.H;
  ScrollBar := TMenuScrollBar.Create(Theme.OptionsSub.ScrollBar,
                                     ScrollArea.X + ScrollArea.W + Theme.OptionsSub.ScrollBar.HSpacing,
                                     ScrollArea.Y,
                                     ScrollBarH,
                                     ScrollArea.Y + ScrollArea.H - ScrollBarH);
end;

procedure TMenu.ResetScroll();
var
  J: integer;
begin
  for J := Low(Widgets) to High(Widgets) do
    Widgets[J].ScrollOffset := 0.0;
  ScrollBar.Y := ScrollArea.Y;
end;

function TMenu.Draw: boolean;
begin
  DrawBG;
  DrawFG;
  Result := true;
end;

{
function TMenu.GetNextScreen(): PMenu;
begin
  Result := NextScreen;
end;
}

{
function TMenu.AddWidget(X, Y: UInt16; WidgetSrc: PSDL_Surface): Int16;
var
  WidgetNum: Int16;
begin
  if (Assigned(WidgetSrc)) then
  begin
    WidgetNum := Length(WidgetsSrc);

    SetLength(WidgetsSrc, WidgetNum + 1);
    SetLength(WidgetsRect, WidgetNum + 1);

    WidgetsSrc[WidgetNum] := WidgetSrc;
    WidgetsRect[WidgetNum] := new(PSDL_Rect);
    WidgetsRect[WidgetNum]^.x := X;
    WidgetsRect[WidgetNum]^.y := Y;
    WidgetsRect[WidgetNum]^.w := WidgetSrc^.w;
    WidgetsRect[WidgetNum]^.h := WidgetSrc^.h;

    Result := WidgetNum;
  end
  else
    Result := -1;
end;
}

{
procedure TMenu.ClearWidgets(MinNumber: Int16);
var
  J: Int16;
begin
  for J := MinNumber to (Length(WidgetsSrc) - 1) do
  begin
    SDL_FreeSurface(WidgetsSrc[J]);
    dispose(WidgetsRect[J]);
  end;

  SetLength(WidgetsSrc, MinNumber);
  SetLength(WidgetsRect, MinNumber);
end;
}

function TMenu.IsSelectable(Int: cardinal): boolean;
begin
  Result := true;
  case Interactions[Int].Typ of
    //Button
    iButton: Result := Button[Interactions[Int].Num].Visible and Button[Interactions[Int].Num].Selectable;

    //Select Slide
    iSelectS: Result := SelectsS[Interactions[Int].Num].Visible;

    //ButtonCollection Child
    iBCollectionChild:
      Result := (ButtonCollection[Button[Interactions[Int].Num].Parent - 1].FirstChild - 1 = Int) and ((Interactions[Interaction].Typ <> iBCollectionChild) or (Button[Interactions[Interaction].Num].Parent <> Button[Interactions[Int].Num].Parent));
  end;
end;

// implemented for the sake of usablility
// [curser down] picks the button left to the actual atm
// this behaviour doesn't make sense for two rows of buttons
procedure TMenu.InteractPrevRow;
var
  Int: integer;
begin
  // these two procedures just make sense for at least 5 buttons, because we
  // usually start a second row when there are more than 4 buttons
  Int := Interaction;

  Int := Int - 4;//ceil(Length(Interactions) / 2);

  //Set Interaction
  if ((Int < 0) or (Int > Length(Interactions) - 1)) then
    Int         := Interaction // invalid button, keep current one
  else
    Interaction := Int;        // select row above
end;

procedure TMenu.InteractNextRow;
var
  Int: integer;
begin
  Int := Interaction;

  Int := Int + 4; //ceil(Length(Interactions) / 2);

  //Set Interaction
  if ((Int < 0) or (Int > Length(Interactions) - 1)) then
    Int         := Interaction // invalid button, keep current one
  else
    Interaction := Int;        // select row above

end;

procedure TMenu.InteractNext;
var
  Int: integer;
begin
  Int := Interaction;

  // change interaction as long as it's needed
  repeat
    Int := (Int + 1) mod Length(Interactions);

    //If no Interaction is Selectable Simply Select Next
    if (Int = Interaction) then
      Break;

  until IsSelectable(Int);

  //Set Interaction
  Interaction := Int;
  if (Scrollable and InteractionIsScrollable) then
    UpdateScrollPosition;

end;

procedure TMenu.InteractPrev;
var
  Int: integer;
begin
  Int := Interaction;
  if Int < 0 then
  begin
       Int := 0;
  end;

  // change interaction as long as it's needed
  repeat
    Int := Int - 1;
    if Int = -1 then
      Int := High(Interactions);

    //If no Interaction is Selectable Simply Select Next
    if (Int = Interaction) then
      Break;
  until IsSelectable(Int);

  //Set Interaction
  Interaction := Int;
  if (Scrollable and InteractionIsScrollable) then
    UpdateScrollPosition;
end;

procedure TMenu.UpdateScrollPosition();
var
  Y1, Y2, YInit: real;
  TopVisible, BottomVisible: boolean;
  ScrollOffset: real;
begin
  case Interactions[Interaction].Typ of
    //Button
    iButton:
    begin
      Y1 := Button[Interactions[Interaction].Num].Y;
      Y2 := Button[Interactions[Interaction].Num].Y + Button[Interactions[Interaction].Num].H;
      YInit := Button[Interactions[Interaction].Num].YInit;
    end;

    //Select Slide
    iSelectS:
    begin
      Y1 := SelectsS[Interactions[Interaction].Num].Y;
      Y2 := SelectsS[Interactions[Interaction].Num].Y + SelectsS[Interactions[Interaction].Num].H;
      YInit := SelectsS[Interactions[Interaction].Num].YInit;
    end;
  end;
  TopVisible := (Y1 > ScrollArea.Y) and (Y1 < (ScrollArea.Y + ScrollArea.H));
  BottomVisible := Y2 < (ScrollArea.Y + ScrollArea.H);
  if (TopVisible and BottomVisible) then
  begin
    Exit;
  end;

  // item is below the scroll area
  if (Y2 > (ScrollArea.Y + ScrollArea.H)) then
  begin
    // New Y = (ScrollArea.Y + ScrollArea.H) - margin - item.h
    // diff = new Y - item.y
    //ScrollAmount := ScrollArea.Y + ScrollArea.H - Y2;
    ScrollOffset := ScrollArea.Y + ScrollArea.H - (Y2 - Y1) - YInit;
    ScrollMenu(ScrollOffset);
    ScrollBar.Move(-1 * ScrollOffset / ScrollRatio);
  end
  else if (Y1 < (ScrollArea.Y)) then
  begin
    //ScrollAmount := (ScrollArea.Y) - Y1;
    ScrollOffset := ScrollArea.Y - YInit;
    ScrollMenu(ScrollOffset);
    ScrollBar.Move(-1 * ScrollOffset / ScrollRatio);
  end;
end;

function TMenu.InteractionIsScrollable(): boolean;
begin
  case Interactions[Interaction].Typ of
    iButton:  Result := Button[Interactions[Interaction].Num].Scrollable;
    iSelectS: Result := SelectsS[Interactions[Interaction].Num].Scrollable;
  else
    Result := false;
  end;
end;

procedure TMenu.ScrollMenu(Offset: real);
var
  J: integer;
begin
  for J := Low(Widgets) to High(Widgets) do
    Widgets[J].Y := Widgets[J].YInit + Offset;
end;

procedure TMenu.ScrollMenuInc(ScrollAmount: real);
var
  J: integer;
  WidgetScrollAmount: real;
begin
  ScrollAmount := ScrollBar.Move(ScrollBar.Y - ScrollBar.YInit + ScrollAmount);
  WidgetScrollAmount := -1 * ScrollAmount * ScrollRatio;
  for J := Low(Widgets) to High(Widgets) do
    Widgets[J].Y := Widgets[J].Y + WidgetScrollAmount;
end;

procedure TMenu.FadeTo(Screen: PMenu);
begin
  if LibraryLockdown.Active and ((Screen = nil) or
    (Screen = @ScreenEditSub) or
    (((Screen = @ScreenOptions) or (Screen^ is TOptionsMenu)) and
      not ((Self = ScreenOptions) or (Self is TOptionsMenu)))) then
    if not RequestLockdownAccess(Screen) then Exit;
  Display.Fade := 0;
  Display.NextScreen := Screen;
end;

procedure TMenu.FadeTo(Screen: PMenu; aSound: TAudioPlaybackStream);
begin
  FadeTo( Screen );
  AudioPlayback.PlaySound( aSound );
end;

procedure OnSaveEncodingError(Value: boolean; Data: Pointer);
begin
  Display.CheckOK := Value;
  if (Value) then
  begin
    //Hack to Finish Singscreen correct on Exit with Q Shortcut
    if (Display.NextScreenWithCheck = nil) then
    begin
      if (Display.CurrentScreen = @ScreenSing) then
        ScreenSing.Finish
      {else if (Display.CurrentScreen = @ScreenSingModi) then
        ScreenSingModi.Finish;}
    end;
  end
  else
  begin
    Display.NextScreenWithCheck := nil;
  end;
end;

//popup hack
procedure TMenu.CheckFadeTo(Screen: PMenu; Msg: UTF8String);
begin
  Display.Fade := 0;
  Display.NextScreenWithCheck := Screen;
  Display.CheckOK := false;
  ScreenPopupCheck.ShowPopup(msg, OnSaveEncodingError, nil, false);
end;

procedure TMenu.AddButtonText(AddX, AddY: real; const AddText: UTF8String);
begin
  AddButtonText(AddX, AddY, 1, 1, 1, AddText);
end;

procedure TMenu.AddButtonText(AddX, AddY: real; ColR, ColG, ColB: real; const AddText: UTF8String);
var
  Il: integer;
begin
  with Button[High(Button)] do
  begin
    Il := Length(Text);
    SetLength(Text, Il+1);
    SetLength(TextOffset, Il+1);
    Text[Il] := TText.Create(X + AddX, Y + AddY, AddText);
    TextOffset[Il].X := AddX;
    TextOffset[Il].Y := AddY;
    Text[Il].ColR := ColR;
    Text[Il].ColG := ColG;
    Text[Il].ColB := ColB;
    Text[Il].Int := 1;//0.5;
  end;
end;

procedure TMenu.AddButtonText(AddX, AddY: real; ColR, ColG, ColB: real; Font, Style: integer; Size: integer; Align: integer; const AddText: UTF8String);
var
  Il: integer;
begin
  with Button[High(Button)] do
  begin
    Il := Length(Text);
    SetLength(Text, Il+1);
    SetLength(TextOffset, Il+1);
    Text[Il] := TText.Create(X + AddX, Y + AddY, AddText);
    TextOffset[Il].X := AddX;
    TextOffset[Il].Y := AddY;
    Text[Il].ColR := ColR;
    Text[Il].ColG := ColG;
    Text[Il].ColB := ColB;
    Text[Il].Int := 1;//0.5;
    Text[Il].Font := Font;
    Text[Il].Style := Style;
    Text[Il].Size := Size;
    Text[Il].Align := Align;
  end;
end;

procedure TMenu.AddButtonText(CustomButton: TButton; AddX, AddY: real; ColR, ColG, ColB: real; Font, Style: integer; Size: integer; Align: integer; const AddText: UTF8String);
var
  Il: integer;
begin
  with CustomButton do
  begin
    Il := Length(Text);
    SetLength(Text, Il+1);
    Text[Il] := TText.Create(X + AddX, Y + AddY, AddText);
    Text[Il].ColR := ColR;
    Text[Il].ColG := ColG;
    Text[Il].ColB := ColB;
    Text[Il].Int := 1;//0.5;
    Text[Il].Font := Font;
    Text[Il].Style := Style;
    Text[Il].Size := Size;
    Text[Il].Align := Align;
  end;
end;

function TMenu.AddSelectSlide(ThemeSelectS: TThemeSelectSlide; var Data: integer; const Values: array of UTF8String): integer;
var
  SO: integer;
begin
  Result := AddSelectSlide(ThemeSelectS.X, ThemeSelectS.Y, ThemeSelectS.W, ThemeSelectS.H, ThemeSelectS.SkipX, ThemeSelectS.SBGW,
    ThemeSelectS.ColR, ThemeSelectS.ColG, ThemeSelectS.ColB, ThemeSelectS.Int,
    ThemeSelectS.DColR, ThemeSelectS.DColG, ThemeSelectS.DColB, ThemeSelectS.DInt,
    ThemeSelectS.TColR, ThemeSelectS.TColG, ThemeSelectS.TColB, ThemeSelectS.TInt,
    ThemeSelectS.TDColR, ThemeSelectS.TDColG, ThemeSelectS.TDColB, ThemeSelectS.TDInt,
    ThemeSelectS.SBGColR, ThemeSelectS.SBGColG, ThemeSelectS.SBGColB, ThemeSelectS.SBGInt,
    ThemeSelectS.SBGDColR, ThemeSelectS.SBGDColG, ThemeSelectS.SBGDColB, ThemeSelectS.SBGDInt,
    ThemeSelectS.STColR, ThemeSelectS.STColG, ThemeSelectS.STColB, ThemeSelectS.STInt,
    ThemeSelectS.STDColR, ThemeSelectS.STDColG, ThemeSelectS.STDColB, ThemeSelectS.STDInt,
    Skin.GetTextureFileName(ThemeSelectS.Tex), ThemeSelectS.Typ,
    Skin.GetTextureFileName(ThemeSelectS.TexSBG), ThemeSelectS.TypSBG,
    ThemeSelectS.Text, Data);
  for SO := 0 to High(Values) do
    AddSelectSlideOption(Values[SO]);

  SelectsS[High(SelectsS)].Text.Size := ThemeSelectS.TextSize;
  SelectsS[High(SelectsS)].Text.Y := ThemeSelectS.Y + (ThemeSelectS.H /2 ) - (ThemeSelectS.TextSize / 2);

  if (ThemeSelectS.ArrowW > 0) then
  begin
    SelectsS[High(SelectsS)].Tex_SelectS_ArrowL.W := ThemeSelectS.ArrowW;
    SelectsS[High(SelectsS)].Tex_SelectS_ArrowR.W := ThemeSelectS.ArrowW;
  end;
  if (ThemeSelectS.ArrowH > 0) then
  begin
    SelectsS[High(SelectsS)].Tex_SelectS_ArrowL.H := ThemeSelectS.ArrowH;
    SelectsS[High(SelectsS)].Tex_SelectS_ArrowR.H := ThemeSelectS.ArrowH;
  end;
  SelectsS[High(SelectsS)].SetX(ThemeSelectS.X);
  SelectsS[High(SelectsS)].SetY(ThemeSelectS.Y);
  
  SelectsS[High(SelectsS)].Texture.Z := ThemeSelectS.Z;
  SelectsS[High(SelectsS)].TextureSBG.Z := ThemeSelectS.Z;
  SelectsS[High(SelectsS)].Tex_SelectS_ArrowL.Z := ThemeSelectS.Z;
  SelectsS[High(SelectsS)].Tex_SelectS_ArrowR.Z := ThemeSelectS.Z;

  SelectsS[High(SelectsS)].showArrows := ThemeSelectS.showArrows;
  SelectsS[High(SelectsS)].oneItemOnly := ThemeSelectS.oneItemOnly;
  SelectsS[High(SelectsS)].UseInactiveValueColor := ThemeSelectS.UseInactiveValueColor;

  //Generate Lines
  SelectsS[High(SelectsS)].GenLines;

  SelectsS[High(SelectsS)].SelectedOption := SelectsS[High(SelectsS)].SelectOptInt; // refresh
end;

function TMenu.AddSelectSlide(X, Y, W, H, SkipX, SBGW, ColR, ColG, ColB, Int, DColR, DColG, DColB, DInt,
  TColR, TColG, TColB, TInt, TDColR, TDColG, TDColB, TDInt,
  SBGColR, SBGColG, SBGColB, SBGInt, SBGDColR, SBGDColG, SBGDColB, SBGDInt,
  STColR, STColG, STColB, STInt, STDColR, STDColG, STDColB, STDInt: real;
  const TexName: IPath; Typ: TTextureType; const SBGName: IPath; SBGTyp: TTextureType;
  const Caption: UTF8String; var Data: integer): integer;
var
  S: integer;
begin
  S := Length(SelectsS);
  SetLength(SelectsS, S + 1);
  SelectsS[S] := TSelectSlide.Create(X, Y, W, H, SkipX, SBGW, ColR, ColG, ColB, Int, DColR, DColG, DColB, DInt,
  TColR, TColG, TColB, TInt, TDColR, TDColG, TDColB, TDInt,
  SBGColR, SBGColG, SBGColB, SBGInt, SBGDColR, SBGDColG, SBGDColB, SBGDInt,
  STColR, STColG, STColB, STInt, STDColR, STDColG, STDColB, STDInt,
  TexName, Typ, SBGName, SBGTyp, Caption, Data);

  // adds interaction
  AddInteraction(iSelectS, S);
  Result := S;
end;

procedure TMenu.AddSelectSlideOption(const AddText: UTF8String);
begin
  AddSelectSlideOption(High(SelectsS), AddText);
end;

procedure TMenu.AddSelectSlideOption(SelectNo: cardinal; const AddText: UTF8String);
var
  SO: integer;
begin
  SO := Length(SelectsS[SelectNo].TextOptT);

  SetLength(SelectsS[SelectNo].TextOptT, SO + 1);
  SelectsS[SelectNo].TextOptT[SO] := AddText;
{
  SelectsS[S].SelectedOption := SelectsS[S].SelectOptInt; // refresh

  if SO = Selects[S].PData^ then
    Selects[S].SelectedOption := SO;
}
end;

procedure TMenu.UpdateSelectSlideOptions(SelectNum: integer; const Values: array of UTF8String; var Data: integer);
var
  SO: integer;
begin
  SetLength(SelectsS[SelectNum].TextOptT, 0);
  for SO := 0 to High(Values) do
    AddSelectSlideOption(SelectNum, Values[SO]);

  SelectsS[SelectNum].GenLines;

//  SelectsS[SelectNum].SelectedOption := SelectsS[SelectNum].SelectOptInt; // refresh
//  SelectS[SelectNum].SetSelectOpt(Data);
//  SelectS[SelectNum].SelectedOption := 0;//Data;

//  Log.LogError(IntToStr(High(SelectsS[SelectNum].TextOptT)));
//  if 0 <= High(SelectsS[SelectNum].TextOptT) then

  SelectsS[SelectNum].PData := @Data;
  SelectsS[SelectNum].SelectedOption := Data;
end;

procedure TMenu.InteractInc;
var
  Num:   integer;
  Value: integer;
begin
  case Interactions[Interaction].Typ of
    iSelectS: begin
        Num := Interactions[Interaction].Num;
        Value := SelectsS[Num].SelectedOption;
//        Value := (Value + 1) Mod (Length(SelectsS[Num].TextOptT));

        // limit
        Value := Value + 1;
        if Value <= High(SelectsS[Num].TextOptT) then
          SelectsS[Num].SelectedOption := Value;
      end;
    //Button Collection Mod
    iBCollectionChild:
      begin

        //Select Next Button in Collection
        for Num := 1 to High(Button) do
        begin
          Value := (Interaction + Num) Mod Length(Button);
          if Value = 0 then
          begin
            InteractNext;
            Break;
          end;
          if (Button[Value].Parent = Button[Interaction].Parent) then
          begin
            Interaction := Value;
            Break;
          end;
        end;
      end;
    //interact Next if there is Nothing to Change
    else InteractNext;
  end;
end;

procedure TMenu.InteractDec;
var
  Num:   integer;
  Value: integer;
begin
  case Interactions[Interaction].Typ of
    iSelectS: begin
        Num := Interactions[Interaction].Num;
        Value := SelectsS[Num].SelectedOption;
        Value := Value - 1;
//        if Value = -1 then
//          Value := High(SelectsS[Num].TextOptT);

        if Value >= 0 then
          SelectsS[Num].SelectedOption := Value;
      end;
    //Button Collection Mod
    iBCollectionChild:
      begin
        //Select Prev Button in Collection
        for Num := High(Button) downto 1 do
        begin
          Value := (Interaction + Num) Mod Length(Button);
          if Value = High(Button) then
          begin
            InteractPrev;
            Break;
          end;
          if (Button[Value].Parent = Button[Interaction].Parent) then
          begin
            Interaction := Value;
            Break;
          end;
        end;
      end;
    // interact prev if there is nothing to change
    else
      begin
        InteractPrev;
        // if buttoncollection with more than 1 entry then select last entry
        if (Button[Interactions[Interaction].Num].Parent <> 0) and (ButtonCollection[Button[Interactions[Interaction].Num].Parent-1].CountChilds > 1) then
        begin
          //Select Last Child
          for Num := High(Button) downto 1 do
          begin
            Value := (Interaction + Num) Mod Length(Button);
            if (Button[Value].Parent = Button[Interaction].Parent) then
            begin
              Interaction := Value;
              Break;
            end;
          end;
        end;
      end;
  end;
end;

procedure TMenu.OnShow;
begin
  if (Background = nil) then
    AddBackground(DEFAULT_BACKGROUND);

  if Scrollable then
    ResetScroll;
  Background.OnShow;
end;

procedure TMenu.TakeBackgroundFrom(Previous: TMenu);
begin
  if Previous.Background = nil then Exit;
  FreeAndNil(Background);
  Background := Previous.Background;
  Previous.Background := nil;
end;

procedure TMenu.OnShowFinish;
begin
  // nothing
end;

procedure TMenu.OnHide;
begin
  // nothing
  Background.OnFinish;
end;

procedure TMenu.OnWindowResized;
begin
  // nothing
end;

function TMenu.ShouldHandleInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; out SuppressKey: boolean): boolean;
begin
  // nothing
  Result := true;
end;

function TMenu.ParseInput(PressedKey: Cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
begin
  // nothing
  Result := true;
end;

function TMenu.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  nBut: integer;
  Action: TMouseClickAction;
  ScrollY: real;
  InRegionScrollBar: boolean;
begin
  //default mouse parsing: clicking generates return keypress,
  //override ParseMouse to customize
  Result := true;

  if RightMbESC and (MouseButton = SDL_BUTTON_RIGHT) and BtnDown then
  begin
    //if RightMbESC is set, send ESC keypress
    Result:=ParseInput(SDLK_ESCAPE, 0, true);
  end;

  // transfer mousecords to the 800x600 raster we use to draw
  X := Round((X / ScreenW) * RenderW);
  Y := Round((Y / ScreenH) * RenderH);

  // allways go to next screen if we don't have any interactions
  if Length(Interactions) = 0 then
  begin
    if (BtnDown) and (MouseButton = SDL_BUTTON_LEFT) then
      Result := ParseInput(SDLK_RETURN, 0, true);
  end
  else
  begin
    nBut := InteractAt(X, Y);
    if (nBut >= 0) and (not Scrolling) then
    begin
      //select on mouse-over
      if (nBut <> Interaction) and ((not Scrollable) or ((mX <> X) or (mY <> Y))) then
        SetInteraction(nBut);

      Action := maNone;

      if (BtnDown) then
      begin
        if (MouseButton = SDL_BUTTON_LEFT) then
        begin
          //click button or SelectS
          if (Interactions[nBut].Typ = iSelectS) then
            Action := SelectsS[Interactions[nBut].Num].OnClick(X, Y)
          else
            Action := maReturn;
        end;
      end;

        // do the action we have to do ;)
      case Action of
        maReturn: Result := ParseInput(SDLK_RETURN, 0, true);
        maLeft:   Result := ParseInput(SDLK_LEFT, 0, true);
        maRight:  Result := ParseInput(SDLK_RIGHT, 0, true);
      end;
    end
    else
    begin
      nBut := CollectionAt(X, Y);
      if (nBut >= 0) and (not ButtonCollection[nBut].Selected) and (not Scrolling) then
      begin
        // if over button collection, that is not already selected
        // -> select first child but don't allow click
        nBut := ButtonCollection[nBut].FirstChild - 1;
        if nBut <> Interaction then
          SetInteraction(nBut);
      end;
      if (Scrollable) then
      begin
        InRegionScrollBar := InRegion(X,Y, ScrollBar.GetMouseOverArea);
        if (not BtnDown) then
          Scrolling := False

        // User has clicked the scroll bar
        else if ((not Scrolling) and InRegionScrollBar) then
        begin
          Scrolling := True;
          ScrollYInit := Y;
          ScrollYPrev := Y;
          ScrollMouseYMin := Y - (ScrollBar.Y - ScrollArea.Y);
          ScrollMouseYMax := Y + ((ScrollArea.Y + ScrollArea.H) - (ScrollBar.Y + ScrollBar.H ));
        end;

        // Set scroll bar state
        if (Scrolling) then
          ScrollBar.State := sbsClicked
        else if InRegionScrollBar then
          ScrollBar.State := sbsHovered
        else
          ScrollBar.State := sbsDefault;

        // If scrollbar's position changed since the last call, scroll the menu
        if (Scrolling and (Y <> ScrollYPrev)) then
        begin
          if (Y > ScrollMouseYMax) then
            ScrollY := ScrollMouseYMax
          else if (Y < ScrollMouseYMin) then
            ScrollY := ScrollMouseYMin
          else
            ScrollY := Y;

          ScrollBar.Move(ScrollY - ScrollMouseYMin);
          ScrollMenu(-1 * (ScrollY - ScrollMouseYMin) * ScrollRatio);
          ScrollYPrev := Y;
        end;
      end;
    end;

    // Scroll with mouse scroll wheel
    if Scrollable and (not Scrolling) and InRegion(X,Y, ScrollArea) then
    begin
      if (MouseButton = SDL_BUTTON_WHEELDOWN) then
        ScrollMenuInc(5.0)
      else if (MouseButton = SDL_BUTTON_WHEELUP) then
        ScrollMenuInc(-5.0);
    end;
  end;
  mX := X;
  mY := Y;
end;

function TMenu.InRegion(X, Y: real; A: TMouseOverRect): boolean;
begin
  // check whether A contains X and Y
  Result := (X >= A.X) and (X <= A.X + A.W) and (Y >= A.Y) and (Y <= A.Y + A.H);
end;

function TMenu.InRegionX(X: real; A: TMouseOverRect): boolean;
begin
  // check whether A contains X
  Result := (X >= A.X) and (X <= A.X + A.W);
end;

function TMenu.InteractionContainsPoint(Index: integer; X, Y: real): boolean;
begin
  Result := false;

  case Interactions[Index].Typ of
    iButton, iBCollectionChild:
      Result := InRegion(X, Y, Button[Interactions[Index].Num].GetMouseOverArea) and
        Button[Interactions[Index].Num].Visible and
        Button[Interactions[Index].Num].Selectable and
        ((not Button[Interactions[Index].Num].Scrollable) or InRegion(X, Y, ScrollArea));
    iSelectS:
      Result := InRegion(X, Y, SelectSs[Interactions[Index].Num].GetMouseOverArea) and
        ((not SelectSs[Interactions[Index].Num].Scrollable) or InRegion(X, Y, ScrollArea));
  end;
end;

function TMenu.GetInteractionZ(Index: integer): real;
begin
  case Interactions[Index].Typ of
    iButton, iBCollectionChild:
      Result := Button[Interactions[Index].Num].Z;
    iSelectS:
      Result := SelectSs[Interactions[Index].Num].Texture.Z;
  else
    Result := 0;
  end;
end;

function TMenu.GetInteractionDrawOrder(Index: integer): integer;
begin
  case Interactions[Index].Typ of
    iButton, iBCollectionChild:
      Result := Interactions[Index].Num;
    iSelectS:
      Result := Length(Button) + Interactions[Index].Num;
  else
    Result := Interactions[Index].Num;
  end;
end;

//takes x,y coordinates and returns the interaction number
//of the control at this position
function TMenu.InteractAt(X, Y: real): integer;
var
  i: integer;
  BestZ: real;
  BestDrawOrder: integer;
  CurZ: real;
  CurDrawOrder: integer;
begin
  Result := -1;
  BestZ := 0;
  BestDrawOrder := 0;

  for i := Low(Interactions) to High(Interactions) do
  begin
    if not InteractionContainsPoint(i, X, Y) then
      continue;

    CurZ := GetInteractionZ(i);
    CurDrawOrder := GetInteractionDrawOrder(i);
    if (Result = -1) or (CurZ > BestZ) or
       (SameValue(CurZ, BestZ) and (CurDrawOrder > BestDrawOrder)) then
    begin
      Result := i;
      BestZ := CurZ;
      BestDrawOrder := CurDrawOrder;
    end;
  end;
end;

function TMenu.GetCollectionZ(Index: integer): real;
begin
  Result := ButtonCollection[Index].Z;
end;

//takes x,y coordinates and returns the button collection id
function TMenu.CollectionAt(X, Y: real): integer;
var
  i: integer;
  BestZ: real;
begin
  Result := -1;
  BestZ := 0;
  for i:= Low(ButtonCollection) to High(ButtonCollection) do
  begin
    if InRegion(X, Y, ButtonCollection[i].GetMouseOverArea) and
        ButtonCollection[i].Visible then
    begin
      if (Result = -1) or (GetCollectionZ(i) > BestZ) or
         (SameValue(GetCollectionZ(i), BestZ) and (i > Result)) then
      begin
        Result := i;
        BestZ := GetCollectionZ(i);
      end;
    end;
  end;
end;

constructor TMenuScrollBar.Create(const ThemeScrollBar: TThemeScrollBar; PosXInit: real; PosYInit: real; ScrollBarH: real; PosYMax: real);
begin
  PosX := PosXInit;
  PosY := PosYInit;
  self.PosYInit := PosYInit;
  self.PosYMax := PosYMax;
  Width := ThemeScrollBar.W;
  Height := ScrollBarH;
  State := sbsDefault;
  ColR := ThemeScrollBar.ColR;
  ColG := ThemeScrollBar.ColG;
  ColB := ThemeScrollBar.ColB;
  HColR := ThemeScrollBar.HColR;
  HColG := ThemeScrollBar.HColG;
  HColB := ThemeScrollBar.HColB;
  CColR := ThemeScrollBar.CColR;
  CColG := ThemeScrollBar.CColG;
  CColB := ThemeScrollBar.CColB;
end;

procedure TMenuScrollBar.Draw;
begin
  case State of
    sbsClicked: Renderer.DrawQuad(PosX, PosY, 0, Width, Height, CColR, CColG, CColB, 1);
    sbsHovered: Renderer.DrawQuad(PosX, PosY, 0, Width, Height, HColR, HColG, HColB, 1);
    sbsDefault: Renderer.DrawQuad(PosX, PosY, 0, Width, Height, ColR, ColG, ColB, 1);
  end;
end;

function TMenuScrollBar.Move(Offset: real): real;
var
  Y0: real;
begin
  Y0 := Y;
  Y := PosYInit + Offset;
  if (Y < (PosYInit)) then
    Y := PosYInit
  else if (Y > PosYMax) then
    Y := PosYMax;
  Result := Y - Y0;
end;

function TMenuScrollBar.GetMouseOverArea: TMouseOverRect;
begin
  Result.X := PosX;
  Result.Y := PosY;
  Result.W := Width;
  Result.H := Height;
end;

constructor TOptionsMenu.Create;
begin
  inherited;
end;

destructor TOptionsMenu.Destroy;
begin
  inherited;
end;

procedure TOptionsMenu.LoadLegend;
var
  I: integer;
begin
  for I := Low(Theme.OptionsSub.LegendStatic) to High(Theme.OptionsSub.LegendStatic) do
    AddStatic(Theme.OptionsSub.LegendStatic[I]);

  for I := Low(Theme.OptionsSub.LegendText) to High(Theme.OptionsSub.LegendText) do
    AddText(Theme.OptionsSub.LegendText[I]);
end;

procedure TOptionsMenu.Load;
var
  MenuHeight: integer;
  ThemeText: TThemeText;
  ThemeButtonBack: TThemeButton;
begin
  LoadFromTheme(Theme.OptionsSub);
  LoadLegend;
  // Add Description and WhereAmI texts (customized per subclass)
  ThemeText := Theme.OptionsSub.TextDescription;
  ThemeText.Text := Description;
  AddText(ThemeText);
  ThemeText := Theme.OptionsSub.TextWhereAmI;
  ThemeText.Text := WhereAmI;
  AddText(ThemeText);
  Description := '';
  WhereAmI := '';

  // Load widgets from the subclass
  YNextWidget := Theme.OptionsSub.Area.Y;
  ScrollArea.X := Theme.OptionsSub.Area.X;
  ScrollArea.Y := Theme.OptionsSub.Area.Y;
  ScrollArea.W := Theme.OptionsSub.Area.W;
  ScrollArea.H := 0;
  LoadWidgets;

  // Initialize scrolling if neesssary
  if (Length(Widgets) > 0) then
  begin
    MenuHeight := Round(Widgets[High(Widgets)].Y + Widgets[High(Widgets)].H - Widgets[0].Y);
    with ScrollArea do
      begin
        X := Theme.OptionsSub.Area.X;
        Y := Theme.OptionsSub.Area.Y;
        W := Theme.OptionsSub.Area.W;
        H := Min(MenuHeight, Theme.OptionsSub.Area.H);
      end;

    // Initialize scrolling if the height of all widgets exceeds the defined area
    if (MenuHeight > Theme.OptionsSub.Area.H) then
    begin
      Scrollable := True;
      InitScrollBar;
    end;
  end;

  ThemeButtonBack := Theme.OptionsSub.ButtonBack;
  ThemeButtonBack.Y := Round(ScrollArea.Y + ScrollArea.H + Theme.OptionsSub.ButtonBackVSpacing);
  AddButton(ThemeButtonBack);
  if Length(ThemeButtonBack.Text) = 0 then
    AddButtonText(20, 3, Theme.Options.Description[OPTIONS_DESC_INDEX_BACK])
  else
    Button[High(Button)].Text[0].Text := Theme.Options.Description[OPTIONS_DESC_INDEX_BACK];
  Interaction := 0;

end;

function TOptionsMenu.AddSelectSlide(const Text: UTF8String; var Data: integer; const Values: array of UTF8String): integer;
var
  NumWidgets: integer;
  SelectS: TSelectSlide;
  ThemeSelect: TThemeSelectSlide;
begin
  ThemeSelect := Theme.OptionsSub.SelectS;
  ThemeSelect.Text := Language.Translate(Text);
  ThemeSelect.Y := YNextWidget;
  Result := AddSelectSlide(ThemeSelect, Data, Values);
  SelectS := SelectsS[High(SelectsS)];
  SelectS.Scrollable := True;
  Inc(YNextWidget, Round(SelectS.H) + Theme.OptionsSub.WidgetVSpacing);
  NumWidgets := Length(Widgets);
  SetLength(Widgets, NumWidgets + 1);
  Widgets[NumWidgets] := SelectS;
end;

function TOptionsMenu.AddButton(const Text: UTF8String): integer;
var
  But: TThemeButton;
  NumWidgets: integer;
begin
  But := Theme.OptionsSub.Button;
  But.Y := YNextWidget;
  if (Length(But.Text) > 0) then
    But.Text[0].Text := Language.Translate(Text);
  Result := AddButton(But);
  Button[Result].Scrollable := True;
  Inc(YNextWidget, Round(But.H) + Theme.OptionsSub.WidgetVSpacing);
  NumWidgets := Length(Widgets);
  SetLength(Widgets, NumWidgets + 1);
  Widgets[NumWidgets] := Button[Result];
end;

procedure TOptionsMenu.AddSection(const Text: UTF8String);
var
  ButtonIndex: integer;
begin
  ButtonIndex := AddButton(Text);
  Button[ButtonIndex].Selectable := false;
end;

function TOptionsMenu.DrawFG;
var
  J: integer;
begin
  for J := 0 to High(Statics) do
    Statics[J].Draw;
  for J := 0 to High(Text) do
    Text[J].Draw;
  for J := 0 to High(Button) do
  begin
    if (not Button[J].Scrollable) then
      Button[J].Draw;
  end;

  Renderer.SetScissorRect(
    Round(ScrollArea.X * (ScreenW/RenderW) + Renderer.ViewportX),
    Round((RenderH - (ScrollArea.Y + ScrollArea.H))*(ScreenH/RenderH)),
    Round(ScrollArea.W*ScreenW/RenderW),
    Round(ScrollArea.H*ScreenH/RenderH)
  );
  Renderer.ScissorTest := true;
  for J := 0 to High(Widgets) do
    Widgets[J].Draw;
  Renderer.ScissorTest := false;
  if (Scrollable) then
    ScrollBar.Draw;
  Result := true;
end;

end.
