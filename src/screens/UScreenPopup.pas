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
 * $URL: svn://basisbit@svn.code.sf.net/p/ultrastardx/svn/trunk/src/screens/UScreenPopup.pas $
 * $Id: UScreenPopup.pas 1939 2009-11-09 00:27:55Z s_alexander $
 *}

unit UScreenPopup;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  sdl2,
  SysUtils,
  UDataBase,
  UDLLManager,
  ULog,
  UMenu,
  UMenuSelectSlide,
  UMusic,
  md5,
  URenderer,
  USkins,
  USongs,
  UScreenSong,
  UNote,
  UFiles,
  UThemes,
  UWebSDK,
  UHelp,
  UText,
  Math,
  Classes;

type
  TPopupCheckHandler = procedure(Value: boolean; Data: Pointer);
  TPopupErrorHandler = procedure(Value: integer; Data: Pointer);

  TScreenPopupCheck = class(TMenu)
    private
      fHandler: TPopupCheckHandler;
      fHandlerData: Pointer;

    public
      Visible: boolean; // whether the menu should be drawn

      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      procedure OnShow; override;
      procedure ShowPopup(const Msg: UTF8String; Handler: TPopupCheckHandler;
          HandlerData: Pointer; DefaultValue: boolean = false);
      function Draw: boolean; override;
  end;

type
  TPopupInsertUserHandler = procedure(Value: boolean; Data: Pointer);

  TScreenPopupInsertUser = class(TMenu)
    private
      fPasswordOnly, fTextOnly: boolean;
      fRestoreTextInput: boolean;
      fNameCaption: UTF8String;
      fHandler: TPopupInsertUserHandler;
      fHandlerData: Pointer;

    public
      Visible: boolean; // whether the menu should be drawn
      Username: UTF8String;
      Password: UTF8String;
      InteractionTmp: integer;

      procedure SetInteraction(Num: integer); override;
      procedure ShowPasswordPrompt(const Title, Msg: UTF8String;
        Handler: TPopupInsertUserHandler; HandlerData: Pointer);

      procedure ShowTextPrompt(const Title, Msg, Caption: UTF8String;
        Handler: TPopupInsertUserHandler; Data: Pointer);
      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      procedure OnShow; override;
      procedure ShowPopup(const Title: UTF8String; Msg: UTF8String; Handler: TPopupInsertUserHandler;
          HandlerData: Pointer);
      function Draw: boolean; override;
  end;

type
  TPopupSendScoreHandler = procedure(Value: integer; Data: Pointer);

  TScreenPopupSendScore = class(TMenu)
    private
      fHandler: TPopupSendScoreHandler;
      fHandlerData: Pointer;

      TColorR: real;
      TColorG: real;
      TColorB: real;

      TDColorR: real;
      TDColorG: real;
      TDColorB: real;

    public
      Visible: boolean; // whether the menu should be drawn
      IWebsite:      array of UTF8String;
      IUsername:     array of UTF8String;
      IPlayersPlay:  array of UTF8String;
      Password: UTF8String;
      Username: UTF8String;

      SelectValueP: integer;
      SelectValueW: integer;
      SelectValueU: integer;

      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      procedure OnShow; override;
      procedure ShowPopup(const Title: UTF8String; Handler: TPopupSendScoreHandler;
          HandlerData: Pointer);
      function Draw: boolean; override;
  end;

type
  TScreenPopup = class(TMenu)
    private
      fHandler: TPopupErrorHandler;
      fHandlerData: Pointer;
      fCancelValue: integer;
      fButtonCount: integer;
      fButtonTextX: real;
      fDefaultTitle: UTF8String;

      procedure ResetLayout;
      procedure ConfigureButtons(const Captions: array of UTF8String; DefaultInteraction: integer);
      procedure HideAndHandle(Value: integer; out Result: boolean);
      function ButtonWidth(const Caption: UTF8String): real;
      function MeasureLineCount(const Msg: UTF8String; MaxWidth: real): integer;
      procedure LayoutPopup(const Msg: UTF8String; const Captions: array of UTF8String);
    public
      Visible: boolean; //Whether the Menu should be Drawn

      constructor Create; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      procedure OnShow; override;
      procedure OnHide; override;
      procedure ShowPopup(const Msg: UTF8String); overload;
      procedure ShowPopup(const Msg: UTF8String; const Captions: array of UTF8String;
          Handler: TPopupErrorHandler; HandlerData: Pointer; DefaultInteraction: integer;
          CancelValue: integer; const Title: UTF8String = ''); overload;
      function Draw: boolean; override;
  end;

  TScreenPopupError = class(TScreenPopup)
    public
      constructor Create; override;
  end;

  TScreenPopupInfo = class(TScreenPopup)
    public
      constructor Create; override;
  end;

type
  TScreenPopupScoreDownload = class(TMenu)
    public
      Visible: boolean; // whether the menu should be drawn
      Actual_Song: integer;
      Actual_Web: integer;
      Index_Song: integer;
      Num_Songs: integer;
      Num_Webs: integer;
      CountSongsUpdate: integer;

      OpScoreFile: boolean;
      ScoreFile: TextFile;

      Download_Phase: integer;

      Text_SongSituation: UTF8String;
      Text_WebSituation: UTF8String;

      Texture_ProgressBar: TTexture;

      List_MD5Song: widestring;
      Receive_List: array[0..2] of widestring;
      Actual_Level: integer;
      Position_Receive_List: array[0..2] of integer;

      constructor Create; override;
      destructor Destroy; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      procedure OnShow; override;
      procedure ShowPopup(optmode: integer; optsong: integer; optweb: integer);
      procedure DownloadTimeBarSong();
      procedure DownloadTimeBarWeb();
      function Draw: boolean; override;
      procedure ReadMD5FileSong();
      procedure ReceiveListScore();
      procedure SaveScoreSong();
      procedure FileSaveScoreSong();
      procedure LogSongUpdate(Artist, Title, WebName: UTF8String);
      procedure OpenFile();
  end;

type
  TRect = record
    left, right, top, bottom: integer;
  end;

  TLine = record
    fX, fY, tX, tY: integer;
  end;

  TText = record
    X, Y:   integer;
    Font:   integer;
    Style:  integer;
    Size:   real;
    Italic: boolean;
    text:   string;
  end;

  TResLine = record
    Y:      integer;
    H:      integer;
    lines:  array of TLine;
    texts:  array of TText;
  end;

  TScreenPopupHelp = class(TMenu)
  private
    TextsGFX:   array of TResLine;
    msg:        TTextResult;
    Rect:       TRect;

    max_high:   real;
    step:       double;
    barH:       double;

    VolumeOptions: array of UTF8String;
    VolumeAudioIndex: Integer;
    VolumeVocalsIndex: Integer;
    VolumeSfxIndex: Integer;
    VolumePreviewIndex: Integer;
    VolumeAudioSelectId: Integer;
    VolumeVocalsSelectId: Integer;
    VolumeSfxSelectId: Integer;
    VolumePreviewSelectId: Integer;
    CursorForcedVisible: boolean;
    ResumeSingAfterPopup: boolean;
    VolumeSettingsDirty: boolean;
    DraggingVolumeSelectId: integer;

    procedure   BuildVolumeOptions;
    procedure   SyncVolumeSliders;
    procedure   ApplyVolumeChanges(const PrevAudio, PrevVocals, PrevSfx, PrevPreview: integer);
    procedure   DrawVolumeControls;
    procedure   ConfigureVolumeSlider(SelectId: integer);
    procedure   DrawVolumeBarFill(SelectId, Value: integer);
    procedure   DrawVolumeLabel(SelectId: integer);
    function    HasVolumeSlider(SelectId: integer): boolean;
    function    VolumeSliderAtPosition(X, Y: integer): integer;
    procedure   UpdateVolumeSliderFromPointer(SelectId, X: integer);
    function    HandleVolumeSliderDrag(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
    procedure   ConvertMouseToRenderCoords(X, Y: integer; out RenderX, RenderY: integer);
    procedure   FocusVolumeSlider;
    function    IsVolumeSelectInteraction(Index: integer): boolean;
    function    StepVolumeSliderFromKeyboard(Delta: integer): boolean;
    procedure   ForceCursorVisibleForSing;
    procedure   RestoreCursorAfterPopup;

    procedure   DrawTable;
    procedure   DrawLine(line, index, Y: integer);
    procedure   DrawText(line, index, Y: integer);
    procedure   DrawScroll(X, Y, W, H: integer; pos, len: double);
  public
    Visible:    Boolean; //Whether the Menu should be Drawn

    constructor Create; override;
    function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
    function ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean; override;
    procedure onShow; override;
    procedure onHide; override;
    procedure ShowPopup; overload;
    procedure ShowPopup(const ResumeSingAfterClose: boolean); overload;
    procedure ClosePopup;
    function Draw: boolean; override;
end;

implementation

uses
  UGraphic,
  UMain,
  UIni,
  ULanguage,
  UParty,
  USong,
  UPlaylist,
  UDisplay,
  UPathUtils,
  UUnicodeUtils;

{ TScreenPopupCheck }

function TScreenPopupCheck.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  Value: boolean;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down
    // check special keys
    case PressedKey of
      SDLK_ESCAPE,
      SDLK_BACKSPACE :
        begin
          Value := false;
          Visible := false;
          Result := false;
        end;

      SDLK_RETURN:
        begin
          Value := (Interaction = 0);
          Visible := false;
          Result := false;
        end;

      SDLK_DOWN:  InteractNext;
      SDLK_UP:    InteractPrev;

      SDLK_RIGHT: InteractNext;
      SDLK_LEFT:  InteractPrev;
    end;
  end;

  if (not Result) then
  begin
    if (@fHandler <> nil) then
      fHandler(Value, fHandlerData);
  end;
end;

constructor TScreenPopupCheck.Create;
begin
  inherited Create;

  fHandler := nil;
  fHandlerData := nil;

  AddText(Theme.CheckPopup.TextCheck);
  
  LoadFromTheme(Theme.CheckPopup);

  AddButton(Theme.CheckPopup.Button1);
  if (Length(Button[0].Text) = 0) then
    AddButtonText(14, 20, 'Button 1');

  AddButton(Theme.CheckPopup.Button2);
  if (Length(Button[1].Text) = 0) then
    AddButtonText(14, 20, 'Button 2');

  Interaction := 0;
end;

function TScreenPopupCheck.Draw: boolean;
begin
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Result := inherited Draw;
end;

procedure TScreenPopupCheck.OnShow;
begin
  inherited;
end;

procedure TScreenPopupCheck.ShowPopup(const Msg: UTF8String; Handler: TPopupCheckHandler;
    HandlerData: Pointer; DefaultValue: boolean);
begin
  if (DefaultValue) then
    Interaction := 0
  else
    Interaction := 1;
  Visible := true;  //Set Visible
  fHandler := Handler;
  fHandlerData := HandlerData;

  Text[0].Text := Language.Translate(msg);

  Button[0].Visible := true;
  Button[1].Visible := true;

  Button[0].Text[0].Text := Language.Translate('SONG_MENU_YES');
  Button[1].Text[0].Text := Language.Translate('SONG_MENU_NO');

  Background.OnShow
end;

{ TScreenPopupInsertUser }

function TScreenPopupInsertUser.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  Value: boolean;
  I: integer;
  Password_TMP: UTF8String;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down
    // check normal keys
    if (IsPrintableChar(CharCode)) then
    begin
      if (Interaction = 0) or (Interaction = 1) then
      begin
        if (Interaction = 0) then
        begin
          Button[0].Text[0].Text := Button[0].Text[0].Text + UCS4ToUTF8String(CharCode);
          Username := Username + UCS4ToUTF8String(CharCode);
        end
        else
        begin
          Password := Password + UCS4ToUTF8String(CharCode);
          Button[1].Text[0].Text := Button[1].Text[0].Text + '*';
        end;
      end;
    end;

    // check special keys
    case PressedKey of
      SDLK_ESCAPE:
        begin
          Value := false;
          Visible := false;
          Result := false;
        end;

      SDLK_BACKSPACE :
      begin
        if (Interaction = 0) or (Interaction = 1) then
        begin
          Button[Interaction].Text[0].DeleteLastLetter();

          if (Interaction = 0) then
            Username := Button[Interaction].Text[0].Text;

          if (Interaction = 1) then
          begin
            I := Length(Password);
            while (I > 1) and ((Ord(Password[I]) and $C0) = $80) do Dec(I);
            if I > 0 then Delete(Password, I, MaxInt);
          end;
        end;
      end;

      SDLK_RETURN:
        begin
          InteractionTmp := Interaction;

          if (Interaction <> 3) then
            Interaction := 2;

          Value := (Interaction = 2);
          Visible := false;
          Result := false;
        end;

      SDLK_TAB:   InteractNext;

      SDLK_DOWN:  InteractNext;
      SDLK_UP:    InteractPrev;

      SDLK_RIGHT: InteractNext;
      SDLK_LEFT:  InteractPrev;
    end;
  end;

  if (not Result) then
  begin
    SetTextInput(fRestoreTextInput);
    if (@fHandler <> nil) then
      fHandler(Value, fHandlerData);
  end;
end;

constructor TScreenPopupInsertUser.Create;
begin
  inherited Create;

  fHandler := nil;
  fHandlerData := nil;

  AddText(Theme.InsertUserPopup.TextInsertUser);

  LoadFromTheme(Theme.InsertUserPopup);

  AddButton(Theme.InsertUserPopup.ButtonUsername);
  if (Length(Button[0].Text) = 0) then
    AddButtonText(14, 20, '');

  AddButton(Theme.InsertUserPopup.ButtonPassword);
  if (Length(Button[1].Text) = 0) then
    AddButtonText(14, 20, '');

  AddButton(Theme.InsertUserPopup.Button1);
  if (Length(Button[2].Text) = 0) then
    AddButtonText(14, 20, 'Add');

  AddButton(Theme.InsertUserPopup.Button2);
  if (Length(Button[3].Text) = 0) then
    AddButtonText(14, 20, 'Cancel');

  if Length(Button[0].Text) > 1 then fNameCaption := Button[0].Text[1].Text;
  Button[0].Text[0].Writable := true;
  Button[1].Text[0].Writable := true;

  Interaction := 0;
end;

function TScreenPopupInsertUser.Draw: boolean;
begin
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Result := inherited Draw;
end;

procedure TScreenPopupInsertUser.OnShow;
begin
  inherited;
end;

procedure TScreenPopupInsertUser.ShowPopup(const Title: UTF8String; Msg: UTF8String; Handler: TPopupInsertUserHandler;
    HandlerData: Pointer);
begin

  fRestoreTextInput := SDL_IsTextInputActive = SDL_TRUE;
  Visible := true;  //Set Visible
  StartTextInput;
  fHandler := Handler;
  fHandlerData := HandlerData;
  fPasswordOnly := false;
  fTextOnly := false;
  if Length(Button[0].Text) > 1 then Button[0].Text[1].Text := fNameCaption;

  Text[0].Text := Language.Translate(Msg);
  Text[1].Text := Title;

  Button[0].Visible := true;
  Button[1].Visible := true;
  Button[2].Visible := true;
  Button[3].Visible := true;

  Password := '';
  Username := '';

  Button[0].Text[0].Text := '';
  Button[1].Text[0].Text := '';
  Button[2].Text[0].Text := Language.Translate('MSG_INSERT_USER_ADD');
  Button[3].Text[0].Text := Language.Translate('MSG_INSERT_USER_CANCEL');

  Interaction := 0;

  Background.OnShow
end;

procedure TScreenPopupInsertUser.SetInteraction(Num: integer);
begin
  if fPasswordOnly and (Num = 0) then Num := 1;
  if fTextOnly and (Num = 1) then
    if Interaction = 0 then Num := 2 else Num := 0;
  inherited SetInteraction(Num);
end;

procedure TScreenPopupInsertUser.ShowPasswordPrompt(const Title, Msg: UTF8String;
  Handler: TPopupInsertUserHandler; HandlerData: Pointer);
begin
  ShowPopup(Title, Msg, Handler, HandlerData);
  fPasswordOnly := true;
  Button[0].Visible := false;
  Button[2].Text[0].Text := Language.Translate('SONG_MENU_YES');
  Interaction := 1;
end;

procedure TScreenPopupInsertUser.ShowTextPrompt(const Title, Msg, Caption: UTF8String;
  Handler: TPopupInsertUserHandler; Data: Pointer);
begin
  ShowPopup(Title, Msg, Handler, Data);
  fTextOnly := true;
  Button[1].Visible := false;
  if Length(Button[0].Text) > 1 then
    Button[0].Text[1].Text := Language.Translate('FILTER_PRESET_NAME');
  Button[2].Text[0].Text := Caption;
  Interaction := 0;
end;

{ TScreenPopupSendScore }

function TScreenPopupSendScore.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  New_User: boolean;
  I, Value: integer;
  Password_TMP: UTF8String;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down
    // check normal keys
    if (IsPrintableChar(CharCode)) then
    begin
      if (Interaction = 3) or (Interaction = 4) then
      begin
        if (Interaction = 3) then
        begin
          Button[0].Text[0].Text := Button[0].Text[0].Text + UCS4ToUTF8String(CharCode);
          Username := Username + UCS4ToUTF8String(CharCode);
        end;

        if (Interaction = 4) then
        begin
          Button[1].Text[0].Text := Button[1].Text[0].Text + '*';
          Password := Password + UCS4ToUTF8String(CharCode);
        end;
      end
    end;

    // check special keys
    case PressedKey of
      SDLK_ESCAPE:
        begin
          Value := 0;
          Visible := false;
          StopTextInput;
          Result := false;
        end;

      SDLK_BACKSPACE:
        begin
          if (Interaction = 3) or (Interaction = 4) then
          begin
            Button[Interaction - 3].Text[0].DeleteLastLetter;

            if (Interaction = 3) then
              Username := Button[Interaction - 3].Text[0].Text;

            if (Interaction = 4) then
            begin
              Password_TMP := '';
              for I := 1 to High(Password) do
                Password_TMP := Password_TMP + Password[I];
              Password := Password_TMP;
            end;

          end
          else
          begin
            Value := 0;
            Visible := false;
            StopTextInput;
            Result := false;
          end;
        end;

      SDLK_RETURN:
        begin

          if (Interaction = 5) then
          begin
            Value := 1;
            Visible := false;
            StopTextInput;
          end;

          if (Interaction = 6) then
          begin
            Value := 2;
            Visible := false;
            StopTextInput;
          end;

          Result := false;
        end;

      SDLK_DOWN: InteractNext;
      SDLK_UP:   InteractPrev;

      SDLK_TAB:  InteractNext;

      SDLK_RIGHT:
        begin
          if (Interaction < 3) then
            InteractInc;

          if (Interaction = 1)  and (SelectValueW <= High(IWebsite)) then
          begin
            New_User := false;

            if (SelectValueU <> High(IUsername)) then
              SelectValueU := 0
            else
              New_User := true;

            SetLength(IUsername, Length(DataBase.NetworkUser[SelectValueW].UserList));
            for I := 0 to High(DataBase.NetworkUser[SelectValueW].UserList) do
              IUsername[I] := DataBase.NetworkUser[SelectValueW].UserList[I].Username;
            SetLength(IUsername, Length(IUsername) + 1);
            IUsername[High(IUsername)] := Language.Translate('SCORE_SEND_OTHER_USER');


            if (New_User = true) then
              SelectValueU := High(IUsername);

            UpdateSelectSlideOptions(2, IUsername, SelectValueU);
          end;

          if (SelectValueU = High(IUsername)) then
          begin
            Button[0].Text[1].ColR := TColorR;
            Button[0].Text[1].ColG := TColorG;
            Button[0].Text[1].ColB := TColorB;

            Button[1].Text[1].ColR := TColorR;
            Button[1].Text[1].ColG := TColorG;
            Button[1].Text[1].ColB := TColorB;

            Button[0].Selectable := true;
            Button[1].Selectable := true;
          end
          else
          begin
            Button[0].Text[1].ColR := TDColorR;
            Button[0].Text[1].ColG := TDColorG;
            Button[0].Text[1].ColB := TDColorB;

            Button[1].Text[1].ColR := TDColorR;
            Button[1].Text[1].ColG := TDColorG;
            Button[1].Text[1].ColB := TDColorB;

            Button[0].Selectable := false;
            Button[1].Selectable := false;
          end;

        end;
      SDLK_LEFT:
        begin
          if (Interaction < 3) then
            InteractDec;

          if (Interaction = 1) then
          begin
            New_User := false;

            SetLength(IUsername, Length(DataBase.NetworkUser[SelectValueW].UserList));

            for I := 0 to High(DataBase.NetworkUser[SelectValueW].UserList) do
              IUsername[I] := DataBase.NetworkUser[SelectValueW].UserList[I].Username;

            SetLength(IUsername, Length(IUsername) + 1);
            IUsername[High(IUsername)] := Language.Translate('SCORE_SEND_OTHER_USER');

            if ((SelectValueU <> High(IUsername)) and (High(IUsername) <> 0)) then
              SelectValueU := 0
            else
              New_User := true;

            if (New_User = true) then
              SelectValueU := High(IUsername);

            UpdateSelectSlideOptions(2, IUsername, SelectValueU);
          end;

          if (SelectValueU = High(IUsername)) then
          begin
            Button[0].Text[1].ColR := TColorR;
            Button[0].Text[1].ColG := TColorG;
            Button[0].Text[1].ColB := TColorB;

            Button[1].Text[1].ColR := TColorR;
            Button[1].Text[1].ColG := TColorG;
            Button[1].Text[1].ColB := TColorB;

            Button[0].Selectable := true;
            Button[1].Selectable := true;
          end
          else
          begin
            Button[0].Text[1].ColR := TDColorR;
            Button[0].Text[1].ColG := TDColorG;
            Button[0].Text[1].ColB := TDColorB;

            Button[1].Text[1].ColR := TDColorR;
            Button[1].Text[1].ColG := TDColorG;
            Button[1].Text[1].ColB := TDColorB;

            Button[0].Selectable := false;
            Button[1].Selectable := false;
          end;

        end;

    end;
  end;

  if (not Result) then
  begin
    if (@fHandler <> nil) then
      fHandler(Value, fHandlerData);
  end;

end;

constructor TScreenPopupSendScore.Create;
var
  I: integer;
begin
  inherited Create;

  fHandler := nil;
  fHandlerData := nil;
  SelectValueP := 0;
  SelectValueW := 0;
  SelectValueU := 0;

  LoadFromTheme(Theme.SendScorePopup);

  SetLength(IWebsite, 0);
  for I := 0 to High(DataBase.NetworkUser) do
  begin
    SetLength(IWebsite, Length(IWebsite) + 1);
    IWebsite[High(IWebsite)] := DataBase.NetworkUser[I].Website;
  end;

  AddSelectSlide(Theme.SendScorePopup.SelectSlide1, SelectValueP, IPlayersPlay);
  AddSelectSlide(Theme.SendScorePopup.SelectSlide2, SelectValueW, IWebsite);
  AddSelectSlide(Theme.SendScorePopup.SelectSlide3, SelectValueU, IUsername);

  TColorR := Theme.SendScorePopup.ButtonUsername.ColR;
  TColorG := Theme.SendScorePopup.ButtonUsername.ColG;
  TColorB := Theme.SendScorePopup.ButtonUsername.ColB;

  TDColorR := Theme.SendScorePopup.ButtonUsername.DColR;
  TDColorG := Theme.SendScorePopup.ButtonUsername.DColG;
  TDColorB := Theme.SendScorePopup.ButtonUsername.DColB;

  AddButton(Theme.SendScorePopup.ButtonUsername);
  AddButton(Theme.SendScorePopup.ButtonPassword);

  AddButton(Theme.SendScorePopup.Button1);
  AddButton(Theme.SendScorePopup.Button2);

  Interaction := 0;
end;

function TScreenPopupSendScore.Draw: boolean;
begin
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Result := inherited Draw;
end;

procedure TScreenPopupSendScore.OnShow;
begin
  inherited;
end;

procedure TScreenPopupSendScore.ShowPopup(const Title: UTF8String; Handler: TPopupSendScoreHandler;
    HandlerData: Pointer);
var
  I: integer;
begin

  Visible := true;  //Set Visible
  StartTextInput;
  fHandler := Handler;
  fHandlerData := HandlerData;
  Password := '';
  Username := '';

  SelectValueP := 0;
  SelectValueW := 0;
  SelectValueU := 0;

  Interaction := 0;

  Text[0].Text := Language.Translate(Title);

  for I := 0 to 3 do
    Button[I].Visible := true;

  Button[0].Text[0].Text := '';
  Button[1].Text[0].Text := '';

  Button[2].Text[0].Text := Language.Translate('SCORE_SEND');
  Button[3].Text[0].Text := Language.Translate('SCORE_SAVE');

  SetLength(IPlayersPlay, PlayersPlay);

  for I := 0 to PlayersPlay - 1 do
    IPlayersPlay[I] := Player[I].Name;

  UpdateSelectSlideOptions(0, IPlayersPlay, SelectValueP);

  UpdateSelectSlideOptions(1, IWebsite, SelectValueW);

  SetLength(IUsername, Length(DataBase.NetworkUser[SelectValueW].UserList));

  for I := 0 to High(DataBase.NetworkUser[SelectValueW].UserList) do
    IUsername[I] := DataBase.NetworkUser[SelectValueW].UserList[I].Username;

  SetLength(IUsername, Length(IUsername) + 1);
  IUsername[High(IUsername)] := Language.Translate('SCORE_SEND_OTHER_USER');

  UpdateSelectSlideOptions(2, IUsername, SelectValueU);

  if (SelectValueU = High(IUsername)) then
  begin
    Button[0].Text[1].ColR := TColorR;
    Button[0].Text[1].ColG := TColorG;
    Button[0].Text[1].ColB := TColorB;

    Button[1].Text[1].ColR := TColorR;
    Button[1].Text[1].ColG := TColorG;
    Button[1].Text[1].ColB := TColorB;

    Button[0].Selectable := true;
    Button[1].Selectable := true;
  end
  else
  begin
    Button[0].Selectable := false;
    Button[1].Selectable := false;

    Button[0].Text[1].ColR := TDColorR;
    Button[0].Text[1].ColG := TDColorG;
    Button[0].Text[1].ColB := TDColorB;

    Button[1].Text[1].ColR := TDColorR;
    Button[1].Text[1].ColG := TDColorG;
    Button[1].Text[1].ColB := TDColorB;
  end;

  SelectsS[0].Visible := true;
  SelectsS[1].Visible := true;
  SelectsS[2].Visible := true;

  Interaction := 0;

  Background.OnShow
end;

{ TScreenPopupScoreDownload }

function TScreenPopupScoreDownload.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  Value: boolean;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down
    // check special keys
    case PressedKey of
      SDLK_ESCAPE,
      SDLK_BACKSPACE :
        begin
          Visible := false;
          Result := false;
          Text[0].Text := Language.Translate('SCORE_DOWNLOAD_RECEIVE_LIST');
          Text[1].Text := '';
        end;

      SDLK_RETURN:
        begin
          if (Interaction = 0) then
          begin
            Visible := false;
            Result := false;
            Text[0].Text := Language.Translate('SCORE_DOWNLOAD_RECEIVE_LIST');
            Text[1].Text := '';
          end;
        end;

      SDLK_DOWN:  Interaction := -1;
      SDLK_UP:    Interaction := -1;

      SDLK_RIGHT: InteractNext;
      SDLK_LEFT:  InteractPrev;
    end;
  end;

end;

constructor TScreenPopupScoreDownload.Create;
begin
  inherited Create;

  Texture_ProgressBar := Renderer.LoadTexture(Skin.GetTextureFileName('ProgressBar'));

  Theme.ScoreDownloadPopup.TextSongScoreDownload.Text := Language.Translate('SCORE_DOWNLOAD_RECEIVE_LIST');
  Theme.ScoreDownloadPopup.TextWebScoreDownload.Text := '';

  AddText(Theme.ScoreDownloadPopup.TextSongScoreDownload);
  AddText(Theme.ScoreDownloadPopup.TextWebScoreDownload);

  LoadFromTheme(Theme.ScoreDownloadPopup);

  AddButton(Theme.ScoreDownloadPopup.Button1);
  if (Length(Button[0].Text) = 0) then
    AddButtonText(14, 20, 'Button 1');

  Interaction := 0;
end;

destructor TScreenPopupScoreDownload.Destroy;
begin
  Texture_ProgressBar.Free;
  inherited;
end;

procedure TScreenPopupScoreDownload.LogSongUpdate(Artist, Title, WebName: UTF8String);
var
  UpdateFile: TextFile;
begin
  AssignFile(UpdateFile, WebScoresPath.Append(WebName + ' [Song Update].txt').ToNative);

  if FileExists(WebScoresPath.Append(WebName + ' [Song Update].txt').ToNative) then
    Append(UpdateFile)
  else
    Rewrite(UpdateFile);

  WriteLn(UpdateFile, Artist + ' - ' + Title);

  Flush(UpdateFile);
  Close(UpdateFile);
end;

procedure TScreenPopupScoreDownload.SaveScoreSong();
var
  String_Text, User_Score, Max_Score, Media_Score: string;
  J, Update: integer;
  DeleteSongLevel: array [0..2] of boolean;
begin

  if not(CatSongs.Song[Index_Song].Main) then
  begin
    Actual_Song := Actual_Song + 1;
    Text_SongSituation := Language.Translate('SCORE_DOWNLOAD_SONG') + ' ' + IntToStr(Actual_Song) + '/' + IntToStr(Num_Songs);
    Text_WebSituation := IntToStr(Actual_Web) + '/' + IntToStr(Num_Webs);

    for J := 0 to 2 do //for each difficulty level
    begin

      if (Position_Receive_List[J] <= Length(Receive_List[J])) then
      begin

        String_Text := '';

        while (Receive_List[J][Position_Receive_List[J]] <> #10) and (Position_Receive_List[J] <= Length(Receive_List[J])) do
        begin
          String_Text := String_Text + Receive_List[J][Position_Receive_List[J]];
          if((Position_Receive_List[J] < Length(Receive_List[J]))) then
          begin
            Position_Receive_List[J] := Position_Receive_List[J] + 1;
          end
          else
          begin
            Break;
          end;
        end;

        // E -> Error song no exist in web
        if (String_Text <> 'ERROR') then
        begin
          DeleteSongLevel[J] := false;

          DataBase.AddSong(CatSongs.Song[Index_Song]);

          Max_Score := Copy(String_Text, 0, 5);
          Media_Score := Copy(String_Text, 6, 5);
          User_Score := Copy(String_Text, 11, Length(String_Text) - 10);

          DataBase.AddMax_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID, StrToInt(Max_Score), J);
          DataBase.AddMedia_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID, StrToInt(Media_Score), J);
          DataBase.AddUser_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID, User_Score, J);
        end
        else
          DeleteSongLevel[J] := true;

        Position_Receive_List[J] := Position_Receive_List[J] + 1;
      end;
    end;

    if (DeleteSongLevel[0]) and (DeleteSongLevel[1]) and (DeleteSongLevel[2]) then
    begin
      Update := DataBase.Delete_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID);

      if (Update <> 0) then
      begin
        LogSongUpdate(CatSongs.Song[Index_Song].Artist, CatSongs.Song[Index_Song].Title, DllMan.Websites[Actual_Web - 1].Name);
        CountSongsUpdate := CountSongsUpdate + 1;
      end;
    end;

  end;

  Index_Song := Index_Song + 1;

end;

procedure TScreenPopupScoreDownload.FileSaveScoreSong();
var
  String_Text, User_Score, Max_Score, Media_Score, MD5_Song: string;
  Level: byte;
  Update: integer;
  SongExist: boolean;
begin

  if not(CatSongs.Song[Index_Song].Main) then
  begin
    Actual_Song := Actual_Song + 1;
    Text_SongSituation := Language.Translate('SCORE_DOWNLOAD_SONG') + ' ' + IntToStr(Actual_Song) + '/' + IntToStr(Num_Songs);
    Text_WebSituation := IntToStr(Actual_Web) + '/' + IntToStr(Num_Webs);

    SongExist := false;

    while not (EOF(ScoreFile)) do
    begin
      ReadLn(ScoreFile, String_Text);

      MD5_Song := Copy(String_Text, 0, 32);

      if (CatSongs.Song[Index_Song].MD5 = MD5_Song) then
      begin
        SongExist := true;
        DataBase.AddSong(CatSongs.Song[Index_Song]);

        Level := StrToInt(Copy(String_Text, 33, 1)) - 1;
        Max_Score := Copy(String_Text, 34, 5);
        Media_Score := Copy(String_Text, 39, 5);
        User_Score := Copy(String_Text, 44, Length(String_Text) - 43);

        DataBase.AddMax_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID, StrToInt(Max_Score), Level);
        DataBase.AddMedia_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID, StrToInt(Media_Score), Level);
        DataBase.AddUser_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID, User_Score, Level);
      end;
    end;

    if not(SongExist) then
    begin
      Update := DataBase.Delete_Score(CatSongs.Song[Index_Song], DllMan.Websites[Actual_Web - 1].ID);

      if (Update <> 0) then
      begin
        LogSongUpdate(CatSongs.Song[Index_Song].Artist, CatSongs.Song[Index_Song].Title, DllMan.Websites[Actual_Web - 1].Name);
        CountSongsUpdate := CountSongsUpdate + 1;
      end;
    end;

    Reset(ScoreFile);
  end;

  Index_Song := Index_Song + 1;

end;

procedure TScreenPopupScoreDownload.ReadMD5FileSong();
var
  I: integer;
begin

  if (Num_Songs = 1) then
  begin
    Index_Song := ScreenSong.Interaction;
    List_MD5Song := CatSongs.Song[ScreenSong.Interaction].MD5;
  end
  else
  begin
    for I := 0 to High(CatSongs.Song) do
    begin
      if not (CatSongs.Song[I].Main) then
        List_MD5Song := List_MD5Song + CatSongs.Song[I].MD5;
    end;
  end;

  ScreenPopupScoreDownload.Download_Phase := 1;
end;

procedure TScreenPopupScoreDownload.ReceiveListScore();
begin

  Text_WebSituation := IntToStr(Actual_Web) + '/' + IntToStr(Num_Webs);
  Text_SongSituation := Language.Translate('SCORE_DOWNLOAD_RECEIVE_LIST');

  Receive_List[Actual_Level] := '';
  Receive_List[Actual_Level] := DllMan.WebsiteDownloadScore(List_MD5Song, Actual_Level + 1);

  if (Receive_List[Actual_Level] = '0') then
  begin
    ScreenPopupError.ShowPopup(Format(Language.Translate('SONG_MENU_REFRESH_SCORES_ERROR_CONNECTION'), [UTF8Encode(DllMan.Websites[Actual_Web -1].Name)]));
    Text_SongSituation := Language.Translate('WEBSITE_NO_CONNECTION');
    Actual_Song := Num_Songs;
    Actual_Level := 2;

    if (Num_Webs = 1) then
      Visible := false
  end;

  Actual_Level := Actual_Level + 1;

end;

procedure TScreenPopupScoreDownload.OpenFile;
var
  Filename: string;
begin

  Filename := WebScoresPath.Append(DataBase.NetworkUser[Actual_Web - 1].Website + ' [Download Scores].txt').ToNative;

  if (FileExists(Filename)) then
  begin
    AssignFile(ScoreFile, Filename);
    Reset(ScoreFile);
  end
  else
  begin
    ScreenPopupError.ShowPopup(Format(Language.Translate('SONG_MENU_REFRESH_SCORES_ERROR_FILE'), [UTF8Encode(DllMan.Websites[Actual_Web -1].Name)]));

    Actual_Song := Num_Songs;
    Actual_Level := 2;

    if (Num_Webs = 1) then
      Visible := false
  end;

end;

function TScreenPopupScoreDownload.Draw: boolean;
var
  I: integer;
begin
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  inherited Draw;

  Text[0].Text := Text_SongSituation;
  Text[1].Text := Text_WebSituation;

  DownloadTimeBarSong();

  if (Num_Webs > 1) then
    DownloadTimeBarWeb();

  if (Download_Phase = 0) then
  begin

    if (OpScoreFile) then
    begin
      OpenFile;
      Download_Phase := 1;
    end
    else
      ReadMD5FileSong();

  end
  else
  begin
    // ONLINE DOWNLOAD SCORE
    if not (OpScoreFile) then
    begin
      if (Download_Phase = 1) then
      begin
        if (Actual_Level <= 2) then
        begin
          DLLMan.LoadWebsite(Actual_Web - 1);
          ReceiveListScore();
        end
        else
          Download_Phase := 2;
      end
      else
      begin
        if (Actual_Song < Num_Songs) then
        begin
          SaveScoreSong();
        end
        else
        begin
          if ((Actual_Web < Num_Webs) and (Num_Webs > 1)) then
          begin
            for I:= 0 to 2 do
            begin
              Receive_List[I] := '';
              Position_Receive_List[I] := 1;
            end;

            Download_Phase := 1;
            Actual_Song := 0;
            Index_Song := 0;
            Actual_Level := 0;
            Actual_Web := Actual_Web + 1;
          end
          else
          begin
            Button[0].Text[0].Text := Language.Translate('SCORE_DOWNLOAD_OK');
            if (CountSongsUpdate > 0) then
            begin
              Visible := false;
              ScreenPopupInfo.ShowPopup(Format(Language.Translate('SCORE_DOWNLOAD_SONG_UPDATE'), [CountSongsUpdate]));
            end
            else
              Interaction := 0;
          end;
        end;
      end;
    end
    else
    begin
      // FILE DOWNLOAD
      if (Actual_Song < Num_Songs) then
      begin
        FileSaveScoreSong();
      end
      else
      begin
        if ((Actual_Web < Num_Webs) and (Num_Webs > 1)) then
        begin
          //Download_Phase := 1;
          Actual_Song := 0;
          Index_Song := 0;
          Actual_Level := 0;
          Actual_Web := Actual_Web + 1;
          OpenFile;
        end
        else
        begin
          Button[0].Text[0].Text := Language.Translate('SCORE_DOWNLOAD_OK');

          if (CountSongsUpdate > 0) then
          begin
            Visible := false;
            ScreenPopupInfo.ShowPopup(Format(Language.Translate('SCORE_DOWNLOAD_SONG_UPDATE'), [CountSongsUpdate]));
          end
          else
            Interaction := 0;
        end;

      end;
    end;
  end;

  Result := true;

end;

procedure TScreenPopupScoreDownload.OnShow;
begin
  inherited;
end;

procedure TScreenPopupScoreDownload.DownloadTimeBarSong();
var
  x, y:           real;
  width, height:  real;
  Progress:       real;
  CurProgress:    real;
begin
  x := Theme.ScoreDownloadPopup.DownloadProgressSong.X;
  y := Theme.ScoreDownloadPopup.DownloadProgressSong.Y;

  width  := Theme.ScoreDownloadPopup.DownloadProgressSong.W;
  height := Theme.ScoreDownloadPopup.DownloadProgressSong.H;

  CurProgress := Actual_Song;
  if (CurProgress > 0) then
    Progress := CurProgress / Num_Songs
  else
    Progress := 0;

  Texture_ProgressBar.X := X;
  Texture_ProgressBar.Y := Y;
  Texture_ProgressBar.W := width * Progress;
  Texture_ProgressBar.H := height;
  Texture_ProgressBar.ColR := Theme.ScoreDownloadPopup.DownloadProgressSong.ColR;
  Texture_ProgressBar.ColG := Theme.ScoreDownloadPopup.DownloadProgressSong.ColG;
  Texture_ProgressBar.ColB := Theme.ScoreDownloadPopup.DownloadProgressSong.ColB;
  Texture_ProgressBar.Alpha := 1;
  Texture_ProgressBar.TexX1 := 0;
  Texture_ProgressBar.TexY1 := 0;
  Texture_ProgressBar.TexX2 := (width * Progress) / 8;
  Texture_ProgressBar.TexY2 := 1;
  Renderer.DrawTexture(Texture_ProgressBar);
end;

procedure TScreenPopupScoreDownload.DownloadTimeBarWeb();
var
  x, y:           real;
  width, height:  real;
  Progress:       real;
  CurProgress:    real;
begin
  x := Theme.ScoreDownloadPopup.DownloadProgressWeb.X;
  y := Theme.ScoreDownloadPopup.DownloadProgressWeb.Y;

  width  := Theme.ScoreDownloadPopup.DownloadProgressWeb.W;
  height := Theme.ScoreDownloadPopup.DownloadProgressWeb.H;

  CurProgress := Actual_Song + ((Actual_Web - 1) * Num_Songs);
  if (CurProgress > 0) then
    Progress := CurProgress / (Num_Songs * Num_Webs)
  else
    Progress := 0;

  Texture_ProgressBar.X := X;
  Texture_ProgressBar.Y := Y;
  Texture_ProgressBar.W := width * Progress;
  Texture_ProgressBar.H := height;
  Texture_ProgressBar.ColR := Theme.ScoreDownloadPopup.DownloadProgressWeb.ColR;
  Texture_ProgressBar.ColG := Theme.ScoreDownloadPopup.DownloadProgressWeb.ColG;
  Texture_ProgressBar.ColB := Theme.ScoreDownloadPopup.DownloadProgressWeb.ColB;
  Texture_ProgressBar.Alpha := 1;
  Texture_ProgressBar.TexX1 := 0;
  Texture_ProgressBar.TexY1 := 0;
  Texture_ProgressBar.TexX2 := (width * Progress) / 8;
  Texture_ProgressBar.TexY2 := 1;
  Renderer.DrawTexture(Texture_ProgressBar);

end;

procedure TScreenPopupScoreDownload.ShowPopup(optmode: integer; optsong: integer; optweb: integer);
var
  I: integer;
begin
  Background.OnShow;

  //reset vars
  Actual_Song := 0;
  Actual_Web := 1;
  Actual_Level := 0;
  Index_Song := 0;
  Download_Phase := 0;
  List_MD5Song := '';
  OpScoreFile := false;
  CountSongsUpdate := 0;

  if (optmode = 1) then
    OpScoreFile := true;

  for I:= 0 to 2 do
  begin
    Receive_List[I] := '';
    Position_Receive_List[I] := 1;
  end;

  Text_SongSituation := Language.Translate('SCORE_DOWNLOAD_CREATE_LIST');
  Text_WebSituation := '';

  if (optsong = 0) then
    Num_Songs := 1
  else
    Num_Songs := Songs.SongList.Count;

  if (optweb = 0) then
  begin
    Num_Webs := High(DataBase.NetworkUser) + 1;
    if (Num_Webs > 1) then
    begin
      Statics[2].Visible := true;
      Text[1].Visible := true;
    end
    else
    begin
      Text[1].Visible := false;
      Statics[2].Visible := false;
    end;
  end
  else
  begin
    Num_Webs := 1;
    Actual_Web := optweb;
    Text[1].Visible := false;
    Statics[2].Visible := false;
  end;

  Visible := true;  //Set Visible
  Button[0].Visible := true;
  Button[0].Text[0].Text := Language.Translate('SCORE_DOWNLOAD_CANCEL');

  Interaction := -1;

end;

{ TScreenPopup }

function TScreenPopup.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  Selection: integer;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down

    case PressedKey of
      SDLK_Q:
        begin
          Result := false;
        end;

      SDLK_ESCAPE,
      SDLK_BACKSPACE :
        begin
          HideAndHandle(fCancelValue, Result);
        end;

      SDLK_RETURN:
        begin
          Selection := EnsureRange(Interaction, 0, fButtonCount - 1);
          HideAndHandle(Selection, Result);
        end;

      SDLK_DOWN:    InteractNext;
      SDLK_UP:      InteractPrev;

      SDLK_RIGHT: InteractNext;
      SDLK_LEFT: InteractPrev;
    end;
  end;
end;

constructor TScreenPopup.Create;
begin
  inherited Create;

  fHandler := nil;
  fHandlerData := nil;
  fCancelValue := 0;
  fButtonCount := 1;

  AddText(Theme.ErrorPopup.TextError);

  LoadFromTheme(Theme.ErrorPopup);

  AddButton(Theme.ErrorPopup.Button1);
  if (Length(Button[0].Text) = 0) then
    AddButtonText(14, 20, 'Button 1');

  AddButton(Theme.ErrorPopup.Button1);
  if (Length(Button[1].Text) = 0) then
    AddButtonText(14, 20, 'Button 2');

  AddButton(Theme.ErrorPopup.Button1);
  if (Length(Button[2].Text) = 0) then
    AddButtonText(14, 20, 'Button 3');

  fButtonTextX := Button[0].TextOffset[0].X;

  ResetLayout;
  Interaction := 0;
end;

function TScreenPopup.Draw: boolean;
begin
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Result := inherited Draw;
end;

procedure TScreenPopup.OnShow;
begin
  inherited;

end;

procedure TScreenPopup.OnHide;
begin
  inherited;
end;

procedure TScreenPopup.ResetLayout;
var
  ButtonIndex: integer;
begin
  Text[0].X := Theme.ErrorPopup.TextError.X;
  Text[0].Y := Theme.ErrorPopup.TextError.Y;
  Text[0].W := Theme.ErrorPopup.TextError.W;
  Text[0].H := Theme.ErrorPopup.TextError.H;
  Text[0].Size := Theme.ErrorPopup.TextError.Size;
  Text[0].Align := Theme.ErrorPopup.TextError.Align;

  if (Length(Text) > 1) and (Length(Theme.ErrorPopup.Text) > 0) then
  begin
    Text[1].X := Theme.ErrorPopup.Text[0].X;
    Text[1].Y := Theme.ErrorPopup.Text[0].Y;
    Text[1].W := Theme.ErrorPopup.Text[0].W;
    Text[1].H := Theme.ErrorPopup.Text[0].H;
    Text[1].Size := Theme.ErrorPopup.Text[0].Size;
    Text[1].Align := Theme.ErrorPopup.Text[0].Align;
  end;

  if (Length(Statics) > 0) and (Length(Theme.ErrorPopup.Statics) > 0) then
  begin
    Statics[0].Texture.X := Theme.ErrorPopup.Statics[0].X;
    Statics[0].Texture.Y := Theme.ErrorPopup.Statics[0].Y;
    Statics[0].Texture.W := Theme.ErrorPopup.Statics[0].W;
    Statics[0].Texture.H := Theme.ErrorPopup.Statics[0].H;
  end;

  for ButtonIndex := 0 to High(Button) do
  begin
    Button[ButtonIndex].W := Theme.ErrorPopup.Button1.W;
    Button[ButtonIndex].H := Theme.ErrorPopup.Button1.H;
    Button[ButtonIndex].TextOffset[0].X := fButtonTextX;
    Button[ButtonIndex].X := Theme.ErrorPopup.Button1.X;
    Button[ButtonIndex].Y := Theme.ErrorPopup.Button1.Y;
  end;
end;

procedure TScreenPopup.ConfigureButtons(const Captions: array of UTF8String; DefaultInteraction: integer);
var
  ButtonCount: integer;
  ButtonIndex: integer;
  ButtonGap: real;
  ButtonWidths: array[0..2] of real;
  TotalButtonWidth: real;
  ButtonX: real;
  PopupScaleX: real;
  PopupX: real;
  PopupW: real;
begin
  ButtonCount := Length(Captions);
  if ButtonCount <= 0 then
    ButtonCount := 1;
  ButtonCount := Min(ButtonCount, Length(Button));
  fButtonCount := ButtonCount;

  PopupScaleX := 1;
  PopupX := Theme.ErrorPopup.Statics[0].X;
  PopupW := Theme.ErrorPopup.Statics[0].W;
  if (Length(Statics) > 0) and (Theme.ErrorPopup.Statics[0].W > 0) then
  begin
    PopupScaleX := Statics[0].Texture.W / Theme.ErrorPopup.Statics[0].W;
    PopupX := Statics[0].Texture.X;
    PopupW := Statics[0].Texture.W;
  end;

  TotalButtonWidth := 0;
  for ButtonIndex := 0 to ButtonCount - 1 do
  begin
    if Length(Captions) > 0 then
      ButtonWidths[ButtonIndex] := ButtonWidth(Captions[ButtonIndex])
    else
      ButtonWidths[ButtonIndex] := Theme.ErrorPopup.Button1.W;
    TotalButtonWidth := TotalButtonWidth + ButtonWidths[ButtonIndex];
  end;

  if ButtonCount > 1 then
    ButtonGap := Max(0, (PopupW - TotalButtonWidth) / (ButtonCount + 1))
  else
    ButtonGap := 0;
  ButtonX := PopupX + ButtonGap;

  for ButtonIndex := 0 to High(Button) do
  begin
    Button[ButtonIndex].Visible := (ButtonIndex < ButtonCount);
    if ButtonIndex < ButtonCount then
    begin
      if Length(Captions) > 0 then
        Button[ButtonIndex].Text[0].Text := Captions[ButtonIndex];
      Button[ButtonIndex].W := ButtonWidths[ButtonIndex];
      case Button[ButtonIndex].Text[0].Align of
        1: Button[ButtonIndex].TextOffset[0].X := fButtonTextX +
            (ButtonWidths[ButtonIndex] - Theme.ErrorPopup.Button1.W) / 2;
        2: Button[ButtonIndex].TextOffset[0].X := fButtonTextX +
            ButtonWidths[ButtonIndex] - Theme.ErrorPopup.Button1.W;
      end;
      if ButtonCount = 1 then
        Button[ButtonIndex].X := PopupX +
            (Theme.ErrorPopup.Button1.X + Theme.ErrorPopup.Button1.W / 2 -
            Theme.ErrorPopup.Statics[0].X) * PopupScaleX -
            ButtonWidths[ButtonIndex] / 2
      else
      begin
        Button[ButtonIndex].X := ButtonX;
        ButtonX := ButtonX + ButtonWidths[ButtonIndex] + ButtonGap;
      end;
    end;
  end;

  Interaction := EnsureRange(DefaultInteraction, 0, ButtonCount - 1);
end;

procedure TScreenPopup.HideAndHandle(Value: integer; out Result: boolean);
begin
  Visible := false;
  Result := false;
  if Assigned(fHandler) then
    fHandler(Value, fHandlerData);
end;

function TScreenPopup.ButtonWidth(const Caption: UTF8String): real;
begin
  SetFontFamily(ResolveThemeFont(Button[0].Text[0].FontFile, Button[0].Text[0].Font));
  SetFontStyle(Button[0].Text[0].Style);
  SetFontSize(Button[0].Text[0].Size);
  Result := Max(Theme.ErrorPopup.Button1.W,
      TextWidth(Caption) + Theme.ErrorPopup.Button1.H);
end;

function TScreenPopup.MeasureLineCount(const Msg: UTF8String; MaxWidth: real): integer;
begin
  Text[0].W := MaxWidth;
  Text[0].H := 0;
  Text[0].Size := Theme.ErrorPopup.TextError.Size;
  Text[0].Text := Msg;
  Result := Max(Text[0].LineCount, 1);
end;

procedure TScreenPopup.LayoutPopup(const Msg: UTF8String; const Captions: array of UTF8String);
const
  HorizontalGrowth = 0.8;
  ScaleIncrement = 0.05;
var
  BaseBodyHeight: real;
  ButtonCount: integer;
  ButtonIndex: integer;
  CenterX: real;
  CenterY: real;
  LineCount: integer;
  MaxScaleX: real;
  MaxScaleY: real;
  ScaleX: real;
  ScaleY: real;
  AvailableBodyHeight: real;
  RequiredButtonWidth: real;
  PopupWidth: real;
  PopupHeight: real;
  PopupX: real;
  PopupY: real;
begin
  ResetLayout;

  if (Length(Statics) = 0) or (Length(Theme.ErrorPopup.Statics) = 0) or
      (Theme.ErrorPopup.Statics[0].W <= 0) or (Theme.ErrorPopup.Statics[0].H <= 0) then
    Exit;

  if Theme.ErrorPopup.TextError.H > 0 then
    BaseBodyHeight := Theme.ErrorPopup.TextError.H
  else
    BaseBodyHeight := Max(Theme.ErrorPopup.TextError.Size,
        Theme.ErrorPopup.Button1.Y - Theme.ErrorPopup.TextError.Y);

  ButtonCount := EnsureRange(Length(Captions), 1, Length(Button));
  RequiredButtonWidth := 0;
  for ButtonIndex := 0 to ButtonCount - 1 do
  begin
    if Length(Captions) > 0 then
      RequiredButtonWidth := RequiredButtonWidth + ButtonWidth(Captions[ButtonIndex])
    else
      RequiredButtonWidth := RequiredButtonWidth + Theme.ErrorPopup.Button1.W;
  end;

  CenterX := Theme.ErrorPopup.Statics[0].X + Theme.ErrorPopup.Statics[0].W / 2;
  CenterY := Theme.ErrorPopup.Statics[0].Y + Theme.ErrorPopup.Statics[0].H / 2;
  MaxScaleX := Max(1, 2 * Min(CenterX, RenderW - CenterX) /
      Theme.ErrorPopup.Statics[0].W);
  MaxScaleY := Max(1, 2 * Min(CenterY, RenderH - CenterY) /
      Theme.ErrorPopup.Statics[0].H);

  ScaleY := 1;
  repeat
    ScaleX := Min(MaxScaleX, 1 + (ScaleY - 1) * HorizontalGrowth);
    AvailableBodyHeight := BaseBodyHeight +
        Theme.ErrorPopup.Statics[0].H * (ScaleY - 1);
    LineCount := MeasureLineCount(Msg, Theme.ErrorPopup.TextError.W * ScaleX);
    if ((LineCount * Theme.ErrorPopup.TextError.Size <= AvailableBodyHeight) and
        (RequiredButtonWidth <= Theme.ErrorPopup.Statics[0].W * ScaleX)) or
        (ScaleY >= MaxScaleY) then
      Break;
    ScaleY := Min(ScaleY + ScaleIncrement, MaxScaleY);
  until false;

  PopupWidth := Theme.ErrorPopup.Statics[0].W * ScaleX;
  PopupHeight := Theme.ErrorPopup.Statics[0].H * ScaleY;
  PopupX := CenterX - PopupWidth / 2;
  PopupY := CenterY - PopupHeight / 2;

  Statics[0].Texture.X := PopupX;
  Statics[0].Texture.Y := PopupY;
  Statics[0].Texture.W := PopupWidth;
  Statics[0].Texture.H := PopupHeight;

  Text[0].X := PopupX + (Theme.ErrorPopup.TextError.X -
      Theme.ErrorPopup.Statics[0].X) * ScaleX;
  Text[0].Y := PopupY + Theme.ErrorPopup.TextError.Y -
      Theme.ErrorPopup.Statics[0].Y;
  Text[0].W := Theme.ErrorPopup.TextError.W * ScaleX;
  Text[0].H := AvailableBodyHeight;

  if (Length(Text) > 1) and (Length(Theme.ErrorPopup.Text) > 0) then
  begin
    Text[1].X := PopupX + (Theme.ErrorPopup.Text[0].X -
        Theme.ErrorPopup.Statics[0].X) * ScaleX;
    Text[1].Y := PopupY + Theme.ErrorPopup.Text[0].Y -
        Theme.ErrorPopup.Statics[0].Y;
    Text[1].W := Theme.ErrorPopup.Text[0].W * ScaleX;
  end;

  for ButtonIndex := 0 to High(Button) do
    Button[ButtonIndex].Y := PopupY + PopupHeight -
        (Theme.ErrorPopup.Statics[0].Y + Theme.ErrorPopup.Statics[0].H -
        Theme.ErrorPopup.Button1.Y);
end;

procedure TScreenPopup.ShowPopup(const Msg: UTF8String); overload;
begin
  ShowPopup(Msg, ['OK'], nil, nil, 0, 0);
end;

procedure TScreenPopup.ShowPopup(const Msg: UTF8String; const Captions: array of UTF8String;
    Handler: TPopupErrorHandler; HandlerData: Pointer; DefaultInteraction: integer;
    CancelValue: integer; const Title: UTF8String); overload;
begin
  Visible := true;
  Background.OnShow;
  fHandler := Handler;
  fHandlerData := HandlerData;
  fCancelValue := CancelValue;

  LayoutPopup(Msg, Captions);
  Text[0].Text := Msg;
  if Length(Text) > 1 then
  begin
    if Title <> '' then Text[1].Text := Title
    else Text[1].Text := fDefaultTitle;
  end;

  ConfigureButtons(Captions, DefaultInteraction);
end;

{ TScreenPopupError }

constructor TScreenPopupError.Create;
begin
  inherited;
  fDefaultTitle := Language.Translate('MSG_ERROR_TITLE');
end;

{ TScreenPopupInfo }

constructor TScreenPopupInfo.Create;
begin
  inherited;
  fDefaultTitle := Language.Translate('MSG_INFO_TITLE');
end;

// Help popup

function TScreenPopupHelp.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
var
  pos:  double;
  PrevAudio: integer;
  PrevVocals: integer;
  PrevSfx: integer;
  PrevPreview: integer;
  PrevInteractionIndex: integer;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down
    PrevAudio := VolumeAudioIndex;
    PrevVocals := VolumeVocalsIndex;
    PrevSfx := VolumeSfxIndex;
    PrevPreview := VolumePreviewIndex;

    pos := Help.GetScrollPos();
    case PressedKey of
      SDLK_TAB,
      SDLK_ESCAPE,
      SDLK_BACKSPACE :
        begin
          ClosePopup;
//          if (Help.GetHelpID() = ScreenSing.GetHelpID()) then
//            ScreenSing.Pause;

          Result := false;
        end;

      SDLK_RETURN:
        begin
          ClosePopup;
          Result := false;
        end;

      SDLK_K:
        begin
          ApplyVolumeChanges(PrevAudio, PrevVocals, PrevSfx, PrevPreview);
          ToggleVocalsVolume;
          SyncVolumeSliders;
          if ScreenOptionsSound <> nil then
            ScreenOptionsSound.SyncVolumeSlidersFromIni;
          Exit;
        end;

      SDLK_DOWN:
        begin
          PrevInteractionIndex := Interaction;
          InteractNext;
          if IsVolumeSelectInteraction(Interaction) and (Interaction <= PrevInteractionIndex) then
          begin
            Interaction := PrevInteractionIndex;
            if pos < (1 - step) then
              Help.SetScrollPos(pos + step)
            else if pos > 0 then
              Help.SetScrollPos(1);
          end;
        end;
      SDLK_UP:
        begin
          if pos > step then
            Help.SetScrollPos(pos - step)
          else if pos > 0 then
            Help.SetScrollPos(0)
          else begin
            PrevInteractionIndex := Interaction;
            InteractPrev;
            if IsVolumeSelectInteraction(Interaction) and (Interaction >= PrevInteractionIndex) then
              Interaction := PrevInteractionIndex;
          end;
        end;

      SDLK_RIGHT:
        begin
          if IsVolumeSelectInteraction(Interaction) then
          begin
            if not StepVolumeSliderFromKeyboard(1) then
              InteractInc;
          end
          else
            InteractNext;
        end;
      SDLK_LEFT:
        begin
          if IsVolumeSelectInteraction(Interaction) then
          begin
            if not StepVolumeSliderFromKeyboard(-1) then
              InteractDec;
          end
          else
            InteractPrev;
        end;
    end;

    ApplyVolumeChanges(PrevAudio, PrevVocals, PrevSfx, PrevPreview);
  end;
end;

function TScreenPopupHelp.ParseMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  PrevAudio: integer;
  PrevVocals: integer;
  PrevSfx: integer;
  PrevPreview: integer;
begin
  PrevAudio := VolumeAudioIndex;
  PrevVocals := VolumeVocalsIndex;
  PrevSfx := VolumeSfxIndex;
  PrevPreview := VolumePreviewIndex;

  HandleVolumeSliderDrag(MouseButton, BtnDown, X, Y);

  Result := inherited ParseMouse(MouseButton, BtnDown, X, Y);

  ApplyVolumeChanges(PrevAudio, PrevVocals, PrevSfx, PrevPreview);
end;

constructor TScreenPopupHelp.Create;
begin
  inherited Create;

  VolumeAudioSelectId := -1;
  VolumeVocalsSelectId := -1;
  VolumeSfxSelectId := -1;
  VolumePreviewSelectId := -1;
  CursorForcedVisible := false;
  ResumeSingAfterPopup := false;
  VolumeSettingsDirty := false;
  DraggingVolumeSelectId := -1;

  BuildVolumeOptions;

  VolumeAudioIndex := EnsureRange(Ini.AudioVolume, 0, 100);
  VolumeVocalsIndex := EnsureRange(Ini.VocalsVolume, 0, 100);
  VolumeSfxIndex := EnsureRange(Ini.SfxVolume, 0, 100);
  VolumePreviewIndex := EnsureRange(Ini.PreviewVolume, 0, 100);

  if Length(VolumeOptions) > 0 then
  begin
    VolumeAudioSelectId := AddSelectSlide(Theme.HelpPopup.SelectVolAudio, VolumeAudioIndex, VolumeOptions);
    if VolumeAudioSelectId >= 0 then
    begin
      SelectsS[VolumeAudioSelectId].ClickSelectsPosition := true;
      SelectsS[VolumeAudioSelectId].Visible := false;
    end;

    VolumeVocalsSelectId := AddSelectSlide(Theme.HelpPopup.SelectVolVocals, VolumeVocalsIndex, VolumeOptions);
    if VolumeVocalsSelectId >= 0 then
    begin
      SelectsS[VolumeVocalsSelectId].ClickSelectsPosition := true;
      SelectsS[VolumeVocalsSelectId].Visible := false;
    end;

    VolumeSfxSelectId := AddSelectSlide(Theme.HelpPopup.SelectVolSfx, VolumeSfxIndex, VolumeOptions);
    if VolumeSfxSelectId >= 0 then
    begin
      SelectsS[VolumeSfxSelectId].ClickSelectsPosition := true;
      SelectsS[VolumeSfxSelectId].Visible := false;
    end;

    VolumePreviewSelectId := AddSelectSlide(Theme.HelpPopup.SelectVolPreview, VolumePreviewIndex, VolumeOptions);
    if VolumePreviewSelectId >= 0 then
    begin
      SelectsS[VolumePreviewSelectId].ClickSelectsPosition := true;
      SelectsS[VolumePreviewSelectId].Visible := false;
    end;
  end;

  AddButton(Theme.HelpPopup.Button1);
  if (Length(Button[0].Text) = 0) then
    AddButtonText(14, 20, 'Button 1');
  Button[0].Visible := false;
  Interaction := 0;
end;

procedure TScreenPopupHelp.BuildVolumeOptions;
var
  I: integer;
begin
  if Length(VolumeOptions) > 0 then
    Exit;

  SetLength(VolumeOptions, 101);
  for I := 0 to 100 do
    VolumeOptions[I] := IntToStr(I);
end;

procedure TScreenPopupHelp.SyncVolumeSliders;
begin
  VolumeAudioIndex := EnsureRange(Ini.AudioVolume, 0, 100);
  if VolumeAudioSelectId >= 0 then
  begin
    SelectsS[VolumeAudioSelectId].SelectedOption := VolumeAudioIndex;
    SelectsS[VolumeAudioSelectId].Visible := Theme.HelpPopup.SelectVolAudio.W > 0;
    ConfigureVolumeSlider(VolumeAudioSelectId);
  end;

  VolumeVocalsIndex := EnsureRange(Ini.VocalsVolume, 0, 100);
  if VolumeVocalsSelectId >= 0 then
  begin
    SelectsS[VolumeVocalsSelectId].SelectedOption := VolumeVocalsIndex;
    SelectsS[VolumeVocalsSelectId].Visible := Theme.HelpPopup.SelectVolVocals.W > 0;
    ConfigureVolumeSlider(VolumeVocalsSelectId);
  end;

  VolumeSfxIndex := EnsureRange(Ini.SfxVolume, 0, 100);
  if VolumeSfxSelectId >= 0 then
  begin
    SelectsS[VolumeSfxSelectId].SelectedOption := VolumeSfxIndex;
    SelectsS[VolumeSfxSelectId].Visible := Theme.HelpPopup.SelectVolSfx.W > 0;
    ConfigureVolumeSlider(VolumeSfxSelectId);
  end;

  VolumePreviewIndex := EnsureRange(Ini.PreviewVolume, 0, 100);
  if VolumePreviewSelectId >= 0 then
  begin
    SelectsS[VolumePreviewSelectId].SelectedOption := VolumePreviewIndex;
    SelectsS[VolumePreviewSelectId].Visible := Theme.HelpPopup.SelectVolPreview.W > 0;
    ConfigureVolumeSlider(VolumePreviewSelectId);
  end;
end;

procedure TScreenPopupHelp.ConfigureVolumeSlider(SelectId: integer);
var
  Slider: TSelectSlide;
  I: integer;
  TextHeight: real;
begin
  if not HasVolumeSlider(SelectId) then
    Exit;

  Slider := SelectsS[SelectId];

  if Length(Slider.TextOpt) > 0 then
  begin
    for I := Low(Slider.TextOpt) to High(Slider.TextOpt) do
      Slider.TextOpt[I].Visible := false;
  end;

  Slider.Text.Align := 1;
  Slider.Text.X := Slider.Texture.X + (Slider.Texture.W / 2);
  TextHeight := Slider.Text.Size;
  Slider.Text.Y := Slider.Texture.Y + (Slider.Texture.H - TextHeight) / 2;

  Slider.TextureSBG.X := Slider.Texture.X;
  Slider.TextureSBG.Y := Slider.Texture.Y;
  Slider.TextureSBG.W := Slider.Texture.W;
  Slider.TextureSBG.H := Slider.Texture.H;
  Slider.SBGW := Slider.Texture.W;
end;

function TScreenPopupHelp.HasVolumeSlider(SelectId: integer): boolean;
begin
  Result := (SelectId >= 0) and (SelectId <= High(SelectsS));
end;

procedure TScreenPopupHelp.ConvertMouseToRenderCoords(X, Y: integer; out RenderX, RenderY: integer);
begin
  RenderX := Round((X / (ScreenW / Screens)) * RenderW);
  if (RenderX > RenderW) then
    RenderX := RenderX - RenderW;
  RenderY := Round((Y / ScreenH) * RenderH);
end;

function TScreenPopupHelp.VolumeSliderAtPosition(X, Y: integer): integer;
var
  Candidates: array[0..3] of integer;
  Index: integer;
  SelectId: integer;
  Slider: TSelectSlide;
begin
  Candidates[0] := VolumeAudioSelectId;
  Candidates[1] := VolumeVocalsSelectId;
  Candidates[2] := VolumeSfxSelectId;
  Candidates[3] := VolumePreviewSelectId;

  Result := -1;
  for Index := Low(Candidates) to High(Candidates) do
  begin
    SelectId := Candidates[Index];
    if not HasVolumeSlider(SelectId) then
      Continue;

    Slider := SelectsS[SelectId];
    if (not Slider.Visible) or (Slider.TextureSBG.W <= 0) or (Slider.TextureSBG.H <= 0) then
      Continue;

    if (X >= Slider.TextureSBG.X) and (X <= Slider.TextureSBG.X + Slider.TextureSBG.W) and
       (Y >= Slider.TextureSBG.Y) and (Y <= Slider.TextureSBG.Y + Slider.TextureSBG.H) then
    begin
      Exit(SelectId);
    end;
  end;
end;

procedure TScreenPopupHelp.UpdateVolumeSliderFromPointer(SelectId, X: integer);
var
  Slider: TSelectSlide;
  Ratio: double;
  NewIndex: integer;
  MaxIndex: integer;
begin
  if not HasVolumeSlider(SelectId) then
    Exit;

  Slider := SelectsS[SelectId];
  if (not Slider.Visible) or (Slider.TextureSBG.W <= 0) or (Length(Slider.TextOptT) = 0) then
    Exit;

  MaxIndex := High(Slider.TextOptT);
  if MaxIndex < 0 then
    Exit;

  Ratio := (X - Slider.TextureSBG.X) / Slider.TextureSBG.W;
  if Ratio < 0 then
    Ratio := 0
  else if Ratio > 1 then
    Ratio := 1;

  NewIndex := Round(Ratio * MaxIndex);
  Slider.SetSelectOpt(NewIndex);
end;

function TScreenPopupHelp.HandleVolumeSliderDrag(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  RenderX, RenderY: integer;
  TargetSelect: integer;
begin
  Result := false;

  ConvertMouseToRenderCoords(X, Y, RenderX, RenderY);

  if (MouseButton = SDL_BUTTON_LEFT) and BtnDown then
  begin
    TargetSelect := VolumeSliderAtPosition(RenderX, RenderY);
    if TargetSelect >= 0 then
    begin
      DraggingVolumeSelectId := TargetSelect;
      UpdateVolumeSliderFromPointer(TargetSelect, RenderX);
      Result := true;
    end;
    Exit;
  end;

  if (MouseButton = 0) and BtnDown then
  begin
    if DraggingVolumeSelectId >= 0 then
    begin
      UpdateVolumeSliderFromPointer(DraggingVolumeSelectId, RenderX);
      Result := true;
    end;
    Exit;
  end;

  if (not BtnDown) and (MouseButton = SDL_BUTTON_LEFT) then
  begin
    if DraggingVolumeSelectId >= 0 then
    begin
      UpdateVolumeSliderFromPointer(DraggingVolumeSelectId, RenderX);
      DraggingVolumeSelectId := -1;
      Result := true;
    end;
    Exit;
  end;

  if not BtnDown then
    DraggingVolumeSelectId := -1;
end;

procedure TScreenPopupHelp.ApplyVolumeChanges(const PrevAudio, PrevVocals, PrevSfx, PrevPreview: integer);
var
  VolumeChanged: boolean;
begin
  VolumeChanged := false;

  if VolumeAudioIndex <> PrevAudio then
  begin
    SetAudioVolumePercent(EnsureRange(VolumeAudioIndex, 0, 100));
    VolumeChanged := true;
  end;

  if VolumeVocalsIndex <> PrevVocals then
  begin
    SetVocalsVolumePercent(EnsureRange(VolumeVocalsIndex, 0, 100), true);
    VolumeChanged := true;
  end;

  if VolumeSfxIndex <> PrevSfx then
  begin
    SetSfxVolumePercent(EnsureRange(VolumeSfxIndex, 0, 100));
    VolumeChanged := true;
  end;

  if VolumePreviewIndex <> PrevPreview then
  begin
    SetPreviewVolumePercent(EnsureRange(VolumePreviewIndex, 0, 100));
    VolumeChanged := true;
  end;

  if VolumeChanged then
  begin
    VolumeSettingsDirty := true;
    if ScreenOptionsSound <> nil then
      ScreenOptionsSound.SyncVolumeSlidersFromIni;
  end;
end;

procedure TScreenPopupHelp.DrawVolumeControls;
begin
  DrawVolumeBarFill(VolumeAudioSelectId, VolumeAudioIndex);
  DrawVolumeBarFill(VolumeVocalsSelectId, VolumeVocalsIndex);
  DrawVolumeBarFill(VolumeSfxSelectId, VolumeSfxIndex);
  DrawVolumeBarFill(VolumePreviewSelectId, VolumePreviewIndex);

  DrawVolumeLabel(VolumeAudioSelectId);
  DrawVolumeLabel(VolumeVocalsSelectId);
  DrawVolumeLabel(VolumeSfxSelectId);
  DrawVolumeLabel(VolumePreviewSelectId);
end;

procedure TScreenPopupHelp.DrawVolumeBarFill(SelectId, Value: integer);
const
  BaseColor: array[0..2] of Single = (0.20, 0.20, 0.22);
  FillColorLow: array[0..2] of Single = (0.35, 0.35, 0.40);
  FillColorHigh: array[0..2] of Single = (0.95, 0.95, 0.98);
  PreferredFillRatio: Single = 0.33;
  OutlineColor: array[0..2] of Single = (0.05, 0.05, 0.05);
  BaseAlpha = 0.75;
  FillAlpha = 0.9;
  OutlineAlpha = 0.9;
var
  Slider: TSelectSlide;
  Ratio: Single;
  FillWidth: Single;
  BaseX, BaseY, BaseW, BaseH: Single;
  FillR, FillG, FillB: Single;
begin
  if not HasVolumeSlider(SelectId) then
    Exit;

  Slider := SelectsS[SelectId];
  if not Slider.Visible then
    Exit;

  BaseX := Slider.Texture.X;
  BaseY := Slider.Texture.Y;
  BaseW := Slider.Texture.W;
  BaseH := Slider.Texture.H;

  if (BaseW <= 0) or (BaseH <= 0) then
    Exit;

  Renderer.DrawQuad(BaseX, BaseY, 0, BaseW, BaseH, BaseColor[0], BaseColor[1], BaseColor[2], BaseAlpha);

  Ratio := EnsureRange(Value, 0, 100) / 100.0;
  FillWidth := BaseW * Ratio;
  FillR := FillColorLow[0] + (FillColorHigh[0] - FillColorLow[0]) * PreferredFillRatio;
  FillG := FillColorLow[1] + (FillColorHigh[1] - FillColorLow[1]) * PreferredFillRatio;
  FillB := FillColorLow[2] + (FillColorHigh[2] - FillColorLow[2]) * PreferredFillRatio;

  if FillWidth > 0 then
    Renderer.DrawQuad(BaseX, BaseY, 0, FillWidth, BaseH, FillR, FillG, FillB, FillAlpha);

  Renderer.DrawBoundedBox(BaseX, BaseY, BaseX + BaseW, BaseY + BaseH, 0, 2, OutlineColor[0], OutlineColor[1], OutlineColor[2], OutlineAlpha);
end;

procedure TScreenPopupHelp.DrawVolumeLabel(SelectId: integer);
begin
  if not HasVolumeSlider(SelectId) then
    Exit;

  if not SelectsS[SelectId].Visible then
    Exit;

  SelectsS[SelectId].Text.Draw;
end;

procedure TScreenPopupHelp.FocusVolumeSlider;
var
  I: integer;
begin
  for I := Low(Interactions) to High(Interactions) do
  begin
    if IsVolumeSelectInteraction(I) then
    begin
      if (Interactions[I].Num >= 0) and (Interactions[I].Num <= High(SelectsS)) and
         SelectsS[Interactions[I].Num].Visible then
      begin
        Interaction := I;
        Exit;
      end;
    end;
  end;
end;

function TScreenPopupHelp.IsVolumeSelectInteraction(Index: integer): boolean;
var
  InteractionType: integer;
  InteractionNum: integer;
begin
  if (Index < 0) or (Index > High(Interactions)) then
    Exit(false);

  InteractionType := Interactions[Index].Typ;
  if InteractionType <> iSelectS then
    Exit(false);

  InteractionNum := Interactions[Index].Num;
  Result := (InteractionNum = VolumeAudioSelectId) or
            (InteractionNum = VolumeVocalsSelectId) or
            (InteractionNum = VolumeSfxSelectId) or
            (InteractionNum = VolumePreviewSelectId);
end;

function TScreenPopupHelp.StepVolumeSliderFromKeyboard(Delta: integer): boolean;
const
  StepSize = 10;
var
  SelectId: integer;
  Slider: TSelectSlide;
  Current: integer;
  Target: integer;
  MaxIndex: integer;
begin
  Result := false;
  if Delta = 0 then
    Exit;

  if (Interaction < 0) or (Interaction > High(Interactions)) then
    Exit;

  if not IsVolumeSelectInteraction(Interaction) then
    Exit;

  SelectId := Interactions[Interaction].Num;
  if not HasVolumeSlider(SelectId) then
    Exit;

  Slider := SelectsS[SelectId];
  if Slider = nil then
    Exit;

  MaxIndex := High(Slider.TextOptT);
  if MaxIndex < 0 then
    Exit;

  Current := Slider.SelectedOption;

  if Delta > 0 then
  begin
    Target := ((Current + StepSize - 1) div StepSize) * StepSize;
    if Target <= Current then
      Target := Target + StepSize;
  end
  else
  begin
    Target := (Current div StepSize) * StepSize;
    if Target >= Current then
      Target := Target - StepSize;
  end;

  Target := EnsureRange(Target, 0, MaxIndex);
  if Target = Current then
    Exit;

  Slider.SetSelectOpt(Target);
  Result := true;
end;

function TScreenPopupHelp.Draw: boolean;
var
  abs:  real;
begin
//inherited Draw; TODO: FIX
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  if step<1 then
    abs := 20
  else
    abs := 5;

  //Background:
  Renderer.DrawQuad(Rect.Left - 5, Rect.Top - 5, 0, Rect.Right + abs - Rect.Left + 5, Rect.Bottom - Rect.top + 10, 0.2, 0.2, 0.2, 0.8);
  Renderer.SetScissorRect(Rect.left-1, ScreenH-Rect.bottom-1, Rect.right-Rect.left+2, Rect.bottom-Rect.top+2);
  Renderer.SetScissorRect(round((Rect.left-1)*(ScreenWPerScreen)/RenderW+(ScreenWPerScreen)*(ScreenAct-1)),
    round((RenderH-Rect.bottom-1)*ScreenH/RenderH),
    round((Rect.right-Rect.left+2)*(ScreenWPerScreen)/RenderW),
    round((Rect.bottom-Rect.top+2)*ScreenH/RenderH));
  Renderer.ScissorTest := true;
  DrawTable();
  Renderer.ScissorTest := false;
  DrawVolumeControls;
  if step<1 then
    DrawScroll(Rect.right+5, Rect.top, 10, Rect.bottom-Rect.top, Help.GetScrollPos(), barH);
end;

procedure TScreenPopupHelp.onShow;
begin
end;

procedure TScreenPopupHelp.onHide;
begin
end;

procedure TScreenPopupHelp.ForceCursorVisibleForSing;
begin
  if CursorForcedVisible then
    Exit;

  if (Display <> nil) and (Display.CurrentScreen = @ScreenSing) and
     Display.Cursor_HiddenByScreen then
  begin
    CursorForcedVisible := true;
    Display.SetCursor;
  end;
end;

procedure TScreenPopupHelp.RestoreCursorAfterPopup;
begin
  if not CursorForcedVisible then
    Exit;

  CursorForcedVisible := false;

  if (Display <> nil) and (Display.CurrentScreen = @ScreenSing) then
    Display.SetCursor;
end;

procedure TScreenPopupHelp.ClosePopup;
begin
  if not Visible then
    Exit;

  Visible := False;
  RestoreCursorAfterPopup;

  if VolumeSettingsDirty then
  begin
    Ini.Save;
    VolumeSettingsDirty := false;
  end;

  if ResumeSingAfterPopup and (ScreenSing <> nil) then
  begin
    if ScreenSing.Paused then
      ScreenSing.Pause;
  end;

  ResumeSingAfterPopup := false;
end;

procedure TScreenPopupHelp.ShowPopup;
begin
  ShowPopup(false);
end;

procedure TScreenPopupHelp.ShowPopup(const ResumeSingAfterClose: boolean);
var
  I, J, K:  integer;
  line:     integer;
  SL:       TStringList;
  tempStr:  String;
  KeyEnd:   integer;
  Font:     integer;
  Style:    integer;
  Size:     real;
  Italic:   boolean;
  fieldh:   integer;
  tline:    integer;
  countline:integer;

  procedure AddLine(l, i, fX, fY, tX, tY: integer);
  begin
    TextsGFX[l].lines[i].fX := fX;
    TextsGFX[l].lines[i].fY := fY;
    TextsGFX[l].lines[i].tX := tX;
    TextsGFX[l].lines[i].tY := tY;
  end;

  procedure NewLine(h, lines: integer);
  begin
    inc(line);
    tline := -1;
    SetLength(TextsGFX, line+1);
    TextsGFX[line].H := h;
    TextsGFX[line].Y := TextsGFX[line-1].Y + TextsGFX[line-1].H;
    SetLength(TextsGFX[line].lines, lines);
  end;

  procedure NewText(X, Y: integer);
  begin
    inc(tline);
    SetLength(TextsGFX[line].texts, tline+1);
    TextsGFX[line].texts[tline].X := X;
    TextsGFX[line].texts[tline].Y := Y;
    TextsGFX[line].texts[tline].Font := Font;
    TextsGFX[line].texts[tline].Style := Style;
    TextsGFX[line].texts[tline].Size := Size;
    TextsGFX[line].texts[tline].Italic := Italic;
  end;

var
  WasVisible: boolean;
begin
  WasVisible := Visible;
  ResumeSingAfterPopup := ResumeSingAfterClose;
  Interaction := 0; //Reset Interaction
  if not WasVisible then
    VolumeSettingsDirty := false;
  Visible := True;  //Set Visible

  SyncVolumeSliders;
  ForceCursorVisibleForSing;
  FocusVolumeSlider;

  SetLength(TextsGFX, 0);
  line := 0;
  tline := -1;

  Font := 0;
  Style := 1;
  Size := 7;
  Italic := false;

  SetFontFamily(Font);
  SetFontStyle(Style);
  SetFontSize(Size);
  SetFontItalic(Italic);


  Rect.left := 25;
  Rect.right := 770;
  Rect.top := 120;
  Rect.bottom := 575;

  KeyEnd := round((Rect.right - Rect.left)*0.4);
  fieldh := 22;

  msg := Help.GetHelpStr();

  //Title
  SetLength(TextsGFX, 1);
  TextsGFX[line].H := round(fieldh/4);
  TextsGFX[line].Y := Rect.top;
  SetLength(TextsGFX[line].lines, 3);

  AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y);
  AddLine(line, 1, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
  AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

  NewLine(fieldh*2, 2);
  AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
  AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

  NewText(Rect.left + 5, TextsGFX[line].Y + 2);
  TextsGFX[line].texts[tline].Size:=36;
  TextsGFX[line].texts[tline].text := Language.Translate('MSG_HELP_TITLE') + ': ' + msg.Title;

  NewLine(round(fieldh/4), 3);
  AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y);
  AddLine(line, 1, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
  AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

  //Description
  Font := 0;
  SetFontFamily(Font);
  Style := 1;
  SetFontStyle(Style);
  Size := 24;
  SetFontSize(Size);
  SL:=TStringList.Create;
  try
    ExtractStrings([' '], [], PChar(msg.Description), SL);
    if SL.Count>0 then
    begin
      NewLine(round(fieldh/4), 3);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y);
      AddLine(line, 1, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

      NewLine(fieldh, 2);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

      NewText(Rect.left + 5, TextsGFX[line].Y + 2);
    end;
    tempStr := '';
    for I := 0 to SL.Count-1 do
    begin
      if TextWidth(PChar(tempStr + SL[I] + ' ')) <= (Rect.right - Rect.left - 10) then
      begin
        if I<SL.Count-1 then
          tempStr := tempStr + SL[I] + ' '
        else
          tempStr := tempStr + SL[I];
        TextsGFX[line].texts[tline].text := tempStr;
      end else
      begin
        TextsGFX[line].texts[tline].text := tempStr;
        NewLine(fieldh, 2);
        AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
        AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

        NewText(Rect.left + 5, TextsGFX[line].Y + 2);

        if I<SL.Count-1 then
          tempStr := SL[I] + ' '
        else
          tempStr := SL[I];
        TextsGFX[line].texts[tline].text := tempStr;
      end;
    end;
  Finally
    SL.Free;
    if Length(msg.Subs)<1 then
    begin
      NewLine(round(fieldh/4), 3);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y + TextsGFX[line].H , Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 1, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
    end else
    begin
      NewLine(round(fieldh/4), 2);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
    end;
  end;

  //Subs
  for K := 0 to Length(msg.Subs) - 1 do
  begin
    //Sub title
    Font := 0;
    SetFontFamily(Font);
    Style := 1;
    SetFontStyle(Style);
    Size := 24;
    SetFontSize(Size);

    tempStr := '';
    NewLine(round(fieldh/2), 2);
    AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
    AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

    NewLine(round(fieldh), 2);
    AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
    AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

    NewText(Rect.left+5, TextsGFX[line].Y + 2);
    TextsGFX[line].texts[tline].text := msg.Subs[K].title+':';

    //text
    Font := 0;
    SetFontFamily(Font);
    Style := 1;
    SetFontStyle(Style);
    Size := 20;
    SetFontSize(Size);


    for J := 0 to length(msg.Subs[K].text) - 1 do
    begin
      NewLine(fieldh, 2);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

      SL:=TStringList.Create;
      try
        ExtractStrings([' '], [], PChar(msg.Subs[K].text[J]), SL);

        NewText(Rect.left + 5, TextsGFX[line].Y + 2);
        tempStr := '';
        for I := 0 to SL.Count-1 do
        begin
          if TextWidth(PChar(tempStr + SL[I] + ' ')) <= (Rect.right - Rect.left - 10) then
          begin
            if I<SL.Count-1 then
              tempStr := tempStr + SL[I] + ' '
            else
              tempStr := tempStr + SL[I];
            TextsGFX[line].texts[tline].text := tempStr;
          end else
          begin
            TextsGFX[line].texts[tline].text := tempStr;

            NewLine(fieldh, 2);
            AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
            AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

            NewText(Rect.left + 5, TextsGFX[line].Y + 2);

            if I<SL.Count-1 then
              tempStr := SL[I] + ' '
            else
              tempStr := SL[I];
            TextsGFX[line].texts[tline].text := tempStr;
          end;
        end;
      Finally
        SL.Free;
      end;
    end;

    if K<Length(msg.Subs) - 1 then
    begin
      NewLine(round(fieldh/4), 2);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
    end else
    begin
      NewLine(round(fieldh/2), 3);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y + TextsGFX[line].H , Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 1, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
    end;
  end;

  //Sections
  for K := 0 to Length(msg.Sections) - 1 do
  begin
    //Section title
    Font := 0;
    SetFontFamily(Font);
    Style := 1;
    SetFontStyle(Style);
    Size := 28;
    SetFontSize(Size);

    tempStr := '';
    NewLine(round(fieldh/2), 2);
    AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
    AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

    NewLine(round(fieldh*1.4), 2);
    AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
    AddLine(line, 1, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

    tempStr := msg.Sections[K].name;
    NewText(Rect.left + round((Rect.right - Rect.left - 10)/2 - TextWidth((PChar(tempStr)))/2), TextsGFX[line].Y + 2);
    TextsGFX[line].texts[tline].text := tempStr;

    NewLine(round(fieldh/2), 3);
    AddLine(line, 0, Rect.left, TextsGFX[line].Y + TextsGFX[line].H , Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
    AddLine(line, 1, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
    AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

    Font := 0;
    SetFontFamily(0);
    Style := 1;
    SetFontStyle(Style);
    Size := 20;
    SetFontSize(Size);
    //keys
    for J := 0 to Length(msg.Sections[K].Keys) - 1 do
    begin
      NewLine(fieldh, 3);
      AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 1, KeyEnd, TextsGFX[line].Y, KeyEnd, TextsGFX[line].Y + TextsGFX[line].H);
      AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

      countline := 1;
      NewText(Rect.left + 5, TextsGFX[line].Y + 2);
      tempStr := '';
      for I := 0 to Length(msg.Sections[K].Keys[J].Key) - 1 do
      begin
        if TextWidth(PChar(tempStr + msg.Sections[K].Keys[J].Key[I] + '+')) <= (KeyEnd - Rect.left - 10) then
        begin
          if I<Length(msg.Sections[K].Keys[J].Key)-1 then
            tempStr := tempStr + msg.Sections[K].Keys[J].Key[I] + '+'
          else
            tempStr := tempStr + msg.Sections[K].Keys[J].Key[I];
          TextsGFX[line].texts[tline].text := tempStr;
        end else
        begin
          TextsGFX[line].texts[tline].text := tempStr;
          NewLine(fieldh, 3);
          AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
          AddLine(line, 1, KeyEnd, TextsGFX[line].Y, KeyEnd, TextsGFX[line].Y + TextsGFX[line].H);
          AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);

          NewText(Rect.left + 5, TextsGFX[line].Y + 2);

          if I<Length(msg.Sections[K].Keys[J].Key)-1 then
            tempStr := msg.Sections[K].Keys[J].Key[I] + '+'
          else
            tempStr := msg.Sections[K].Keys[J].Key[I];
          TextsGFX[line].texts[tline].text := tempStr;
          inc(countline);
        end;
      end;

      //key-description
      SL:=TStringList.Create;
      try
        ExtractStrings([' '], [], PChar(msg.Sections[K].KeyDescription[J]), SL);
        line := line - countline + 1;
        tline := Length(TextsGFX[line].texts) -1;

        NewText(KeyEnd + 5, TextsGFX[line].Y + 2);
        tempStr := '';
        for I := 0 to SL.Count-1 do
        begin
          if TextWidth(PChar(tempStr + SL[I] + ' ')) <= (Rect.right - KeyEnd - 10) then
          begin
            if I<SL.Count-1 then
              tempStr := tempStr + SL[I] + ' '
            else
              tempStr := tempStr + SL[I];
            TextsGFX[line].texts[tline].text := tempStr;
          end else
          begin
            TextsGFX[line].texts[tline].text := tempStr;
            if countline<2 then
            begin
              NewLine(fieldh, 3);
              AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
              AddLine(line, 1, KeyEnd, TextsGFX[line].Y, KeyEnd, TextsGFX[line].Y + TextsGFX[line].H);
              AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
            end else
            begin
              dec(countline);
              inc(line);
              tline := Length(TextsGFX[line].texts) -1;
            end;

            NewText(KeyEnd + 5, TextsGFX[line].Y + 2);

            if I<SL.Count-1 then
              tempStr := SL[I] + ' '
            else
              tempStr := SL[I];
            TextsGFX[line].texts[tline].text := tempStr;
          end;
        end;
      Finally
        SL.Free;
        line := line + countline -1;
        NewLine(round(fieldh/4), 4);
        AddLine(line, 0, Rect.left, TextsGFX[line].Y, Rect.left, TextsGFX[line].Y + TextsGFX[line].H);
        AddLine(line, 1, KeyEnd, TextsGFX[line].Y, KeyEnd, TextsGFX[line].Y + TextsGFX[line].H);
        AddLine(line, 2, Rect.right, TextsGFX[line].Y, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
        AddLine(line, 3, Rect.left, TextsGFX[line].Y+TextsGFX[line].H, Rect.right, TextsGFX[line].Y + TextsGFX[line].H);
      end;
    end;
  end;

  max_high := (TextsGFX[Length(TextsGFX)-1].Y + TextsGFX[Length(TextsGFX)-1].H);

  if max_high=0 then
    max_high:=1.0; //TODO error.log!
  if max_high<=Rect.bottom-Rect.top then
  begin
    barH := 1;
    step := 1;
  end
  else
  begin
    barH := (Rect.bottom-Rect.top)/max_high;
    step := barH/(1/barH);
  end;
end;

procedure TScreenPopupHelp.DrawTable();
var
  I, J:integer;
  maxh:   integer;
  h, offset:      integer;
begin

  maxh := 2*RenderH+Rect.Bottom;
  h := 0;

  offset := round(Help.GetScrollPos()*(max_high-Rect.Bottom));

  I := 0;
  if (Length(TextsGFX) = 0) then
    Exit;
  while (I<Length(TextsGFX)) and (h<maxh) do
  begin
    if (TextsGFX[I].Y >= offset-20) then
    begin

      for J := 0 to Length(TextsGFX[I].lines) - 1 do
        DrawLine(I, J, offset);
      for J := 0 to Length(TextsGFX[I].texts) - 1 do
        DrawText(I, J, offset);

      h := h + TextsGFX[I].H;
    end;
    inc(I);
  end;
end;

procedure TScreenPopupHelp.DrawLine(line, index, Y: integer);
begin
  Renderer.DrawLine(TextsGFX[line].lines[index].fX, TextsGFX[line].lines[index].fY - Y, TextsGFX[line].lines[index].tX, TextsGFX[line].lines[index].tY - Y, 0, 2, 1, 1 ,1, 1);
end;

procedure TScreenPopupHelp.DrawText(line, index, Y: integer);
begin
  SetFontFamily(TextsGFX[line].texts[index].Font);
  SetFontStyle(TextsGFX[line].texts[index].Style);
  SetFontItalic(TextsGFX[line].texts[index].Italic);
  SetFontSize(TextsGFX[line].texts[index].Size);
  SetFontPos (TextsGFX[line].texts[index].X, TextsGFX[line].texts[index].Y - Y);
  SetFontColor(1, 1, 1, 1);
  PrintText(PChar(TextsGFX[line].texts[index].text));
end;

procedure TScreenPopupHelp.DrawScroll(X, Y, W, H: integer; pos, len: double);
var
  fY, tY: double;
begin
  Renderer.DrawBoundedBox(X, Y, X + W, Y + H, 0, 1, 1, 1, 1, 1);

  fY := Y+(H-H*len)*Pos;
  tY := fY+H*len;
  if tY+0.001>=Y+H then
    tY := Y+H;

  Renderer.DrawQuad(X, fY, 0, W, ty - fy, 1, 1, 1, 1);
end;

end.
