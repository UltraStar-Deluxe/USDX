{ Modern player selection: the cards of the players at the top, below them everything
  that can be changed per player, the favorites on F1 to F12 at the bottom.
  Data and saving are still handled by the rest of UScreenName. }

const
  ACT_COUNT = 0;
  ACT_FACE  = 1;
  ACT_PHOTO = 2;
  ACT_FILE  = 3;
  ACT_COLOR = 4;
  ACTIONS   = 5;
  ROW_LEVEL = 4;   // row of the difficulty, directly below the cards
  GRID_W    = 9;
  GRID_H    = 4;
  SLOTS     = 12;  // visible players of the list, the plus always stays in front of them
  SLOT_W    = 760 / (SLOTS + 1);
  // fields for editing a player
  ED_NAME   = 0;
  ED_FACE   = 1;
  ED_PHOTO  = 2;
  ED_FILE   = 3;
  ED_PLACE  = 4;
  ED_DELETE = 5;
  ED_SAVE   = 6;
  // additional mouse targets (0..7 see ModernMouse)
  HIT_EDIT  = 8;
  HIT_FIELD = 9;
  HIT_LESS  = 10;
  HIT_MORE  = 11;
  HIT_EASIER = 12;
  HIT_HARDER = 13;
  HIT_PHONES = 14;

function TScreenName.FaceTexture(Avatar: integer): TTexture;
begin
  if (Avatar <= 0) or (Avatar > High(PlayerAvatarButton)) or (Avatar > High(AvatarsList)) then
    Result := NoAvatarTexture[1]
  else
    Result := Button[PlayerAvatarButton[Avatar]].Texture;
end;

procedure TScreenName.Hit(Kind, Index: integer; X, Y, W, H: single);
begin
  SetLength(Hits, Length(Hits) + 1);
  with Hits[High(Hits)] do
  begin
    K := Kind;
    I := Index;
    X1 := X;
    Y1 := Y;
    X2 := X + W;
    Y2 := Y + H;
  end;
end;

procedure TScreenName.ModernShow;
var
  I: integer;
begin
  Row := 0;
  Col := 0;
  Mode := nmCards;
  Editing := false;
  FavHover := -1;
  FreshName := true;
  ShowTick := SDL_GetTicks;
  for I := 0 to High(Lift) do
    Lift[I] := 0;
  SetTextInput(true);
end;

procedure TScreenName.SetRow(NewRow: integer);
begin
  if NewRow < 0 then
    NewRow := 0;
  if NewRow > ROW_LEVEL then
    NewRow := 3;
  if NewRow <> Row then
  begin
    // the selection stays at about the same position when the row changes
    case NewRow of
      1: if Row = 2 then
           Col := EnsureRange(Ord(Col < BookCount) * (Col - FavFirst) * ACTIONS div SLOTS, 0, ACTIONS - 1)
         else
           Col := EnsureRange(PlayerIndex, 0, ACTIONS - 1);
      2: if Row = 1 then
           Col := EnsureRange(FavFirst + Col * 2, 0, BookCount - 1)
         else
           Col := EnsureRange(FavFirst + SLOTS div 2 - 1, 0, BookCount - 1);
    end;
    Row := NewRow;
    FreshName := true;
    AudioPlayback.PlaySound(SoundLib.Change);
  end;
  Focus;
end;

{ Row above or below. The difficulty is between cards and buttons. }
procedure TScreenName.StepRow(Delta: integer);
const
  ORDER: array[0..4] of integer = (0, ROW_LEVEL, 1, 2, 3);
var
  I: integer;
begin
  for I := 0 to High(ORDER) do
    if ORDER[I] = Row then
    begin
      SetRow(ORDER[EnsureRange(I + Delta, 0, High(ORDER))]);
      Exit;
    end;
end;

{ Changes the difficulty of a player by one level and selects this player }
procedure TScreenName.StepLevel(Index, Delta: integer);
var
  N: integer;
begin
  if (Index < 0) or (Index >= UIni.IPlayersVals[CountIndex]) then
    Exit;
  N := Length(IDifficultyTranslated);
  PlayerIndex := Index;
  FreshName := true;
  PlayerLevel[Index] := (PlayerLevel[Index] + Delta + N) mod N;
  RefreshProfile;
  AudioPlayback.PlaySound(SoundLib.Option);
end;

{ Text input only where a name is really being typed }
procedure TScreenName.Focus;
begin
  SetTextInput(((Mode = nmCards) and (Row = 0)) or ((Mode = nmEdit) and (EditFocus = ED_NAME)));
end;

procedure TScreenName.SetFace(Avatar: integer);
begin
  if Editing then
  begin
    EditAvatar := Avatar;
    Exit;
  end;
  PlayerAvatars[PlayerIndex] := Avatar;
  SetPlayerAvatar(PlayerIndex);
  AvatarTarget := Avatar;
  Celebrate(PlayerIndex);
end;

{ Sparks on the card of the player }
procedure TScreenName.Celebrate(Index: integer);
var
  C: TRGB;
begin
  if Index > High(Lift) then
    Exit;
  C := GetPlayerColor(Num[Index]);
  Stage.Ring(CardX[Index], 195, C.R, C.G, C.B, 90);
  Stage.Spark(CardX[Index], 195, C.R, C.G, C.B, 40, 2.6);
  Lift[Index] := 1.6;
end;

{ Adds a new picture to the list of faces and gives it to the player }
procedure TScreenName.AddFace(const FileName: IPath);
var
  N: integer;
  Avatar: TAvatar;
begin
  if (FileName = nil) or FileName.IsUnset or (not FileName.IsFile) then
  begin
    ScreenPopupError.ShowPopup(Language.Translate('NAME_PHOTO_FAILED'));
    Exit;
  end;
  N := Length(AvatarsList);
  SetLength(AvatarsList, N + 1);
  SetLength(AvatarsMD5, N + 1);
  SetLength(PlayerAvatarButton, N + 1);
  AvatarsList[N] := FileName;
  AvatarsMD5[N] := UpperCase(MD5Print(MD5File(FileName.ToNative)));
  PlayerAvatarButton[N] := AddButton(Theme.Name.PlayerAvatar);
  Avatar := Avatars.AddAvatar(FileName);
  Button[PlayerAvatarButton[N]].Texture.Free;
  Button[PlayerAvatarButton[N]].Texture := Avatar.GetTexture();
  Button[PlayerAvatarButton[N]].Selectable := false;
  Button[PlayerAvatarButton[N]].Visible := false;
  Avatar.Free;
  Interaction := 0;
  SetFace(N);
  AudioPlayback.PlaySound(SoundLib.Start);
end;

{ Picture file, also by drag and drop on the window }
procedure TScreenName.TakeFile(const FileName: IPath);
begin
  if (FileName = nil) or FileName.IsUnset then
    Exit;
  AddFace(StorePhoto(FileName, WhoName));
end;

procedure TScreenName.OpenCamera;
begin
  if not Webcam.StartPhoto then
  begin
    ScreenPopupError.ShowPopup(Language.Translate('NAME_NO_CAMERA'));
    Exit;
  end;
  Mode := nmCamera;
  ShotTick := 0;
  ShotDone := false;
  CameraTick := SDL_GetTicks;
  SetTextInput(false);
end;

procedure TScreenName.CloseCamera;
begin
  Webcam.KeepPixels := false;
  Webcam.Release;
  Mode := nmCards;
  if Editing then
    Mode := nmEdit;
  Focus;
end;

procedure TScreenName.DoAction(Action: integer);
var
  C: integer;
begin
  case Action of
    ACT_COUNT:
      begin
        CountIndex := (CountIndex + 1) mod Length(IPlayers);
        RefreshPlayers;
        PlayerIndex := UIni.IPlayersVals[CountIndex] - 1;
        if CountIndex = 0 then
          PlayerIndex := 0;
        RefreshProfile;
        AudioPlayback.PlaySound(SoundLib.Option);
      end;
    ACT_FACE:
      begin
        Mode := nmFaces;
        FaceSel := PlayerAvatars[PlayerIndex];
        if Editing then
          FaceSel := EditAvatar;
        SetTextInput(false);
        AudioPlayback.PlaySound(SoundLib.Option);
      end;
    ACT_PHOTO: OpenCamera;
    ACT_FILE:
      if CanChoosePhoto then
        TakeFile(ChoosePhoto)
      else
        ScreenPopupInfo.ShowPopup(Language.Translate('NAME_DROP_FILE'));
    ACT_COLOR:
      begin
        C := NoRepeatColors(Num[PlayerIndex] + 1, PlayerIndex, 1);
        PlayerColorButton(C);
        RefreshProfile;
        AudioPlayback.PlaySound(SoundLib.Option);
      end;
  end;
end;

procedure TScreenName.UseTemplate(Index: integer);
var
  Who: integer;
begin
  // free place or the plus at the end: new player
  if (Index >= BookCount) or (BookName(Index) = '') then
  begin
    OpenEdit(-1, Index);
    Exit;
  end;
  Who := PlayerIndex;
  ApplyTemplate(Index);
  Celebrate(Who);
  FreshName := true;
end;

{ ---- Player list ---- }

function TScreenName.BookCount: integer;
begin
  Result := TemplateCount + Length(Ini.MorePlayers);
end;

function TScreenName.BookName(Index: integer): UTF8String;
begin
  if (Index < 0) or (Index >= BookCount) then
    Result := ''
  else if Index < TemplateCount then
  begin
    Result := Ini.NameTemplate[Index];
    if Result = 'Template' + IntToStr(Index + 1) then // default of a new config.ini: still free
      Result := '';
  end
  else
    Result := Ini.MorePlayers[Index - TemplateCount].Name;
end;

function TScreenName.BookAvatar(Index: integer): integer;
begin
  if (Index < 0) or (Index >= BookCount) then
    Exit(0);
  if Index < TemplateCount then
    Result := GetArrayIndex(AvatarsMD5, Ini.NameTemplateAvatar[Index])
  else
    Result := GetArrayIndex(AvatarsMD5, Ini.MorePlayers[Index - TemplateCount].Avatar);
  if Result < 0 then
    Result := 0;
end;

function TScreenName.BookFind(const Name: UTF8String): integer;
var
  I: integer;
begin
  Result := -1;
  if Name <> '' then
    for I := 0 to BookCount - 1 do
      if UTF8CompareText(BookName(I), Name) = 0 then
        Exit(I);
end;

procedure TScreenName.BookSet(Index: integer; const Name, Avatar: UTF8String);
begin
  if Index < TemplateCount then
  begin
    Ini.NameTemplate[Index] := Name;
    Ini.NameTemplateAvatar[Index] := Avatar;
    Exit;
  end;
  Index := Index - TemplateCount;
  if Index > High(Ini.MorePlayers) then
    SetLength(Ini.MorePlayers, Index + 1);
  Ini.MorePlayers[Index].Name := Name;
  Ini.MorePlayers[Index].Avatar := Avatar;
end;

{ first free place, otherwise the one behind the last player }
function TScreenName.BookFree: integer;
begin
  Result := 0;
  while (Result < BookCount) and (BookName(Result) <> '') do
    Inc(Result);
end;

function TScreenName.FaceOf(const Name: UTF8String): TTexture;
var
  I: integer;
begin
  Result := nil;
  I := BookFind(Name);
  if (I >= 0) and (BookAvatar(I) > 0) then
    Result := FaceTexture(BookAvatar(I));
end;

{ Player whose face or photo is being chosen }
function TScreenName.WhoName: UTF8String;
begin
  if not Editing then
    Result := PlayerNames[PlayerIndex]
  else if EditName <> '' then
    Result := EditName
  else
    Result := Language.Translate('NAME_EDIT_NEW');
end;

function TScreenName.WhoColor: TRGB;
begin
  Result := GetPlayerColor(Num[PlayerIndex]);
  if Editing then
  begin
    Result.R := INK_ACCENT.R;
    Result.G := INK_ACCENT.G;
    Result.B := INK_ACCENT.B;
  end;
end;

{ Index -1: new player for the given place }
procedure TScreenName.OpenEdit(Index, Place: integer);
var
  I: integer;
begin
  EditIndex := Index;
  EditPlace := Place;
  EditFocus := ED_NAME;
  EditSure := false;
  EditName := BookName(Index);
  EditAvatar := BookAvatar(Index);
  if Index < 0 then
  begin
    // whoever is on the card and not in the list yet is added
    if (BookFind(PlayerNames[PlayerIndex]) < 0) then
    begin
      EditName := PlayerNames[PlayerIndex];
      EditAvatar := PlayerAvatars[PlayerIndex];
    end;
    if Place >= BookCount then
      EditPlace := BookFree;
  end;
  for I := 0 to High(EditLit) do
    EditLit[I] := 0;
  Editing := true;
  Mode := nmEdit;
  Focus;
  AudioPlayback.PlaySound(SoundLib.Option);
end;

procedure TScreenName.CloseEdit;
begin
  Editing := false;
  Mode := nmCards;
  Focus;
end;

procedure TScreenName.SaveEdit;
var
  I, From: integer;
  Old, OtherName, OtherFace: UTF8String;
begin
  EditName := Trim(EditName);
  if EditName = '' then
  begin
    EditFocus := ED_NAME;
    Focus;
    ScreenPopupError.ShowPopup(Language.Translate('NAME_EDIT_EMPTY'));
    Exit;
  end;
  I := BookFind(EditName);
  if (I >= 0) and (I <> EditIndex) then
  begin
    EditFocus := ED_NAME;
    Focus;
    ScreenPopupError.ShowPopup(Format(Language.Translate('NAME_EDIT_EXISTS'), [EditName]));
    Exit;
  end;

  Old := BookName(EditIndex);
  From := EditIndex;
  if From < 0 then
    From := BookFree;
  if EditPlace <> From then
  begin
    // the player at this place moves to the previous or first free place
    OtherName := BookName(EditPlace);
    OtherFace := AvatarsMD5[BookAvatar(EditPlace)];
    BookSet(From, OtherName, OtherFace);
  end;
  BookSet(EditPlace, EditName, AvatarsMD5[EditAvatar]);
  // leave no empty places at the end
  I := High(Ini.MorePlayers);
  while I >= 0 do
  begin
    if Ini.MorePlayers[I].Name = '' then
    begin
      for From := I to High(Ini.MorePlayers) - 1 do
        Ini.MorePlayers[From] := Ini.MorePlayers[From + 1];
      SetLength(Ini.MorePlayers, Length(Ini.MorePlayers) - 1);
    end;
    Dec(I);
  end;
  Ini.SaveNameTemplates;
  UsdxPhone.ListenAendern;

  if EditIndex < 0 then
  begin
    // the new player joins at once
    PlayerNames[PlayerIndex] := EditName;
    PlayerAvatars[PlayerIndex] := EditAvatar;
    SetPlayerAvatar(PlayerIndex);
  end
  else
    for I := 0 to High(PlayerNames) do
      if PlayerNames[I] = Old then
      begin
        PlayerNames[I] := EditName;
        PlayerAvatars[I] := EditAvatar;
        if I < UIni.IPlayersVals[CountIndex] then
          SetPlayerAvatar(I);
      end;
  Row := 2;
  Col := Max(0, BookFind(EditName));
  CloseEdit;
  RefreshProfile;
  Celebrate(PlayerIndex);
  AudioPlayback.PlaySound(SoundLib.Start);
end;

procedure TScreenName.DeleteEdit;
var
  I: integer;
begin
  if not EditSure then
  begin
    EditSure := true;
    AudioPlayback.PlaySound(SoundLib.Option);
    Exit;
  end;
  if EditIndex < TemplateCount then
    BookSet(EditIndex, '', '') // the others keep their F key
  else
  begin
    for I := EditIndex - TemplateCount to High(Ini.MorePlayers) - 1 do
      Ini.MorePlayers[I] := Ini.MorePlayers[I + 1];
    SetLength(Ini.MorePlayers, Length(Ini.MorePlayers) - 1);
  end;
  Ini.SaveNameTemplates;
  UsdxPhone.ListenAendern;
  Row := 2;
  Col := EnsureRange(Col, 0, BookCount);
  CloseEdit;
  AudioPlayback.PlaySound(SoundLib.Back);
end;

procedure TScreenName.EditKey(PressedKey: cardinal; CharCode: UCS4Char);
var
  Old, Last: integer;
begin
  Old := EditFocus;
  Last := BookCount - 1;
  if EditIndex < 0 then
    Last := Max(Last, BookFree);
  case PressedKey of
    SDLK_ESCAPE:
      begin
        CloseEdit;
        AudioPlayback.PlaySound(SoundLib.Back);
        Exit;
      end;
    SDLK_DOWN:
      case EditFocus of
        ED_PLACE: EditFocus := ED_SAVE;
        ED_DELETE, ED_SAVE: EditFocus := ED_NAME;
      else
        Inc(EditFocus);
      end;
    SDLK_UP:
      case EditFocus of
        ED_NAME: EditFocus := ED_SAVE;
        ED_DELETE, ED_SAVE: EditFocus := ED_PLACE;
      else
        Dec(EditFocus);
      end;
    SDLK_LEFT, SDLK_RIGHT:
      case EditFocus of
        ED_PLACE:
          begin
            if PressedKey = SDLK_LEFT then
              Dec(EditPlace)
            else
              Inc(EditPlace);
            if EditPlace < 0 then
              EditPlace := Last
            else if EditPlace > Last then
              EditPlace := 0;
            AudioPlayback.PlaySound(SoundLib.Option);
          end;
        ED_DELETE: EditFocus := ED_SAVE;
        ED_SAVE: if EditIndex >= 0 then EditFocus := ED_DELETE;
      end;
    SDLK_RETURN, SDLK_KP_ENTER:
      case EditFocus of
        ED_NAME, ED_PLACE, ED_SAVE:
          begin
            SaveEdit;
            Exit;
          end;
        ED_FACE: begin DoAction(ACT_FACE); Exit; end;
        ED_PHOTO: begin DoAction(ACT_PHOTO); Exit; end;
        ED_FILE: begin DoAction(ACT_FILE); Exit; end;
        ED_DELETE:
          begin
            DeleteEdit;
            Exit;
          end;
      end;
    SDLK_BACKSPACE:
      if EditFocus = ED_NAME then
      begin
        Button[PlayerName].Text[0].Text := EditName;
        Button[PlayerName].Text[0].DeleteLastLetter();
        EditName := Button[PlayerName].Text[0].Text;
      end;
  else
    if (EditFocus = ED_NAME) and IsPrintableChar(CharCode) and (LengthUTF8(EditName) < 16) then
      EditName := EditName + UCS4ToUTF8String(CharCode);
  end;
  if EditFocus <> Old then
  begin
    EditSure := false;
    AudioPlayback.PlaySound(SoundLib.Change);
    Focus;
  end;
end;

{ Returns false if the key should be handled as before (next, back, help) }
function TScreenName.ModernKey(PressedKey: cardinal; CharCode: UCS4Char): boolean;
var
  N, Count: integer;
  Shift: boolean;
begin
  Result := true;
  Count := UIni.IPlayersVals[CountIndex];
  Shift := (SDL_GetModState and (KMOD_SHIFT or KMOD_ALT)) <> 0;

  if Mode = nmFaces then
  begin
    N := FaceSel;
    case PressedKey of
      SDLK_LEFT:  Dec(N);
      SDLK_RIGHT: Inc(N);
      SDLK_UP:    Dec(N, GRID_W);
      SDLK_DOWN:  Inc(N, GRID_W);
      SDLK_PAGEUP: Dec(N, GRID_W * GRID_H);
      SDLK_PAGEDOWN: Inc(N, GRID_W * GRID_H);
      SDLK_RETURN, SDLK_KP_ENTER:
        begin
          Mode := nmCards;
          if Editing then
            Mode := nmEdit;
          SetFace(FaceSel);
          Focus;
          AudioPlayback.PlaySound(SoundLib.Start);
          Exit;
        end;
      SDLK_ESCAPE, SDLK_BACKSPACE:
        begin
          Mode := nmCards;
          if Editing then
            Mode := nmEdit;
          Focus;
          AudioPlayback.PlaySound(SoundLib.Back);
          Exit;
        end;
    end;
    N := EnsureRange(N, 0, High(AvatarsList));
    if N <> FaceSel then
      AudioPlayback.PlaySound(SoundLib.Change);
    FaceSel := N;
    Exit;
  end;

  if Mode = nmCamera then
  begin
    case PressedKey of
      SDLK_RETURN, SDLK_KP_ENTER, SDLK_SPACE:
        if ShotDone then
        begin
          CloseCamera;
          AddFace(StorePixels(@ShotData[0], ShotW, ShotH, ShotStride, WhoName));
        end
        else if ShotTick = 0 then
          ShotTick := SDL_GetTicks;
      SDLK_BACKSPACE:
        if ShotDone then
        begin
          ShotDone := false;
          ShotTick := 0;
        end
        else
          CloseCamera;
      SDLK_ESCAPE:
        begin
          CloseCamera;
          AudioPlayback.PlaySound(SoundLib.Back);
        end;
    end;
    Exit;
  end;

  if Mode = nmEdit then
  begin
    EditKey(PressedKey, CharCode);
    Exit;
  end;

  // player list: E edits, Ins adds, Del deletes after a confirmation
  if (Row = 2) and (Col < BookCount) and (BookName(Col) <> '') then
    case PressedKey of
      SDLK_E:
        begin
          OpenEdit(Col, Col);
          Exit;
        end;
      SDLK_DELETE:
        begin
          OpenEdit(Col, Col);
          EditFocus := ED_DELETE;
          Focus;
          DeleteEdit;
          Exit;
        end;
    end;
  if PressedKey = SDLK_INSERT then
  begin
    OpenEdit(-1, BookCount);
    Exit;
  end;

  case PressedKey of
    SDLK_F1..SDLK_F12:
      begin
        N := PressedKey - SDLK_F1;
        if Shift then
          StoreTemplate(N)
        else
          UseTemplate(N);
        Exit;
      end;
    SDLK_ESCAPE, SDLK_TAB:
      Exit(false);
    SDLK_RETURN, SDLK_KP_ENTER:
      case Row of
        1: DoAction(Col);
        2: UseTemplate(Col);
        ROW_LEVEL: StepLevel(PlayerIndex, 1);
      else
        Exit(false);
      end;
    SDLK_DOWN: StepRow(1);
    SDLK_UP: StepRow(-1);
    SDLK_PAGEUP: StepLevel(PlayerIndex, 1);
    SDLK_PAGEDOWN: StepLevel(PlayerIndex, -1);
    SDLK_LEFT, SDLK_RIGHT:
      begin
        if PressedKey = SDLK_LEFT then
          N := -1
        else
          N := 1;
        case Row of
          0, 3, ROW_LEVEL:
            begin
              PlayerIndex := (PlayerIndex + N + Count) mod Count;
              FreshName := true;
              RefreshProfile;
            end;
          1: Col := (Col + N + ACTIONS) mod ACTIONS;
          2: Col := (Col + N + BookCount + 1) mod (BookCount + 1);
        end;
        AudioPlayback.PlaySound(SoundLib.Change);
      end;
    SDLK_BACKSPACE:
      if Row = 0 then
      begin
        FreshName := false;
        Button[PlayerName].Text[0].Text := PlayerNames[PlayerIndex];
        Button[PlayerName].Text[0].DeleteLastLetter();
        PlayerNames[PlayerIndex] := Button[PlayerName].Text[0].Text;
      end
      else
        StepRow(-1);
  else
    if Row = ROW_LEVEL then
    begin
      if PressedKey = SDLK_SPACE then
        StepLevel(PlayerIndex, 1)
      else if (PressedKey >= SDLK_1) and (PressedKey <= SDLK_6) then
        StepLevel(PressedKey - SDLK_1, 1);
    end
    else if (Row = 0) and IsPrintableChar(CharCode) then
    begin
      if FreshName then // like selected text: the first letter replaces the old name
        PlayerNames[PlayerIndex] := '';
      FreshName := false;
      if LengthUTF8(PlayerNames[PlayerIndex]) < 16 then
        PlayerNames[PlayerIndex] := PlayerNames[PlayerIndex] + UCS4ToUTF8String(CharCode);
      Button[PlayerName].Text[0].Text := PlayerNames[PlayerIndex];
    end;
  end;
end;

function TScreenName.ModernMouse(MouseButton: integer; BtnDown: boolean; X, Y: integer): boolean;
var
  N: integer;
begin
  Result := true;
  if BtnDown and (Mode = nmFaces) then
  begin
    if MouseButton = SDL_BUTTON_WHEELDOWN then
      ModernKey(SDLK_DOWN, 0)
    else if MouseButton = SDL_BUTTON_WHEELUP then
      ModernKey(SDLK_UP, 0);
  end;
  if BtnDown and (Mode = nmCards) then
  begin
    if MouseButton = SDL_BUTTON_WHEELDOWN then
      FavFirst := FavFirst + 1
    else if MouseButton = SDL_BUTTON_WHEELUP then
      FavFirst := FavFirst - 1;
    FavFirst := EnsureRange(FavFirst, 0, Max(0, BookCount - SLOTS));
  end;
  FavHover := -1;
  if BtnDown and (MouseButton = SDL_BUTTON_RIGHT) and RightMbESC then
    Exit(ParseInput(SDLK_ESCAPE, 0, true));

  for N := High(Hits) downto 0 do
    if (X >= Hits[N].X1) and (X < Hits[N].X2) and (Y >= Hits[N].Y1) and (Y < Hits[N].Y2) then
    begin
      if BtnDown and (MouseButton = SDL_BUTTON_LEFT) then
        case Hits[N].K of
          0:
            begin
              PlayerIndex := Hits[N].I;
              Row := 0;
              FreshName := true;
              RefreshProfile;
              SetTextInput(true);
              AudioPlayback.PlaySound(SoundLib.Change);
            end;
          1:
            begin
              Row := 1;
              Col := Hits[N].I;
              DoAction(Col);
            end;
          2:
            begin
              Row := 2;
              Col := Hits[N].I;
              UseTemplate(Col);
            end;
          3:
            begin
              Row := 0;
              Exit(ParseInput(SDLK_RETURN, 0, true));
            end;
          4:
            begin
              FaceSel := Hits[N].I;
              ModernKey(SDLK_RETURN, 0);
            end;
          5: ModernKey(SDLK_RETURN, 0);
          6: ModernKey(SDLK_ESCAPE, 0);
          7: ModernKey(SDLK_BACKSPACE, 0);
          HIT_EASIER, HIT_HARDER:
            begin
              Row := ROW_LEVEL;
              Focus;
              StepLevel(Hits[N].I, 1 - 2 * Ord(Hits[N].K = HIT_EASIER));
            end;
          HIT_PHONES: HandyAnzeige.Umschalten;
          HIT_EDIT:
            begin
              Row := 2;
              Col := Hits[N].I;
              OpenEdit(Col, Col);
            end;
          HIT_FIELD:
            begin
              EditFocus := Hits[N].I;
              Focus;
              if (EditFocus <> ED_NAME) and (EditFocus <> ED_PLACE) then
                EditKey(SDLK_RETURN, 0);
            end;
          HIT_LESS, HIT_MORE:
            begin
              EditFocus := ED_PLACE;
              Focus;
              if Hits[N].K = HIT_LESS then
                EditKey(SDLK_LEFT, 0)
              else
                EditKey(SDLK_RIGHT, 0);
            end;
        end
      else if not BtnDown then
        case Hits[N].K of
          2, HIT_EDIT: FavHover := Hits[N].I;
          4: FaceSel := Hits[N].I;
        end;
      Exit;
    end;
end;

procedure TScreenName.DrawCards(Age: single);
const
  WIDTHS: array[1..6] of integer = (250, 230, 205, 172, 140, 118);
var
  I, Count, W: integer;
  X, Y, H, D, L, In_, Step, CW, LX, LY, Lit: single;
  C: TRGB;
  Tint: TInk;
  S: UTF8String;
begin
  Count := UIni.IPlayersVals[CountIndex];
  W := WIDTHS[EnsureRange(Count, 1, 6)];
  H := 214;
  Step := W + 14;
  for I := 0 to Count - 1 do
  begin
    if (I = PlayerIndex) then
      Lift[I] := Lift[I] + (1 - Lift[I]) * Min(1, TimeSkip * 9)
    else
      Lift[I] := Lift[I] * (1 - Min(1, TimeSkip * 9));
    L := Lift[I];
    In_ := Overshoot(Age * 2.4 - I * 0.22);
    X := 400 + (I - (Count - 1) / 2) * Step - W / 2;
    Y := 96 - 7 * L + (1 - In_) * 240;
    CardX[I] := X + W / 2;
    C := GetPlayerColor(Num[I]);
    Tint := Ink(C.R, C.G, C.B);

    if L > 0.02 then
      Shine(X, Y, W, H, Tint, 0.42 * L, 34, 22);
    Glass(X, Y, W, H, Blend(INK_GLASS, Tint, 0.16 + 0.22 * L), 0.10 * L, 22);
    // the selected player gets a sparkling golden frame
    Stage.GoldFrame(X, Y, W, H, 22, L);
    // light edge in the player's color
    Glass(X + W * 0.30, Y + H - 13, W * 0.40, 5, Tint, 1, -1);

    D := Min(132, W * 0.62 / Square(1));
    Face(FaceTexture(PlayerAvatars[I]), X + W / 2, Y + 24 + D / 2 + 4 * L, D, Tint, 0.35 + 0.5 * Min(1, L));

    S := PlayerNames[I];
    if (I = PlayerIndex) and (Row = 0) and (Mode = nmCards) and not FreshName and ((SDL_GetTicks div 450) mod 2 = 0) then
      S := S + '|';
    Write(X + W / 2, Y + 168, 34, 1, S, INK_WHITE, 1, true, W - 20);
    Write(X + 12, Y + 8, 17, 0, 'P' + IntToStr(I + 1), Blend(Tint, INK_WHITE, 0.45), 1, true);
    if UsdxPhone.Aktiv(I) then
      Symbol('SymbolHandy', X + W - 18, Y + 19, 24, Blend(Tint, INK_WHITE, 0.45));
    Hit(0, I, X, Y, W, H);

    // difficulty directly below the card, arrows or a click change it
    CW := Min(W, 190);
    LX := X + (W - CW) / 2;
    LY := 318 + (1 - In_) * 240;
    Lit := Ord((I = PlayerIndex) and (Row = ROW_LEVEL) and (Mode = nmCards));
    if Lit > 0 then
      Shine(LX, LY, CW, 34, INK_ACCENT, 0.6, 14);
    Glass(LX, LY, CW, 34, Blend(INK_GLASS, INK_ACCENT, Lit), Lit, -1);
    Symbol('Select_ArrowLeft', LX + 14, LY + 17, 15, Blend(INK_SAND, INK_WHITE, Lit));
    Symbol('Select_ArrowRight', LX + CW - 14, LY + 17, 15, Blend(INK_SAND, INK_WHITE, Lit));
    Write(LX + CW / 2, LY + 8, 18, 1, IDifficultyTranslated[EnsureRange(PlayerLevel[I], 0, High(IDifficultyTranslated))], INK_WHITE, 1, Lit > 0, CW - 50);
    Hit(HIT_EASIER, I, LX, LY, CW * 0.3, 34);
    Hit(HIT_HARDER, I, LX + CW * 0.3, LY, CW * 0.7, 34);
  end;
end;

procedure TScreenName.DrawActions(Age: single);
const
  ICONS: array[0..ACTIONS - 1] of string = ('KTParty', 'SymbolGast', 'SymbolKamera', 'SymbolBild', 'SymbolFarbe');
var
  I: integer;
  X, Y, A, L: single;
  S: UTF8String;
  C: TRGB;
  T: TInk;
begin
  A := Ease(Age * 2 - 0.6);
  Y := 362 + (1 - A) * 40;
  for I := 0 to ACTIONS - 1 do
  begin
    X := 27 + I * 150;
    if (Row = 1) and (Col = I) then
      ActLit[I] := ActLit[I] + (1 - ActLit[I]) * Min(1, TimeSkip * 14)
    else
      ActLit[I] := ActLit[I] * (1 - Min(1, TimeSkip * 9));
    L := ActLit[I];
    case I of
      ACT_COUNT: S := Format(Language.Translate('NAME_ACT_COUNT'), [UIni.IPlayersVals[CountIndex]]);
      ACT_FACE:  S := Language.Translate('NAME_ACT_FACE');
      ACT_PHOTO: S := Language.Translate('NAME_ACT_PHOTO');
      ACT_FILE:  S := Language.Translate('NAME_ACT_FILE');
    else
      S := Language.Translate('NAME_ACT_COLOR');
    end;
    Glass(X, Y - 2 * L, 146, 40, Blend(INK_GLASS, INK_ACCENT, L), L, -1, A);
    T := INK_WHITE;
    if I = ACT_COLOR then
    begin
      C := GetPlayerColor(Num[PlayerIndex]);
      T := Blend(Ink(C.R, C.G, C.B), INK_WHITE, 0.25);
      Glass(X + 13, Y + 11 - 2 * L, Square(18), 18, T, 1, -1, A);
    end
    else
      Symbol(ICONS[I], X + 20, Y + 20 - 2 * L, 25, INK_WHITE, A);
    Write(X + 34, Y + 10 - 2 * L, 18, 0, S, INK_WHITE, A, false, 104);
    Hit(1, I, X, Y, 146, 40);
  end;
end;

{ Player list: the plus for new players always in front, then F1 to F12 and the others.
  Col = BookCount is the plus, from there right leads to the first player. }
procedure TScreenName.DrawFavorites(Age: single);
var
  I, J, Avatar, Owner, Count, N: integer;
  X, Y, A, L, D, Edge: single;
  C: TRGB;
  T: TInk;
  Name: UTF8String;
begin
  Count := BookCount + 1;
  N := Length(FavLit);
  SetLength(FavLit, Count);
  for I := N to Count - 1 do
    FavLit[I] := 0;
  if (Row = 2) and (Mode = nmCards) and (Col < BookCount) then
  begin
    if Col < FavFirst then
      FavFirst := Col
    else if Col >= FavFirst + SLOTS then
      FavFirst := Col - SLOTS + 1;
  end;
  FavFirst := EnsureRange(FavFirst, 0, Max(0, BookCount - SLOTS));
  FavShift := FavShift + (FavFirst - FavShift) * Min(1, TimeSkip * 12);

  A := Ease(Age * 2 - 0.9);
  Glass(20, 416 + (1 - A) * 40, 760, 118, INK_GLASS, 0, 24, 0.9 * A);
  for I := 0 to Count - 1 do
  begin
    if (Row = 2) and (Col = I) then
      FavLit[I] := FavLit[I] + (1 - FavLit[I]) * Min(1, TimeSkip * 14)
    else if FavHover = I then
      FavLit[I] := FavLit[I] + (0.45 - FavLit[I]) * Min(1, TimeSkip * 14)
    else
      FavLit[I] := FavLit[I] * (1 - Min(1, TimeSkip * 9));
    if I = Count - 1 then
    begin
      X := 20 + 0.5 * SLOT_W;
      Edge := 1;
    end
    else
    begin
      X := 20 + (I - FavShift + 1.5) * SLOT_W;
      // fade out at the edge instead of cutting
      Edge := EnsureRange(Min(X - 20 - SLOT_W, 780 - X) / SLOT_W + 0.52, 0, 1);
    end;
    if Edge < 0.05 then
      Continue;
    A := Ease(Age * 2 - 0.9) * Edge;
    Y := 463 + (1 - Ease(Age * 2 - 0.9)) * 40;
    L := FavLit[I];
    D := 48 + 11 * L;
    Name := BookName(I);
    Owner := -1;
    Avatar := BookAvatar(I);
    if Name <> '' then
      for J := 0 to UIni.IPlayersVals[CountIndex] - 1 do
        if PlayerNames[J] = Name then
        begin
          Owner := J;
          Avatar := PlayerAvatars[J];
        end;
    T := Blend(INK_GLASS, INK_SOFT, 0.35);
    if Owner >= 0 then
    begin
      C := GetPlayerColor(Num[Owner]);
      T := Ink(C.R, C.G, C.B);
    end;
    if L > 0.02 then
      T := Blend(T, INK_ACCENT, L);
    if Name = '' then
    begin
      if L > 0.05 then
        Shine(X - Square(D) / 2, Y - D / 2, Square(D), D, INK_ACCENT, 0.5 * A * L, 14);
      Glass(X - Square(D) / 2, Y - D / 2, Square(D), D, Blend(INK_GLASS, INK_ACCENT, L), L, -1, 0.8 * A);
      Write(X, Y - 19, 34, 1, '+', INK_WHITE, A);
    end
    else
    begin
      if (Owner >= 0) or (L > 0.05) then
        Shine(X - Square(D) / 2, Y - D / 2, Square(D), D, T, 0.5 * A, 14);
      Face(FaceTexture(Avatar), X, Y, D, T, L, A);
    end;
    if (Row = 2) and (Col = I) then
      Stage.GoldFrame(X - Square(D + 5) / 2, Y - (D + 5) / 2, Square(D + 5), D + 5, -1, L * A);
    if I = Count - 1 then
      Name := Language.Translate('NAME_EDIT_NEW_SHORT');
    Write(X, 498 + (1 - A) * 40 * Ord(Edge >= 1), 17, 1, Name, Blend(INK_WHITE, INK_SAND, L), A, L > 0.5, SLOT_W - 4);
    if I < TemplateCount then
      Write(X, 516, 13, 1, 'F' + IntToStr(I + 1), INK_SOFT, 0.85 * A);
    if Edge >= 0.9 then
    begin
      Hit(2, I, X - SLOT_W / 2, 420, SLOT_W, 112);
      // pencil for editing
      if (BookName(I) <> '') and (L > 0.3) then
      begin
        Glass(X + 11, Y - 35, Square(24), 24, INK_ACCENT, 0.6, -1, A * L);
        Symbol('IconEdit', X + 11 + Square(12), Y - 23, 15, INK_WHITE, A * L);
        Hit(HIT_EDIT, I, X + 9, Y - 38, 28, 30);
      end;
    end;
  end;
  // hint at more players on the left and right
  if FavFirst > 0 then
    Symbol('Select_ArrowLeft', 20 + SLOT_W + 1, 463, 18, INK_SAND);
  if FavFirst < BookCount - SLOTS then
    Symbol('Select_ArrowRight', 789, 463, 20, INK_SAND);
end;

{ Add or edit a player }
procedure TScreenName.DrawEdit;
var
  I: integer;
  S: UTF8String;
  Color: TInk;

  procedure Pill(Index: integer; X, Y, W, H: single; const Icon: string; const Caption: UTF8String; const Lamp: TInk);
  var
    L: single;
  begin
    if (EditFocus = Index) and (Mode = nmEdit) then
      EditLit[Index] := EditLit[Index] + (1 - EditLit[Index]) * Min(1, TimeSkip * 14)
    else
      EditLit[Index] := EditLit[Index] * (1 - Min(1, TimeSkip * 9));
    L := EditLit[Index];
    if L > 0.05 then
      Shine(X, Y, W, H, Lamp, 0.55 * L, 16);
    Glass(X, Y, W, H, Blend(INK_GLASS, Lamp, L), L, -1);
    if Icon <> '' then
    begin
      Symbol(Icon, X + 26, Y + H / 2, 25, INK_WHITE);
      Write(X + 46, Y + H / 2 - 11, 20, 0, Caption, INK_WHITE, 1, false, W - 58);
    end
    else
      Write(X + W / 2, Y + H / 2 - 12, 22, 1, Caption, INK_WHITE, 1, L > 0.5, W - 24);
    Hit(HIT_FIELD, Index, X, Y, W, H);
  end;

begin
  Renderer.CaptureBackdrop;
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0, 0.01, 0.02, 0.55);
  Glass(130, 60, 540, 470, INK_GLASS, 0, 30);
  SetLength(Hits, 0);
  if EditIndex < 0 then
    S := Language.Translate('NAME_EDIT_NEW')
  else
    S := Language.Translate('NAME_EDIT_TITLE');
  Write(400, 78, 34, 1, S, INK_WHITE, 1, true, 480);

  Shine(255 - Square(170) / 2, 145, Square(170), 170, INK_ACCENT, 0.4, 30);
  Face(FaceTexture(EditAvatar), 255, 230, 168, INK_ACCENT, 0.7);
  S := EditName;
  if S = '' then
    S := Language.Translate('NAME_EDIT_NAME');
  Color := INK_WHITE;
  if EditName = '' then
    Color := INK_SOFT;
  Write(255, 336, 34, 1, S, Color, 1, true, 210);

  S := EditName;
  if (EditFocus = ED_NAME) and (Mode = nmEdit) and ((SDL_GetTicks div 450) mod 2 = 0) then
    S := S + '|';
  if S = '' then
    S := ' ';
  Pill(ED_NAME, 380, 136, 256, 46, 'SymbolGast', S, INK_ACCENT);
  Pill(ED_FACE, 380, 194, 256, 40, 'SymbolGast', Language.Translate('NAME_ACT_FACE'), INK_ACCENT);
  Pill(ED_PHOTO, 380, 242, 256, 40, 'SymbolKamera', Language.Translate('NAME_ACT_PHOTO'), INK_ACCENT);
  Pill(ED_FILE, 380, 290, 256, 40, 'SymbolBild', Language.Translate('NAME_ACT_FILE'), INK_ACCENT);
  if EditPlace < TemplateCount then
    S := Format(Language.Translate('NAME_EDIT_KEY'), [EditPlace + 1])
  else
    S := Format(Language.Translate('NAME_EDIT_PLACE'), [EditPlace + 1]);
  Pill(ED_PLACE, 380, 338, 256, 40, '', S, INK_ACCENT);
  Symbol('Select_ArrowLeft', 402, 358, 20, INK_WHITE);
  Symbol('Select_ArrowRight', 614, 358, 20, INK_WHITE);
  Hit(HIT_LESS, 0, 380, 338, 50, 40);
  Hit(HIT_MORE, 0, 586, 338, 50, 40);

  if EditIndex >= 0 then
    Write(400, 404, 16, 1, Language.Translate('NAME_EDIT_NOTE'), INK_SOFT, 1, false, 500);
  I := 180;
  if EditIndex >= 0 then
  begin
    if EditSure then
      S := Language.Translate('NAME_EDIT_SURE')
    else
      S := Language.Translate('NAME_EDIT_DELETE');
    Pill(ED_DELETE, 165, 444, 190, 48, '', S, Ink(0.85, 0.12, 0.14));
    I := 380;
  end;
  Pill(ED_SAVE, I, 444, 636 - I, 48, '', Language.Translate('NAME_EDIT_SAVE'), INK_ACCENT);
end;

procedure TScreenName.DrawFaces;
var
  I, First, N: integer;
  X, Y, D: single;
  C: TRGB;
begin
  Renderer.CaptureBackdrop;
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0, 0.01, 0.02, 0.5);
  Glass(40, 46, 720, 500, INK_GLASS, 0, 28);
  Write(400, 62, 32, 1, Format(Language.Translate('NAME_CHOOSE_FACE'), [WhoName]), INK_WHITE, 1, true, 660);
  C := WhoColor;
  First := (FaceSel div GRID_W - GRID_H div 2 + 1) * GRID_W;
  First := EnsureRange(First, 0, Max(0, ((High(AvatarsList)) div GRID_W - GRID_H + 1) * GRID_W));
  SetLength(Hits, 0);
  for I := 0 to GRID_W * GRID_H - 1 do
  begin
    N := First + I;
    if N > High(AvatarsList) then
      Break;
    X := 82 + (I mod GRID_W) * 79.5;
    Y := 158 + (I div GRID_W) * 96;
    D := 74;
    if N = FaceSel then
    begin
      Shine(X - Square(92) / 2, Y - 46, Square(92), 92, Ink(C.R, C.G, C.B), 0.7, 22);
      D := 88;
    end;
    if N = FaceSel then
      Face(FaceTexture(N), X, Y, D, Ink(C.R, C.G, C.B), 1)
    else
      Face(FaceTexture(N), X, Y, D, Blend(INK_GLASS, INK_SOFT, 0.3));
    Hit(4, N, X - 38, Y - 46, 76, 92);
  end;
  Write(400, 510, 17, 1, Language.Translate('NAME_FACES_HELP'), INK_SOFT, 1, false, 640);
end;

procedure TScreenName.DrawCamera;
var
  D, T, Flash: single;
  C: TRGB;
  Tint: TInk;
  Left_: integer;
begin
  Renderer.CaptureBackdrop;
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0, 0.01, 0.02, 0.55);
  Glass(175, 40, 450, 512, INK_GLASS, 0, 30);
  SetLength(Hits, 0);
  C := WhoColor;
  Tint := Ink(C.R, C.G, C.B);
  Write(400, 56, 32, 1, Format(Language.Translate('NAME_PHOTO_TITLE'), [WhoName]), INK_WHITE, 1, true, 410);

  if not ShotDone then
    Webcam.GetWebcamFrame;
  D := 330;
  Shine(400 - Square(D) / 2, 275 - D / 2, Square(D), D, Tint, 0.55, 40);
  Glass(400 - Square(D * 1.07) / 2, 275 - D * 1.07 / 2, Square(D * 1.07), D * 1.07, Tint, 0.8, -1);
  if (Webcam.TextureCam <> nil) and (Webcam.PixelsH > 0) then
  begin
    // square crop as in the saved photo
    T := Webcam.PixelsH / Webcam.PixelsW / 2;
    if T < 0.5 then
    begin
      Webcam.TextureCam.TexX1 := 0.5 - T;
      Webcam.TextureCam.TexX2 := 0.5 + T;
    end;
    Picture(Webcam.TextureCam, 400 - Square(D) / 2, 275 - D / 2, Square(D), D, INK_WHITE);
  end
  else
  begin
    Symbol('SymbolKamera', 400, 262, 90, INK_SOFT, 0.7);
    if SDL_GetTicks - CameraTick > 6000 then
      Write(400, 320, 20, 1, Language.Translate('NAME_NO_CAMERA'), INK_SAND, 1, false, 230);
  end;

  if (ShotTick > 0) and not ShotDone then
  begin
    T := (SDL_GetTicks - ShotTick) / 1000;
    Left_ := 3 - Trunc(T);
    if (Left_ > 0) then
      Write(400, 275 - 105, 190, 1, IntToStr(Left_), INK_WHITE, 1 - Frac(T) * 0.7, true)
    else if Length(Webcam.Pixels) > 0 then
    begin
      ShotW := Webcam.PixelsW;
      ShotH := Webcam.PixelsH;
      ShotStride := Webcam.PixelsStride;
      SetLength(ShotData, Length(Webcam.Pixels));
      Move(Webcam.Pixels[0], ShotData[0], Length(ShotData));
      ShotDone := true;
      FlashTick := SDL_GetTicks;
      AudioPlayback.PlaySound(SoundLib.Start);
    end;
  end;
  if ShotDone then
  begin
    Flash := 1 - (SDL_GetTicks - FlashTick) / 450;
    if Flash > 0 then
      Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 1, 1, 1, Flash * 0.9);
    Glass(205, 484, 185, 44, INK_ACCENT, 1, -1);
    Write(297, 495, 21, 1, Language.Translate('NAME_PHOTO_USE'), INK_WHITE, 1, true, 165);
    Hit(5, 0, 205, 484, 185, 44);
    Glass(410, 484, 185, 44, INK_GLASS, 0, -1);
    Write(502, 495, 21, 1, Language.Translate('NAME_PHOTO_AGAIN'), INK_WHITE, 1, false, 165);
    Hit(7, 0, 410, 484, 185, 44);
  end
  else
  begin
    Glass(290, 484, 220, 44, INK_ACCENT, 1, -1);
    Write(400, 495, 21, 1, Language.Translate('NAME_PHOTO_SHOOT'), INK_WHITE, 1, true, 200);
    Hit(5, 0, 290, 484, 220, 44);
  end;
end;

function TScreenName.DrawModern: boolean;
var
  Age: single;
begin
  Result := true;
  DrawBG;
  if Ini.ReloadNames then
    OnShow;
  Age := (SDL_GetTicks - ShowTick) / 1000;
  SetLength(Hits, 0);
  PaintBegin;
  Write(400, 22, 50, 1, Language.Translate('NAME_NEW_TITLE'), INK_WHITE, Ease(Age * 2.5), true);
  if UsdxPhone.Vorhanden() and not HandyAnzeige.CardFree then // otherwise the card with the code is there
  begin
    Glass(640, 26, 134, 36, INK_GLASS, 0, -1, Ease(Age * 2.5));
    Symbol('SymbolHandy', 658, 44, 22, INK_WHITE, Ease(Age * 2.5));
    Write(672, 34, 18, 0, Language.Translate('HANDY_SHORT'), INK_WHITE, Ease(Age * 2.5), false, 96);
    Hit(HIT_PHONES, 0, 640, 26, 134, 36);
  end;
  DrawCards(Age);
  DrawActions(Age);
  DrawFavorites(Age);
  if Row = 3 then
    Shine(310, 546, 180, 42, INK_ACCENT, 0.75, 22);
  Glass(310, 546, 180, 42, INK_ACCENT, 0.35 + 0.65 * Ord(Row = 3), -1, Ease(Age * 2 - 1));
  Write(400, 555, 24, 1, Language.Translate('SING_LEGEND_CONTINUE'), INK_WHITE, Ease(Age * 2 - 1), true);
  Hit(3, 0, 310, 546, 180, 42);
  if Row = 2 then
  begin
    Write(24, 560, 16, 0, Language.Translate('NAME_HINT_EDIT'), INK_SOFT, 0.9, false, 270);
    Write(776, 560, 16, 2, Language.Translate('NAME_HINT_DELETE'), INK_SOFT, 0.9, false, 270);
  end
  else if Row = ROW_LEVEL then
  begin
    Write(24, 560, 16, 0, Language.Translate('NAME_HINT_TYPE'), INK_SOFT, 0.9, false, 270);
    Write(776, 560, 16, 2, Language.Translate('NAME_HINT_LEVEL'), INK_SOFT, 0.9, false, 270);
  end
  else
  begin
    Write(24, 560, 16, 0, Language.Translate('NAME_HINT_TYPE'), INK_SOFT, 0.9, false, 270);
    Write(776, 560, 16, 2, Language.Translate('NAME_HINT_STORE'), INK_SOFT, 0.9, false, 270);
  end;
  if Editing and (Mode <> nmCamera) then
    DrawEdit;
  if Mode = nmFaces then
    DrawFaces
  else if Mode = nmCamera then
    DrawCamera;
  PaintEnd;
end;
