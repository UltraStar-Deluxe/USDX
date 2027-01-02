{ Song folders as covers on a roulette like the songs themselves.
  Cover of a folder, in this order:
    1. covers/<name>.jpg or an entry below [Folder] in covers.ini, as in the category view
    2. cover.jpg, folder.jpg or the same as .png in the folder
    3. a picture put together from the covers of its songs
  The pictures are loaded one by one while the screen is drawn, nearest folder first. }

const
  COVER_X      = 315;  // same place and path as the covers of the song selection
  COVER_Y      = 140;
  COVER_SIZE   = 170;
  PANEL_Y      = 372;
  TEX_SIZE     = 512;
  TEX_KEEP     = 12;   // folders around the selected one that keep their picture
  TEX_GAP      = 4;    // dark line between the song covers

{ Distance to the centered cover. Three and more folders form a ring. }
function TScreenSongFolder.Distance(Index: integer): single;
var
  N: integer;
begin
  Result := Index - Current;
  N := Length(Entries);
  if (N >= 3) then
    Result := Result - N * Floor(Result / N + 0.5);
end;

procedure TScreenSongFolder.SelectModern(Index: integer; Wrap: boolean);
var
  N: integer;
begin
  N := Length(Entries);
  if Wrap then
    Index := (Index + N) mod N
  else
    Index := EnsureRange(Index, 0, N - 1);
  if (Index = Selected) then
    Exit;
  Selected := Index;
  SelectTick := SDL_GetTicks;
  AudioPlayback.PlaySound(SoundLib.Change);
end;

procedure TScreenSongFolder.FreePictures;
var
  I: integer;
begin
  for I := 0 to High(Entries) do
  begin
    FreeAndNil(Entries[I].Tex);
    if (Entries[I].Canvas <> nil) then
      SDL_FreeSurface(Entries[I].Canvas);
    Entries[I].Canvas := nil;
    Entries[I].Step := 0;
  end;
end;

{ Collects the pictures for the cover of a folder }
procedure TScreenSongFolder.FindPictures(var Entry: TSongFolderEntry);
const
  NAMES: array[0..3] of string = ('cover.jpg', 'folder.jpg', 'cover.png', 'folder.png');
var
  I, N, Want, Tries: integer;
  Song: TSong;
  F: IPath;
begin
  SetLength(Entry.Pictures, 0);

  if (Entry.Folder <> '') and (Pos(PathDelim, Entry.Folder) = 0) then
  begin
    F := PATH_NONE;
    if CatCovers.CoverExists(sFolder, Entry.Folder) then
      F := CatCovers.GetCover(sFolder, Entry.Folder)
    else
      for I := 0 to SongPaths.Count - 1 do
        for N := 0 to High(NAMES) do
          if F.IsUnset and (SongPaths[I] as IPath).Append(Entry.Folder).Append(NAMES[N]).IsFile then
            F := (SongPaths[I] as IPath).Append(Entry.Folder).Append(NAMES[N]);
    if F.IsSet and F.IsFile then
    begin
      SetLength(Entry.Pictures, 1);
      Entry.Pictures[0] := F;
      Exit;
    end;
  end;

  // songs spread evenly over the folder, all songs get a larger grid
  N := Length(Entry.SongIDs);
  Want := 4;
  if (Entry.Folder = '') then
    Want := 9;
  Tries := Min(N, Want * 4); // some songs have no cover
  for I := 0 to Tries - 1 do
  begin
    Song := TSong(Songs.SongList[Entry.SongIDs[((I mod Want) * (N div Want) + (I div Want) * Max(1, N div (Want * 4))) mod N]]);
    if (N <= Want * 4) then
      Song := TSong(Songs.SongList[Entry.SongIDs[I]]);
    if (Song.Cover = nil) or Song.Cover.IsUnset then
      Continue;
    F := Song.Path.Append(Song.Cover);
    if not F.IsFile then
      Continue;
    SetLength(Entry.Pictures, Length(Entry.Pictures) + 1);
    Entry.Pictures[High(Entry.Pictures)] := F;
    if (Length(Entry.Pictures) = Want) then
      Break;
  end;

  // only full grids: 1, 4 or 9 pictures
  N := Length(Entry.Pictures);
  if (N > 4) and (N < 9) then
    SetLength(Entry.Pictures, 4)
  else if (N > 1) and (N < 4) then
    SetLength(Entry.Pictures, 1)
  else if (N = 0) then
  begin
    SetLength(Entry.Pictures, 1);
    Entry.Pictures[0] := Skin.GetTextureFileName('SongCover');
  end;
end;

{ Next step for the picture of a folder, at most one image file per call }
procedure TScreenSongFolder.LoadPicture(var Entry: TSongFolderEntry);
var
  Image: PSDL_Surface;
  Src, Dst: TSDL_Rect;
  Grid, Size: integer;
begin
  if (Entry.Canvas = nil) then
  begin
    FindPictures(Entry);
    Entry.Canvas := SDL_CreateRGBSurface(0, TEX_SIZE, TEX_SIZE, 32, $000000FF, $0000FF00, $00FF0000, $FF000000);
    if (Entry.Canvas = nil) then
      Exit;
    SDL_FillRect(Entry.Canvas, nil, $FF120E0A);
    Entry.Step := 0;
  end;

  Grid := Round(Sqrt(Length(Entry.Pictures)));
  Size := (TEX_SIZE - (Grid - 1) * TEX_GAP) div Grid;
  Image := LoadImage(Entry.Pictures[Entry.Step]);
  if (Image <> nil) then
  begin
    // the middle square, scaled smoothly first
    if (Min(Image^.w, Image^.h) > Size) then
      ScaleImage(Image, Max(Size, Round(Image^.w * Size / Min(Image^.w, Image^.h))),
                        Max(Size, Round(Image^.h * Size / Min(Image^.w, Image^.h))));
    Src.w := Min(Image^.w, Image^.h);
    Src.h := Src.w;
    Src.x := (Image^.w - Src.w) div 2;
    Src.y := (Image^.h - Src.h) div 2;
    Dst.x := (Entry.Step mod Grid) * (Size + TEX_GAP);
    Dst.y := (Entry.Step div Grid) * (Size + TEX_GAP);
    Dst.w := Size;
    Dst.h := Size;
    SDL_UpperBlitScaled(Image, @Src, Entry.Canvas, @Dst);
    SDL_FreeSurface(Image);
  end;
  Inc(Entry.Step);

  if (Entry.Step >= Length(Entry.Pictures)) then
  begin
    SDL_LockSurface(Entry.Canvas);
    Entry.Tex := Renderer.CreateTexture(Entry.Canvas^.pixels, PATH_NONE, TEX_SIZE, TEX_SIZE, TEXTURE_TYPE_TRANSPARENT, true);
    SDL_UnlockSurface(Entry.Canvas);
    SDL_FreeSurface(Entry.Canvas);
    Entry.Canvas := nil;
    Entry.ReadyTick := SDL_GetTicks;
  end;
end;

procedure TScreenSongFolder.LoadPictures;
var
  I, Best: integer;
  D, BestD: single;
begin
  Best := -1;
  BestD := 5; // what is visible and the next ones
  for I := 0 to High(Entries) do
  begin
    D := Abs(Distance(I));
    if (D > TEX_KEEP) then
      FreeAndNil(Entries[I].Tex)
    else if (Entries[I].Tex = nil) and (D < BestD) then
    begin
      Best := I;
      BestD := D;
    end;
  end;
  if (Best >= 0) then
    LoadPicture(Entries[Best]);
end;

{ The artists with the most songs in a folder }
function TScreenSongFolder.ArtistsOf(const Entry: TSongFolderEntry): UTF8String;
var
  Names: TStringList;
  I, J, Best, N: integer;
begin
  Result := '';
  Names := TStringList.Create;
  try
    Names.Sorted := true;
    Names.Duplicates := dupIgnore;
    for I := 0 to High(Entry.SongIDs) do
    begin
      J := Names.Add(TSong(Songs.SongList[Entry.SongIDs[I]]).Artist);
      Names.Objects[J] := TObject(PtrInt(Names.Objects[J]) + 1);
    end;
    for N := 1 to 5 do
    begin
      Best := -1;
      for I := 0 to Names.Count - 1 do
        if (PtrInt(Names.Objects[I]) > 0) and ((Best < 0) or (PtrInt(Names.Objects[I]) > PtrInt(Names.Objects[Best]))) then
          Best := I;
      if (Best < 0) then
        Break;
      if (WriteWidth(20, Result + Names[Best], false) > 660) then
        Break;
      if (Result <> '') then
        Result := Result + ', ';
      Result := Result + Names[Best];
      Names.Objects[Best] := nil;
    end;
  finally
    Names.Free;
  end;
end;

{ Position of a cover with the given distance, false = not visible }
function TScreenSongFolder.CoverAt(Pos: single; out X, Y, W, H: single): boolean;
var
  Angle, PathAngle, Aspect, Scale, Way: single;
begin
  Result := Abs(Pos) < 2.5;
  if not Result then
    Exit;
  Aspect := 1 / Square(1);
  Angle := Pi * Pos / 5;
  PathAngle := Angle;
  if (Abs(Pos) > 1) and (Abs(Pos) < 2) then
  begin
    // smaller first, then outwards: no cover touches the QR code, see TScreenSong.SetRouletteScroll
    Way := Abs(Pos) - 1;
    PathAngle := Pi * Sign(Pos) * (1 + Way * Way * Way) / 5;
    Way := 1 - Way;
    Angle := Pi * Sign(Pos) * (2 - Way * Way * Way) / 5;
  end;
  Scale := Cos(Angle * 0.8) * (1 - 0.09 * Min(1, Abs(Pos)));
  W := COVER_SIZE * Scale;
  H := W * Aspect;
  X := COVER_X + COVER_SIZE * Sin(PathAngle * 1.3) * 1.44 - (W - COVER_SIZE) / 2;
  Y := COVER_Y + COVER_SIZE * (1 - Cos(Angle)) * 0.5 - (H - H / Aspect);
end;

{ Folder below the mouse, -1 = none. The front covers hide the ones behind them. }
function TScreenSongFolder.FolderAt(MX, MY: integer): integer;
var
  I: integer;
  X, Y, W, H, D, Best: single;
begin
  Result := -1;
  Best := 9;
  for I := 0 to High(Entries) do
  begin
    D := Abs(Distance(I));
    if (D < Best) and CoverAt(Distance(I), X, Y, W, H) and (MX >= X) and (MX <= X + W) and (MY >= Y) and (MY <= Y + H) then
    begin
      Result := I;
      Best := D;
    end;
  end;
end;

procedure TScreenSongFolder.DrawModern;
var
  I, Layer, Order: integer;
  D, Dx, X, Y, W, H, A, N: single;
  Caption: UTF8String;
begin
  LoadPictures;

  // glide to the selected folder on the shorter way
  Dx := Distance(Selected);
  if (Abs(Dx) < 0.002) then
    Current := Selected
  else
    Current := Current + Dx * Min(1, TimeSkip * 7);

  PaintBegin;
  // from the back to the front
  for Layer := 2 downto 0 do
    for I := 0 to High(Entries) do
    begin
      D := Distance(I);
      Order := Min(2, Round(Abs(D)));
      if (Order <> Layer) or not CoverAt(D, X, Y, W, H) then
        Continue;
      // covers at the edge come and go softly
      A := EnsureRange((EnsureRange(Length(Entries) / 2, 1.5, 2.5) - Abs(D)) * 3, 0, 1);
      N := 1 - 0.42 * Min(1, Abs(D));
      if (Layer = 0) then
        Shine(X, Y, W, H, INK_WHITE, 0.55 * (1 - Min(1, Abs(D) * 2)), 16, 14);
      if (Entries[I].Tex = nil) then
      begin
        Glass(X, Y, W, H, INK_GLASS, 0, 14, A);
        Continue;
      end;
      A := A * Ease((SDL_GetTicks - Entries[I].ReadyTick) / 250);
      Picture(Entries[I].Tex, X, Y, W, H, Ink(N, N, N), 14, A, -EnsureRange((X + W / 2 - 400) / 230, -1, 1) * 0.62);
      // name below the covers at the sides, the one in the middle has the panel
      A := A * EnsureRange(1 - Abs(Abs(D) - 1) * 2.2, 0, 1);
      if (A > 0) then
        Write(X + W / 2, Y + H + 26, 20, 1, Entries[I].Caption, INK_SOFT, A, true, 190);
    end;

  // panel with the name, the number of songs and the most frequent artists
  if (SelectedArtists <> Selected) then
  begin
    SelectedArtists := Selected;
    Artists := ArtistsOf(Entries[Selected]);
  end;
  A := Ease((SDL_GetTicks - SelectTick) / 260);
  Glass(26, PANEL_Y, 750, 160, INK_GLASS, 0, 18);
  Write(400, PANEL_Y + 20, 42, 1, Entries[Selected].Caption, INK_WHITE, A, true, 560);
  if (Entries[Selected].Count = 1) then
    Caption := Format(Language.Translate('STAT_COUNT_SONG'), [1])
  else
    Caption := Format(Language.Translate('STAT_COUNT_SONGS'), [Entries[Selected].Count]);
  Write(400, PANEL_Y + 70, 26, 1, Caption, INK_SAND, A, false);
  Write(400, PANEL_Y + 112, 20, 1, Artists, INK_SOFT, A, false, 720);
  Write(762, PANEL_Y + 16, 20, 2, Format('%d/%d', [Selected + 1, Length(Entries)]), INK_WHITE, 1, false);
  PaintEnd;

  if (Entries[Selected].Tex <> nil) then
    Stage.TakeColors(Entries[Selected].Tex);
end;
