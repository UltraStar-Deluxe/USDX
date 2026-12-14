unit TestSongFilter;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, USong, USongs, UPlaylist;

type
  TTestSongFilter = class(TTestCase)
  private
    FCatalog: TCatSongs;
    FPlaylistManager: TPlaylistManager;
    FPreviousCatSongs: TCatSongs;
    FPreviousPlaylistManager: TPlaylistManager;
    procedure SetSong(Index: integer; const Title: UTF8String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure SearchOnlyReturnsMatchingPlaylistSongs;
    procedure ClearingSearchRestoresPlaylistSongs;
    procedure SearchWithoutPlaylistRemainsGlobal;
  end;

implementation

procedure TTestSongFilter.SetUp;
var
  I: integer;
begin
  inherited SetUp;

  FPreviousCatSongs := CatSongs;
  FPreviousPlaylistManager := PlayListMan;

  FCatalog := TCatSongs.Create;
  SetLength(FCatalog.Song, 3);
  for I := 0 to High(FCatalog.Song) do
    FCatalog.Song[I] := TSong.Create;

  SetSong(0, 'playlist match');
  SetSong(1, 'outside match');
  SetSong(2, 'playlist other');

  // Avoid loading user playlists or requiring the application filesystem.
  FPlaylistManager := TPlaylistManager(TPlaylistManager.NewInstance);
  FPlaylistManager.CurPlayList := 0;
  SetLength(FPlaylistManager.Playlists, 1);
  SetLength(FPlaylistManager.Playlists[0].Items, 2);
  FPlaylistManager.Playlists[0].Items[0].SongID := 0;
  FPlaylistManager.Playlists[0].Items[1].SongID := 2;

  CatSongs := FCatalog;
  PlayListMan := FPlaylistManager;
end;

procedure TTestSongFilter.TearDown;
var
  I: integer;
begin
  CatSongs := FPreviousCatSongs;
  PlayListMan := FPreviousPlaylistManager;

  for I := 0 to High(FCatalog.Song) do
    FCatalog.Song[I].Free;
  FCatalog.Free;
  FPlaylistManager.Free;

  inherited TearDown;
end;

procedure TTestSongFilter.SetSong(Index: integer; const Title: UTF8String);
begin
  FCatalog.Song[Index].TitleASCII := Title;
end;

procedure TTestSongFilter.SearchOnlyReturnsMatchingPlaylistSongs;
begin
  CheckEquals(1, Integer(FCatalog.SetFilter('match', fltAll, 0)));
  CheckTrue(FCatalog.Song[0].Visible);
  CheckFalse(FCatalog.Song[1].Visible);
  CheckFalse(FCatalog.Song[2].Visible);
  CheckEquals(-2, FCatalog.CatNumShow);

  CheckEquals(0, Integer(FCatalog.SetFilter('outside', fltAll, 0)));
  CheckFalse(FCatalog.Song[0].Visible);
  CheckFalse(FCatalog.Song[1].Visible);
  CheckFalse(FCatalog.Song[2].Visible);
end;

procedure TTestSongFilter.ClearingSearchRestoresPlaylistSongs;
begin
  FCatalog.SetFilter('match', fltAll, 0);

  CheckEquals(2, Integer(FCatalog.SetFilter('', fltAll, 0)));
  CheckTrue(FCatalog.Song[0].Visible);
  CheckFalse(FCatalog.Song[1].Visible);
  CheckTrue(FCatalog.Song[2].Visible);
  CheckEquals(-3, FCatalog.CatNumShow);
end;

procedure TTestSongFilter.SearchWithoutPlaylistRemainsGlobal;
begin
  CheckEquals(2, Integer(FCatalog.SetFilter('match', fltAll)));
  CheckTrue(FCatalog.Song[0].Visible);
  CheckTrue(FCatalog.Song[1].Visible);
  CheckFalse(FCatalog.Song[2].Visible);
end;

initialization
  RegisterTest(TTestSongFilter);
end.
