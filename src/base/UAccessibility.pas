{* UltraStar Deluxe - Karaoke Game
 *
 * Accessibility support: speech output via NVDA (nvdaControllerClient.dll)
 * with SAPI as fallback when no screen reader is running.
 *
 * The game draws everything itself with OpenGL, so screen readers cannot
 * see anything. This unit watches which screen and which menu element is
 * active (once per frame, see TDisplay.Draw) and announces changes.
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public License
 * as published by the Free Software Foundation; either version 2
 * of the License, or (at your option) any later version.
 *}

unit UAccessibility;

interface

{$IFDEF FPC}
  {$MODE Delphi}
  {$CODEPAGE UTF8} // the German string literals below are UTF-8
{$ENDIF}

{$I switches.inc}

uses
  SysUtils,
  UMenu;

{ Speaks Text. If Interrupt is true, speech in progress is cancelled first. }
procedure AccSpeak(const Text: UTF8String; Interrupt: boolean = true);

{ Called once per frame with the screen that currently has the input focus
  (a popup if one is visible). Announces screen and focus changes. }
procedure AccUpdate(Screen: TMenu);

{ Forces the next AccUpdate to announce screen and focus again. }
procedure AccRepeat;

{ Keys on the sing screen. Returns true if the key was handled.
  F5: remaining time and score, F6: line announcement after/early/off,
  F7: guide tone on/off, F8: repeat the current/next line,
  F9: line ratings on/off. }
function AccSingKey(Key: integer): boolean;

{ Called by the sing screen when a player gets the rating for a sung line
  (0..8, the same as the popup: 0 "Grausam!" .. 8 "Perfekt!"). }
procedure AccLineRating(PlayerIndex, Rating: integer);

{ Called by the sing screen after K (with/without the original vocals) was
  handled; announces the result. }
procedure AccKaraokeToggled;

{ Keys in the jukebox. F5: playing song, remaining time, position in the list. }
function AccJukeboxKey(Key: integer): boolean;

implementation

uses
  Math,
  UNote,
  {$IFDEF MSWINDOWS}
  Windows,
  ComObj,
  Variants,
  {$ENDIF}
  UMenuButton,
  UMenuSelectSlide,
  UMenuText,
  USong,
  USongs,
  UThemes,
  UParty,
  UPartyTournament,
  ULanguage,
  UMusic,
  UIni,
  UPath,
  UPlatform,
  IniFiles,
  UGraphic,
  UScreenSingController,
  UScreenJukebox,
  sdl2,
  ULog;

type
  // gives access to the protected interaction data of TMenu
  TMenuAccess = class(TMenu);

{$IFDEF MSWINDOWS}
type
  TNvdaTestIfRunning = function: longword; stdcall;
  TNvdaSpeakText     = function(Text: PWideChar): longword; stdcall;
  TNvdaCancelSpeech  = function: longword; stdcall;
  TNvdaBraille       = function(Text: PWideChar): longword; stdcall;

var
  NvdaLib:          HMODULE = 0;
  NvdaLoadTried:    boolean = false;
  NvdaTestIfRunning: TNvdaTestIfRunning = nil;
  NvdaSpeakText:    TNvdaSpeakText = nil;
  NvdaCancelSpeech: TNvdaCancelSpeech = nil;
  NvdaBraille:      TNvdaBraille = nil;

  Sapi:             OleVariant;
  SapiTried:        boolean = false;
{$ENDIF}

var
  LastScreen:   TMenu = nil;
  LastScreenKey: UTF8String = '';
  LastFocus:    UTF8String = '';
  ForceRepeat:  boolean = false;

{$IFDEF MSWINDOWS}
procedure LoadNvda;
var
  DllPath: IPath;
begin
  if NvdaLoadTried then
    Exit;
  NvdaLoadTried := true;
  // load it from the game folder only, never via the DLL search path, so a
  // different DLL with the same name elsewhere on the system is not picked up
  DllPath := Platform.GetExecutionDir.Append('nvdaControllerClient.dll');
  NvdaLib := LoadLibraryW(PWideChar(DllPath.ToWide));
  if NvdaLib = 0 then
  begin
    Log.LogWarn(DllPath.ToUTF8 + ' not found, using SAPI only', 'UAccessibility');
    Exit;
  end;
  NvdaTestIfRunning := TNvdaTestIfRunning(GetProcAddress(NvdaLib, 'nvdaController_testIfRunning'));
  NvdaSpeakText     := TNvdaSpeakText(GetProcAddress(NvdaLib, 'nvdaController_speakText'));
  NvdaCancelSpeech  := TNvdaCancelSpeech(GetProcAddress(NvdaLib, 'nvdaController_cancelSpeech'));
  NvdaBraille       := TNvdaBraille(GetProcAddress(NvdaLib, 'nvdaController_brailleMessage'));
  Log.LogStatus('NVDA controller client loaded', 'UAccessibility');
end;

function SpeakNvda(const W: WideString; Interrupt: boolean): boolean;
begin
  Result := false;
  LoadNvda;
  if not (Assigned(NvdaTestIfRunning) and Assigned(NvdaSpeakText)) then
    Exit;
  if NvdaTestIfRunning() <> 0 then
    Exit;
  if Interrupt and Assigned(NvdaCancelSpeech) then
    NvdaCancelSpeech();
  Result := NvdaSpeakText(PWideChar(W)) = 0;
  if Result and Assigned(NvdaBraille) then
    NvdaBraille(PWideChar(W));
end;

procedure SpeakSapi(const W: WideString; Interrupt: boolean);
const
  SVSFlagsAsync        = 1;
  SVSFPurgeBeforeSpeak = 2;
var
  Flags: integer;
begin
  if not SapiTried then
  begin
    SapiTried := true;
    try
      Sapi := CreateOleObject('SAPI.SpVoice');
    except
      on E: Exception do
      begin
        Sapi := Unassigned;
        Log.LogWarn('SAPI not available: ' + E.Message, 'UAccessibility');
      end;
    end;
  end;
  if VarIsEmpty(Sapi) then
    Exit;
  Flags := SVSFlagsAsync;
  if Interrupt then
    Flags := Flags or SVSFPurgeBeforeSpeak;
  try
    Sapi.Speak(W, Flags);
  except
    // never let speech output break the game
  end;
end;
{$ENDIF}

procedure AccSpeak(const Text: UTF8String; Interrupt: boolean);
{$IFDEF MSWINDOWS}
var
  W: WideString;
{$ENDIF}
begin
  if Trim(Text) = '' then
    Exit;
  Log.LogInfo('Speak: ' + Text, 'UAccessibility');
  {$IFDEF MSWINDOWS}
  W := UTF8Decode(Text);
  if not SpeakNvda(W, Interrupt) then
    SpeakSapi(W, Interrupt);
  {$ENDIF}
end;

procedure AccRepeat;
begin
  ForceRepeat := true;
end;

// ---------------------------------------------------------------------------
// Describing screens and elements
// ---------------------------------------------------------------------------

// Announcements follow the game language: German if the game is set to
// German, English for every other language.
function IsGerman: boolean;
begin
  Result := Assigned(Ini) and (Ini.Language >= 0) and (Ini.Language <= High(ILanguage)) and
            SameText(ILanguage[Ini.Language], 'German');
end;

function L(const De, En: UTF8String): UTF8String;
begin
  if IsGerman then
    Result := De
  else
    Result := En;
end;

// "3 von 16" / "3 of 16"
function OfText(N, Total: integer): UTF8String;
begin
  Result := IntToStr(N) + L(' von ', ' of ') + IntToStr(Total);
end;

// "Titel von Interpret" / "Title by Artist"
function ByText(const Title, Artist: UTF8String): UTF8String;
begin
  Result := Title + L(' von ', ' by ') + Artist;
end;

procedure Append(var S: UTF8String; const Part: UTF8String; const Sep: UTF8String = ', ');
var
  P: UTF8String;
begin
  P := Trim(Part);
  if P = '' then
    Exit;
  if S = '' then
    S := P
  else if (Trim(Sep) <> '') and (S[Length(S)] in ['.', '?', '!', ':', ',']) then
    S := S + ' ' + P // don't double punctuation like "beenden?."
  else
    S := S + Sep + P;
end;

function ScreenName(Screen: TMenu): UTF8String;
var
  C: string;
begin
  C := Screen.ClassName;
  if      C = 'TScreenMain'                  then Result := L('Hauptmenü', 'Main menu')
  else if C = 'TScreenName'                  then Result := L('Spielernamen', 'Player names')
  else if C = 'TScreenLevel'                 then Result := L('Schwierigkeit', 'Difficulty')
  else if C = 'TScreenSong'                  then Result := L('Liedauswahl', 'Song selection')
  else if C = 'TScreenSongMenu'              then Result := L('Liedmenü', 'Song menu')
  else if C = 'TScreenSongJumpto'            then Result := L('Lied suchen', 'Search song')
  else if C = 'TScreenSingController'        then Result := L('Singen', 'Singing')
  else if C = 'TScreenScore'                 then Result := L('Punkte', 'Score')
  else if C = 'TScreenTop5'                  then Result := L('Bestenliste', 'High scores')
  else if C = 'TScreenOptions'               then Result := L('Optionen', 'Options')
  else if C = 'TScreenOptionsGame'           then Result := L('Optionen Spiel', 'Game options')
  else if C = 'TScreenOptionsGraphics'       then Result := L('Optionen Grafik', 'Graphics options')
  else if C = 'TScreenOptionsSound'          then Result := L('Optionen Ton', 'Sound options')
  else if C = 'TScreenOptionsInput'          then Result := L('Optionen Eingabe', 'Input options')
  else if C = 'TScreenOptionsLyrics'         then Result := L('Optionen Liedtext', 'Lyrics options')
  else if C = 'TScreenOptionsThemes'         then Result := L('Optionen Design', 'Theme options')
  else if C = 'TScreenOptionsRecord'         then Result := L('Optionen Aufnahme', 'Recording options')
  else if C = 'TScreenOptionsAdvanced'       then Result := L('Optionen Erweitert', 'Advanced options')
  else if C = 'TScreenOptionsNetwork'        then Result := L('Optionen Netzwerk', 'Network options')
  else if C = 'TScreenOptionsWebcam'         then Result := L('Optionen Webcam', 'Webcam options')
  else if C = 'TScreenOptionsJukebox'        then Result := L('Optionen Jukebox', 'Jukebox options')
  else if C = 'TScreenJukebox'               then Result := 'Jukebox'
  else if C = 'TScreenJukeboxOptions'        then Result := L('Jukebox-Optionen', 'Jukebox options')
  else if C = 'TScreenJukeboxPlaylist'       then Result := L('Jukebox-Wiedergabeliste', 'Jukebox playlist')
  else if C = 'TScreenStatMain'              then Result := L('Statistik', 'Statistics')
  else if C = 'TScreenStatDetail'            then Result := L('Statistik Details', 'Statistics details')
  else if C = 'TScreenHighScores'            then Result := L('Bestenliste', 'High scores')
  else if C = 'TScreenAbout'                 then Result := L('Über', 'About')
  else if C = 'TScreenCredits'               then Result := L('Mitwirkende', 'Credits')
  else if C = 'TScreenEdit'                  then Result := 'Editor'
  else if C = 'TScreenEditSub'               then Result := 'Editor'
  else if C = 'TScreenEditConvert'           then Result := L('Konvertieren', 'Convert')
  else if C = 'TScreenOpen'                  then Result := L('Datei öffnen', 'Open file')
  else if C = 'TScreenLoading'               then Result := L('Lädt', 'Loading')
  else if C = 'TScreenPartyOptions'          then Result := L('Party-Optionen', 'Party options')
  else if C = 'TScreenPartyPlayer'           then Result := L('Party-Spieler', 'Party players')
  else if C = 'TScreenPartyRounds'           then Result := L('Party-Runden', 'Party rounds')
  else if C = 'TScreenPartyNewRound'         then Result := L('Neue Party-Runde', 'New party round')
  else if C = 'TScreenPartyScore'            then Result := L('Party-Punkte', 'Party score')
  else if C = 'TScreenPartyWin'              then Result := L('Party-Sieger', 'Party winner')
  else if C = 'TScreenPartyTournamentOptions' then Result := L('Turnier-Optionen', 'Tournament options')
  else if C = 'TScreenPartyTournamentPlayer' then Result := L('Turnier-Spieler', 'Tournament players')
  else if C = 'TScreenPartyTournamentRounds' then Result := L('Turnier-Runden', 'Tournament rounds')
  else if C = 'TScreenPartyTournamentWin'    then Result := L('Turnier-Zwischenstand', 'Tournament standings')
  else if C = 'TScreenPopupCheck'            then Result := L('Frage', 'Question')
  else if C = 'TScreenPopupError'            then Result := L('Fehler', 'Error')
  else if C = 'TScreenPopupInfo'             then Result := L('Hinweis', 'Information')
  else if C = 'TScreenPopupHelp'             then Result := L('Hilfe', 'Help')
  else if C = 'TScreenPopupInsertUser'       then Result := L('Benutzer eingeben', 'Enter user')
  else if C = 'TScreenPopupSendScore'        then Result := L('Punkte senden', 'Send score')
  else if C = 'TScreenPopupScoreDownload'    then Result := L('Punkte herunterladen', 'Download scores')
  else
  begin
    Result := C;
    if Copy(Result, 1, 7) = 'TScreen' then
      Delete(Result, 1, 7);
  end;
end;

function IsPopup(Screen: TMenu): boolean;
begin
  Result := Copy(Screen.ClassName, 1, 12) = 'TScreenPopup';
end;

function ButtonText(B: TButton): UTF8String;
var
  I: integer;
begin
  Result := '';
  for I := 0 to High(B.Text) do
    if Assigned(B.Text[I]) then
      Append(Result, B.Text[I].Text, ' ');
end;

function SelectSlideText(S: TSelectSlide): UTF8String;
var
  Value: UTF8String;
begin
  Result := '';
  if Assigned(S.Text) then
    Result := Trim(S.Text.Text);
  Value := '';
  if (S.SelectOptInt >= 0) and (S.SelectOptInt <= High(S.TextOptT)) then
    Value := S.TextOptT[S.SelectOptInt];
  if Result = '' then
    Result := Value
  else if Trim(Value) <> '' then
    Result := Result + ': ' + Trim(Value);
end;

function DescribeSong(Screen: TMenu): UTF8String;
var
  Idx: integer;
  Song: TSong;
begin
  Result := '';
  if not Assigned(CatSongs) then
    Exit;
  Idx := Screen.Interaction;
  if (Idx < 0) or (Idx > High(CatSongs.Song)) then
    Exit;
  Song := CatSongs.Song[Idx];
  if not Assigned(Song) then
    Exit;
  if Song.Main then
  begin
    Result := L('Ordner ', 'Folder ') + Song.Artist;
    if Song.CatNumber > 0 then
      Result := Result + ', ' + IntToStr(Song.CatNumber) + L(' Lieder', ' songs');
  end
  else
  begin
    Result := ByText(Song.Title, Song.Artist);
    if Song.isDuet then
      Append(Result, L('Duett', 'duet'));
  end;
  Append(Result, OfText(CatSongs.VisibleIndex(Idx) + 1, CatSongs.VisibleSongs));
end;

// The player name screen (TScreenName) uses six interactions in fixed order:
// 0 player count, 1 current player, 2 avatar, 3 name, 4 color, 5 difficulty.
// Several of them have no visible label.
function DescribeNameScreen(M: TMenuAccess; Sel: integer; const Default: UTF8String): UTF8String;

  function InteractionText(Index: integer): UTF8String;
  var
    Num: integer;
  begin
    Result := '';
    if Index > High(M.Interactions) then
      Exit;
    Num := M.Interactions[Index].Num;
    case M.Interactions[Index].Typ of
      iButton:  if Num <= High(M.Button) then Result := ButtonText(M.Button[Num]);
      iSelectS: if Num <= High(M.SelectsS) then Result := SelectSlideText(M.SelectsS[Num]);
    end;
  end;

begin
  Result := Default;
  if Length(M.Interactions) < 6 then
    Exit;
  case Sel of
    1: Result := L('Spieler wählen: ', 'Choose player: ') + InteractionText(3) +
                 L('. Pfeil links und rechts wechselt den Spieler',
                   '. Left and right arrow change the player');
    2: Result := L('Avatar. Pfeil links und rechts wechselt das Bild',
                   'Avatar. Left and right arrow change the picture');
    3: Result := 'Name: ' + Default + L('. Zum Ändern tippen', '. Type to change');
    4: Result := L('Farbe: ', 'Colour: ') + Default;
    5: Result := L('Schwierigkeit: ', 'Difficulty: ') + Default;
  end;
end;

// TScreenPartyPlayer: SelectsS[0] = number of teams, SelectsS[T+1] = player
// count of team T; Button[T*5] = team name, Button[T*5+1..4] = player names.
function DescribePartyPlayer(M: TMenuAccess; Sel: integer; const Default: UTF8String): UTF8String;
var
  Typ, Num, Team: integer;

  function TeamLabel(T: integer): UTF8String;
  begin
    Result := 'Team ' + IntToStr(T + 1);
    if (T * 5 <= High(M.Button)) and (Trim(ButtonText(M.Button[T * 5])) <> '') then
      Result := ButtonText(M.Button[T * 5]);
  end;

begin
  Result := Default;
  Typ := M.Interactions[Sel].Typ;
  Num := M.Interactions[Sel].Num;
  if (Typ = iSelectS) and (Num >= 1) then
    Result := TeamLabel(Num - 1) + ', ' + Default
  else if Typ = iButton then
  begin
    Team := Num div 5;
    if Num mod 5 = 0 then
      Result := L('Teamname: ', 'Team name: ') + Default + L('. Zum Ändern tippen', '. Type to change')
    else
      Result := TeamLabel(Team) + L(', Spieler ', ', player ') + IntToStr(Num mod 5) + ': ' + Default +
                L('. Zum Ändern tippen', '. Type to change');
  end;
end;

// ---- jukebox ---------------------------------------------------------------

type
  TJukeboxAccess = class(TScreenJukebox); // access to the protected Paused

function JukeboxSongText(J: TScreenJukebox; Index: integer): UTF8String;
var
  S: TSong;
begin
  Result := '';
  if (Index < 0) or (Index > High(J.JukeboxVisibleSongs)) then
    Exit;
  if (J.JukeboxVisibleSongs[Index] < 0) or (J.JukeboxVisibleSongs[Index] > High(CatSongs.Song)) then
    Exit;
  S := CatSongs.Song[J.JukeboxVisibleSongs[Index]];
  Result := ByText(S.Title, S.Artist);
end;

// focus: the entry selected in the song list (only while the list is shown)
function DescribeJukeboxFocus(J: TScreenJukebox): UTF8String;
begin
  Result := '';
  if not J.SongListVisible then
    Exit;
  Result := JukeboxSongText(J, J.ActualInteraction);
  if Result <> '' then
    Result := Result + ', ' + OfText(J.ActualInteraction + 1, Length(J.JukeboxVisibleSongs));
end;

function PausedText: UTF8String;
begin
  Result := L('Pause', 'Paused');
end;

// state: the song that is playing, or that playback is paused
function JukeboxState(J: TScreenJukebox): UTF8String;
begin
  if TJukeboxAccess(J).Paused then
    Result := PausedText
  // the loaded song, not the list position: the list changes while searching
  else if Assigned(CurrentSong) then
    Result := L('Läuft: ', 'Playing: ') + ByText(CurrentSong.Title, CurrentSong.Artist)
  else
    Result := '';
end;

type
  TJukeboxSnapshot = record
    Valid, Searching, RepeatOn, RandomOn, OrderOn, Lyrics: boolean;
    SearchText: UTF8String;
    Order, Shuffles: integer;
  end;

var
  LastJukebox: TJukeboxSnapshot;

function OnOff(B: boolean): UTF8String;
begin
  if B then
    Result := L('an', 'on')
  else
    Result := L('aus', 'off');
end;

function OrderName(Order: integer): UTF8String;
begin
  case Order of
    1: Result := L('Künstler', 'artist');
    2: Result := L('Titel', 'title');
    3: Result := 'Edition';
    4: Result := 'Genre';
    5: Result := L('Sprache', 'language');
  else
    Result := IntToStr(Order);
  end;
end;

// Changes of search and list settings since the last frame, as one message.
// Reset = true (screen just shown): remember the state, announce nothing.
function JukeboxNotice(J: TScreenJukebox; Reset: boolean): UTF8String;
var
  N: TJukeboxSnapshot;
  Hits: integer;
begin
  Result := '';
  J.AccGetState(N.Searching, N.SearchText, N.RepeatOn, N.RandomOn, N.OrderOn, N.Order);
  N.Lyrics := J.ShowLyrics;
  N.Shuffles := J.AccShuffleCount;
  N.Valid := true;

  if LastJukebox.Valid and not Reset then
  begin
    if N.Searching <> LastJukebox.Searching then
    begin
      if N.Searching then
        Result := L('Suche, Suchbegriff tippen', 'Search, type the search term')
      else
        Result := L('Suche beendet', 'Search ended');
    end;
    if N.Searching and ((N.SearchText <> LastJukebox.SearchText) or not LastJukebox.Searching) and
       ((N.SearchText <> '') or LastJukebox.Searching) then
    begin
      Hits := Length(J.JukeboxVisibleSongs);
      if N.SearchText = '' then
        Append(Result, L('Suchfeld leer', 'Search field empty'), '. ')
      else
        Append(Result, N.SearchText, '. ');
      if Hits = 0 then
        Append(Result, L('keine Treffer', 'no matches'), ', ')
      else if Hits = 1 then
        Append(Result, L('1 Treffer', '1 match'), ', ')
      else
        Append(Result, IntToStr(Hits) + L(' Treffer', ' matches'), ', ');
    end;
    if N.Lyrics <> LastJukebox.Lyrics then
      Append(Result, L('Liedtext ', 'Lyrics ') + OnOff(N.Lyrics), '. ');
    if N.RepeatOn <> LastJukebox.RepeatOn then
      Append(Result, L('Wiederholung ', 'Repeat ') + OnOff(N.RepeatOn), '. ');
    if N.Shuffles <> LastJukebox.Shuffles then
      Append(Result, L('Zufällige Reihenfolge', 'Shuffled'), '. ');
    if N.OrderOn and ((N.Order <> LastJukebox.Order) or not LastJukebox.OrderOn) then
      Append(Result, L('Sortiert nach ', 'Sorted by ') + OrderName(N.Order), '. ');
  end;
  LastJukebox := N;
end;

function DescribeFocus(Screen: TMenu): UTF8String;
var
  M: TMenuAccess;
  Sel, Num: integer;
begin
  Result := '';
  if Screen.ClassName = 'TScreenSong' then
  begin
    Result := DescribeSong(Screen);
    Exit;
  end;
  if Screen is TScreenJukebox then
  begin
    Result := DescribeJukeboxFocus(TScreenJukebox(Screen));
    Exit;
  end;

  M := TMenuAccess(Screen);
  Sel := M.SelInteraction;
  if (Sel < 0) or (Sel > High(M.Interactions)) then
    Exit;
  Num := M.Interactions[Sel].Num;
  case M.Interactions[Sel].Typ of
    iButton, iBCollectionChild:
      if (Num >= 0) and (Num <= High(M.Button)) then
      begin
        Result := ButtonText(M.Button[Num]);
        // the main menu shows a longer description of the focused button
        if (Screen.ClassName = 'TScreenMain') and
           (Sel >= Low(Theme.Main.DescriptionLong)) and (Sel <= High(Theme.Main.DescriptionLong)) and
           (AnsiCompareText(Trim(Theme.Main.DescriptionLong[Sel]), Trim(Result)) <> 0) then
          Append(Result, Theme.Main.DescriptionLong[Sel], '. ');
      end;
    iSelectS:
      if (Num >= 0) and (Num <= High(M.SelectsS)) then
        Result := SelectSlideText(M.SelectsS[Num]);
    iText:
      if (Num >= 0) and (Num <= High(M.Text)) then
        Result := M.Text[Num].Text;
  end;

  if Screen.ClassName = 'TScreenName' then
    Result := DescribeNameScreen(M, Sel, Result)
  else if Screen.ClassName = 'TScreenPartyPlayer' then
    Result := DescribePartyPlayer(M, Sel, Result)
  else if (Screen.ClassName = 'TScreenPartyTournamentPlayer') and
          (M.Interactions[Sel].Typ = iButton) then
    Result := L('Spieler ', 'Player ') + IntToStr(Num + 1) + ': ' + Result +
              L('. Zum Ändern tippen', '. Type to change')
  else if (Screen.ClassName = 'TScreenPartyTournamentRounds') and
          Assigned(PartyTournament) and PartyTournament.TournamentFinish then
    Result := L('Enter beendet das Turnier', 'Enter ends the tournament')
  else if (Screen.ClassName = 'TScreenPartyTournamentRounds') and
          (M.Interactions[Sel].Typ = iButton) and Assigned(PartyTournament) then
  begin
    if Num = PartyTournament.Next.Player1 then
      Result := L('Spieler 1: ', 'Player 1: ') + Result
    else if Num = PartyTournament.Next.Player2 then
      Result := L('Spieler 2: ', 'Player 2: ') + Result;
    Append(Result, L('Strg+Pfeil hoch oder runter ändert die Farbe',
                     'Ctrl+up or down arrow changes the colour'), '. ');
  end;

  if Trim(Result) = '' then
    Result := L('Element ', 'Item ') + OfText(Sel + 1, Length(M.Interactions));
end;

// all visible static texts of a screen, used for popups (their message)
// The screen name comes first; a text equal to it (e.g. a popup title) is skipped.
function VisibleTexts(Screen: TMenu): UTF8String;
const
  LEGEND_Y = 540; // texts below this (theme coordinates, 800x600) are the key help bar (Y = 548)
  ROW_TOLERANCE = 10; // texts whose Y differs less than this form one row
type
  TItem = record
    S: UTF8String;
    X, Y: single;
  end;
var
  I, J: integer;
  Name, S: UTF8String;
  Items: array of TItem;
  Tmp: TItem;
  IsDup, IsPlaceholder: boolean;

  function Before(const A, B: TItem): boolean;
  begin
    if Abs(A.Y - B.Y) >= ROW_TOLERANCE then
      Result := A.Y < B.Y
    else
      Result := A.X < B.X;
  end;

begin
  Result := '';
  Items := nil;
  Name := ScreenName(Screen);
  for I := 0 to High(Screen.Text) do
  begin
    if not (Assigned(Screen.Text[I]) and Screen.Text[I].Visible) then
      Continue;
    if Screen.Text[I].Y > LEGEND_Y then
      Continue;
    // texts use a literal "\n" for line breaks
    S := Trim(StringReplace(Screen.Text[I].Text, '\n', ' ', [rfReplaceAll]));
    if (S = '') or (AnsiCompareText(S, Name) = 0) then
      Continue;
    // unfilled theme placeholders such as "Stat1"
    IsPlaceholder := (Length(S) > 4) and (Copy(S, 1, 4) = 'Stat') and
                     (StrToIntDef(Copy(S, 5, MaxInt), -1) >= 0);
    if IsPlaceholder then
      Continue;
    // skip repeated headings, but keep repeated numbers (e.g. two scores of 0)
    IsDup := false;
    if StrToIntDef(S, -1) < 0 then
      for J := 0 to High(Items) do
        if AnsiCompareText(Items[J].S, S) = 0 then
          IsDup := true;
    if IsDup then
      Continue;
    SetLength(Items, Length(Items) + 1);
    Items[High(Items)].S := S;
    Items[High(Items)].X := Screen.Text[I].X;
    Items[High(Items)].Y := Screen.Text[I].Y;
  end;

  // read in screen order: top to bottom, left to right (insertion sort)
  for I := 1 to High(Items) do
  begin
    Tmp := Items[I];
    J := I - 1;
    while (J >= 0) and Before(Tmp, Items[J]) do
    begin
      Items[J + 1] := Items[J];
      Dec(J);
    end;
    Items[J + 1] := Tmp;
  end;

  for I := 0 to High(Items) do
    if (I > 0) and (Abs(Items[I].Y - Items[I - 1].Y) < ROW_TOLERANCE) then
      Append(Result, Items[I].S, ' ')  // same row, e.g. "Team1 0"
    else
      Append(Result, Items[I].S, '. ');
end;

// overall rating shown on the score screen, same limits as TScreenScore.ShowRating
function RankText(Score: integer): UTF8String;
var
  Key: string;
begin
  if Score >= 9010 then Key := 'SING_SCORE_ULTRASTAR'
  else if Score >= 8510 then Key := 'SING_SCORE_SUPERSTAR'
  else if Score >= 7510 then Key := 'SING_SCORE_LEAD_SINGER'
  else if Score >= 6010 then Key := 'SING_SCORE_RISING_STAR'
  else if Score >= 5010 then Key := 'SING_SCORE_HOPEFUL'
  else if Score >= 4010 then Key := 'SING_SCORE_WANNABE'
  else if Score >= 2010 then Key := 'SING_SCORE_AMATEUR'
  else Key := 'SING_SCORE_TONE_DEAF';
  Result := Trim(Language.Translate(Key));
end;

function DescribeScores: UTF8String;
var
  I: integer;
  P: UTF8String;
begin
  Result := '';
  if Assigned(CurrentSong) then
    Result := ByText(CurrentSong.Title, CurrentSong.Artist);
  for I := 0 to Min(PlayersPlay, Length(Player)) - 1 do
  begin
    P := Player[I].Name;
    if Trim(P) = '' then
      P := L('Spieler ', 'Player ') + IntToStr(I + 1);
    P := P + ': ' + IntToStr(Player[I].ScoreTotalInt) + L(' Punkte, ', ' points, ') +
         RankText(Player[I].ScoreTotalInt) + '. ' +
         L('Noten ', 'Notes ') + IntToStr(Player[I].ScoreInt) +
         L(', Phrasenbonus ', ', line bonus ') + IntToStr(Player[I].ScoreLineInt) +
         L(', Goldene Noten ', ', golden notes ') + IntToStr(Player[I].ScoreGoldenInt);
    Append(Result, P, '. ');
  end;
end;

function PartyModeText(const ModeName, Suffix: string): UTF8String;
begin
  Result := Trim(Language.Translate('MODE_' + UpperCase(ModeName) + Suffix));
end;

// "Runde 1 von 7: Balken halten. Halte deine Leistung ... Es singen: Armin
//  gegen Player5. Stand: Team1 0, Team2 0"
function DescribePartyNewRound: UTF8String;
var
  R, M, I, NP: integer;
  Singers, Standing: UTF8String;
begin
  Result := '';
  if not Assigned(Party) then
    Exit;
  R := Party.CurrentRound;
  if (R >= 0) and (R <= High(Party.Rounds)) then
  begin
    Result := L('Runde ', 'Round ') + OfText(R + 1, Length(Party.Rounds));
    M := Party.Rounds[R].Mode;
    if (M >= 0) and (M <= High(Party.Modes)) then
    begin
      Result := Result + ': ' + PartyModeText(Party.Modes[M].Name, '_NAME');
      Append(Result, PartyModeText(Party.Modes[M].Name, '_DESC'), '. ');
    end;
  end;
  Singers := '';
  Standing := '';
  for I := 0 to High(Party.Teams) do
  begin
    NP := Party.Teams[I].NextPlayer;
    if (NP >= 0) and (NP <= High(Party.Teams[I].Players)) then
      Append(Singers, Party.Teams[I].Players[NP].Name, L(' gegen ', ' against '));
    Append(Standing, Party.Teams[I].Name + ' ' + IntToStr(Party.Teams[I].Score), ', ');
  end;
  if Singers <> '' then
    Append(Result, L('Es singen: ', 'Singing: ') + Singers, '. ');
  if Standing <> '' then
    Append(Result, L('Stand: ', 'Standings: ') + Standing, '. ');
end;

// ---- tournament --------------------------------------------------------------

function TournamentPhaseName(Phase: integer): UTF8String;
begin
  case Phase of
    0: Result := L('Achtelfinale', 'Round of 16');
    1: Result := L('Viertelfinale', 'Quarter final');
    2: Result := L('Halbfinale', 'Semi final');
  else
    Result := L('Finale', 'Final');
  end;
end;

function Wins(N: integer): UTF8String;
begin
  if N = 1 then
    Result := L('1 Sieg', '1 win')
  else
    Result := IntToStr(N) + L(' Siege', ' wins');
end;

// bracket screen: current phase and the next duel, or the winner
function DescribeTournamentRounds: UTF8String;
begin
  with PartyTournament do
    if TournamentFinish then
      Result := L('Turnier beendet. Sieger: ', 'Tournament finished. Winner: ') + Winner
    else
      Result := TournamentPhaseName(Phase) + L('. Es singen: ', '. Singing: ') +
                Next.NamePlayer1 + L(' gegen ', ' against ') + Next.NamePlayer2;
end;

// result after each song of a duel: songs won so far and how many are needed
function DescribeTournamentWin: UTF8String;

  function Score(Player: integer): integer;
  begin
    Result := StrToIntDef(PartyTournament.ResultPlayer[PartyTournament.Phase, Player].Text, 0);
  end;

begin
  with PartyTournament do
  begin
    Result := TournamentPhaseName(Phase) + '. ' +
              Next.NamePlayer1 + ': ' + Wins(Score(Next.Player1)) + '. ' +
              Next.NamePlayer2 + ': ' + Wins(Score(Next.Player2));
    Append(Result, L('Zum Weiterkommen nötig: ', 'Needed to advance: ') +
                   Wins(Rounds[Phase] div 2 + 1), '. ');
  end;
end;

// Content of screens that mainly show information rather than controls.
function ScreenContent(Screen: TMenu): UTF8String;
var
  C: string;
begin
  Result := '';
  C := Screen.ClassName;
  if C = 'TScreenScore' then
    Result := DescribeScores
  else if C = 'TScreenPartyNewRound' then
    Result := DescribePartyNewRound
  else if C = 'TScreenPartyTournamentRounds' then
    Result := DescribeTournamentRounds
  else if C = 'TScreenPartyTournamentWin' then
    Result := DescribeTournamentWin
  else if C = 'TScreenSingController' then
  begin
    if Assigned(CurrentSong) then
      Result := ByText(CurrentSong.Title, CurrentSong.Artist);
    Append(Result, L('F5 Restzeit, F6 Zeilenansage umschalten, F7 Führungston, F8 Zeile wiederholen, F9 Bewertung',
                     'F5 remaining time, F6 switch line announcement, F7 guide tone, F8 repeat line, F9 ratings'), '. ');
  end
  else if (C = 'TScreenStatMain') or (C = 'TScreenStatDetail') or
          (C = 'TScreenAbout') or (C = 'TScreenTop5') or (C = 'TScreenCredits') or
          (C = 'TScreenSongMenu') or
          (C = 'TScreenPartyScore') or
          (C = 'TScreenPartyWin') then
    Result := VisibleTexts(Screen);
end;

// ---------------------------------------------------------------------------
// Singing aids
// ---------------------------------------------------------------------------

{$IFDEF MSWINDOWS}
const
  MIDI_MAPPER = UINT(-1);
  GUIDE_CHANNEL = 0;
  GUIDE_PROGRAM = 73;   // General MIDI flute: clear, steady pitch
  GUIDE_VELOCITY = 90;

function midiOutOpen(lphmo: PHandle; uDeviceID: UINT; dwCallback, dwInstance: PtrUInt;
  fdwOpen: DWORD): UINT; stdcall; external 'winmm.dll';
function midiOutShortMsg(hmo: THandle; dwMsg: DWORD): UINT; stdcall; external 'winmm.dll';
function midiOutClose(hmo: THandle): UINT; stdcall; external 'winmm.dll';
{$ENDIF}

type
  // when the next lyrics line is spoken
  TLineMode = (
    lmAfter,  // as soon as the current line has been sung
    lmEarly,  // as soon as the current line starts (overlaps singing it)
    lmOff
  );

var
  SingLineMode:      TLineMode = lmAfter;
  SingGuideOn:       boolean = false;  // play the target note as a MIDI tone
  SingRatingsOn:     boolean = true;   // speak the line rating of each singer
  PendingRatings:    UTF8String = '';  // ratings not spoken yet, see AccLineRating
  // per track (duets: track 0 = players 1, 3, ...; track 1 = players 2, 4, ...)
  SingAnnouncedLine: array[0..1] of integer = (-1, -1);
  SingLastBeat:      integer = 0;
  SingLastSong:      TSong = nil;
  GuideMidi:         THandle = 0;
  GuideMidiTried:    boolean = false;
  GuidePitch:        integer = -1;

// ---- settings, stored in config.ini, section [Accessibility] ---------------

const
  ACC_SECTION = 'Accessibility';
  LINE_MODE_NAMES: array[TLineMode] of string = ('After', 'Early', 'Off');

var
  SettingsLoaded: boolean = false;

procedure LoadSettings;
var
  F: TIniFile;
  S: string;
  M: TLineMode;
begin
  if SettingsLoaded or not Assigned(Ini) or not Assigned(Ini.Filename) then
    Exit;
  SettingsLoaded := true;
  try
    F := TIniFile.Create(Ini.Filename.ToNative);
    try
      S := F.ReadString(ACC_SECTION, 'LineAnnouncement', LINE_MODE_NAMES[lmAfter]);
      for M := Low(TLineMode) to High(TLineMode) do
        if SameText(S, LINE_MODE_NAMES[M]) then
          SingLineMode := M;
      SingGuideOn := SameText(F.ReadString(ACC_SECTION, 'GuideTone', 'Off'), 'On');
      SingRatingsOn := not SameText(F.ReadString(ACC_SECTION, 'LineRatings', 'On'), 'Off');
    finally
      F.Free;
    end;
  except
    on E: Exception do
      Log.LogWarn('Could not read accessibility settings: ' + E.Message, 'UAccessibility');
  end;
end;

procedure SaveSettings;
var
  F: TIniFile;
begin
  if not Assigned(Ini) or not Assigned(Ini.Filename) then
    Exit;
  try
    F := TIniFile.Create(Ini.Filename.ToNative);
    try
      F.WriteString(ACC_SECTION, 'LineAnnouncement', LINE_MODE_NAMES[SingLineMode]);
      if SingGuideOn then
        F.WriteString(ACC_SECTION, 'GuideTone', 'On')
      else
        F.WriteString(ACC_SECTION, 'GuideTone', 'Off');
      if SingRatingsOn then
        F.WriteString(ACC_SECTION, 'LineRatings', 'On')
      else
        F.WriteString(ACC_SECTION, 'LineRatings', 'Off');
      F.UpdateFile;
    finally
      F.Free;
    end;
  except
    on E: Exception do
      Log.LogWarn('Could not save accessibility settings: ' + E.Message, 'UAccessibility');
  end;
end;

procedure MidiSend(Status, Data1, Data2: integer);
begin
  {$IFDEF MSWINDOWS}
  if GuideMidi <> 0 then
    midiOutShortMsg(GuideMidi, DWORD(Status or (Data1 shl 8) or (Data2 shl 16)));
  {$ENDIF}
end;

function GuideOpen: boolean;
begin
  {$IFDEF MSWINDOWS}
  if not GuideMidiTried then
  begin
    GuideMidiTried := true;
    if midiOutOpen(@GuideMidi, MIDI_MAPPER, 0, 0, 0) <> 0 then
    begin
      GuideMidi := 0;
      Log.LogWarn('Could not open MIDI output for the guide tone', 'UAccessibility');
    end
    else
      MidiSend($C0 or GUIDE_CHANNEL, GUIDE_PROGRAM, 0); // program change
  end;
  {$ENDIF}
  Result := GuideMidi <> 0;
end;

procedure GuideOff;
begin
  if GuidePitch >= 0 then
  begin
    MidiSend($80 or GUIDE_CHANNEL, GuidePitch, 0);
    GuidePitch := -1;
  end;
end;

// releases the MIDI device; GuideOpen opens it again when it is needed
procedure GuideClose;
begin
  GuideOff;
  {$IFDEF MSWINDOWS}
  if GuideMidi <> 0 then
    midiOutClose(GuideMidi);
  {$ENDIF}
  GuideMidi := 0;
  GuideMidiTried := false;
end;

procedure GuideOn(Pitch: integer);
begin
  if Pitch = GuidePitch then
    Exit;
  GuideOff;
  if not GuideOpen then
    Exit;
  MidiSend($90 or GUIDE_CHANNEL, Pitch, GUIDE_VELOCITY);
  GuidePitch := Pitch;
end;

function SingTrackValid(Track: integer): boolean;
begin
  Result := Assigned(CurrentSong) and (Track >= 0) and (Track < Length(CurrentSong.Tracks)) and
            (Length(CurrentSong.Tracks[Track].Lines) > 0);
end;

// tracks that are sung: 2 in a duet with several singers (player I sings
// track I mod 2, as in UNote), otherwise only track 0
function SingTrackCount: integer;
begin
  if Assigned(CurrentSong) and CurrentSong.isDuet and (PlayersPlay > 1) and SingTrackValid(1) then
    Result := 2
  else
    Result := 1;
end;

function LineText(Track, LineIndex: integer): UTF8String;
var
  I: integer;
begin
  Result := '';
  if not SingTrackValid(Track) or (LineIndex < 0) or
     (LineIndex > High(CurrentSong.Tracks[Track].Lines)) then
    Exit;
  with CurrentSong.Tracks[Track].Lines[LineIndex] do
    for I := 0 to High(Notes) do
      Result := Result + Notes[I].Text;
  Result := Trim(StringReplace(Result, '~', '', [rfReplaceAll]));
end;

function LineFirstBeat(Track, LineIndex: integer): integer;
begin
  with CurrentSong.Tracks[Track].Lines[LineIndex] do
    if Length(Notes) > 0 then
      Result := Notes[0].StartBeat
    else
      Result := StartBeat;
end;

function LineLastBeat(Track, LineIndex: integer): integer;
begin
  with CurrentSong.Tracks[Track].Lines[LineIndex] do
    if Length(Notes) > 0 then
      Result := Notes[High(Notes)].StartBeat + Notes[High(Notes)].Duration
    else
      Result := EndBeat;
end;

// the line being sung on a track, or the next one if we are between lines
function CurrentOrNextLine(Track: integer): integer;
begin
  Result := CurrentSong.Tracks[Track].CurrentLine;
  if (Result >= 0) and (Result <= High(CurrentSong.Tracks[Track].Lines)) and
     (LyricsState.CurrentBeat >= LineLastBeat(Track, Result)) then
    Inc(Result);
end;

// name of singer I (index into Player); the tournament doesn't fill in Player[].Name
function SingerName(I: integer): UTF8String;
begin
  Result := '';
  if (I >= 0) and (I < Length(Player)) then
    Result := Player[I].Name;
  if Assigned(PartyTournament) and Assigned(ScreenSong) and (ScreenSong.Mode = smPartyTournament) then
  begin
    if I = 0 then Result := PartyTournament.Next.NamePlayer1
    else if I = 1 then Result := PartyTournament.Next.NamePlayer2;
  end;
  if Trim(Result) = '' then
    Result := L('Spieler ', 'Player ') + IntToStr(I + 1);
end;

// names of the singers of a duet track, e.g. "Armin und Lisa"
function TrackSingers(Track: integer): UTF8String;
var
  I: integer;
begin
  Result := '';
  for I := 0 to PlayersPlay - 1 do
    if I mod 2 = Track then
      Append(Result, SingerName(I), L(' und ', ' and '));
end;

// a line as it is spoken: in a duet with the names of the singers of its track
function SpokenLine(Track, LineIndex: integer): UTF8String;
begin
  Result := LineText(Track, LineIndex);
  if (Result <> '') and (SingTrackCount > 1) then
    Result := TrackSingers(Track) + ': ' + Result;
end;

procedure AccLineRating(PlayerIndex, Rating: integer);
var
  S: UTF8String;
begin
  try
    LoadSettings;
    if not SingRatingsOn then
      Exit;
    S := Trim(Theme.Sing.LineBonusText[Max(0, Min(8, Rating))]);
    if S = '' then
      Exit;
    // one singer: just "Toll!"; several: "Armin Toll! Lisa Mies!"
    if PlayersPlay > 1 then
      S := SingerName(PlayerIndex) + ' ' + S;
    Append(PendingRatings, S, ', ');
  except
    // never let speech output break the game
  end;
end;

// Called every frame. Active = the sing screen has the focus.
procedure SingUpdate(Active: boolean);
var
  Beat, Cur, Target, I, T: integer;
  Text: UTF8String;
  Found, NewStart: boolean;
begin
  LoadSettings;
  if not Active or not SingTrackValid(0) or not Assigned(ScreenSing) or ScreenSing.Paused then
  begin
    PendingRatings := '';
    // leaving the sing screen frees the MIDI device; a pause only silences it
    if Active then
      GuideOff
    else
      GuideClose;
    Exit;
  end;

  Beat := LyricsState.CurrentBeat;
  // new song (also medley) or jump backwards (restart, seek): start over
  NewStart := (CurrentSong <> SingLastSong) or (Beat < SingLastBeat - 8);
  SingLastSong := CurrentSong;
  SingLastBeat := Beat;

  // announce the next line of each sung track (line 1 right at the start of the
  // song). In a duet each part comes with the names of its singers.
  for T := 0 to SingTrackCount - 1 do
  begin
    Cur := CurrentSong.Tracks[T].CurrentLine;
    if (Cur < 0) or (Cur > High(CurrentSong.Tracks[T].Lines)) then
      Continue;
    if NewStart then
      SingAnnouncedLine[T] := Cur - 1;
    if SingLineMode = lmOff then
      Continue;

    Target := -1;
    if (Cur = 0) and (Beat < LineFirstBeat(T, 0)) then
      Target := 0
    else if (SingLineMode = lmAfter) and (Beat >= LineLastBeat(T, Cur)) then
      Target := Cur + 1
    else if (SingLineMode = lmEarly) and (Beat >= LineFirstBeat(T, Cur)) then
      Target := Cur + 1;
    if (Target > SingAnnouncedLine[T]) and (Target <= High(CurrentSong.Tracks[T].Lines)) then
    begin
      SingAnnouncedLine[T] := Target;
      Text := SpokenLine(T, Target);
      // "after": interrupt, the old line is no longer useful. "early": queue, so a
      // line that is still being read is not cut off. Never cut off the screen
      // announcement before line 1. In a duet always queue, so one part's line
      // doesn't cut off the other's.
      if Text <> '' then
      begin
        // a rating that is still waiting goes first, so the line doesn't cut it off
        if PendingRatings <> '' then
        begin
          Text := PendingRatings + ' ' + Text;
          PendingRatings := '';
        end;
        AccSpeak(Text, (Target > 0) and (SingLineMode = lmAfter) and (SingTrackCount = 1));
      end;
    end;
  end;

  // ratings of the line just sung: queued behind the next line, never cut it off
  if PendingRatings <> '' then
  begin
    AccSpeak(PendingRatings, false);
    PendingRatings := '';
  end;

  // guide tone: the note that should be sung right now (duets: first part)
  Cur := CurrentSong.Tracks[0].CurrentLine;
  if SingGuideOn and (Cur >= 0) and (Cur <= High(CurrentSong.Tracks[0].Lines)) then
  begin
    Found := false;
    with CurrentSong.Tracks[0].Lines[Cur] do
      for I := 0 to High(Notes) do
        if (Notes[I].NoteType in [ntNormal, ntGolden]) and
           (Beat >= Notes[I].StartBeat) and (Beat < Notes[I].StartBeat + Notes[I].Duration) then
        begin
          GuideOn(Max(0, Min(127, Notes[I].Tone + 60)));
          Found := true;
          Break;
        end;
    if not Found then
      GuideOff;
  end
  else
    GuideOff;
end;

procedure AccKaraokeToggled;
begin
  try
    // without an instrumental track K does nothing, so say so
    if not Assigned(AudioPlayback) or not AudioPlayback.HasInstrumentalTrack then
      AccSpeak(L('Kein Playback ohne Gesang für dieses Lied',
                 'No instrumental track for this song'), true)
    else if AudioPlayback.GetVocalsBalance > 0.5 then
      AccSpeak(L('Mit Gesang', 'With vocals'), true)
    else
      AccSpeak(L('Ohne Gesang, nur Musik', 'Without vocals, music only'), true);
  except
    // never let speech output break the game
  end;
end;

function FormatDuration(Seconds: integer): UTF8String;

  function Units(N: integer; const One, Many: UTF8String): UTF8String;
  begin
    if N = 1 then
      Result := '1 ' + One
    else
      Result := IntToStr(N) + ' ' + Many;
  end;

begin
  if Seconds < 0 then
    Seconds := 0;
  if Seconds >= 60 then
    Result := Units(Seconds div 60, L('Minute', 'minute'), L('Minuten', 'minutes')) + ' ' +
              Units(Seconds mod 60, L('Sekunde', 'second'), L('Sekunden', 'seconds'))
  else
    Result := Units(Seconds, L('Sekunde', 'second'), L('Sekunden', 'seconds'));
end;

function AccJukeboxKey(Key: integer): boolean;
var
  Msg: UTF8String;
begin
  Result := false;
  if (Key <> SDLK_F5) or not Assigned(ScreenJukebox) then
    Exit;
  Result := true;
  Msg := JukeboxState(ScreenJukebox);
  if Assigned(AudioPlayback) then
    Append(Msg, L('Noch ', '') + FormatDuration(Round(AudioPlayback.Length - AudioPlayback.Position)) +
                L('', ' left'), '. ');
  Append(Msg, L('Lied ', 'Song ') + OfText(ScreenJukebox.CurrentSongList + 1,
              Length(ScreenJukebox.JukeboxVisibleSongs)), '. ');
  AccSpeak(Msg, true);
end;

function AccSingKey(Key: integer): boolean;
var
  Msg, Name: UTF8String;
  I, Cur: integer;
begin
  Result := true;
  LoadSettings;
  case Key of
    SDLK_F5:
      begin
        Msg := L('Noch ', '') + FormatDuration(Round(LyricsState.TotalTime - LyricsState.GetCurrentTime())) +
               L('', ' left');
        for I := 0 to Min(PlayersPlay, Length(Player)) - 1 do
        begin
          Name := SingerName(I);
          Append(Msg, Name + ' ' + IntToStr(Player[I].ScoreTotalInt) + L(' Punkte', ' points'), '. ');
        end;
        AccSpeak(Msg, true);
      end;
    SDLK_F9:
      begin
        SingRatingsOn := not SingRatingsOn;
        PendingRatings := '';
        if SingRatingsOn then
          AccSpeak(L('Bewertung jeder Zeile an', 'Line ratings on'), true)
        else
          AccSpeak(L('Bewertung jeder Zeile aus', 'Line ratings off'), true);
        SaveSettings;
      end;
    SDLK_F6:
      begin
        // cycle: after the line -> early -> off -> after ...
        if SingLineMode = High(TLineMode) then
          SingLineMode := Low(TLineMode)
        else
          Inc(SingLineMode);
        // the line in progress counts as announced, so switching doesn't repeat it
        for I := 0 to SingTrackCount - 1 do
          if SingTrackValid(I) then
            SingAnnouncedLine[I] := Max(SingAnnouncedLine[I], CurrentSong.Tracks[I].CurrentLine);
        case SingLineMode of
          lmAfter: AccSpeak(L('Zeilenansage nach jeder Zeile', 'Line announcement after each line'), true);
          lmEarly: AccSpeak(L('Zeilenansage früh, während der aktuellen Zeile',
                              'Line announcement early, during the current line'), true);
          lmOff:   AccSpeak(L('Zeilenansage aus', 'Line announcement off'), true);
        end;
        SaveSettings;
      end;
    SDLK_F7:
      begin
        SingGuideOn := not SingGuideOn;
        if SingGuideOn then
        begin
          if GuideOpen then
            AccSpeak(L('Führungston an', 'Guide tone on'), true)
          else
          begin
            SingGuideOn := false;
            AccSpeak(L('Führungston nicht verfügbar, kein MIDI-Gerät',
                       'Guide tone not available, no MIDI device'), true);
          end;
        end
        else
        begin
          GuideClose;
          AccSpeak(L('Führungston aus', 'Guide tone off'), true);
        end;
        SaveSettings;
      end;
    SDLK_F8:
      begin
        // the line that is being sung, or the next one if we are between lines;
        // in a duet the line of each part, with the names of its singers
        if SingTrackValid(0) then
        begin
          Msg := '';
          for I := 0 to SingTrackCount - 1 do
          begin
            Cur := CurrentOrNextLine(I);
            Append(Msg, SpokenLine(I, Cur), '. ');
          end;
          if Msg = '' then
            Msg := L('Keine Zeile', 'No line');
          AccSpeak(Msg, true);
        end;
      end;
  else
    Result := false;
  end;
end;

// ---------------------------------------------------------------------------

var
  LastState: UTF8String = '';
  ScreenAnnouncedAt: UInt32 = 0;

procedure AccUpdate(Screen: TMenu);
var
  Focus, ScreenKey, Msg, Content, State, Notice: UTF8String;
  ScreenChanged: boolean;
begin
  if not Assigned(Screen) then
    Exit;
  try
    Focus := DescribeFocus(Screen);
    Content := ScreenContent(Screen);
    // a changed content (e.g. next statistics page) is announced like a new screen
    ScreenKey := Screen.ClassName + '|' + Content;
    if IsPopup(Screen) then
      ScreenKey := ScreenKey + '|' + VisibleTexts(Screen);

    ScreenChanged := (Screen <> LastScreen) or (ScreenKey <> LastScreenKey);

    // jukebox: playing song / pause, announced on its own when it changes;
    // Notice: changed search text and list settings
    Notice := '';
    if Screen is TScreenJukebox then
    begin
      State := JukeboxState(TScreenJukebox(Screen));
      // the jukebox sets lyrics and sorting up during its first frames: ignore that
      Notice := JukeboxNotice(TScreenJukebox(Screen), ScreenChanged or ForceRepeat or
                              (SDL_GetTicks() - ScreenAnnouncedAt < 1500));
    end
    else
      State := '';

    if (Notice <> '') and not (ScreenChanged or ForceRepeat) then
    begin
      // e.g. "abba, 2 Treffer. Waterloo von ABBA, 1 von 2" in one go
      if Focus <> LastFocus then
        Append(Notice, Focus, '. ');
      AccSpeak(Notice, true);
      LastFocus := Focus;
    end;

    if ScreenChanged or ForceRepeat then
    begin
      Msg := ScreenName(Screen);
      if IsPopup(Screen) then
        Append(Msg, VisibleTexts(Screen), '. ');
      Append(Msg, Content, '. ');
      Append(Msg, State, '. ');
      Append(Msg, Focus, '. ');
      AccSpeak(Msg, true);
    end
    else
    begin
      // shortly after the screen announcement: queue, don't cut it off
      if (State <> LastState) and (State <> '') then
      begin
        if State = PausedText then
          AccSpeak(State, true)
        else if LastState = PausedText then
          AccSpeak(L('Weiter', 'Continued'), true)
        else
          AccSpeak(State, SDL_GetTicks() - ScreenAnnouncedAt >= 1500);
      end;
      // the jukebox opens its song list by itself right after the start: queue
      // that entry instead of cutting off the screen announcement
      if Focus <> LastFocus then
        AccSpeak(Focus, (State = LastState) and
          not ((Screen is TScreenJukebox) and (SDL_GetTicks() - ScreenAnnouncedAt < 2000)));
    end;
    if ScreenChanged or ForceRepeat then
      ScreenAnnouncedAt := SDL_GetTicks();
    LastState := State;

    LastScreen := Screen;
    LastScreenKey := ScreenKey;
    LastFocus := Focus;
    ForceRepeat := false;

    // after the screen announcement, so the first lyrics line is queued behind it
    SingUpdate(Screen.ClassName = 'TScreenSingController');
  except
    on E: Exception do
    begin
      // accessibility must never crash the game
      Log.LogWarn('AccUpdate: ' + E.Message, 'UAccessibility');
      LastScreen := Screen;
    end;
  end;
end;

finalization
  GuideClose;

end.
