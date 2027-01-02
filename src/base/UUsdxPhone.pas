{* UltraStar Deluxe - Karaoke Game
 *
 * SPDX-License-Identifier: GPL-2.0-or-later
 *
 * UsdxPhone: Telefone als Mikrofone.
 *
 * Andockstelle fuer das Plugin plugins/usdx_phone. Das Hilfsprogramm dort nimmt den Ton
 * der Telefone entgegen, das Spiel startet es und spricht mit ihm ueber dessen
 * Standardein- und -ausgabe. Fehlt der Ordner, bleibt diese Unit ohne Wirkung.
 *
 * Zeitbezug: Jeder Tonwert traegt den Zeitpunkt seiner Aufnahme (Nummer n = n/48000 s
 * auf der Uhr von SDL_GetPerformanceCounter). Fuer jeden Platz wartet das Spiel eine feste
 * Zeit (Verzug), bis auch verspaetete Pakete da sind, und wertet die Toene dann gegen die
 * Noten vom Aufnahmezeitpunkt (Versatz). Schwankungen im WLAN aendern die Wertung nicht.
 *}

unit UUsdxPhone;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  Classes,
  SysUtils,
  Process,
  sdl2,
  UIni,
  UMusic,
  Math;

const
  HANDY_RATE      = 48000;
  HANDY_RING      = 1 shl 17;   // 2,7 s Ton je Platz
  HANDY_PROTOKOLL = '1';
  HANDY_KEIN_TON  = -99;
  HANDY_PLAETZE   = 6;          // so viele Spieler kennt der Singbildschirm
  HANDY_JUSTAGE   = 300; // limit of the fine adjustment in ms

type
  TWerte = array of smallint;

  // Tonspeicher, in dem jeder Wert unter seinem Aufnahmezeitpunkt liegt
  TZeitRing = class
    private
      fWerte: TWerte;
      fHoch:  int64; // erste noch nicht beschriebene Nummer
    public
      constructor Create;
      procedure Schreibe(Start: int64; Quelle: PSmallInt; Anzahl: integer);
      // Werte vor der Nummer Ende; false = noch nicht (oder nicht mehr) vorhanden
      function Lies(Ende: int64; Ziel: PSmallInt; Anzahl: integer): boolean;
      property Hoch: int64 read fHoch;
  end;

  THandyPlatz = record
    Aktiv:       boolean;    // ein Telefon liefert gerade Ton
    Name:        UTF8String;
    Gesicht:     UTF8String; // MD5 des Avatars
    App:         boolean;
    Gemessen:    boolean;    // Versatz beruht auf einem Abgleich
    Verzug:      integer;    // ms zwischen Aufnahme und Auswertung
    Versatz:     integer;    // ms, um die spaeter als beim Funkmikrofon gewertet wird
    Justage:     integer;    // ms, set by hand for this phone, part of Versatz
    Ring:        TZeitRing;
    Punkte:      integer;    // zuletzt gemeldet
    Echo:        boolean;    // the phone was told that it only hears the loudspeakers
  end;

  TUsdxPhone = class
    private
      fProzess:   TProcess;
      fLeser:     TThread;
      fSperre:    PSDL_Mutex;
      fZeilen:    TStringList;     // vom Leser, fuer den Hauptthread
      fEnde:      boolean;         // Hilfsprogramm hat sich beendet
      fStarts:    integer;
      fNeustart:  cardinal;
      fBereit:    boolean;
      fImLied:    boolean;
      fLage:      UTF8String;
      fAnzahl:    integer;
      fSchwelle:  integer;
      fSpieler:   array[0..HANDY_PLAETZE-1] of UTF8String;
      fKandidat: array[0..UIni.IMaxPlayerCount-1] of UTF8String;
      fKandidatZeit: array[0..UIni.IMaxPlayerCount-1] of cardinal;
      fWartend:   array[0..HANDY_PLAETZE-1] of record Offen: boolean; Name, Gesicht: UTF8String; end;
      fPunkteZeit: cardinal;
      fPegelZeit: cardinal;
      fLiedZeit:  cardinal;
      fNotenLied: TObject;         // song whose notes the phones have

      function  Programm(): UTF8String;
      procedure Starte;
      procedure Zeile(const Text: UTF8String);
      procedure Verarbeite(Felder: TStringList);
      procedure ListenSenden;
      procedure SpielerSenden(Alles: boolean);
      procedure LageSenden;
      procedure SpielerUebernehmen;
      procedure FunkpegelMelden;
      procedure NotenSenden;
    public
      Platz:    array[0..HANDY_PLAETZE-1] of THandyPlatz;
      Adresse:  UTF8String;
      Pin:      UTF8String;
      Fehler:   UTF8String;
      QR:       array of string;
      Messwunsch: integer; // player whose phone asked to measure its delay, -1 = none

      constructor Create;
      destructor Destroy; override;

      // einmal je Bild im Hauptthread
      procedure Takt;

      function Vorhanden(): boolean;  // Plugin installiert
      function Ordner(): IInterface;
      function Aktiv(Spieler: integer): boolean;
      function Versatz(Spieler: integer): integer; // ms after Ini.MicDelay, also for local mics

      // Fuellt Ziel mit den neuesten auswertbaren Werten; false = Telefon nicht zustaendig
      function Fenster(Spieler: integer; Ziel: PSmallInt; Anzahl: integer): boolean;
      function TonAb(Spieler: integer; Start: int64; Anzahl: integer; out Werte: TWerte): boolean;

      procedure LiedBeginnt;
      procedure LiedEndet;
      procedure TonMelden(Spieler, Beat, Soll, Ist: integer; Treffer: boolean);
      procedure ZeileMelden(Spieler, Wertung: integer);
      procedure AbgleichMelden(Spieler, Korrektur: integer; const Quelle: UTF8String);
      procedure MessungMelden(Spieler: integer; const Stand: UTF8String); // answer to Messwunsch
      procedure Justieren(Spieler, Ms: integer); // fine adjustment of one phone, the helper remembers it
      procedure MicDelayMoved(Ms: integer); // Ini.MicDelay is larger by Ms now
      procedure ListenAendern; // Spielervorlagen wurden geaendert
      property ImLied: boolean read fImLied;
      property Anzahl: integer read fAnzahl; // number of players set on the PC
  end;

// aktuelle Zeit als Nummer des Tonwerts, der gerade aufgenommen wird
function HandyJetzt(): int64;
function UsdxPhone(): TUsdxPhone;
procedure UsdxPhoneBeenden;

implementation

uses
  UAvatars,
  UCommon,
  UDisplay,
  UGraphic,
  UMain,
  UMicGuard,
  ULog,
  UNote,
  UParty,
  UPath,
  UPathUtils,
  URecord,
  UThemes,
  UScreenScore,
  UScreenSong,
  USong,
  UScreenSingController;

type
  TLeser = class(TThread)
    private
      fBesitzer: TUsdxPhone;
    protected
      procedure Execute; override;
    public
      constructor Create(Besitzer: TUsdxPhone);
  end;

var
  Einzig: TUsdxPhone = nil;
  Beendet: boolean = false;

function UsdxPhone(): TUsdxPhone;
begin
  if (Einzig = nil) and not Beendet then
    Einzig := TUsdxPhone.Create;
  Result := Einzig;
end;

procedure UsdxPhoneBeenden;
begin
  Beendet := true;
  FreeAndNil(Einzig);
end;

function HandyJetzt(): int64;
begin
  Result := Trunc(SDL_GetPerformanceCounter() / SDL_GetPerformanceFrequency() * HANDY_RATE);
end;

{ TZeitRing }

constructor TZeitRing.Create;
begin
  inherited;
  SetLength(fWerte, HANDY_RING);
end;

procedure TZeitRing.Schreibe(Start: int64; Quelle: PSmallInt; Anzahl: integer);
var
  I: int64;
begin
  if (Anzahl <= 0) or (Anzahl > HANDY_RING) or (Start < 0) or (Start + Anzahl <= fHoch - HANDY_RING) then
    Exit;

  // Luecke bis zum neuen Block mit Stille fuellen
  if (Start - fHoch >= HANDY_RING) then
    FillChar(fWerte[0], HANDY_RING * SizeOf(smallint), 0)
  else
  begin
    I := fHoch;
    while (I < Start) do
    begin
      fWerte[I and (HANDY_RING-1)] := 0;
      Inc(I);
    end;
  end;

  for I := Start to Start + Anzahl - 1 do
  begin
    fWerte[I and (HANDY_RING-1)] := Quelle^;
    Inc(Quelle);
  end;
  if (Start + Anzahl > fHoch) then
    fHoch := Start + Anzahl;
end;

function TZeitRing.Lies(Ende: int64; Ziel: PSmallInt; Anzahl: integer): boolean;
var
  I: int64;
begin
  Result := (Ende <= fHoch) and (Ende - Anzahl > fHoch - HANDY_RING) and (Ende >= Anzahl);
  if not Result then
    Exit;
  for I := Ende - Anzahl to Ende - 1 do
  begin
    Ziel^ := fWerte[I and (HANDY_RING-1)];
    Inc(Ziel);
  end;
end;

{ TLeser }

constructor TLeser.Create(Besitzer: TUsdxPhone);
begin
  fBesitzer := Besitzer;
  FreeOnTerminate := false;
  inherited Create(false);
end;

// Liest die Bloecke des Hilfsprogramms: 'H' 'M', Art, Platz, Laenge (4 Byte), Inhalt
procedure TLeser.Execute;
var
  Kopf:   array[0..7] of byte;
  Inhalt: array of byte;
  Laenge: cardinal;
  Start:  int64;
  Text:   UTF8String;

  function Hole(Ziel: PByte; Anzahl: integer): boolean;
  var
    N: integer;
  begin
    Result := false;
    while (Anzahl > 0) do
    begin
      N := fBesitzer.fProzess.Output.Read(Ziel^, Anzahl);
      if (N <= 0) then
        Exit;
      Inc(Ziel, N);
      Dec(Anzahl, N);
    end;
    Result := true;
  end;

begin
  try
    while not Terminated and Hole(@Kopf[0], 8) do
    begin
      Laenge := LEtoN(PCardinal(@Kopf[4])^);
      if (Kopf[0] <> Ord('H')) or (Kopf[1] <> Ord('M')) or (Laenge > 1 shl 20) then
        Break;
      SetLength(Inhalt, Laenge);
      if (Laenge > 0) and not Hole(@Inhalt[0], Laenge) then
        Break;

      SDL_LockMutex(fBesitzer.fSperre);
      try
        case Kopf[2] of
          1: if (Laenge > 8) and (Kopf[3] >= 1) and (Kopf[3] <= HANDY_PLAETZE) then
             begin
               Start := LEtoN(PInt64(@Inhalt[0])^);
               fBesitzer.Platz[Kopf[3]-1].Ring.Schreibe(Start, PSmallInt(@Inhalt[8]), (Laenge - 8) div 2);
             end;
          2: if (Laenge > 0) then
             begin
               SetString(Text, PAnsiChar(@Inhalt[0]), Laenge);
               fBesitzer.fZeilen.Add(Text);
             end;
        end;
      finally
        SDL_UnlockMutex(fBesitzer.fSperre);
      end;
    end;
  except
    // Hilfsprogramm weg: unten vermerken, Takt kuemmert sich
  end;
  fBesitzer.fEnde := true;
end;

{ TUsdxPhone }

constructor TUsdxPhone.Create;
var
  I: integer;
begin
  inherited;
  fSperre := SDL_CreateMutex();
  Messwunsch := -1;
  fZeilen := TStringList.Create;
  for I := 0 to High(Platz) do
    Platz[I].Ring := TZeitRing.Create;
  fAnzahl := -1;
  fSchwelle := -1;
  if Vorhanden() then
    Starte;
end;

destructor TUsdxPhone.Destroy;
var
  I: integer;
begin
  if assigned(fProzess) then
  begin
    // Eingabe schliessen: Das Hilfsprogramm beendet sich und damit auch der Leser
    try
      fProzess.CloseInput;
      for I := 1 to 40 do
      begin
        if fEnde then
          Break;
        SDL_Delay(25);
      end;
      if not fEnde then
        fProzess.Terminate(0);
    except
      on E: Exception do
        Log.LogError('Beenden: ' + E.Message, 'UsdxPhone');
    end;
  end;
  if assigned(fLeser) then
  begin
    fLeser.WaitFor;
    FreeAndNil(fLeser);
  end;
  FreeAndNil(fProzess);
  FreeAndNil(fZeilen);
  for I := 0 to High(Platz) do
    FreeAndNil(Platz[I].Ring);
  SDL_DestroyMutex(fSperre);
  inherited;
end;

function TUsdxPhone.Ordner(): IInterface;
var
  I: integer;
  P: IPath;
begin
  Result := nil;
  for I := 0 to PluginPaths.Count - 1 do
  begin
    P := IPath(PluginPaths[I]).Append('usdx_phone');
    if P.IsDirectory() then
    begin
      Result := P;
      Exit;
    end;
  end;
end;

function TUsdxPhone.Programm(): UTF8String;
var
  P: IPath;
begin
  Result := '';
  P := IPath(Ordner());
  if (P = nil) then
    Exit;
  P := P.Append({$IFDEF MSWINDOWS}'usdx_phone.exe'{$ELSE}'usdx_phone'{$ENDIF});
  if P.IsFile() then
    Result := P.GetAbsolutePath().ToUTF8();
end;

function TUsdxPhone.Vorhanden(): boolean;
begin
  Result := assigned(fProzess) or (Programm() <> '');
end;

procedure TUsdxPhone.Starte;
begin
  Inc(fStarts);
  fEnde := false;
  fBereit := false;
  Fehler := '';
  try
    fProzess := TProcess.Create(nil);
    fProzess.Executable := Programm();
    fProzess.Parameters.Add('--spiel');
    fProzess.Options := [poUsePipes, poNoConsole];
    fProzess.Execute;
    fLeser := TLeser.Create(Self);
    Log.LogStatus('Gestartet: ' + fProzess.Executable, 'UsdxPhone');
  except
    on E: Exception do
    begin
      Log.LogError('Start fehlgeschlagen: ' + E.Message, 'UsdxPhone');
      Fehler := E.Message;
      FreeAndNil(fProzess);
    end;
  end;
end;

procedure TUsdxPhone.Zeile(const Text: UTF8String);
var
  S: UTF8String;
begin
  if not assigned(fProzess) or fEnde or not fBereit then
    Exit;
  S := Text + #10;
  try
    fProzess.Input.WriteBuffer(S[1], Length(S));
  except
    fEnde := true;
  end;
end;

function Feld(const S: UTF8String): UTF8String;
begin
  Result := StringReplace(StringReplace(StringReplace(S, #9, ' ', [rfReplaceAll]), #10, ' ', [rfReplaceAll]), #13, ' ', [rfReplaceAll]);
end;

procedure TUsdxPhone.Takt;
var
  Neu, Felder: TStringList;
  I: integer;
begin
  if not assigned(fProzess) then
    Exit;

  if fEnde then
  begin
    // Hilfsprogramm unerwartet beendet: bis zu drei Neustarts, sonst Telefone abmelden
    for I := 0 to High(Platz) do
      Platz[I].Aktiv := false;
    if (fNeustart = 0) then
    begin
      Log.LogError('Hilfsprogramm hat sich beendet', 'UsdxPhone');
      fNeustart := SDL_GetTicks() + 2000;
    end;
    if (fStarts <= 3) and (SDL_GetTicks() > fNeustart) then
    begin
      fNeustart := 0;
      fLeser.WaitFor;
      FreeAndNil(fLeser);
      FreeAndNil(fProzess);
      Starte;
    end;
    Exit;
  end;

  Neu := TStringList.Create;
  Felder := TStringList.Create;
  try
    SDL_LockMutex(fSperre);
    Neu.Assign(fZeilen);
    fZeilen.Clear;
    SDL_UnlockMutex(fSperre);

    for I := 0 to Neu.Count - 1 do
    begin
      Felder.Clear;
      Felder.StrictDelimiter := true;
      Felder.QuoteChar := #0;
      Felder.Delimiter := #9;
      Felder.DelimitedText := Neu[I];
      while (Felder.Count < 10) do
        Felder.Add('');
      Verarbeite(Felder);
    end;
  finally
    Neu.Free;
    Felder.Free;
  end;

  if fBereit then
  begin
    if (fSchwelle <> Ini.ThresholdIndex) then
    begin
      fSchwelle := Ini.ThresholdIndex;
      Zeile('schwelle'#9 + FloatToStr(IThresholdVals[fSchwelle]));
    end;
    LageSenden;
    SpielerSenden(false);
    SpielerUebernehmen;
    FunkpegelMelden;
  end;
end;

procedure TUsdxPhone.Verarbeite(Felder: TStringList);
var
  P, I: integer;
  War: boolean;
  NeuVerzug, NeuVersatz: integer;
begin
  if (Felder[0] = 'hallo') then
  begin
    if (Felder[2] <> HANDY_PROTOKOLL) then
    begin
      Fehler := 'Plugin ' + Felder[1] + ' passt nicht zu dieser Spielversion';
      Log.LogError(Fehler, 'UsdxPhone');
      fStarts := 99;
      fProzess.CloseInput;
      Exit;
    end;
    fBereit := true;
    fSchwelle := Ini.ThresholdIndex;
    Zeile('hallo'#9 + HANDY_PROTOKOLL + #9 + HANDY_PROTOKOLL + #9 + FloatToStr(IThresholdVals[fSchwelle]));
    ListenSenden;
    SpielerSenden(true);
    fLage := '';
  end
  else if (Felder[0] = 'adresse') then
  begin
    Adresse := StringReplace(Felder[1], 'http://', '', []);
    Pin := Felder[2];
    if (Adresse = '') then
      QR := nil;
  end
  else if (Felder[0] = 'qr') then
  begin
    while (Felder.Count > 1) and (Felder[Felder.Count-1] = '') do
      Felder.Delete(Felder.Count-1);
    SetLength(QR, Felder.Count - 1);
    for I := 0 to High(QR) do
      QR[I] := Felder[I+1];
  end
  else if (Felder[0] = 'fehler') then
  begin
    Fehler := Felder[1];
    Log.LogError(Fehler, 'UsdxPhone');
    fStarts := 99; // ein Neustart hilft hier nicht
  end
  else
  begin
    P := StrToIntDef(Felder[1], 0) - 1;
    if (P < 0) or (P > High(Platz)) then
      Exit;
    if (Felder[0] = 'platz') then
    begin
      War := Platz[P].Aktiv;
      Platz[P].Aktiv := (Felder[2] = '1');
      if not Platz[P].Aktiv then
        Exit;
      Platz[P].Name := Felder[3];
      Platz[P].Gesicht := Felder[4];
      NeuVerzug := EnsureRange(StrToIntDef(Felder[5], 120), 0, 1000);
      NeuVersatz := EnsureRange(StrToIntDef(Felder[6], 100), -500, 1000);
      Platz[P].Gemessen := (Felder[7] = '1');
      Platz[P].App := (Felder[8] = 'app');
      Platz[P].Justage := EnsureRange(StrToIntDef(Felder[9], 0), -HANDY_JUSTAGE, HANDY_JUSTAGE);
      // Waehrend des Lieds darf die Wartezeit nur wachsen, sonst wuerden Toene uebersprungen
      if not (fImLied and War) or (NeuVerzug >= Platz[P].Verzug) then
      begin
        Platz[P].Verzug := NeuVerzug;
        Platz[P].Versatz := NeuVersatz;
      end;
    end
    else if (Felder[0] = 'verstaerkung') then
      MicGuard.SetPhoneGain(P, StrToIntDef(Felder[2], 100) / 100)
    else if (Felder[0] = 'messen') then
      Messwunsch := P
    else if (Felder[0] = 'spieler') then
    begin
      fWartend[P].Offen := true;
      fWartend[P].Name := Felder[2];
      fWartend[P].Gesicht := Felder[3];
    end;
  end;
end;

// Phones that were measured without a local mic count from Ini.MicDelay on, for them nothing may change
procedure TUsdxPhone.MicDelayMoved(Ms: integer);
begin
  Zeile('mikverschoben'#9 + IntToStr(Ms));
end;

procedure TUsdxPhone.ListenAendern;
begin
  ListenSenden;
end;

procedure TUsdxPhone.ListenSenden;
var
  I: integer;
begin
  Zeile('listen');
  for I := 0 to High(Ini.NameTemplate) do
    // "Template1" und so weiter stehen in einer neuen config.ini fuer freie Plaetze
    if (Ini.NameTemplate[I] <> '') and (Ini.NameTemplate[I] <> 'Template' + IntToStr(I + 1)) then
      Zeile('vorlage'#9 + Feld(Ini.NameTemplate[I]) + #9 + Ini.NameTemplateAvatar[I]);
  for I := 0 to High(Ini.MorePlayers) do
    if (Ini.MorePlayers[I].Name <> '') then
      Zeile('vorlage'#9 + Feld(Ini.MorePlayers[I].Name) + #9 + Ini.MorePlayers[I].Avatar);
  for I := 1 to High(AvatarsList) do
    Zeile('gesicht'#9 + AvatarsMD5[I] + #9 + AvatarsList[I].GetAbsolutePath().ToUTF8());
  Zeile('listenende');
end;

procedure TUsdxPhone.SpielerSenden(Alles: boolean);
var
  I: integer;
  S, PName, Gesicht: UTF8String;
  C: TRGB;
  Geaendert: boolean;
begin
  Geaendert := false;
  for I := 0 to High(fSpieler) do
  begin
    C := GetPlayerColor(Ini.PlayerColor[I]);
    PName := Ini.Name[I];
    Gesicht := Ini.PlayerAvatar[I];
    // the cards of "Who sings?" count at once, a phone must not keep the place of somebody who was replaced
    if (Display.CurrentScreen = @ScreenName) then
      ScreenName.HandyStand(I, PName, Gesicht);
    S := IntToStr(I+1) + #9 + Feld(PName) + #9 + Gesicht + #9 +
      Format('#%.2x%.2x%.2x', [Round(EnsureRange(C.R, 0, 1) * 255), Round(EnsureRange(C.G, 0, 1) * 255), Round(EnsureRange(C.B, 0, 1) * 255)]);
    if (S <> fKandidat[I]) then
    begin
      fKandidat[I] := S;
      fKandidatZeit[I] := SDL_GetTicks;
    end;
    // not while a name is typed or the list is browsed
    if Alles or ((S <> fSpieler[I]) and (SDL_GetTicks - fKandidatZeit[I] >= 700)) then
    begin
      fSpieler[I] := S;
      Zeile('spieler'#9 + S);
      Geaendert := true;
    end;
  end;
  // the setting on the PC counts, while singing what the song (or party round) really uses
  if fImLied then
    I := PlayersPlay
  else
    I := UIni.IPlayersVals[Ini.Players];
  if (Display.CurrentScreen = @ScreenName) then
    I := ScreenName.HandyAnzahl();
  if Geaendert or (I <> fAnzahl) then
  begin
    fAnzahl := I;
    Zeile('anzahl'#9 + IntToStr(I)); // schliesst die Meldung ab
  end;
end;

procedure TUsdxPhone.NotenSenden;
var
  T, L, N, Spuren: integer;
  S, Texte: UTF8String;
begin
  fNotenLied := CurrentSong;
  // tolerance in halftones, same rule as in NewNote
  S := 'toleranz';
  for N := 0 to High(Platz) do
    if (ScreenSong.Mode = smNormal) or ((ScreenSong.Mode = smMedley) and not Party.bPartyGame) then
    begin
      if (N <= High(Player)) then
        S := S + #9 + IntToStr(2 - Player[N].Level)
      else
        S := S + #9'0';
    end
    else
      S := S + #9 + IntToStr(2 - Ini.Difficulty);
  Zeile(S);
  Spuren := 1;
  if CurrentSong.isDuet and (PlayersPlay <> 1) then
    Spuren := 2;
  S := '';
  Texte := '';
  for T := 0 to Min(Spuren, Length(CurrentSong.Tracks)) - 1 do
  begin
    S := S + #9;
    Texte := Texte + #9;
    for L := 0 to High(CurrentSong.Tracks[T].Lines) do
    begin
      // lyrics: lines and syllables in the order of the notes
      if (L > 0) then
        Texte := Texte + #30;
      for N := 0 to High(CurrentSong.Tracks[T].Lines[L].Notes) do
        with CurrentSong.Tracks[T].Lines[L].Notes[N] do
        begin
          // start and length in ms, tone, type
          S := S + IntToStr(Round(GetTimeFromBeat(StartBeat) * 1000)) + ',' + IntToStr(Round(Duration * 60000 / Max(1, CurrentSong.BPM))) + ',' +
            IntToStr(Tone) + ',' + IntToStr(Ord(NoteType)) + ';';
          Texte := Texte + StringReplace(StringReplace(Feld(Text), #30, ' ', [rfReplaceAll]), #31, ' ', [rfReplaceAll]) + #31;
        end;
    end;
  end;
  Zeile('texte' + Texte); // first, the phones get them together with the notes
  Zeile('noten' + S);
end;

procedure TUsdxPhone.LageSenden;
var
  S: UTF8String;
  I: integer;
begin
  if fImLied and (CurrentSong <> nil) then
  begin
    if ScreenSing.Paused then
      S := 'pause'
    else
      S := 'singen';
    S := S + #9 + Feld(CurrentSong.Artist) + #9 + Feld(CurrentSong.Title);
  end
  else
    S := 'menue'#9#9;
  if (S <> fLage) then
  begin
    fLage := S;
    Zeile('lage'#9 + S);
  end;

  // notes in advance and the position in the song, so that the phones can show what comes next
  if fImLied and (CurrentSong <> nil) then
  begin
    if (TObject(CurrentSong) <> fNotenLied) then
      NotenSenden;
    if not ScreenSing.Paused and (SDL_GetTicks() - fLiedZeit >= 200) then
    begin
      fLiedZeit := SDL_GetTicks();
      Zeile('zeit'#9 + IntToStr(Round(LyricsState.GetCurrentTime() * 1000)) + #9 + IntToStr(Ini.MicDelay));
    end;
  end;

  if fImLied and (SDL_GetTicks() - fPunkteZeit > 200) then
  begin
    fPunkteZeit := SDL_GetTicks();
    for I := 0 to Min(High(Player), High(Platz)) do
      if Platz[I].Aktiv and (Platz[I].Punkte <> Player[I].ScoreTotalInt) then
      begin
        Platz[I].Punkte := Player[I].ScoreTotalInt;
        Zeile('punkte'#9 + IntToStr(I+1) + #9 + IntToStr(Platz[I].Punkte) + #9'-1');
      end;
    for I := 0 to High(Platz) do
      if Platz[I].Aktiv and (Platz[I].Echo <> MicGuard.OnlyEcho(I)) then
      begin
        Platz[I].Echo := not Platz[I].Echo;
        Zeile('echo'#9 + IntToStr(I+1) + #9 + IntToStr(Ord(Platz[I].Echo)));
      end;
  end;
end;

// Name und Gesicht vom Telefon ins Spiel uebernehmen, sobald der Bildschirm es zulaesst
procedure TUsdxPhone.SpielerUebernehmen;
var
  I: integer;
  Neu: boolean;
begin
  if fImLied or assigned(Display.NextScreen) then
    Exit;
  Neu := false;
  for I := 0 to High(fWartend) do
  begin
    if not fWartend[I].Offen then
      Continue;
    if (Display.CurrentScreen = @ScreenName) then
    begin
      fWartend[I].Offen := false;
      ScreenName.HandySpieler(I, fWartend[I].Name, fWartend[I].Gesicht);
    end
    else if (Display.CurrentScreen = @ScreenSong) or (Display.CurrentScreen = @ScreenMain) then
    begin
      fWartend[I].Offen := false;
      if (I >= UIni.IPlayersVals[Ini.Players]) then
        Continue;
      if (Ini.Name[I] = fWartend[I].Name) and (Ini.PlayerAvatar[I] = fWartend[I].Gesicht) then
        Continue;
      Ini.Name[I] := fWartend[I].Name;
      Ini.PlayerAvatar[I] := fWartend[I].Gesicht;
      Neu := Neu or (I < PlayersPlay);
      Ini.SaveNames;
      Ini.SavePlayerAvatars;
    end;
  end;
  if Neu then
  begin
    // wie beim Verlassen der Spielerauswahl: Singbildschirm mit neuen Gesichtern aufbauen
    ScreenName.LoadPlayersFromIni;
    ScreenScore.Free;
    ScreenSing.Free;
    ScreenScore := TScreenScore.Create;
    ScreenSing  := TScreenSingController.Create;
  end;
end;

function TUsdxPhone.Aktiv(Spieler: integer): boolean;
begin
  Result := (Spieler >= 0) and (Spieler <= High(Platz)) and Platz[Spieler].Aktiv;
end;

function TUsdxPhone.Versatz(Spieler: integer): integer;
begin
  if fImLied and Aktiv(Spieler) then
    Result := Platz[Spieler].Versatz
  else
    Result := AudioInputProcessor.DelayOffset(Spieler);
end;

function TUsdxPhone.Fenster(Spieler: integer; Ziel: PSmallInt; Anzahl: integer): boolean;
var
  Ende: int64;
begin
  Result := fImLied and Aktiv(Spieler);
  if not Result then
    Exit;
  Ende := HandyJetzt() - int64(Platz[Spieler].Verzug) * HANDY_RATE div 1000;
  SDL_LockMutex(fSperre);
  try
    // Kurzer Aussetzer: lieber die letzten vorhandenen Werte als Stille
    if (Ende > Platz[Spieler].Ring.Hoch) and (Ende - Platz[Spieler].Ring.Hoch < HANDY_RATE * 80 div 1000) then
      Ende := Platz[Spieler].Ring.Hoch;
    if not Platz[Spieler].Ring.Lies(Ende, Ziel, Anzahl) then
      FillChar(Ziel^, Anzahl * SizeOf(smallint), 0);
  finally
    SDL_UnlockMutex(fSperre);
  end;
end;

function TUsdxPhone.TonAb(Spieler: integer; Start: int64; Anzahl: integer; out Werte: TWerte): boolean;
begin
  SetLength(Werte, Anzahl);
  SDL_LockMutex(fSperre);
  Result := Platz[Spieler].Ring.Lies(Start + Anzahl, @Werte[0], Anzahl);
  SDL_UnlockMutex(fSperre);
end;

procedure TUsdxPhone.LiedBeginnt;
var
  I: integer;
begin
  fImLied := true;
  fNotenLied := nil;
  MicGuard.SongStarts;
  for I := 0 to High(Platz) do
    Platz[I].Punkte := -1;
end;

procedure TUsdxPhone.LiedEndet;
begin
  if not fImLied then
    Exit;
  fPunkteZeit := 0;
  LageSenden; // letzte Punkte
  fImLied := false;
  MicGuard.SongEnds;
end;

procedure TUsdxPhone.TonMelden(Spieler, Beat, Soll, Ist: integer; Treffer: boolean);
begin
  if Aktiv(Spieler) then
    Zeile('ton'#9 + IntToStr(Spieler+1) + #9 + IntToStr(Soll) + #9 + IntToStr(Ist) + #9 + IntToStr(Ord(Treffer)) +
      #9 + IntToStr(Round(GetTimeFromBeat(Beat) * 1000)) + #9 + IntToStr(Round(60000 / Max(1, CurrentSong.BPM))));
end;

procedure TUsdxPhone.ZeileMelden(Spieler, Wertung: integer);
begin
  if Aktiv(Spieler) then
    Zeile('punkte'#9 + IntToStr(Spieler+1) + #9 + IntToStr(Player[Spieler].ScoreTotalInt) + #9 + IntToStr(Wertung));
end;

procedure TUsdxPhone.MessungMelden(Spieler: integer; const Stand: UTF8String);
begin
  Zeile('messung'#9 + IntToStr(Spieler+1) + #9 + Stand);
end;

// The helper matches the volume of the phones to that of the local mics while singing
procedure TUsdxPhone.FunkpegelMelden;
var
  I: integer;
begin
  if not fImLied or (SDL_GetTicks() - fPegelZeit < 100) then
    Exit;
  fPegelZeit := SDL_GetTicks();
  for I := 0 to Min(PlayersPlay, Length(Platz)) - 1 do
    if not Aktiv(I) then
      Zeile('funkpegel'#9 + IntToStr(I+1) + #9 + IntToStr(Round(AudioInputProcessor.Sound[I].MaxSampleVolume * 1000)));
end;

procedure TUsdxPhone.Justieren(Spieler, Ms: integer);
begin
  if not Aktiv(Spieler) then
    Exit;
  Platz[Spieler].Justage := EnsureRange(Ms, -HANDY_JUSTAGE, HANDY_JUSTAGE);
  Zeile('justage'#9 + IntToStr(Spieler+1) + #9 + IntToStr(Platz[Spieler].Justage));
end;

procedure TUsdxPhone.AbgleichMelden(Spieler, Korrektur: integer; const Quelle: UTF8String);
begin
  Zeile('abgleich'#9 + IntToStr(Spieler+1) + #9 + IntToStr(Korrektur) + #9 + Quelle);
end;

end.
