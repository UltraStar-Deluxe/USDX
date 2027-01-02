{* UltraStar Deluxe - Karaoke Game
 *
 * SPDX-License-Identifier: GPL-2.0-or-later
 *
 * UsdxPhone: Anzeige zum Verbinden der Telefone (Strg+H) und Laufzeitabgleich.
 *
 * Der Abgleich spielt kurze Toene ueber die Lautsprecher. Telefone und Funkmikrofone hoeren
 * dieselben Toene; der Unterschied ihrer Ankunftszeiten ist genau die Korrektur, die ein
 * Telefon gegenueber den Funkmikrofonen braucht. Lautsprecher und Receiver kuerzen sich heraus.
 *}

unit UHandyAnzeige;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UIni,
  UUsdxPhone,
  UMenu,
  UMusic;

const
  TOENE = 7;

type
  // Aufnahme eines Funkmikrofons waehrend des Abgleichs
  TFunkAufnahme = record
    Werte:  TWerte;
    Anzahl: integer;
    Rate:   double;
    Basis:  double; // Zeitpunkt des ersten Werts in s
    Block:  double; // Laenge eines Blocks in s
  end;

  TFokus = (foHandy, foMessen, foCode, foSchliessen);

  THandyAnzeige = class
    private
      fTon:       TAudioPlaybackStream;
      fLaeuft:    boolean;
      fNr:        integer;
      fNaechster: cardinal;
      fGespielt:  array[0..TOENE-1] of int64;
      fAnlauf:    array[0..TOENE-1] of double;  // ms until the tone left the mixer like a song does, -1 = not seen
      fAusgewertet: integer;
      fFunk:      array[0..HANDY_PLAETZE-1] of TFunkAufnahme;
      fHandyMs, fFunkMs: array[0..HANDY_PLAETZE-1, 0..TOENE-1] of double; // -1 = nicht gehoert
      fErgebnis:  UTF8String;
      fWahl:      integer;  // phone that the arrow keys adjust
      fNur:       integer;  // measure only this phone (it asked for it), -1 = all
      fZu:        cardinal; // close the panel at this time, 0 = stays open
      fSeit:      cardinal; // geoeffnet seit, fuer das Einblenden
      fFokus:     TFokus;   // what the keys work on (only the modern look)
      fVorschau:  boolean;  // song preview paused for the measurement

      procedure Mithoeren(Player: integer; Samples: PSmallInt; Count: integer; SampleRate: double);
      procedure Auswerten(Nr: integer);
      procedure Abschliessen;
      procedure VomTelefon(Spieler: integer);
      function  Zustand(I: integer): UTF8String;
      function  HasMic(Player: integer): boolean; // a local mic is assigned
      function  Plaetze: integer;               // players that can take part
      function  MicsUebernehmen: integer;
      function  Anlauf(Nr: integer): double;
      function  Gewaehlt(): integer; // selected phone, -1 = none connected
      procedure Waehlen(Richtung: integer);
      procedure Justieren(Platz, Ms: integer);
      procedure CodeUmschalten;
      procedure MusikAus;
      procedure MusikAn;
      procedure TasteModern(PressedKey: cardinal);
      procedure DrawModern;
      function  Pegel(Platz: integer): single;
      procedure Schreibe(X, Y, Groesse: single; const S: UTF8String; Hell: single = 1; MaxBreite: single = 0);
      function  GetCardFree: boolean;
    private
      Card: record X, Y, W, H: single; end; // W = 0: not shown
      CardX, CardY: integer;                // mouse
    public
      Visible: boolean;

      procedure Umschalten;
      procedure Einmessen; // opens the panel and measures at once, also without phones
      procedure Schliessen;
      procedure AbgleichStarten;
      procedure Takt;
      procedure Draw;
      function Telefone(): integer; // Zahl der verbundenen Telefone
      procedure ParseInput(PressedKey: cardinal);
      procedure ParseMouse(X, Y: integer);
      property Laeuft: boolean read fLaeuft;

      // card with the QR code in the top right corner, the same on all screens
      procedure DrawCard(Beside, Focus: boolean);
      procedure DrawCardOn(Screen: PMenu);
      function  CardShown: boolean;
      function  CardAt(X, Y: integer): boolean; // raster of 800 x 600
      // mouse in window pixels, true = the click opened the panel
      function  CardMouse(X, Y: integer; Click: boolean): boolean;
      property CardFree: boolean read GetCardFree; // there is a code to show
  end;

function HandyAnzeige(): THandyAnzeige;

// QR code, H high and square on the screen; returns the width, 0 = there is no code.
// Normally black on a bright area with margin. Light = only the modules in white, for dark glass.
function DrawPhoneCode(X, Y, H, A: single; Light: boolean = false): single;

// Laufzeit in s, nach der der Pruefton in den Werten (16 kHz) beginnt; -1 = nicht gefunden
function FindePruefton(const Werte: TWerte): double;

implementation

uses
  sdl2,
  Math,
  SysUtils,
  UCommon,
  UDisplay,
  ULanguage,
  ULog,
  UGraphic,
  UMaterial,
  UPaint,
  UStage,
  UPath,
  UPathUtils,
  URecord,
  URenderer,
  UText,
  UThemes,
  UNote;

const
  MESSRATE  = 16000;
  TON_WERTE = MESSRATE * 60 div 1000;  // 60 ms
  MESSWERTE = MESSRATE * 600 div 1000; // so lange wird nach jedem Ton gesucht
  ABSTAND   = 700;                     // ms zwischen den Toenen

  // Flaeche der Anzeige im Raster 800 x 600
  FX = 60; FY = 50; FW = 680; FH = 500;
  // Anordnung im Design Rampenlicht
  TX = 40; TY = 96; TW = 276; TH = 390;
  QR_H = 212;
  TASTE_Y = 506; TASTE_H = 46;
  ZU_X = 640; ZU_W = 114;
  // places and the adjustment row in them
  PX = 334; PW = 204; PH = 122; PDX = 216; PDY = 134;
  JX = 62; JY = 84; JW = 132; JH = 28; JT = 32;
  SCHRITT = 5; // ms per key press or click
  CODE_X = 334; CODE_W = 292; // switch for the code in the corner
  KNOPF_X = 90; KNOPF_Y = 498; KNOPF_W = 300; KNOPF_H = 34;

var
  Einzig: THandyAnzeige = nil;
  Muster: array of single;

function HandyAnzeige(): THandyAnzeige;
begin
  if (Einzig = nil) then
    Einzig := THandyAnzeige.Create;
  Result := Einzig;
end;

// Pruefton: von 1500 auf 6000 Hz steigend, weich ein- und ausgeblendet (wie abgleich.wav)
procedure MusterBauen;
var
  I: integer;
  T, E: double;
begin
  SetLength(Muster, TON_WERTE);
  E := 0;
  for I := 0 to TON_WERTE-1 do
  begin
    T := I / MESSRATE;
    Muster[I] := Sin(2*Pi * (1500*T + (6000-1500) / (2*0.06) * T*T)) * (0.5 - 0.5*Cos(2*Pi * I / TON_WERTE));
    E := E + Sqr(Muster[I]);
  end;
  for I := 0 to TON_WERTE-1 do
    Muster[I] := Muster[I] / Sqrt(E);
end;

function FindePruefton(const Werte: TWerte): double;
var
  L, I, Letzte: integer;
  C, Bestes, Energie: double;
  Treffer: array of single;
begin
  Result := -1;
  if (Length(Muster) = 0) then
    MusterBauen;
  Letzte := Length(Werte) - TON_WERTE;
  if (Letzte < 1) then
    Exit;
  SetLength(Treffer, Letzte + 1);

  Energie := 0;
  for I := 0 to TON_WERTE-1 do
    Energie := Energie + Sqr(1.0 * Werte[I]);
  Bestes := 0;
  for L := 0 to Letzte do
  begin
    C := 0;
    for I := 0 to TON_WERTE-1 do
      C := C + Werte[L+I] * Muster[I];
    // Aehnlichkeit 0..1, unabhaengig von der Lautstaerke; sehr leise Stellen zaehlen nicht
    Treffer[L] := Abs(C) / Sqrt(Energie + 1e4);
    Bestes := Max(Bestes, Treffer[L]);
    if (L < Letzte) then
      Energie := Max(0, Energie - Sqr(1.0 * Werte[L]) + Sqr(1.0 * Werte[L+TON_WERTE]));
  end;
  if (Bestes < 0.3) then
    Exit;

  // Der direkte Schall kommt zuerst, Echos des Raums koennen staerker sein
  for L := 0 to Letzte do
    if (Treffer[L] >= 0.7 * Bestes) then
    begin
      I := L;
      while (I < Letzte) and (Treffer[I+1] > Treffer[I]) do
        Inc(I);
      Exit(I / MESSRATE);
    end;
end;

procedure THandyAnzeige.Mithoeren(Player: integer; Samples: PSmallInt; Count: integer; SampleRate: double);
var
  I: integer;
begin
  if (Player > High(fFunk)) then
    Exit;
  with fFunk[Player] do
  begin
    if (Rate = 0) then
    begin
      Rate := SampleRate;
      Basis := MaxDouble;
    end;
    if (Anzahl + Count > Length(Werte)) then
      Exit;
    for I := 0 to Count-1 do
    begin
      Werte[Anzahl + I] := Samples^;
      Inc(Samples);
    end;
    // puenktlichster Block bestimmt die Zeitlage, spaetere wurden nur aufgehalten
    Basis := Min(Basis, HandyJetzt() / HANDY_RATE - (Anzahl + Count) / Rate);
    Block := Count / Rate;
    Inc(Anzahl, Count);
  end;
end;

// The measurement needs silence: in the song selection the preview plays instead of the menu music
procedure THandyAnzeige.MusikAus;
begin
  SoundLib.PauseBgMusic;
  fVorschau := (Display.CurrentScreen = @ScreenSong) and not AudioPlayback.Finished and (AudioPlayback.Position > 0);
  if fVorschau then
    AudioPlayback.Pause;
end;

procedure THandyAnzeige.MusikAn;
begin
  if (Display.CurrentScreen = @ScreenOptionsRecord) then
    // it is silent there anyway
  else if (Display.CurrentScreen <> @ScreenSong) then
    SoundLib.StartBgMusic
  else if fVorschau then
    AudioPlayback.Play;
  fVorschau := false;
end;

procedure THandyAnzeige.AbgleichStarten;
var
  I, N, Handys: integer;
  P: IPath;
begin
  if fLaeuft then
    Exit;
  Handys := 0;
  for I := 0 to High(UsdxPhone.Platz) do
    if UsdxPhone.Aktiv(I) or HasMic(I) then
      Inc(Handys);
  if (Handys = 0) then
  begin
    fErgebnis := Language.Translate('HANDY_CAL_NO_PHONE');
    Exit;
  end;

  if not assigned(fTon) then
  begin
    P := SoundPath.Append('abgleich.wav'); // also without the helper for phones
    if not P.IsFile and (UsdxPhone.Ordner() <> nil) then
      P := IPath(UsdxPhone.Ordner()).Append('abgleich.wav');
    if P.IsFile() then
      fTon := AudioPlayback.OpenSound(P);
  end;
  if not assigned(fTon) then
  begin
    fErgebnis := Language.Translate('HANDY_CAL_NO_SOUND');
    Exit;
  end;

  MusikAus;
  for I := 0 to High(fFunk) do
  begin
    SetLength(fFunk[I].Werte, 96000 * 9);
    fFunk[I].Anzahl := 0;
    fFunk[I].Rate := 0;
    for N := 0 to TOENE-1 do
    begin
      fHandyMs[I, N] := -1;
      fFunkMs[I, N] := -1;
    end;
  end;
  CaptureListener := Mithoeren;
  // alle zugewiesenen Mikrofone oeffnen, auch wenn noch keine Spielerzahl gewaehlt ist
  N := PlayersPlay;
  PlayersPlay := HANDY_PLAETZE;
  AudioInput.CaptureStart;
  PlayersPlay := N;
  fNr := 0;
  fNur := -1;
  fZu := 0;
  fAusgewertet := 0;
  fNaechster := SDL_GetTicks() + 700;
  fErgebnis := '';
  fLaeuft := true;
end;

// A phone wants to measure its own delay: show the panel, measure, close it again
procedure THandyAnzeige.VomTelefon(Spieler: integer);
var
  Offen: boolean;
begin
  if fLaeuft then
    UsdxPhone.MessungMelden(Spieler, 'besetzt')
  else if UsdxPhone.ImLied or assigned(Display.NextScreen) or
          ((Display.CurrentScreen <> @ScreenMain) and (Display.CurrentScreen <> @ScreenName) and
           (Display.CurrentScreen <> @ScreenSong)) then
    UsdxPhone.MessungMelden(Spieler, 'menue')
  else
  begin
    Offen := Visible and (fZu = 0);
    if not Visible then
      fSeit := SDL_GetTicks();
    Visible := true;
    AbgleichStarten;
    fZu := 0;
    if fLaeuft then
    begin
      fNur := Spieler;
      fWahl := Spieler;
      if not Offen then
        fZu := High(cardinal); // set when the measurement is done
      UsdxPhone.MessungMelden(Spieler, 'laeuft');
    end
    else
      UsdxPhone.MessungMelden(Spieler, 'ton');
  end;
end;

procedure THandyAnzeige.Takt;
var
  P: integer;
begin
  P := UsdxPhone.Messwunsch;
  UsdxPhone.Messwunsch := -1;
  if (P >= 0) then
    VomTelefon(P);
  if Visible and not fLaeuft and (fZu <> 0) and (SDL_GetTicks() > fZu) then
    Schliessen;
  if not fLaeuft then
    Exit;
  if (fNr < TOENE) and (SDL_GetTicks() >= fNaechster) then
  begin
    fTon.Volume := 1;
    fGespielt[fNr] := HandyJetzt();
    fAnlauf[fNr] := -1;
    AudioPlayback.PlaySound(fTon);
    Inc(fNr);
    fNaechster := SDL_GetTicks() + ABSTAND;
  end;
  // The position of a stream leaves out what is still in the buffer of the sound card. The songs are
  // timed by it, so the delay has to count from there on and not from the call of PlaySound.
  if (fNr > 0) and (fAnlauf[fNr-1] < 0) then
    if (fTon.Position > 0.005) and (fTon.Status = ssPlaying) then
      fAnlauf[fNr-1] := Max(0, (HandyJetzt() - fGespielt[fNr-1]) * 1000 / HANDY_RATE - fTon.Position * 1000);
  // auswerten, sobald auch verspaetete Pakete da sind
  if (fAusgewertet < fNr) and (HandyJetzt() - fGespielt[fAusgewertet] > HANDY_RATE * 1100 div 1000) then
  begin
    Auswerten(fAusgewertet);
    Inc(fAusgewertet);
    if (fAusgewertet = TOENE) then
      Abschliessen;
  end;
end;

procedure THandyAnzeige.Auswerten(Nr: integer);
var
  P, I, K: integer;
  Roh, W: TWerte;
  Pos, D: double;
begin
  SetLength(W, MESSWERTE);
  for P := 0 to High(fFunk) do
  begin
    if UsdxPhone.Aktiv(P) and UsdxPhone.TonAb(P, fGespielt[Nr], MESSWERTE * 3, Roh) then
    begin
      for I := 0 to MESSWERTE-1 do
        W[I] := (Roh[3*I] + Roh[3*I+1] + Roh[3*I+2]) div 3;
      D := FindePruefton(W);
      if (D >= 0) then
        fHandyMs[P, Nr] := D * 1000;
    end;

    with fFunk[P] do
      if (Rate > 0) then
      begin
        for I := 0 to MESSWERTE-1 do
        begin
          Pos := (fGespielt[Nr] / HANDY_RATE + I / MESSRATE - Basis) * Rate;
          K := Floor(Pos);
          if (K >= 1) and (K + 1 < Anzahl) then
            W[I] := Round(((1 - (Pos-K)) * Werte[K] + (Pos-K) * Werte[K+1] + 0.5 * (Werte[K-1] + Werte[K])) / 2)
          else
            W[I] := 0;
        end;
        D := FindePruefton(W);
        // Das Spiel sieht den neuesten Block im Mittel erst nach seiner halben Laenge
        if (D >= 0) then
          fFunkMs[P, Nr] := (D + Block / 2) * 1000;
      end;
  end;
end;

// Median; -1000 bei weniger als drei Werten oder zu grosser Streuung
function Mitte(var A: array of double; N: integer; Streuung: double): double;
var
  I, J: integer;
  T: double;
begin
  Result := -1000;
  if (N < 3) then
    Exit;
  for I := 1 to N-1 do
    for J := I downto 1 do
      if (A[J] < A[J-1]) then
      begin
        T := A[J]; A[J] := A[J-1]; A[J-1] := T;
      end;
  if (A[(3*N) div 4] - A[N div 4] > Streuung) then
    Exit;
  if Odd(N) then
    Result := A[N div 2]
  else
    Result := (A[N div 2] + A[N div 2 - 1]) / 2;
end;

function THandyAnzeige.Anlauf(Nr: integer): double;
var
  I, N: integer;
begin
  Result := fAnlauf[Nr];
  if (Result >= 0) then
    Exit;
  Result := 0;
  N := 0;
  for I := 0 to TOENE - 1 do
    if (fAnlauf[I] >= 0) then
    begin
      Result := Result + fAnlauf[I];
      Inc(N);
    end;
  Result := Result / Max(1, N);
end;

function THandyAnzeige.Plaetze: integer;
begin
  if UsdxPhone.Vorhanden() then
    Result := UsdxPhone.Anzahl
  else
    Result := HANDY_PLAETZE;
end;

function THandyAnzeige.HasMic(Player: integer): boolean;
var
  D, K: integer;
begin
  Result := false;
  for D := 0 to High(AudioInputProcessor.DeviceList) do
    with Ini.InputDeviceConfig[AudioInputProcessor.DeviceList[D].CfgIndex] do
      for K := 0 to High(ChannelToPlayerMap) do
        if (ChannelToPlayerMap[K] = Player + 1) then
          Exit(true);
end;

{ Delay of the local mics: from the tone in the game to the sample in the game, plus half of the
  window of the pitch detection. One value per device, because the channels of an adapter with two
  mics (SingStar) come together. The first device sets the common delay, the others differ from it. }
function THandyAnzeige.MicsUebernehmen: integer;
var
  D, K, P, Q, N, Erstes: integer;
  A: array[0..TOENE * 2 - 1] of double;
  Gesamt: array of double;
  Neu, Alt: integer;
begin
  Result := 0;
  SetLength(Gesamt, Length(AudioInputProcessor.DeviceList));
  Erstes := -1;
  for D := 0 to High(Gesamt) do
  begin
    Gesamt[D] := -1000;
    N := 0;
    with Ini.InputDeviceConfig[AudioInputProcessor.DeviceList[D].CfgIndex] do
      for K := 0 to High(ChannelToPlayerMap) do
      begin
        P := ChannelToPlayerMap[K] - 1;
        if (P < 0) or (P > High(fFunkMs)) then
          Continue;
        for Q := 0 to TOENE - 1 do
          if (fFunkMs[P, Q] >= 0) and (N <= High(A)) then
          begin
            A[N] := fFunkMs[P, Q] + 43 - Anlauf(Q) - Ini.AVDelay;
            Inc(N);
          end;
      end;
    Gesamt[D] := Mitte(A, N, 50);
    if (Gesamt[D] < 20) or (Gesamt[D] > 600) then
      Gesamt[D] := -1000;
    if (Gesamt[D] > 0) then
    begin
      Inc(Result);
      if (Erstes < 0) then
        Erstes := D;
    end;
  end;
  if (Erstes < 0) then
    Exit;

  Alt := Ini.MicDelay;
  Neu := Round(Gesamt[Erstes]);
  for D := 0 to High(Gesamt) do
    with Ini.InputDeviceConfig[AudioInputProcessor.DeviceList[D].CfgIndex] do
      if (Gesamt[D] > 0) then
        Offset := Round(Gesamt[D]) - Neu
      else
        Offset := EnsureRange(Offset + Alt - Neu, -300, 300); // not heard, stays as it was
  Ini.MicDelay := Neu;
  Ini.SaveMicLevels;
  if (Neu <> Alt) then
    UsdxPhone.MicDelayMoved(Neu - Alt);
  Log.LogStatus(Format('Mikrofone eingemessen: %d ms (bisher %d)', [Neu, Alt]), 'UsdxPhone');
end;

procedure THandyAnzeige.Abschliessen;
var
  P, Q, N, Zahl, Fehlt: integer;
  A: array[0..TOENE * HANDY_PLAETZE - 1] of double;
  Korrektur: double;
  MitFunk: boolean;
begin
  fLaeuft := false;
  AudioInput.CaptureStop;
  CaptureListener := nil;
  MusikAn;

  // Rohwerte ins Protokoll, sie helfen bei der Fehlersuche
  for P := 0 to High(fFunk) do
    if (fFunk[P].Rate > 0) then
      Log.LogStatus(Format('Funkmikrofon P%d: %d Werte, %.0f Hz, Beginn %.3f s nach dem ersten Ton', [P+1, fFunk[P].Anzahl, fFunk[P].Rate,
        fFunk[P].Basis - fGespielt[0] / HANDY_RATE]), 'UsdxPhone');
  for P := 0 to High(fHandyMs) do
    for Q := 0 to TOENE-1 do
      if (fHandyMs[P, Q] >= 0) or (fFunkMs[P, Q] >= 0) then
        Log.LogStatus(Format('Ton %d, P%d: Handy %.1f ms, Funk %.1f ms', [Q+1, P+1, fHandyMs[P, Q], fFunkMs[P, Q]]), 'UsdxPhone');

  Zahl := 0;
  Fehlt := 0;
  if (fNur < 0) then
    Zahl := MicsUebernehmen;
  for P := 0 to High(fHandyMs) do
  begin
    if not UsdxPhone.Aktiv(P) or ((fNur >= 0) and (P <> fNur)) then
      Continue;
    // Unterschied zum Funkmikrofon je Ton, das kuerzt Schwankungen der Wiedergabe heraus
    N := 0;
    for Q := 0 to High(fFunkMs) * TOENE + TOENE - 1 do
      if (fHandyMs[P, Q mod TOENE] >= 0) and (fFunkMs[Q div TOENE, Q mod TOENE] >= 0) then
      begin
        A[N] := fHandyMs[P, Q mod TOENE] - fFunkMs[Q div TOENE, Q mod TOENE] + AudioInputProcessor.DelayOffset(Q div TOENE);
        Inc(N);
      end;
    MitFunk := (N >= 3);
    if MitFunk then
      Korrektur := Mitte(A, N, 15)
    else
    begin
      // ohne Funkmikrofon: gesamte Laufzeit plus halbe Fensterlaenge der Tonerkennung
      N := 0;
      for Q := 0 to TOENE-1 do
        if (fHandyMs[P, Q] >= 0) then
        begin
          A[N] := fHandyMs[P, Q] + 43 - Anlauf(Q) - Ini.AVDelay - Ini.MicDelay;
          Inc(N);
        end;
      Korrektur := Mitte(A, N, 50); // hier bleibt das Schwanken der Wiedergabe enthalten
    end;
    if (Abs(Korrektur) > 450) then
    begin
      Inc(Fehlt);
      Continue;
    end;
    if MitFunk then
      UsdxPhone.AbgleichMelden(P, Round(Korrektur), 'funk')
    else
      UsdxPhone.AbgleichMelden(P, Round(Korrektur), 'lautsprecher');
    Inc(Zahl);
    Log.LogStatus(Format('Abgleich P%d: %.1f ms aus %d Toenen', [P+1, Korrektur, N]), 'UsdxPhone');
  end;

  if (fNur >= 0) then
  begin
    if (Zahl > 0) then
      UsdxPhone.MessungMelden(fNur, 'fertig')
    else
      UsdxPhone.MessungMelden(fNur, 'fehl');
    if (fZu <> 0) then
      fZu := SDL_GetTicks() + 3500;
  end;

  if (Fehlt = 0) and (Zahl > 0) then
    fErgebnis := Language.Translate('HANDY_CAL_DONE')
  else if (Zahl = 0) then
    fErgebnis := Language.Translate('HANDY_CAL_FAILED')
  else
    fErgebnis := Language.Translate('HANDY_CAL_PARTLY');
end;

procedure THandyAnzeige.Umschalten;
begin
  if Visible then
    Schliessen
  else if UsdxPhone.Vorhanden() and not UsdxPhone.ImLied then
  begin
    Visible := true;
    fSeit := SDL_GetTicks();
    fErgebnis := '';
    fFokus := foMessen;
  end
  else if not UsdxPhone.Vorhanden() then
    ScreenPopupInfo.ShowPopup(Language.Translate('HANDY_MISSING'));
end;

procedure THandyAnzeige.Einmessen;
begin
  if fLaeuft or UsdxPhone.ImLied then
    Exit;
  Visible := true;
  fSeit := SDL_GetTicks();
  fErgebnis := '';
  fFokus := foMessen;
  AbgleichStarten;
end;

procedure THandyAnzeige.Schliessen;
begin
  Visible := false;
  fZu := 0;
  if fLaeuft then
  begin
    if (fNur >= 0) then
      UsdxPhone.MessungMelden(fNur, 'abbruch');
    fLaeuft := false;
    AudioInput.CaptureStop;
    CaptureListener := nil;
    MusikAn;
  end;
end;

function THandyAnzeige.Gewaehlt(): integer;
begin
  Result := fWahl;
  if not UsdxPhone.Aktiv(Result) then
  begin
    Result := High(UsdxPhone.Platz);
    while (Result >= 0) and not UsdxPhone.Aktiv(Result) do
      Dec(Result);
  end;
end;

procedure THandyAnzeige.Waehlen(Richtung: integer);
var
  I, N: integer;
begin
  N := Length(UsdxPhone.Platz);
  fWahl := Gewaehlt();
  if (fWahl < 0) then
    Exit;
  for I := 1 to N do
  begin
    fWahl := (fWahl + Richtung + N) mod N;
    if UsdxPhone.Aktiv(fWahl) then
      Exit;
  end;
end;

procedure THandyAnzeige.CodeUmschalten;
begin
  Ini.PhoneCard := 1 - Ini.PhoneCard;
  Ini.SaveMicLevels;
end;

procedure THandyAnzeige.Justieren(Platz, Ms: integer);
begin
  if fLaeuft or not UsdxPhone.Aktiv(Platz) then
    Exit;
  fWahl := Platz;
  UsdxPhone.Justieren(Platz, UsdxPhone.Platz[Platz].Justage + Ms);
end;

{ Modern look: up and down walk through the phones and the row of buttons below them,
  left and right adjust the phone or change the button, enter presses it }
procedure THandyAnzeige.TasteModern(PressedKey: cardinal);
var
  First, Last, I: integer;
begin
  First := -1;
  Last := -1;
  for I := 0 to High(UsdxPhone.Platz) do
    if UsdxPhone.Aktiv(I) then
    begin
      if (First < 0) then
        First := I;
      Last := I;
    end;
  if (First < 0) and (fFokus = foHandy) then
    fFokus := foMessen; // the phone is gone

  case PressedKey of
    SDLK_RETURN, SDLK_KP_ENTER:
      if (fFokus = foSchliessen) then
        Schliessen
      else if (fFokus = foCode) then
        CodeUmschalten
      else
        AbgleichStarten;
    SDLK_UP, SDLK_DOWN:
      if (First < 0) then
        // only the buttons are there
      else if (fFokus <> foHandy) then
      begin
        fFokus := foHandy;
        if (PressedKey = SDLK_UP) then
          fWahl := Last
        else
          fWahl := First;
      end
      else if ((PressedKey = SDLK_UP) and (Gewaehlt() = First)) or ((PressedKey = SDLK_DOWN) and (Gewaehlt() = Last)) then
        fFokus := foMessen
      else if (PressedKey = SDLK_UP) then
        Waehlen(-1)
      else
        Waehlen(1);
    SDLK_LEFT:
      if (fFokus = foHandy) then
        Justieren(Gewaehlt(), -SCHRITT)
      else if (fFokus > foMessen) then
      begin
        Dec(fFokus);
        if (fFokus = foCode) and not UsdxPhone.Vorhanden() then
          Dec(fFokus);
      end;
    SDLK_RIGHT:
      if (fFokus = foHandy) then
        Justieren(Gewaehlt(), SCHRITT)
      else if (fFokus < foSchliessen) then
      begin
        Inc(fFokus);
        if (fFokus = foCode) and not UsdxPhone.Vorhanden() then
          Inc(fFokus);
      end;
  end;
end;

procedure THandyAnzeige.ParseInput(PressedKey: cardinal);
begin
  if MaterialsActive then
    case PressedKey of
      SDLK_RETURN, SDLK_KP_ENTER, SDLK_UP, SDLK_DOWN, SDLK_LEFT, SDLK_RIGHT:
      begin
        TasteModern(PressedKey);
        Exit;
      end;
    end;
  case PressedKey of
    SDLK_ESCAPE, SDLK_BACKSPACE, SDLK_H:
      Schliessen;
    SDLK_RETURN, SDLK_A:
      AbgleichStarten;
    SDLK_UP:
      Waehlen(-1);
    SDLK_DOWN:
      Waehlen(1);
    SDLK_LEFT, SDLK_MINUS, SDLK_KP_MINUS:
      Justieren(Gewaehlt(), -SCHRITT);
    SDLK_RIGHT, SDLK_PLUS, SDLK_KP_PLUS:
      Justieren(Gewaehlt(), SCHRITT);
  end;
end;

procedure THandyAnzeige.ParseMouse(X, Y: integer);
var
  I, KX, KY: integer;
begin
  X := Round(X / (ScreenW / Screens) * RenderW) mod RenderW;
  Y := Round(Y / ScreenH * RenderH);
  if MaterialsActive then
  begin
    if (Y >= TASTE_Y) and (Y <= TASTE_Y + TASTE_H) then
      if (X >= TX) and (X <= TX + TW) then
        AbgleichStarten
      else if UsdxPhone.Vorhanden() and (X >= CODE_X) and (X <= CODE_X + CODE_W) then
        CodeUmschalten
      else if (X >= ZU_X) and (X <= ZU_X + ZU_W) then
        Schliessen;
    for I := 0 to High(UsdxPhone.Platz) do
    begin
      KX := X - PX - (I mod 2) * PDX;
      KY := Y - TY - (I div 2) * PDY;
      if UsdxPhone.Aktiv(I) and (KX >= 0) and (KX <= PW) and (KY >= 0) and (KY <= PH) then
      begin
        fWahl := I;
        fFokus := foHandy;
        if (KY >= JY - 4) and (KX >= JX - 4) and (KX <= JX + JT + 4) then
          Justieren(I, -SCHRITT)
        else if (KY >= JY - 4) and (KX >= JX + JW - JT - 4) then
          Justieren(I, SCHRITT);
      end;
    end;
    Exit;
  end;
  if (X >= KNOPF_X) and (X <= KNOPF_X + KNOPF_W) and (Y >= KNOPF_Y) and (Y <= KNOPF_Y + KNOPF_H) then
    AbgleichStarten
  else if (X < FX) or (X > FX + FW) or (Y < FY) or (Y > FY + FH) then
    Schliessen;
end;

procedure THandyAnzeige.Schreibe(X, Y, Groesse: single; const S: UTF8String; Hell, MaxBreite: single);
var
  B: single;
begin
  SetFontSize(Groesse);
  if (MaxBreite > 0) then
  begin
    B := TextWidth(S);
    if (B > MaxBreite) then
      SetFontSize(Groesse * MaxBreite / B);
  end;
  SetFontPos(X, Y);
  SetFontColor(Hell, Hell, Hell, 1);
  PrintText(S);
end;

function MitZeichen(Ms: integer): UTF8String;
begin
  Result := IntToStr(Ms) + ' ms';
  if (Ms > 0) then
    Result := '+' + Result;
end;

// What is really set for this phone: measured (or estimated) delay against the radio microphone plus
// the adjustment by hand. The time to wait for the Wi-Fi changes by itself and is not part of it.
function Latenz(I: integer): integer;
begin
  Result := UsdxPhone.Platz[I].Versatz - UsdxPhone.Platz[I].Verzug;
end;

function THandyAnzeige.Zustand(I: integer): UTF8String;
begin
  with UsdxPhone.Platz[I] do
    if Aktiv then
    begin
      if Gemessen then
        Result := Language.Translate('HANDY_STATE_MEASURED')
      else
        Result := Language.Translate('HANDY_STATE_ESTIMATED');
      if (Justage > 0) then
        Result := Result + ' +' + IntToStr(Justage)
      else if (Justage < 0) then
        Result := Result + ' ' + IntToStr(Justage);
      Result := Result + Format(Language.Translate('HANDY_STATE_WIFI'), [Verzug]);
      if not MaterialsActive then
        Result := MitZeichen(Latenz(I)) + ' ' + Result;
      Exit;
    end;
  if (I >= Plaetze()) then
    Exit(Language.Translate('HANDY_STATE_OFF'));
  if not HasMic(I) then
    Exit(Language.Translate('HANDY_STATE_FREE'));
  Result := Language.Translate('HANDY_STATE_MIC') + Format(', %d ms', [Ini.MicDelay + AudioInputProcessor.DelayOffset(I)]);
end;

procedure THandyAnzeige.Draw;
var
  I, J, N: integer;
  G, B, X, Y: single;
  Liste: TQuadList;
  Zahl: integer;
  C: TRGB;
  S: UTF8String;

  procedure Kasten(KX, KY, KW, KH, R, Gr, B, A: single);
  begin
    if (Zahl > High(Liste)) then
      SetLength(Liste, Length(Liste) * 2 + 16);
    with Liste[Zahl] do
    begin
      X := KX; Y := KY; W := KW; H := KH; Z := 0;
      Gradient := gdNone;
      ColR := R; ColG := Gr; ColB := B; Alpha := A;
    end;
    Inc(Zahl);
  end;

begin
  if MaterialsActive then
  begin
    DrawModern;
    Exit;
  end;
  Renderer.ClearFrameBuffer(CLEAR_DEPTH);
  Zahl := 0;
  Kasten(0, 0, 800, 600, 0, 0, 0, 0.55);
  Kasten(FX, FY, FW, FH, 0.08, 0.10, 0.12, 0.97);

  // QR-Code mit weissem Rand; dunkle Module zeilenweise zusammengefasst
  N := Length(UsdxPhone.QR);
  if (N > 0) then
  begin
    // Module muessen auf dem Schirm quadratisch sein, das Raster 800 x 600 ist es nicht
    G := 200 / (N + 8);
    B := G * (ScreenH / RenderH) / (ScreenW / Screens / RenderW);
    Kasten(90, 118, B * (N + 8), G * (N + 8), 1, 1, 1, 1);
    for I := 0 to N-1 do
    begin
      J := 1;
      while (J <= N) do
      begin
        if (UsdxPhone.QR[I][J] = '1') then
        begin
          X := J - 1;
          while (J < N) and (UsdxPhone.QR[I][J+1] = '1') do
            Inc(J);
          Kasten(90 + (X + 4) * B, 118 + (I + 4) * G, (J - X) * B, G, 0, 0, 0, 1);
        end;
        Inc(J);
      end;
    end;
  end;

  // Plaetze
  for I := 0 to High(UsdxPhone.Platz) do
  begin
    C := GetPlayerColor(Ini.PlayerColor[I]);
    if (I = Gewaehlt()) then
      Kasten(86 + (I div 3) * 320, 352 + (I mod 3) * 42, 42, 40, 1, 1, 1, 1);
    Kasten(90 + (I div 3) * 320, 356 + (I mod 3) * 42, 34, 32, C.R, C.G, C.B, 1);
  end;

  if fLaeuft then
  begin
    Kasten(KNOPF_X, KNOPF_Y, KNOPF_W, KNOPF_H, 0.20, 0.24, 0.28, 1);
    Kasten(KNOPF_X, KNOPF_Y, KNOPF_W * fAusgewertet / TOENE, KNOPF_H, 0.89, 0.34, 0.18, 1);
  end
  else
    Kasten(KNOPF_X, KNOPF_Y, KNOPF_W, KNOPF_H, 0.89, 0.34, 0.18, 1);

  SetLength(Liste, Zahl);
  Renderer.DrawQuads(Liste);

  SetFont(0, 0);
  SetFontItalic(false);
  SetFontReflection(false, 0);
  if UsdxPhone.Vorhanden() then
    Schreibe(90, 66, 30, Language.Translate('HANDY_TITLE'))
  else
    Schreibe(90, 66, 30, Language.Translate('SING_OPTIONS_RECORD_MEASURE'));

  X := 310 - IfThen(ScreenW / Screens / ScreenH > 1.5, 30, 0);
  if not UsdxPhone.Vorhanden() then
    Schreibe(90, 122, 21, Language.Translate('HANDY_CAL_HINT'), 1, 600)
  else if (UsdxPhone.Fehler <> '') then
  begin
    Schreibe(X, 122, 21, Language.Translate('HANDY_ERROR'), 1, 400);
    Schreibe(X, 152, 18, UsdxPhone.Fehler, 0.8, 400);
  end
  else if (N = 0) then
    Schreibe(X, 122, 21, Language.Translate('HANDY_NO_NETWORK'), 1, 400)
  else
  begin
    Schreibe(X, 122, 21, Language.Translate('HANDY_STEP1'), 1, 400);
    Schreibe(X, 152, 21, Language.Translate('HANDY_STEP2'), 1, 400);
    Schreibe(X, 194, 18, Language.Translate('HANDY_ADDRESS'), 0.7, 400);
    Schreibe(X, 214, 34, UsdxPhone.Adresse, 1, 400);
    if (UsdxPhone.Pin <> '') then
      Schreibe(X, 256, 24, 'PIN ' + UsdxPhone.Pin);
    Schreibe(X, 288, 18, Language.Translate('HANDY_WARNING'), 0.7, 400);
  end;

  for I := 0 to High(UsdxPhone.Platz) do
  begin
    X := 90 + (I div 3) * 320;
    Y := 356 + (I mod 3) * 42;
    SetFontSize(22);
    SetFontPos(X + 17 - TextWidth(IntToStr(I+1)) / 2, Y + 4);
    SetFontColor(0, 0, 0, 1);
    PrintText(IntToStr(I+1));
    if UsdxPhone.Aktiv(I) then
      S := UsdxPhone.Platz[I].Name
    else
      S := Ini.Name[I];
    Schreibe(X + 44, Y - 2, 21, S, IfThen(UsdxPhone.Aktiv(I), 1, 0.6), 250);
    Schreibe(X + 44, Y + 17, 15, Zustand(I), IfThen(UsdxPhone.Aktiv(I), 0.85, 0.6), 250);
  end;

  if fLaeuft then
    S := Language.Translate('HANDY_CAL_RUNNING')
  else
    S := Language.Translate('HANDY_CAL_BUTTON');
  Schreibe(KNOPF_X + 14, KNOPF_Y + 6, 20, S, 1, KNOPF_W - 28);
  if (fErgebnis <> '') then
    S := fErgebnis
  else
    S := Language.Translate('HANDY_CAL_HINT');
  Schreibe(KNOPF_X + KNOPF_W + 16, KNOPF_Y + 8, 17, S, 0.85, 316);
end;

function THandyAnzeige.GetCardFree: boolean;
begin
  Result := MaterialsActive and (Ini.PhoneCard = 1) and UsdxPhone.Vorhanden() and (Length(UsdxPhone.QR) > 0) and (UsdxPhone.Fehler = '');
end;

{ A phone can join at any time, a click shows the panel with the large code.
  Beside = low card with the caption beside the code, Focus = selected by the keys }
procedure THandyAnzeige.DrawCard(Beside, Focus: boolean);
const
  RIGHT_EDGE = 796;
  TOP_EDGE   = 5;
  PAD        = 6;
  FREE_W     = 76; // width, the covers of the roulettes stay left of it
var
  Code, W, H, X, Lit, CW, NW, CX: single;
  Caption, Number: UTF8String;
  Color: TInk;
begin
  Card.W := 0;
  if not CardFree then
    Exit;
  Caption := Language.Translate('HANDY_SHORT') + ':';
  Number := IntToStr(Telefone);
  Color := INK_GOLD;
  if Telefone = 0 then
    Color := INK_SOFT;

  if Beside then
  begin
    Code := 64;
    H := Code + 2 * PAD;
    W := Square(H) + 84;
  end
  else
  begin
    Code := Min(104, FREE_W / Square(1) - 2 * PAD);
    H := Code + 2 * PAD + 17;
    W := Square(Code + 2 * PAD);
  end;
  X := RIGHT_EDGE - W;
  Card.X := X;
  Card.Y := TOP_EDGE;
  Card.W := W;
  Card.H := H;
  Lit := Ord(Focus or CardAt(CardX, CardY));

  PaintBegin;
  if Lit > 0 then
    Shine(X, TOP_EDGE, W, H, INK_ACCENT, 0.7, 12, 12);
  Glass(X, TOP_EDGE, W, H, Blend(INK_GLASS, INK_ACCENT, 0.25 * Lit), 0.12 * Lit, 12, 1);
  DrawPhoneCode(RIGHT_EDGE - Square(Code + PAD), TOP_EDGE + PAD, Code, 1, true);

  // the number of connected phones stands out
  CW := WriteWidth(15, Caption, true);
  NW := WriteWidth(20, Number, true);
  if Beside then
  begin
    CX := X + 44;
    Symbol('SymbolHandy', CX, TOP_EDGE + H * 0.34, 30, INK_WHITE);
    CX := CX - (CW + NW + 5) / 2;
    Write(CX, TOP_EDGE + H - 23, 15, 0, Caption, INK_WHITE, 1, true);
    Write(CX + CW + 5, TOP_EDGE + H - 26, 20, 0, Number, Color, 1, true);
  end
  else
  begin
    CX := X + (W - CW - NW - 5) / 2;
    Write(CX, TOP_EDGE + H - 20, 15, 0, Caption, INK_WHITE, 1, true);
    Write(CX + CW + 5, TOP_EDGE + H - 23, 20, 0, Number, Color, 1, true);
  end;
  PaintEnd;
end;

{ Called for every screen. The song selection draws the card itself, below its menus.
  Not while singing (places are fixed then, scores stand there), not above videos of the
  jukebox and not in the editor, which has its volumes in this corner. }
procedure THandyAnzeige.DrawCardOn(Screen: PMenu);
begin
  if (Screen = @ScreenSong) then
    Exit;
  Card.W := 0;
  if (Screen = @ScreenSing) or (Screen = @ScreenJukebox) or (Screen = @ScreenEditSub) or (Screen = @ScreenLoading) then
    Exit;
  DrawCard(false, false);
end;

function THandyAnzeige.CardShown: boolean;
begin
  Result := Card.W > 0;
end;

function THandyAnzeige.CardAt(X, Y: integer): boolean;
begin
  Result := CardShown and (X >= Card.X) and (X <= Card.X + Card.W) and (Y >= Card.Y) and (Y <= Card.Y + Card.H);
end;

function THandyAnzeige.CardMouse(X, Y: integer; Click: boolean): boolean;
begin
  CardX := Round(X / (ScreenW / Screens) * RenderW);
  if (CardX > RenderW) then
    CardX := CardX - RenderW;
  CardY := Round(Y / ScreenH * RenderH);
  Result := Click and (Display.CurrentScreen <> @ScreenSong) and CardAt(CardX, CardY);
  if Result then
    Umschalten;
end;

function DrawPhoneCode(X, Y, H, A: single; Light: boolean): single;
var
  I, J, K, N, Count, Margin: integer;
  G, B: single;
  List: TQuadList;

  procedure Box(BX, BY, BW, BH, Color: single);
  begin
    List[Count].X := BX;
    List[Count].Y := BY;
    List[Count].W := BW;
    List[Count].H := BH;
    List[Count].Gradient := gdNone;
    List[Count].ColR := Color;
    List[Count].ColG := Color;
    List[Count].ColB := Color;
    List[Count].Alpha := A;
    Inc(Count);
  end;

begin
  Result := 0;
  N := Length(UsdxPhone.QR);
  if (N = 0) or (UsdxPhone.Fehler <> '') then
    Exit;
  Margin := 4 * Ord(not Light);
  G := H / (N + 2 * Margin);
  B := Square(G);
  Result := B * (N + 2 * Margin);
  // modules of a row are drawn in one piece
  SetLength(List, N * N + 1);
  FillChar(List[0], Length(List) * SizeOf(List[0]), 0);
  Count := 0;
  if not Light then
    Box(X, Y, Result, H, 1);
  for I := 0 to N - 1 do
  begin
    J := 1;
    while (J <= N) do
    begin
      if (UsdxPhone.QR[I][J] = '1') then
      begin
        K := J - 1;
        while (J < N) and (UsdxPhone.QR[I][J + 1] = '1') do
          Inc(J);
        Box(X + (K + Margin) * B, Y + (I + Margin) * G, (J - K) * B, G * 1.02, Ord(Light));
      end;
      Inc(J);
    end;
  end;
  SetLength(List, Count);
  Renderer.DrawQuads(List);
end;

// Design Rampenlicht: links der QR-Code, rechts die sechs Plaetze
procedure THandyAnzeige.DrawModern;
var
  I, J, N: integer;
  A, X, Y, H, L: single;
  Farbe: TInk;
  C: TRGB;
  An, Phones: boolean;
  S: UTF8String;
begin
  A := Ease((SDL_GetTicks() - fSeit) / 260);
  Renderer.CaptureBackdrop;
  Renderer.DrawQuad(0, 0, 0, RenderW, RenderH, 0, 0.01, 0.02, 0.30 * A);
  PaintBegin;

  Phones := UsdxPhone.Vorhanden();
  if Phones then
  begin
    Symbol('SymbolHandy', 62, 56, 46, INK_ACCENT, A);
    Write(88, 32, 44, 0, Language.Translate('HANDY_PANEL_TITLE'), INK_WHITE, A, true, 660);
  end
  else
  begin
    Symbol('OptAufnahme', 62, 56, 46, INK_ACCENT, A);
    Write(88, 32, 44, 0, Language.Translate('SING_OPTIONS_RECORD_MEASURE'), INK_WHITE, A, true, 660);
  end;

  // Tafel mit QR-Code
  Glass(TX, TY, TW, TH, INK_GLASS, 0, 24, A);
  N := Length(UsdxPhone.QR);
  if not Phones then
  begin
    // only the mics, without the helper there is no code
    Symbol('OptAufnahme', TX + TW / 2, TY + 130, 120, INK_WHITE, 0.85 * A);
    Write(TX + TW / 2, 330, 21, 1, Language.Translate('HANDY_CAL_HINT'), INK_WHITE, A, true, TW - 30);
  end
  else if (UsdxPhone.Fehler <> '') then
  begin
    Write(TX + TW / 2, 260, 24, 1, Language.Translate('HANDY_ERROR'), INK_WHITE, A, true, TW - 30);
    Write(TX + TW / 2, 296, 17, 1, UsdxPhone.Fehler, INK_SOFT, A, false, TW - 30);
  end
  else if (N = 0) then
    Write(TX + TW / 2, 270, 22, 1, Language.Translate('HANDY_NO_NETWORK'), INK_WHITE, A, true, TW - 30)
  else
  begin
    DrawPhoneCode(TX + TW / 2 - Square(QR_H) / 2, TY + 20, QR_H, A);

    Write(TX + TW / 2, 342, 22, 1, Language.Translate('HANDY_PANEL_SCAN'), INK_WHITE, A, true, TW - 30);
    Write(TX + TW / 2, 374, 17, 1, Language.Translate('HANDY_PANEL_BROWSER'), INK_SOFT, A, false, TW - 30);
    Write(TX + TW / 2, 396, 27, 1, UsdxPhone.Adresse, INK_SAND, A, true, TW - 30);
    if (UsdxPhone.Pin <> '') then
      Write(TX + TW / 2, 432, 21, 1, 'PIN ' + UsdxPhone.Pin, INK_GOLD, A, true, TW - 30);
    Write(TX + TW / 2, 464, 15, 1, Language.Translate('HANDY_WARNING'), INK_SOFT, A, false, TW - 30);
  end;

  // Plaetze
  for I := 0 to High(UsdxPhone.Platz) do
  begin
    An := UsdxPhone.Aktiv(I);
    C := GetPlayerColor(Ini.PlayerColor[I]);
    Farbe := Ink(C.R, C.G, C.B);
    X := PX + (I mod 2) * PDX;
    Y := TY + (I div 2) * PDY;
    L := 0.45 + 0.55 * Ord(An);
    if not An and HasMic(I) then
      L := 0.85; // plays along with the mic
    if (I >= Plaetze()) then
      L := 0.2;
    if An then
      Shine(X, Y, PW, PH, Farbe, (0.25 + 0.45 * Ord((I = Gewaehlt()) and (fFokus = foHandy))) * A, 20, 20);
    Glass(X, Y, PW, PH, Blend(INK_GLASS, Farbe, 0.10 + 0.16 * Ord(An) + 0.16 * Ord((I = Gewaehlt()) and (fFokus = foHandy))), 0.08 * Ord(An), 20, A * IfThen(I < Plaetze(), 1, 0.45));
    if An then
      S := UsdxPhone.Platz[I].Name
    else
      S := Ini.Name[I];
    SingerFace(S, -1, X + 36, Y + 52, 62, A * L);
    Write(X + 12, Y + 97, 15, 0, 'P' + IntToStr(I + 1), Blend(Farbe, INK_WHITE, 0.45), A * L, true);
    Write(X + 66, Y + 26 - 16 * Ord(An), 23, 0, S, INK_WHITE, A * L, true, 130 - 20 * Ord(An));
    Write(X + 66, Y + 54 - 18 * Ord(An), 15, 0, Zustand(I), INK_SOFT, A * L, false, 130);
    if An then
    begin
      Symbol('SymbolHandy', X + 188, Y + 18, 20, INK_WHITE, A);
      for J := 0 to 11 do
      begin
        H := 3 + 15 * Abs(Sin(Stage.Time * (3.1 + I * 0.4) + J * 0.9) * Sin(Stage.Time * 1.7 + J * 0.37 + I)) * Pegel(I);
        Glass(X + 66 + J * 10.5, Y + 68 - H / 2, 6, H, Farbe, 1, -1, A);
      end;
      // fine adjustment of this phone
      Glass(X + JX, Y + JY, JT, JH, INK_GLASS, 0, -1, A);
      Write(X + JX + JT / 2, Y + JY + 1, 21, 1, '-', INK_WHITE, A, true);
      Glass(X + JX + JW - JT, Y + JY, JT, JH, INK_GLASS, 0, -1, A);
      Write(X + JX + JW - JT / 2, Y + JY + 1, 21, 1, '+', INK_WHITE, A, true);
      Write(X + JX + JW / 2, Y + JY + 4, 17, 1, MitZeichen(Latenz(I)), INK_WHITE, A, true, JW - 2 * JT - 6);
    end;
  end;

  // Laufzeit messen
  L := Ord(not fLaeuft and (fFokus = foMessen));
  if (L > 0) then
    Shine(TX, TASTE_Y, TW, TASTE_H, INK_ACCENT, 0.5 * A, 16);
  Glass(TX, TASTE_Y, TW, TASTE_H, Blend(INK_GLASS, INK_ACCENT, L), L, -1, A);
  if fLaeuft then
  begin
    Glass(TX + 20, TASTE_Y + TASTE_H - 11, Max(5, (TW - 40) * fAusgewertet / TOENE), 5, INK_ACCENT, 1, -1, A);
    S := Language.Translate('HANDY_CAL_RUNNING');
  end
  else
    S := Language.Translate('HANDY_CAL_MEASURE');
  Write(TX + TW / 2, TASTE_Y + 11, 20, 1, S, INK_WHITE, A, true, TW - 30);
  if (fErgebnis <> '') then
    S := fErgebnis
  else if (Gewaehlt() >= 0) and (SDL_GetTicks() div 5000 mod 2 = 0) then
    S := Language.Translate('HANDY_ADJUST_HINT')
  else
    S := Language.Translate('HANDY_CAL_HINT');
  Write(TX, TASTE_Y + TASTE_H + 9, 17, 0, S, INK_SOFT, A, false, ZU_X + ZU_W - TX);

  // code in the corner of all screens
  if Phones then
  begin
    L := Ord(fFokus = foCode);
    if (L > 0) then
      Shine(CODE_X, TASTE_Y, CODE_W, TASTE_H, INK_ACCENT, 0.5 * A, 16);
    Glass(CODE_X, TASTE_Y, CODE_W, TASTE_H, Blend(INK_GLASS, INK_ACCENT, L), L, -1, A);
    Write(CODE_X + 22, TASTE_Y + 12, 19, 0, Language.Translate('HANDY_PANEL_CODE'), INK_WHITE, A, L > 0, CODE_W - 110);
    X := CODE_X + CODE_W - 70;
    if (Ini.PhoneCard = 1) then
      Farbe := Ink(0.18, 0.78, 0.36)
    else
      Farbe := INK_GLASS;
    Glass(X, TASTE_Y + 11, 50, 24, Farbe, Ini.PhoneCard, -1, A);
    Glass(X + 2 + (48 - Square(20)) * Ini.PhoneCard, TASTE_Y + 13, Square(20), 20, INK_WHITE, 1, -1, A);
  end;

  L := Ord(fFokus = foSchliessen);
  if (L > 0) then
    Shine(ZU_X, TASTE_Y, ZU_W, TASTE_H, INK_ACCENT, 0.5 * A, 16);
  Glass(ZU_X, TASTE_Y, ZU_W, TASTE_H, Blend(INK_GLASS, INK_ACCENT, L), L, -1, A);
  Write(ZU_X + ZU_W / 2, TASTE_Y + 12, 19, 1, Language.Translate('HANDY_PANEL_CLOSE'), INK_WHITE, A, L > 0, ZU_W - 20);
  PaintEnd;
end;

// Lautstaerke 0..1 der letzten 40 ms eines Telefons
function THandyAnzeige.Pegel(Platz: integer): single;
var
  W: array[0..1919] of smallint;
  I: integer;
  Spitze: integer;
begin
  Result := 0.12;
  if not UsdxPhone.Platz[Platz].Ring.Lies(UsdxPhone.Platz[Platz].Ring.Hoch, @W[0], Length(W)) then
    Exit;
  Spitze := 0;
  for I := 0 to High(W) do
    Spitze := Max(Spitze, Abs(integer(W[I])));
  Result := EnsureRange(0.12 + Sqrt(Spitze / 32768) * 1.1, 0.12, 1);
end;

function THandyAnzeige.Telefone(): integer;
var
  I: integer;
begin
  Result := 0;
  for I := 0 to High(UsdxPhone.Platz) do
    if UsdxPhone.Aktiv(I) then
      Inc(Result);
end;

initialization

finalization
  Einzig.Free;

end.
