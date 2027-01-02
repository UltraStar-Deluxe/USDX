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
 * $URL$
 * $Id$
 *}

unit UNote;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  SysUtils,
  Classes,
  sdl2,
  UDisplay,
  UIni,
  ULog,
  ULyrics,
  UMusic,
  URecord,
  UScreenSingController,
  UScreenJukebox,
  USong,
  UTime;

type
  PPLayerNote = ^TPlayerNote;
  TPlayerNote = record
    Start:    integer;
    Duration: integer;
    Tone:     real;
    Perfect:  boolean; // true if the note matches the original one, light the star
    Hit:      boolean; // true if the note hits the line
    NoteType: TNoteType;
  end;

  PPLayer = ^TPlayer;
  TPlayer = record
  private
    _Score:       real;
    _ScoreLine:   real;
    _ScoreGolden: real;
    _ScoreInt:       integer;
    _ScoreLineInt:   integer;
    _ScoreGoldenInt: integer;
    _ScoreTotalInt:  integer;
    procedure SetScore(newScore: real);
    procedure SetScoreLine(newScoreLine: real);
    procedure SetScoreGolden(newScoreGolden: real);
    procedure UpdateIntScores;

  public
    Name:           UTF8String;
    Level:          integer; // 0 - easy, 1 - medium, 2 - hard
    Track:          integer; // 0 - track 1, 1 - track 2 (duet)

    // Index in Teaminfo record
    TeamID:         byte;
    PlayerID:       byte;

    // LineBonus
    ScoreLast:      real;    // Last Line Score

    // PerfectLineTwinkle (effect)
    LastSentencePerfect: boolean;

    HighNote:       integer; // index of last note (= High(Note)?)
    LengthNote:     integer; // number of notes (= Length(Note)?).
    Note:           array of TPlayerNote;

    // Scores
    property Score:       real read _Score write SetScore;
    property ScoreLine:   real read _ScoreLine write SetScoreLine;
    property ScoreGolden: real read _ScoreGolden write SetScoreGolden;

    property ScoreInt:       integer read _ScoreInt;
    property ScoreLineInt:   integer read _ScoreLineInt;
    property ScoreGoldenInt: integer read _ScoreGoldenInt;
    property ScoreTotalInt:  integer read _ScoreTotalInt;
    procedure ResetScores;
  end;

  TStats = record
    Player: array of TPlayer;
    SongArtist:   String;
    SongTitle:    String;
  end;

  TMedleyPlaylist = record
    Song:               array of integer;
    NumMedleySongs:     integer;
    CurrentMedleySong:  integer;
    ApplausePlayed:     boolean;
    Stats:              array of TStats;
    NumPlayer:          integer;
  end;

{* Player and music info *}
var
  {**
   * Player info and state for each player.
   * The amount of players is given by PlayersPlay.
   *}
  Player: array of TPlayer;

  {**
   * Number of players or teams playing.
   * Possible values: 1 - 6
   *}
  PlayersPlay: integer;

  {**
   * Selected song for singing.
   *}
  CurrentSong: TSong;

  PlaylistMedley: TMedleyPlaylist;  // playlist medley

const
  MAX_SONG_SCORE = 10000;     // max. achievable points per song
  MAX_SONG_LINE_BONUS = 1000; // max. achievable line bonus per song

procedure Sing(Screen: TScreenSingController);
procedure NewSentence(CP: integer; Screen: TScreenSingController);
procedure NewBeatClick(Screen: TScreenSingController);  // executed when on then new beat for click
procedure NewBeatDetect(Screen: TScreenSingController); // executed when on then new beat for detection
procedure NewNote(CP: integer; Screen: TScreenSingController);       // detect note
function  GetMidBeat(Time: real): real;
function  GetTimeFromBeat(Beat: integer; SelfSong: TSong = nil): real;

procedure SingJukebox(Screen: TScreenJukebox);

implementation

uses
  Math,
  StrUtils,
  UCatCovers,
  UCommandLine,
  UCommon,
  UConfig,
  UDataBase,
  UGraphic,
  UGraphicClasses,
  UUsdxPhone,
  UJoystick,
  ULanguage,
  UParty,
  UPathUtils,
  UPlatform,
  UPlaylist,
  USkins,
  USongs,
  UThemes;

procedure TPlayer.SetScore(newScore: real);
begin
  _Score := newScore;
  UpdateIntScores;
end;
procedure TPlayer.SetScoreLine(newScoreLine: real);
begin
  _ScoreLine := newScoreLine;
  UpdateIntScores;
end;
procedure TPlayer.SetScoreGolden(newScoreGolden: real);
begin
  _ScoreGolden := newScoreGolden;
  UpdateIntScores;
end;
procedure TPlayer.UpdateIntScores();
begin
  // total score
  _ScoreTotalInt := round(Score + ScoreGolden + ScoreLine);
  // components
  _ScoreInt := round(Score);
  _ScoreGoldenInt := round(ScoreGolden);
  _ScoreLineInt := round(ScoreLine);
  // _ScoreTotalInt = as close to the truth as possible, but the components might not add up to it
  // this can happen if:
  // * all the components are .2 (total is one higher than sum of components)
  // * all the components are .6 (total is one less than the sum of components)
  // in these cases we just +1/-1 a component so that it fits
  if (_ScoreInt + _ScoreGoldenInt + _ScoreLineInt > _ScoreTotalInt) then begin
    // prefer decreasing golden notes first, then regular notes, as a last resort just -1 the line bonus
    if (_ScoreGoldenInt > 0) then
      _ScoreGoldenInt := _ScoreGoldenInt - 1
    else if (_ScoreInt > 0) then
      _ScoreInt := _ScoreInt - 1
    else
      _ScoreLineInt := _ScoreLineInt - 1;
  end else if (_ScoreInt + _ScoreGoldenInt + _ScoreLineInt < _ScoreTotalInt) then begin
    // if the very first note(s) is golden AND this is the very beginning of the song, this might (temporarily) increase the wrong one.
    // it is estimated that there are way more songs that simply don't have golden notes at all and where it thus would pick the correct one.
    if (_ScoreInt > 0) or (_ScoreGoldenInt = 0) then
      _ScoreInt := _ScoreInt + 1
    else
      _ScoreGoldenInt := _ScoreGoldenInt + 1;
  end;
end;
procedure TPlayer.ResetScores();
begin
  _Score := 0;
  _ScoreLine := 0;
  _ScoreGolden := 0;
  _ScoreInt := 0;
  _ScoreLineInt := 0;
  _ScoreGoldenInt := 0;
  _ScoreTotalInt := 0;
end;

function GetMidBeat(Time: real): real;
begin
  try
    if CurrentSong.BPM >= MIN_BPM then
      Result := Time * CurrentSong.BPM / 60
    else
      Result := 0;
  except
    on E : Exception do
      Result := 0;
  end;
end;

function GetTimeFromBeat(Beat: integer; SelfSong: TSong = nil): real;
var
  Song: TSong;
begin
  if (SelfSong <> nil) then
    Song := SelfSong
  else
    Song := CurrentSong;

  if Song.BPM >= MIN_BPM then
    Result := Song.GAP / 1000 + Beat * 60 / Song.BPM
  else
    Result := 0;
end;

procedure Sing(Screen: TScreenSingController);
var
  LineIndex:  integer;
  CountGr:    integer;
  TrackIndex: integer;
  PetGr:      integer;
begin
  LyricsState.UpdateBeats();

  PetGr := 0;
  if (CurrentSong.isDuet) and (PlayersPlay <> 1) then
    PetGr := 1;

  // sentences routines
  for CountGr := 0 to PetGr do //High(Tracks)
  begin;
    TrackIndex := CountGr;

    // old parts
    LyricsState.OldLine := CurrentSong.Tracks[TrackIndex].CurrentLine;

    // choose current parts
    for LineIndex := 0 to CurrentSong.Tracks[TrackIndex].High do
    begin
      if LyricsState.CurrentBeat >= CurrentSong.Tracks[TrackIndex].Lines[LineIndex].StartBeat then
        CurrentSong.Tracks[TrackIndex].CurrentLine := LineIndex;
    end;

    // clean player note if there is a new line
    // (optimization on halfbeat time)
    if CurrentSong.Tracks[TrackIndex].CurrentLine <> LyricsState.OldLine then
      NewSentence(TrackIndex, Screen);
  end; // for CountGr

  // make some operations on clicks
  if {(LyricsState.CurrentBeatC >= 0) and }(LyricsState.OldBeatC <> LyricsState.CurrentBeatC) then
    NewBeatClick(Screen);

  // make some operations when detecting new voice pitch
  for CountGr := 0 to Min(PlayersPlay, IMaxPlayerCount)-1 do
    if (LyricsState.CurrentBeatP[CountGr] >= 0) and (LyricsState.OldBeatP[CountGr] <> LyricsState.CurrentBeatP[CountGr]) then
    begin
      NewBeatDetect(Screen);
      Break;
    end;
end;

procedure SingJukebox(Screen: TScreenJukebox);
var
  Count:   integer;
  CountGr: integer;
  CP:      integer;
begin
  LyricsState.UpdateBeats();

  // sentences routines
  for CountGr := 0 to 0 do //High(Tracks)
  begin;
    CP := CountGr;
    // old parts
    LyricsState.OldLine := CurrentSong.Tracks[CP].CurrentLine;

    // choose current parts
    for Count := 0 to CurrentSong.Tracks[CP].High do
    begin
      if LyricsState.CurrentBeat >= CurrentSong.Tracks[CP].Lines[Count].StartBeat then
        CurrentSong.Tracks[CP].CurrentLine := Count;
    end;
  end; // for CountGr

  // on sentence change...
  Screen.onSentenceChange(CurrentSong.Tracks[0].CurrentLine);
end;

procedure NewSentence(CP: integer; Screen: TScreenSingController);
var
  I: integer;
begin
  // clean note of player
  for I := 0 to High(Player) do
  begin
    if (not CurrentSong.isDuet) or (I mod 2 = CP) then
    begin
      Player[I].LengthNote := 0;
      Player[I].HighNote := -1;
      SetLength(Player[I].Note, 0);
    end;
  end;

  Screen.onSentenceChange(CP, CurrentSong.Tracks[CP].CurrentLine)
end;

procedure NewBeatClick;
var
  Count: integer;
begin
  // beat click

  if not (CurrentSong.isDuet) or (PlayersPlay = 1) then
  begin
  if ((Ini.BeatClick = 1) and
    ((LyricsState.CurrentBeatC + USong.DEFAULT_RESOLUTION + CurrentSong.Tracks[0].NotesGAP) mod USong.DEFAULT_RESOLUTION = 0)) then
    begin
      AudioPlayback.PlaySound(SoundLib.Click);
    end;

    for Count := 0 to CurrentSong.Tracks[0].Lines[CurrentSong.Tracks[0].CurrentLine].HighNote do
    begin
      //basisbit todo
      if (CurrentSong.Tracks[0].Lines[CurrentSong.Tracks[0].CurrentLine].Notes[Count].StartBeat = LyricsState.CurrentBeatC) then
      begin
        // click assist
        if Ini.ClickAssist = 1 then
          AudioPlayback.PlaySound(SoundLib.Click);

        // drum machine
        (*
        TempBeat := LyricsState.CurrentBeat; // + 2;
        if (TempBeat mod 8 = 0) then Music.PlayDrum;
        if (TempBeat mod 8 = 4) then Music.PlayClap;
        //if (TempBeat mod 4 = 2) then Music.PlayHihat;
        if (TempBeat mod 4 <> 0) then Music.PlayHihat;
        *)
      end;
    end;
  end;
end;

procedure NewBeatDetect(Screen: TScreenSingController);
  var
    MaxCP, CP, SentenceEnd, StartLine, EndLine: integer;
    I, J: cardinal;
    P: integer;
begin
  // check for sentence end
  // we check three lines (previous, current, next)
  // here because a new sentence may have started
  // before the old one finished due to corrupt line breaks

  MaxCP := 0;
  if (CurrentSong.isDuet) and (PlayersPlay <> 1) then
    MaxCP := 1;

  if (assigned(Screen)) then
  begin
    for J := 0 to MaxCP do
    begin
      CP := J;

      StartLine := CurrentSong.Tracks[CP].CurrentLine - 1;
      if StartLine < 0 then
        StartLine := 0;
      EndLine := StartLine + 1;
      if EndLine > CurrentSong.Tracks[CP].High then
        EndLine := CurrentSong.Tracks[CP].High;

      NewNote(CP, Screen);

      for I := StartLine to EndLine do
      begin
        with CurrentSong.Tracks[CP].Lines[I] do
        begin
          if (HighNote >= 0) then
          begin
            SentenceEnd := Notes[HighNote].StartBeat + Notes[HighNote].Duration;

            for P := 0 to Min(PlayersPlay, IMaxPlayerCount)-1 do
              if (LyricsState.OldBeatP[P] < SentenceEnd) and (LyricsState.CurrentBeatP[P] >= SentenceEnd) then
                Screen.OnSentenceEnd(CP, I, P);
          end;
        end;
      end;
    end;
  end;
end;

procedure NewNote(CP: integer; Screen: TScreenSingController);
var
  LineFragmentIndex:   integer;
  CurrentLineFragment: PLineFragment;
  PlayerIndex:         integer;
  CurrentSound:        TCaptureBuffer;
  CurrentPlayer:       PPlayer;
  LastPlayerNote:      PPlayerNote;
  Line: 	       PLine;
  SentenceIndex:       integer;
  SentenceMin:         integer;
  SentenceMax:         integer;
  SentenceDetected:    integer; // sentence of detected note
  ActualBeat:          integer;
  ActualTone:          integer;
  NoteAvailable:       boolean;
  NewNote:             boolean;
  Range:               integer;
  NoteHit:             boolean;
  MaxSongPoints:       integer; // max. points for the song (without line bonus)
  CurNotePoints:       real;    // Points for the cur. Note (PointsperNote * ScoreFactor[CurNote])
  CurrentNoteType:     TNoteType;
  SollTone:            integer; // tone of the note in the song
begin
  ActualTone := 0;
  SollTone := 0;
  NoteHit := false;

  // TODO: add duet mode support
  // use CurrentSong.Tracks[LineSetIndex] with LineSetIndex depending on the current player

  // count min and max sentence range for checking
  // (detection is delayed to the notes we see on the screen)
  SentenceMin := CurrentSong.Tracks[CP].CurrentLine-1;
  if (SentenceMin < 0) then
    SentenceMin := 0;
  SentenceMax := CurrentSong.Tracks[CP].CurrentLine;

  // analyze player signals
  for PlayerIndex := 0 to PlayersPlay-1 do
  begin
    // each player has his own beats as phones are analyzed later than local mics
    for ActualBeat := LyricsState.OldBeatP[PlayerIndex]+1 to LyricsState.CurrentBeatP[PlayerIndex] do
    begin
      if (ActualBeat >= 0) and ((not CurrentSong.isDuet) or (PlayerIndex mod 2 = CP)) then
      begin
        // check for an active note at the current time defined in the lyrics
        NoteAvailable := false;
        SentenceDetected := SentenceMin;
        for SentenceIndex := SentenceMin to SentenceMax do
        begin
          Line := @CurrentSong.Tracks[CP].Lines[SentenceIndex];
          for LineFragmentIndex := 0 to Line.HighNote do
          begin
            CurrentLineFragment := @Line.Notes[LineFragmentIndex];
            // check if line is active
            if ((CurrentLineFragment.StartBeat <= ActualBeat) and
              (CurrentLineFragment.StartBeat + CurrentLineFragment.Duration-1 >= ActualBeat)) and
              (CurrentLineFragment.NoteType <> ntFreestyle) and       // but ignore FreeStyle notes
              (CurrentLineFragment.Duration > 0) then                   // and make sure the note length is at least 1
            begin
              SentenceDetected := SentenceIndex;
              NoteAvailable := true;
              SollTone := CurrentLineFragment.Tone;
              Break;
            end;
          end;
          // TODO: break here, if NoteAvailable is true? We would then use the first instead
          // of the last note matching the current beat if notes overlap. But notes
          // should not overlap at all.
          //if (NoteAvailable) then
          //  Break;
        end;

        CurrentPlayer := @Player[PlayerIndex];
        CurrentSound := AudioInputProcessor.Sound[PlayerIndex];

        // at the beginning of the song there is no previous note
        if (Length(CurrentPlayer.Note) > 0) and (CurrentPlayer.HighNote > -1) then
          LastPlayerNote := @CurrentPlayer.Note[CurrentPlayer.HighNote]
        else
          LastPlayerNote := nil;

        // analyze buffer
        CurrentSound.AnalyzeBuffer;

        // add some noise
        // TODO: do we need this?
        //LyricsState.Tone := LyricsState.Tone + Round(Random(3)) - 1;

        if NoteAvailable and not CurrentSound.ToneValid then
          UsdxPhone.TonMelden(PlayerIndex, ActualBeat, SollTone, HANDY_KEIN_TON, false);

        // add note if possible
        if (CurrentSound.ToneValid and NoteAvailable) then
        begin
          CurrentNoteType := ntNormal;
          Line := @CurrentSong.Tracks[CP].Lines[SentenceDetected];
          // process until last note
          for LineFragmentIndex := 0 to Line.HighNote do
          begin
            CurrentLineFragment := @Line.Notes[LineFragmentIndex];
            if (CurrentLineFragment.StartBeat <= ActualBeat) and
              (CurrentLineFragment.StartBeat + CurrentLineFragment.Duration > ActualBeat) then
            begin
              // set the current note type
              CurrentNoteType := CurrentLineFragment.NoteType;
              // compare notes (from song-file and from player)

              // move players tone to proper octave
              while (CurrentSound.Tone - CurrentLineFragment.Tone > 6) do
                CurrentSound.Tone := CurrentSound.Tone - 12;

              while (CurrentSound.Tone - CurrentLineFragment.Tone < -6) do
                CurrentSound.Tone := CurrentSound.Tone + 12;

              // half size notes patch
              NoteHit := false;
              ActualTone := CurrentSound.Tone;
              if (ScreenSong.Mode = smNormal) or
                ((ScreenSong.Mode = smMedley) and not Party.bPartyGame) then
                Range := 2 - Player[PlayerIndex].Level
              else
                Range := 2 - Ini.Difficulty;

              // check if the player hit the correct tone within the tolerated range
              if (Abs(CurrentLineFragment.Tone - CurrentSound.Tone) <= Range) or (CurrentLineFragment.NoteType = ntRap) or (CurrentLineFragment.NoteType = ntRapGolden) then
              begin
                // adjust the players tone to the correct one
                // TODO: do we need to do this?
                // Philipp: I think we do, at least when we draw the notes.
                //          Otherwise the notehit thing would be shifted to the
                //          correct unhit note. I think this will look kind of strange.
                ActualTone := CurrentLineFragment.Tone;

                // half size notes patch
                NoteHit := true;

                MaxSongPoints := MAX_SONG_SCORE - MAX_SONG_LINE_BONUS;

                // Note: ScoreValue is the sum of all note values of the song
                // (MaxSongPoints / ScoreValue) is the points that a player
                // gets for a hit of one beat of a normal note
                // CurNotePoints is the amount of points that is meassured
                // for a hit of the note per full beat
                CurNotePoints := (MaxSongPoints / CurrentSong.Tracks[CP].ScoreValue) * ScoreFactor[CurrentLineFragment.NoteType];

                case CurrentLineFragment.NoteType of
                  ntNormal:    CurrentPlayer.Score       := CurrentPlayer.Score       + CurNotePoints;
                  ntGolden:    CurrentPlayer.ScoreGolden := CurrentPlayer.ScoreGolden + CurNotePoints;
                  ntRap:       CurrentPlayer.Score       := CurrentPlayer.Score       + CurNotePoints;
                  ntRapGolden: CurrentPlayer.ScoreGolden := CurrentPlayer.ScoreGolden + CurNotePoints;
                end;
              end;
            end; // operation
          end; // for

          UsdxPhone.TonMelden(PlayerIndex, ActualBeat, SollTone, ActualTone, NoteHit);

          // check if we have to add a new note or extend the note's length
          if (SentenceDetected = SentenceMax) then
          begin
            // we will add a new note
            NewNote := true;

            // if previous note (if any) was the same, extend previous note
            if ((CurrentPlayer.LengthNote > 0) and
                (LastPlayerNote <> nil) and
                (LastPlayerNote.Tone = ActualTone) and
                ((LastPlayerNote.Start + LastPlayerNote.Duration) = ActualBeat)) then
            begin
              NewNote := false;
            end;

            // if is not as new note to control
            for LineFragmentIndex := 0 to Line.HighNote do
            begin
              if (Line.Notes[LineFragmentIndex].StartBeat = ActualBeat) then
                NewNote := true;
            end;

            // add new note
            if NewNote then
            begin
              // new note
              Inc(CurrentPlayer.LengthNote);
              Inc(CurrentPlayer.HighNote);
              SetLength(CurrentPlayer.Note, CurrentPlayer.LengthNote);

              // update player's last note
              LastPlayerNote := @CurrentPlayer.Note[CurrentPlayer.HighNote];
              with LastPlayerNote^ do
              begin
                Start    := ActualBeat;
                Duration := 1;
                Tone     := ActualTone; // Tone || ToneAbs
                Hit      := NoteHit; // half note patch
                NoteType := CurrentNoteType;
              end;
            end
            else
            begin
              // extend note length
              if (LastPlayerNote <> nil) then
                Inc(LastPlayerNote.Duration);
            end;

            // check for perfect note and then light the star (on Draw)
            for LineFragmentIndex := 0 to Line.HighNote do
            begin
              CurrentLineFragment := @Line.Notes[LineFragmentIndex];
              if (CurrentLineFragment.StartBeat  = LastPlayerNote.Start) and
                (CurrentLineFragment.Duration = LastPlayerNote.Duration) and
                (CurrentLineFragment.Tone   = LastPlayerNote.Tone) then
              begin
                LastPlayerNote.Perfect := true;
              end;
            end;
          end; // if SentenceDetected = SentenceMax

        end; // if Detected
      end;
    end; // for ActualBeat
  end; // for PlayerIndex
  //Log.LogStatus('EndBeat', 'NewBeat');
end;

end.
