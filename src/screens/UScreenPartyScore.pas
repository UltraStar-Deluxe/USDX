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
 * $URL: https://ultrastardx.svn.sourceforge.net/svnroot/ultrastardx/trunk/src/screens/UScreenPartyScore.pas $
 * $Id: UScreenPartyScore.pas 2654 2010-10-10 11:46:53Z b_krueger $
 *}

unit UScreenPartyScore;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

{$I switches.inc}

uses
  UDisplay,
  UIni,
  UMenu,
  UMusic,
  URenderer,
  UThemes,
  sdl2,
  SysUtils;

type
  TScreenPartyScore = class(TMenu)
    public
      TextScoreTeam:    array[0..2] of integer;
      TextRoundPoints:  array[0..2] of integer;
      TextNameTeam1:     cardinal;
      TextNameTeam2:     cardinal;
      TextNameTeam3:     cardinal;
      StaticTeam1:       cardinal;
      StaticTeam1BG:     cardinal;
      StaticTeam1Deco:   cardinal;
      StaticTeam2:       cardinal;
      StaticTeam2BG:     cardinal;
      StaticTeam2Deco:   cardinal;
      StaticTeam3:       cardinal;
      StaticTeam3BG:     cardinal;
      StaticTeam3Deco:   cardinal;
      TextWinner:        cardinal;

      DecoTex:          array[0..UIni.IMaxPlayerCount-1] of TTexture;
      DecoColor:        array[0..UIni.IMaxPlayerCount-1] of Record
                                        R, G, B: real;
                        end;

      
      constructor Create; override;
      destructor Destroy; override;
      function ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean; override;
      procedure OnShow; override;
  end;

const
  ID='ID_034';   //for help system

implementation

uses
  UGraphic,
  UHelp,
  ULanguage,
  ULog,
  UMain,
  UParty,
  USkins,
  USong,
  UUnicodeUtils;

function TScreenPartyScore.ParseInput(PressedKey: cardinal; CharCode: UCS4Char; PressedDown: boolean; Repeated: boolean = false): boolean;
begin
  Result := true;
  if (PressedDown) then
  begin // Key Down
    // check normal keys
    case PressedKey of
      SDLK_Q:
        begin
          Result := false;
          Exit;
        end;
    end;

    // check special keys
    case PressedKey of
      SDLK_ESCAPE,
      SDLK_BACKSPACE,
      SDLK_RETURN:
        begin
          AudioPlayback.PlaySound(SoundLib.Start);

          Party.NextRound; //< go to next round

          if (not Party.GameFinished) then
          begin
            FadeTo(@ScreenPartyNewRound);
          end
          else
          begin
            FadeTo(@ScreenPartyWin);
          end;
        end;
      SDLK_TAB:
        begin
          ScreenPopupHelp.ShowPopup();
        end;
    end;
  end;
end;

constructor TScreenPartyScore.Create;
var
  R, G, B: real;
  Color: integer;
  Team: integer;
begin
  inherited Create;

  TextScoreTeam[0] := AddText(Theme.PartyScore.TextScoreTeam1);
  TextScoreTeam[1] := AddText(Theme.PartyScore.TextScoreTeam2);
  TextScoreTeam[2] := AddText(Theme.PartyScore.TextScoreTeam3);
  for Team := 0 to High(TextRoundPoints) do
  begin
    TextRoundPoints[Team] := -1;
    if Theme.PartyScore.RoundPointsEnabled[Team] then
      TextRoundPoints[Team] := AddText(Theme.PartyScore.RoundPoints[Team]);
  end;
  TextNameTeam1 := AddText (Theme.PartyScore.TextNameTeam1);
  TextNameTeam2 := AddText (Theme.PartyScore.TextNameTeam2);
  TextNameTeam3 := AddText (Theme.PartyScore.TextNameTeam3);

  StaticTeam1 := AddStatic (Theme.PartyScore.StaticTeam1);
  StaticTeam1BG := AddStatic (Theme.PartyScore.StaticTeam1BG);
  StaticTeam1Deco := AddStatic (Theme.PartyScore.StaticTeam1Deco);
  StaticTeam2 := AddStatic (Theme.PartyScore.StaticTeam2);
  StaticTeam2BG := AddStatic (Theme.PartyScore.StaticTeam2BG);
  StaticTeam2Deco := AddStatic (Theme.PartyScore.StaticTeam2Deco);
  StaticTeam3 := AddStatic (Theme.PartyScore.StaticTeam3);
  StaticTeam3BG := AddStatic (Theme.PartyScore.StaticTeam3BG);
  StaticTeam3Deco := AddStatic (Theme.PartyScore.StaticTeam3Deco);

  TextWinner := AddText (Theme.PartyScore.TextWinner);

  //Load Deco Textures
  if Theme.PartyScore.DecoTextures.ChangeTextures then
  begin
    //Get Color
    LoadColor(R, G, B, Theme.PartyScore.DecoTextures.FirstColor);
    Color := $10000 * Round(R*255) + $100 * Round(G*255) + Round(B*255);
    DecoColor[0].R := R;
    DecoColor[0].G := G;
    DecoColor[0].B := B;

    //Load Texture
    DecoTex[0] := Renderer.LoadTexture(Skin.GetTextureFileName(Theme.PartyScore.DecoTextures.FirstTexture), Theme.PartyScore.DecoTextures.FirstTyp, Color);

    //Get Second Color
    LoadColor(R, G, B, Theme.PartyScore.DecoTextures.SecondColor);
    Color := $10000 * Round(R*255) + $100 * Round(G*255) + Round(B*255);
    DecoColor[1].R := R;
    DecoColor[1].G := G;
    DecoColor[1].B := B;

    //Load Second Texture
    DecoTex[1] := Renderer.LoadTexture(Skin.GetTextureFileName(Theme.PartyScore.DecoTextures.SecondTexture), Theme.PartyScore.DecoTextures.SecondTyp, Color);

    //Get Third Color
    LoadColor(R, G, B, Theme.PartyScore.DecoTextures.ThirdColor);
    Color := $10000 * Round(R*255) + $100 * Round(G*255) + Round(B*255);
    DecoColor[2].R := R;
    DecoColor[2].G := G;
    DecoColor[2].B := B;

    //Load Third Texture
    DecoTex[2] := Renderer.LoadTexture(Skin.GetTextureFileName(Theme.PartyScore.DecoTextures.ThirdTexture), Theme.PartyScore.DecoTextures.ThirdTyp, Color);
  end;

  LoadFromTheme(Theme.PartyScore);
end;

destructor TScreenPartyScore.Destroy();
begin
  DecoTex[0].Free;
  DecoTex[1].Free;
  Decotex[2].Free;
  inherited;
end;

procedure TScreenPartyScore.OnShow;
var
  Ranking: AParty_TeamRanking;
  Team, RoundPoints, TextIndex: integer;
  HasTeam: boolean;
  Total, Gain: UTF8String;
begin
  inherited;

  if not Help.SetHelpID(ID) then
    Log.LogWarn('No Entry for Help-ID ' + ID, 'ScreenPartyScore');

  // restart time
  //if (ScreenSong.Mode = smPartyTournament) then
  //  ScreenSong.CurrentPartyTime := 0;

  // indicate that round is finished
  Party.RoundPlayed;

  // get rankings for current round
  Ranking := Party.Rounds[Party.CurrentRound].Ranking;
  for Team := 0 to High(TextRoundPoints) do
  begin
    HasTeam := Team < Length(Party.Teams);
    Text[TextScoreTeam[Team]].Visible := HasTeam;
    TextIndex := TextRoundPoints[Team];
    if TextIndex >= 0 then Text[TextIndex].Visible := HasTeam;
    if not HasTeam then Continue;

    RoundPoints := Party.CurrentRoundPoints(Team);
    Total := IntToStr(Party.Teams[Team].Score + RoundPoints);
    Gain := Format(Language.Translate('PARTY_SCORE_ROUND_POINTS'), [RoundPoints]);
    if TextIndex >= 0 then
      Text[TextIndex].Text := Gain
    else
      Total := Total + ' (' + Gain + ')';
    Text[TextScoreTeam[Team]].Text := Total;
  end;

  //Set Winnertext
  Text[TextWinner].Text := Format(Language.Translate('PARTY_SCORE_WINS'), [Party.GetWinnerString(Party.CurrentRound)]);

  if (Length(Party.Teams) >= 1) then
  begin
    Text[TextNameTeam1].Text := Utf8String(Party.Teams[0].Name);

    //Set Deco Texture
    if Theme.PartyScore.DecoTextures.ChangeTextures then
    begin
      if (Length(Ranking) >= 1) and (Ranking[0].Rank >= 1) and (Ranking[0].Rank <= Length(DecoTex)) then
      begin
        DecoTex[Ranking[0].Rank-1].X := Statics[StaticTeam1Deco].Texture.X;
        DecoTex[Ranking[0].Rank-1].Y := Statics[StaticTeam1Deco].Texture.Y;
        DecoTex[Ranking[0].Rank-1].W := Statics[StaticTeam1Deco].Texture.W;
        DecoTex[Ranking[0].Rank-1].H := Statics[StaticTeam1Deco].Texture.H;
        Statics[StaticTeam1Deco].Texture.Free;
        Statics[StaticTeam1Deco].Texture := DecoTex[Ranking[0].Rank-1].Clone;
        Statics[StaticTeam1Deco].Texture.ColR := DecoColor[Ranking[0].Rank-1].R;
        Statics[StaticTeam1Deco].Texture.ColG := DecoColor[Ranking[0].Rank-1].G;
        Statics[StaticTeam1Deco].Texture.ColB := DecoColor[Ranking[0].Rank-1].B;
      end;
    end;

    Text[TextNameTeam1].Visible := true;
    Statics[StaticTeam1].Visible := true;
    Statics[StaticTeam1BG].Visible := true;
    Statics[StaticTeam1Deco].Visible := true;
  end
  else
  begin
    Text[TextNameTeam1].Visible := false;
    Statics[StaticTeam1].Visible := false;
    Statics[StaticTeam1BG].Visible := false;
    Statics[StaticTeam1Deco].Visible := false;
  end;

  if (Length(Party.Teams) >= 2) then
  begin
    Text[TextNameTeam2].Text := UTF8String(Party.Teams[1].Name);

    //Set Deco Texture
    if Theme.PartyScore.DecoTextures.ChangeTextures then
    begin
      if (Length(Ranking) >= 2) and (Ranking[1].Rank >= 1) and (Ranking[1].Rank <= Length(DecoTex)) then
      begin
        DecoTex[Ranking[1].Rank-1].X := Statics[StaticTeam2Deco].Texture.X;
        DecoTex[Ranking[1].Rank-1].Y := Statics[StaticTeam2Deco].Texture.Y;
        DecoTex[Ranking[1].Rank-1].W := Statics[StaticTeam2Deco].Texture.W;
        DecoTex[Ranking[1].Rank-1].H := Statics[StaticTeam2Deco].Texture.H;
        Statics[StaticTeam2Deco].Texture.Free;
        Statics[StaticTeam2Deco].Texture := DecoTex[Ranking[1].Rank-1].Clone;
        Statics[StaticTeam2Deco].Texture.ColR := DecoColor[Ranking[1].Rank-1].R;
        Statics[StaticTeam2Deco].Texture.ColG := DecoColor[Ranking[1].Rank-1].G;
        Statics[StaticTeam2Deco].Texture.ColB := DecoColor[Ranking[1].Rank-1].B;

      end;
    end;

    Text[TextNameTeam2].Visible := true;
    Statics[StaticTeam2].Visible := true;
    Statics[StaticTeam2BG].Visible := true;
    Statics[StaticTeam2Deco].Visible := true;
  end
  else
  begin
    Text[TextNameTeam2].Visible := false;
    Statics[StaticTeam2].Visible := false;
    Statics[StaticTeam2BG].Visible := false;
    Statics[StaticTeam2Deco].Visible := false;
  end;

  if (Length(Party.Teams) >= 3) then
  begin
    Text[TextNameTeam3].Text := UTF8String(Party.Teams[2].Name);

    //Set Deco Texture
    if Theme.PartyScore.DecoTextures.ChangeTextures then
    begin
      if (Length(Ranking) >= 3) and (Ranking[2].Rank >= 1) and (Ranking[2].Rank <= Length(DecoTex)) then
      begin
        DecoTex[Ranking[2].Rank-1].X := Statics[StaticTeam3Deco].Texture.X;
        DecoTex[Ranking[2].Rank-1].Y := Statics[StaticTeam3Deco].Texture.Y;
        DecoTex[Ranking[2].Rank-1].W := Statics[StaticTeam3Deco].Texture.W;
        DecoTex[Ranking[2].Rank-1].H := Statics[StaticTeam3Deco].Texture.H;
        Statics[StaticTeam3Deco].Texture.Free;
        Statics[StaticTeam3Deco].Texture := DecoTex[Ranking[2].Rank-1].Clone;
        Statics[StaticTeam3Deco].Texture.ColR := DecoColor[Ranking[2].Rank-1].R;
        Statics[StaticTeam3Deco].Texture.ColG := DecoColor[Ranking[2].Rank-1].G;
        Statics[StaticTeam3Deco].Texture.ColB := DecoColor[Ranking[2].Rank-1].B;
      end;
    end;

    Text[TextNameTeam3].Visible := true;
    Statics[StaticTeam3].Visible := true;
    Statics[StaticTeam3BG].Visible := true;
    Statics[StaticTeam3Deco].Visible := true;
  end
  else
  begin
    Text[TextNameTeam3].Visible := false;
    Statics[StaticTeam3].Visible := false;
    Statics[StaticTeam3BG].Visible := false;
    Statics[StaticTeam3Deco].Visible := false;
  end;

  //start Background-Music
  SoundLib.StartBgMusic;
end;

end.
