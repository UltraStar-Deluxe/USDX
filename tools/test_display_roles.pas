program TestDisplayRoles;
{$MODE Delphi}

uses
  UDisplayRoles;

var
  Roles: TDisplayRoles;
  SavedNames, Names: TDisplayNames;

procedure Check(Condition: boolean; const Scenario: string);
begin
  if Condition then Exit;
  WriteLn(Scenario);
  Halt(1);
end;

begin
  Roles := ReadDisplayRoles('', 6);
  Check(WriteDisplayRoles(Roles) = '100000', 'Default to the first display');
  Check(NextPlayerRole(Roles) = drPlayer2, 'Offer only the next player role');
  AssignDisplayRole(Roles, 1, drPlayer2);
  Check(NextPlayerRole(Roles) = drPlayer3, 'Offer the third role after assigning two');
  AssignDisplayRole(Roles, 2, drPlayer3);
  AssignDisplayRole(Roles, 3, drPlayer4);
  AssignDisplayRole(Roles, 4, drLyrics);
  AssignDisplayRole(Roles, 5, drVideo);
  Check(WriteDisplayRoles(Roles) = '123456', 'Keep all six distinct roles');
  AssignDisplayRole(Roles, 3, drPlayer1);
  Check(WriteDisplayRoles(Roles) = '123156', 'Allow the same player view on two displays');
  AssignDisplayRole(Roles, 0, drPlayer4);
  Check(WriteDisplayRoles(Roles) = '423156', 'Move the other role to swap the displays');
  AssignDisplayRole(Roles, 1, drUnused);
  Check(WriteDisplayRoles(Roles) = '302156', 'Compact the remaining player sequence');
  Roles := ReadDisplayRoles('000001', 1);
  Check(WriteDisplayRoles(Roles) = '1', 'Fall back when the configured display is unavailable');
  AssignDisplayRole(Roles, 0, drVideo);
  Check(WriteDisplayRoles(Roles) = '1', 'Retain one player display');
  Roles := ReadDisplayRoles('33456', 5);
  Check(WriteDisplayRoles(Roles) = '11256', 'Compact missing roles while preserving mirrors');
  AssignDisplayRole(Roles, 4, drLyrics);
  Check(WriteDisplayRoles(Roles) = '11255', 'Allow mirrored lyrics');
  Roles := ReadDisplayRoles('1166', 4);
  Check(CountDisplayRole(Roles, drVideo) = 2, 'Allow mirrored video');
  AssignDisplayRole(Roles, 0, drPlayer2);
  Check(WriteDisplayRoles(Roles) = '2166', 'Split a mirrored role into separate player screens');
  Check(WriteDisplayRoles(LegacyDisplayRoles(2, 1, 2)) = '21', 'Move the main display to the saved point');
  Check(WriteDisplayRoles(LegacyDisplayRoles(2, 1, 1)) = '01', 'Keep only the selected legacy display');
  Check(WriteDisplayRoles(LegacyDisplayRoles(1, 0, 2)) = '1', 'Use the available display');

  SavedNames := ReadDisplayNames('v1:Primary,Lyrics,Video');
  Names := ReadDisplayNames('v1:Video,Primary');
  Check(WriteDisplayRoles(ReadDisplayRoles('156', SavedNames, Names)) = '61',
    'Video retains its role when the middle output is disconnected and indexes reorder');
  Names := ReadDisplayNames('v1:Primary,Replacement,Video');
  Check(WriteDisplayRoles(ReadDisplayRoles('156', SavedNames, Names)) = '106',
    'A replacement does not inherit the unplugged named monitor role');

  SavedNames := ReadDisplayNames('v1:Display,Display');
  Check(WriteDisplayRoles(ReadDisplayRoles('12', SavedNames, SavedNames)) = '12',
    'Identical monitors retain index assignments');
  SavedNames := ReadDisplayNames('v1:Primary');
  Names := ReadDisplayNames('v1:Primary,New');
  Check(WriteDisplayRoles(ReadDisplayRoles('12', SavedNames, Names)) = '12',
    'A legacy second display can reconnect after migration');
  Names := ReadDisplayNames('v1:"Display, One","Panel ""Two"""');
  SavedNames := ReadDisplayNames(WriteDisplayNames(Names));
  Check((Length(SavedNames) = 2) and (SavedNames[0] = 'Display, One') and
    (SavedNames[1] = 'Panel "Two"'), 'Display name punctuation survives saving');
  WriteLn('Display role tests passed');
end.
