// UltraStar Community Edition - Karaoke Game
// SPDX-License-Identifier: GPL-2.0-or-later

unit UDisplayRoles;

interface

{$IFDEF FPC}
  {$MODE Delphi}
{$ENDIF}

type
  TDisplayRole = (drUnused, drPlayer1, drPlayer2, drPlayer3, drPlayer4, drLyrics, drVideo);
  TDisplayRoles = array of TDisplayRole;
  TDisplayNames = array of string;

const
  MaxPlayerDisplays = Ord(drPlayer4);

function DisplayForRole(const Roles: TDisplayRoles; Role: TDisplayRole): integer;
procedure NormalizeRoles(var Roles: TDisplayRoles);
function ReadDisplayRoles(const Setting: string; Count: integer): TDisplayRoles; overload;
function ReadDisplayRoles(const Setting: string; const SavedNames, CurrentNames: TDisplayNames): TDisplayRoles; overload;
function WriteDisplayRoles(const Roles: TDisplayRoles): string;
function ReadDisplayNames(const Setting: string): TDisplayNames;
function WriteDisplayNames(const Names: TDisplayNames): string;
function LegacyDisplayRoles(Count, Primary, PlayerScreens: integer): TDisplayRoles;
function NextPlayerRole(const Roles: TDisplayRoles): TDisplayRole;
function CountDisplayRole(const Roles: TDisplayRoles; Role: TDisplayRole): integer;
procedure AssignDisplayRole(var Roles: TDisplayRoles; DisplayIndex: integer; Role: TDisplayRole);

implementation

uses Classes;

function DisplayForRole(const Roles: TDisplayRoles; Role: TDisplayRole): integer;
var
  I: integer;
begin
  for I := 0 to High(Roles) do
    if Roles[I] = Role then Exit(I);
  Result := -1;
end;

function CountDisplayRole(const Roles: TDisplayRoles; Role: TDisplayRole): integer;
var
  AssignedRole: TDisplayRole;
begin
  Result := 0;
  for AssignedRole in Roles do
    if AssignedRole = Role then Inc(Result);
end;

procedure NormalizeRoles(var Roles: TDisplayRoles);
var
  Role, Next: TDisplayRole;
  I: integer;
begin
  Next := drPlayer1;
  for Role := drPlayer1 to drPlayer4 do
  begin
    if DisplayForRole(Roles, Role) < 0 then Continue;
    for I := 0 to High(Roles) do
      if Roles[I] = Role then Roles[I] := Next;
    Next := Succ(Next);
  end;
  if (Next = drPlayer1) and (Length(Roles) > 0) then Roles[0] := drPlayer1;
end;

function ReadDisplayRoles(const Setting: string; Count: integer): TDisplayRoles;
var
  I, Value: integer;
begin
  Result := nil;
  if Count <= 0 then Exit;
  SetLength(Result, Count);
  for I := 0 to High(Result) do
  begin
    if I >= Length(Setting) then Break;
    Value := Ord(Setting[I + 1]) - Ord('0');
    if (Value >= Ord(Low(TDisplayRole))) and (Value <= Ord(High(TDisplayRole))) then
      Result[I] := TDisplayRole(Value);
  end;
  NormalizeRoles(Result);
end;

function WriteDisplayRoles(const Roles: TDisplayRoles): string;
var
  I: integer;
begin
  SetLength(Result, Length(Roles));
  for I := 0 to High(Roles) do Result[I + 1] := Chr(Ord('0') + Ord(Roles[I]));
end;

function UniqueDisplayIndex(const Names: TDisplayNames; const Name: string): integer;
var
  I: integer;
begin
  Result := -1;
  if Name = '' then Exit;
  for I := 0 to High(Names) do
    if Names[I] = Name then
    begin
      if Result >= 0 then Exit(-1);
      Result := I;
    end;
end;

function ReadDisplayRoles(const Setting: string; const SavedNames, CurrentNames: TDisplayNames): TDisplayRoles;
var
  SavedRoles: TDisplayRoles;
  Used, Matched: array of boolean;
  I, SavedIndex: integer;
begin
  if Length(SavedNames) = 0 then Exit(ReadDisplayRoles(Setting, Length(CurrentNames)));
  SavedRoles := ReadDisplayRoles(Setting, Length(Setting));
  Result := nil;
  SetLength(Result, Length(CurrentNames));
  SetLength(Used, Length(SavedRoles));
  SetLength(Matched, Length(CurrentNames));
  for I := 0 to High(CurrentNames) do
    if UniqueDisplayIndex(CurrentNames, CurrentNames[I]) = I then
    begin
      SavedIndex := UniqueDisplayIndex(SavedNames, CurrentNames[I]);
      if (SavedIndex >= 0) and (SavedIndex <= High(SavedRoles)) then
      begin
        Result[I] := SavedRoles[SavedIndex];
        Used[SavedIndex] := true;
        Matched[I] := true;
      end;
    end;
  // An unknown or duplicate identity can still use its corresponding slot.
  // A different named display must not inherit the role of an unplugged one.
  for I := 0 to High(CurrentNames) do
    if (I <= High(SavedRoles)) and not Used[I] and not Matched[I] and
       ((I > High(SavedNames)) or (SavedNames[I] = '') or
        (CurrentNames[I] = '') or (SavedNames[I] = CurrentNames[I])) then
      Result[I] := SavedRoles[I];
  NormalizeRoles(Result);
end;

function ReadDisplayNames(const Setting: string): TDisplayNames;
var
  List: TStringList;
  I: integer;
begin
  Result := nil;
  if Copy(Setting, 1, 3) <> 'v1:' then Exit;
  List := TStringList.Create;
  try
    List.StrictDelimiter := true;
    List.DelimitedText := Copy(Setting, 4, MaxInt);
    SetLength(Result, List.Count);
    for I := 0 to High(Result) do Result[I] := List[I];
  finally
    List.Free;
  end;
end;

function WriteDisplayNames(const Names: TDisplayNames): string;
var
  List: TStringList;
  Name: string;
begin
  List := TStringList.Create;
  try
    List.StrictDelimiter := true;
    for Name in Names do List.Add(Name);
    Result := 'v1:' + List.DelimitedText;
  finally
    List.Free;
  end;
end;

function LegacyDisplayRoles(Count, Primary, PlayerScreens: integer): TDisplayRoles;
var
  I: integer;
begin
  Result := nil;
  if Count < 1 then Exit;
  SetLength(Result, Count);
  if (Primary < 0) or (Primary >= Count) then Primary := 0;
  Result[Primary] := drPlayer1;
  if PlayerScreens <> 2 then Exit;
  for I := 0 to High(Result) do
    if I <> Primary then
    begin
      Result[I] := drPlayer2;
      Break;
    end;
end;

function NextPlayerRole(const Roles: TDisplayRoles): TDisplayRole;
begin
  for Result := drPlayer2 to drPlayer4 do
    if DisplayForRole(Roles, Result) < 0 then Exit;
  Result := drPlayer4;
end;

procedure AssignDisplayRole(var Roles: TDisplayRoles; DisplayIndex: integer; Role: TDisplayRole);
begin
  if (DisplayIndex < 0) or (DisplayIndex > High(Roles)) then Exit;
  if (Roles[DisplayIndex] = drPlayer1) and (Role in [drUnused, drLyrics, drVideo]) and
     (DisplayForRole(Roles, drPlayer2) < 0) and (CountDisplayRole(Roles, drPlayer1) = 1) then Exit;
  Roles[DisplayIndex] := Role;
  NormalizeRoles(Roles);
end;

end.
