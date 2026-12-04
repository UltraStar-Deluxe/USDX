// UltraStar Community Edition - Karaoke Game
// SPDX-License-Identifier: GPL-2.0-or-later

unit UWindowsCaptureIdentity;
{$MODE Delphi}{$H+}

interface

type
  TWindowsCaptureMatch = (wcmNone, wcmModel, wcmUSB, wcmEndpoint);

function MatchWindowsCapture(const Endpoint, USB, Model, CandidateEndpoint,
  CandidateUSB, CandidateModel: UTF8String): TWindowsCaptureMatch;
function OtherWindowsCaptureHasPriority(Match, OtherMatch: TWindowsCaptureMatch;
  const Name, OtherName, CandidateName: UTF8String): boolean;

{$IFDEF MSWINDOWS}
function WindowsCaptureUSB(const Endpoint: UTF8String; out Serial, Model: UTF8String): UTF8String;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses Windows, SysUtils;
{$ENDIF}

function MatchWindowsCapture(const Endpoint, USB, Model, CandidateEndpoint,
  CandidateUSB, CandidateModel: UTF8String): TWindowsCaptureMatch;
begin
  if (Endpoint = '') or (CandidateEndpoint = '') then Exit(wcmNone);
  if (Endpoint = CandidateEndpoint) and
     ((USB = '') or (CandidateUSB = '') or (USB = CandidateUSB)) then Exit(wcmEndpoint);
  if (USB <> '') and (USB = CandidateUSB) then Exit(wcmUSB);
  if (Model <> '') and (Model = CandidateModel) then Exit(wcmModel);
  Result := wcmNone;
end;

function OtherWindowsCaptureHasPriority(Match, OtherMatch: TWindowsCaptureMatch;
  const Name, OtherName, CandidateName: UTF8String): boolean;
begin
  if OtherMatch <> Match then Exit(OtherMatch > Match);
  if not (Match in [wcmModel, wcmUSB]) or (CandidateName = Name) then Exit(false);
  // Sibling endpoints on the same USB device share its serial. Reserve the
  // sibling's original name. If neither name survived, wait for a fresh scan.
  Result := (CandidateName = OtherName) or (Match = wcmUSB);
end;

{$IFDEF MSWINDOWS}
function CM_Locate_DevNodeW(out Node: DWORD; InstanceID: PWideChar; Flags: DWORD): DWORD;
  stdcall; external 'cfgmgr32.dll';
function CM_Get_Parent(out Parent: DWORD; Node, Flags: DWORD): DWORD;
  stdcall; external 'cfgmgr32.dll';
function CM_Get_Device_IDW(Node: DWORD; Buffer: PWideChar; Length, Flags: DWORD): DWORD;
  stdcall; external 'cfgmgr32.dll';
function CM_Get_DevNode_Registry_PropertyW(Node, Prop: DWORD; Kind, Buffer,
  Size: PDWORD; Flags: DWORD): DWORD; stdcall; external 'cfgmgr32.dll';

function WindowsCaptureUSB(const Endpoint: UTF8String; out Serial, Model: UTF8String): UTF8String;
const
  CR_SUCCESS = 0;
  CM_DRP_CAPABILITIES = $10;
  CM_DEVCAP_UNIQUEID = $10;
var
  Node, Parent, Caps, Kind, Size: DWORD;
  Buffer: array[0..199] of WideChar;
  ID, ModelID: UnicodeString;
  Slash, Depth: integer;
begin
  Result := '';
  Serial := '';
  Model := '';
  if Endpoint = '' then Exit;

  ID := 'SWD\MMDEVAPI\' + UTF8Decode(Endpoint);
  if CM_Locate_DevNodeW(Node, PWideChar(ID), 0) <> CR_SUCCESS then Exit;
  for Depth := 1 to 16 do
  begin
    if CM_Get_Parent(Parent, Node, 0) <> CR_SUCCESS then Exit;
    Node := Parent;
    if CM_Get_Device_IDW(Node, @Buffer[0], Length(Buffer), 0) <> CR_SUCCESS then Exit;
    ID := UpperCase(UnicodeString(PWideChar(@Buffer[0])));
    if Copy(ID, 1, 8) <> 'USB\VID_' then Continue;
    Slash := Length(ID);
    while (Slash > 0) and (ID[Slash] <> '\') do Dec(Slash);
    if (Slash <= 5) or (Slash >= Length(ID)) then Exit;
    ModelID := Copy(ID, 5, Slash - 5);
    if Pos('&MI_', ModelID) <> 0 then Continue; // USB interface, not the physical device
    // Stop at this device even without a serial. Its parent can be a shared hub.
    Model := UTF8Encode(ModelID);
    Size := SizeOf(Caps);
    if (CM_Get_DevNode_Registry_PropertyW(Node, CM_DRP_CAPABILITIES, @Kind,
        @Caps, @Size, 0) <> CR_SUCCESS) or (Kind <> REG_DWORD) or
       (Size <> SizeOf(Caps)) or ((Caps and CM_DEVCAP_UNIQUEID) = 0) then Exit;
    Serial := UTF8Encode(Copy(ID, Slash + 1, MaxInt));
    Exit(UTF8Encode(ID));
  end;
end;
{$ENDIF}

end.
