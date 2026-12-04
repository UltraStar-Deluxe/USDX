program TestWindowsCaptureIdentity;
{$MODE Delphi}{$H+}

uses UWindowsCaptureIdentity;

procedure Check(Condition: boolean; const Message: string);
begin
  if Condition then Exit;
  WriteLn(StdErr, Message);
  Halt(1);
end;

var First, Second: TWindowsCaptureMatch;
begin
  // Both mics have the same display name, model and format. The order of
  // Windows' device list changes when they reconnect.
  First := MatchWindowsCapture('endpoint-A', 'usb-A', 'model', 'endpoint-B', 'usb-B', 'model');
  Second := MatchWindowsCapture('endpoint-B', 'usb-B', 'model', 'endpoint-B', 'usb-B', 'model');
  Check((First = wcmModel) and (Second = wcmEndpoint) and (Second > First),
    'Reserve the second endpoint for its assigned singer, even when the first is absent');
  Check(OtherWindowsCaptureHasPriority(First, Second, 'Mic', 'Mic (2)', 'Mic'),
    'An exact endpoint has priority even if its display name changed to that of a missing mic');

  First := MatchWindowsCapture('endpoint-A', 'usb-A', 'model', 'new-endpoint-A', 'usb-A', 'model');
  Second := MatchWindowsCapture('endpoint-B', 'usb-B', 'model', 'new-endpoint-A', 'usb-A', 'model');
  Check((First = wcmUSB) and (First > Second), 'A moved USB microphone keeps its singer');
  Check(not OtherWindowsCaptureHasPriority(First, Second, 'Mic', 'Mic (2)', 'Mic (2)'),
    'A USB serial has priority over another mic with the same model and display name');

  First := MatchWindowsCapture('old-mic', 'one-device', 'model', 'new-loopback', 'one-device', 'model');
  Second := MatchWindowsCapture('old-loopback', 'one-device', 'model', 'new-loopback', 'one-device', 'model');
  Check(OtherWindowsCaptureHasPriority(First, Second, 'Mic', 'Loopback', 'Loopback'),
    'A missing input must leave its sibling endpoint for the assigned singer');
  Check(not OtherWindowsCaptureHasPriority(Second, First, 'Loopback', 'Mic', 'Loopback'),
    'The assigned sibling can reopen its new endpoint');
  Check(OtherWindowsCaptureHasPriority(First, Second, 'Mic', 'Loopback', 'Unknown'),
    'A shared USB serial alone cannot distinguish renamed sibling endpoints');

  Check(MatchWindowsCapture('old', '', '', 'old', '', '') = wcmEndpoint,
    'Non-USB devices retain an exact endpoint match');
  Check(MatchWindowsCapture('old', '', '', 'new', '', '') = wcmNone,
    'An unrelated endpoint must not match by display name');
  Check(MatchWindowsCapture('old', 'serial-A', 'model', 'old', 'serial-B', 'model') = wcmModel,
    'A recycled endpoint with a different USB identity is only a possible substitute');
  Check(MatchWindowsCapture('old', 'serial-A', 'model', '', 'serial-A', 'model') = wcmNone,
    'Do not claim a stream without a verified endpoint');
  WriteLn('Windows capture identity checks passed');
end.
