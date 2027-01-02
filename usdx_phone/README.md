# usdx_phone: phones as microphones

Players scan a QR code and sing into their phone, in the browser or in the Android app. Everything stays in the local network, the helper only accepts private addresses. Without the helper the game runs as before.

| Part | Folder | Purpose |
|---|---|---|
| Helper (Go, standard library only) | `helfer` | web server, receives the sound, aligns the clocks, hands 48 kHz samples to the game |
| Web interface | `helfer/web` | the same files in the browser and in the app |
| Android app (Java, no Gradle) | `android` | records without the sound processing of the phone, sends by UDP |
| Game side | `src/base/UUsdxPhone.pas`, `src/screens/UHandyAnzeige.pas` | starts the helper, reads sound and messages over standard input and output, view with QR code and calibration |

## Build

    cd usdx_phone/helfer
    GOOS=windows CGO_ENABLED=0 go build -ldflags "-s -w -H windowsgui" -o ../../game/plugins/usdx_phone/usdx_phone.exe .
    cp ../plugin/abgleich.wav ../../game/plugins/usdx_phone/

`usdx_phone/bauen.sh alles` also builds the app. It needs your own signing key (`HM_KEYSTORE`, `HM_KEYSTORE_PASS`), none is part of this repository. `go test ./...` in `helfer` runs the unit tests.

Windows asks once for the firewall, `usdx_phone-Firewall.cmd` sets the rule without the question. The browser shows a warning for the self-signed certificate once, browsers only allow the microphone on encrypted pages.

## Timing

Every packet carries the time of the recording. The helper compares the clock of the phone with its own (shortest of many round trips, like NTP), so the delay of the network does not change the score. The rest, the buffer inside the phone, is measured with test tones from the loudspeakers, separately for each phone.

Comments in this folder are German, the game side is commented in English.
