# UltraStar Deluxe local launcher prototype

This launcher provides a static HTML/CSS/JavaScript UI, a Python development/fallback backend, and a minimal Tauri 2 native shell. The UI scans `.txt` songs, shows a five-cover roulette or a grid with a selected-song preview card, edits UltraStar config values, and starts the game as a separate process. Selecting “Jahr” in the sort menu groups songs by year, newest first; the roulette shows the selected song's year group above the covers, while the grid uses section headings and keeps the selected song highlighted beside its preview and details. Other sort modes show a flat list. Its home screen links to Normal, Party, Settings, and Stats views.

## Run

From the repository root:

```sh
python3 launcher/server.py
```

Open `http://127.0.0.1:8765`. The server binds to loopback only. Enter the song directory, executable and config file if the detected defaults are not correct. Launcher-only paths are stored in the user's config directory; game settings are written to the selected `config.ini`.

## Tauri shell

The Tauri 2 project is in `src-tauri/` and serves the same static files from `public/`; there is no separate frontend build step. With Rust and the platform's Tauri prerequisites installed, run `cargo run --manifest-path launcher/src-tauri/Cargo.toml` from the repository root. The JavaScript backend adapter uses Tauri `invoke()` when the native bridge is present and the Python HTTP API otherwise. Both backends use the same launcher settings directory.

The native commands cover config round-tripping, song scanning, safe argument-array process launch, launcher-window focus/return, and microphone input through CPAL. CPAL enumerates real input devices and matches them case-insensitively to saved `[Record]` `DeviceName[i]` entries, preserving saved channel assignments and marking unmatched entries missing. A selected channel opens one input stream and emits normalized RMS/peak levels to the settings UI; changing channels or stopping the test drops the prior stream. A dedicated worker keeps CPAL's non-thread-safe stream on its creating thread; Tauri state owns its stop handle and joins the worker when the application exits. Device matching depends on the names exposed by CPAL and may differ from names recorded by USDX's audio backend. The Python backend retains its explicit device/level stubs for development. In native mode the optional auto-exit setting closes the launcher after USDX exits; otherwise its window is restored and focused.

The scanner reads `#TITLE`, `#ARTIST`, `#GENRE`, `#YEAR`, `#BPM`, `#GAP`, `#PREVIEWSTART`, `#COVER`, `#VIDEO`, `#AUDIO`, and legacy `#MP3` tags. `#AUDIO` takes precedence over `#MP3`, matching USDX. Previews honor a positive `#PREVIEWSTART`; otherwise, the launcher detects repeated lyric-line sequences using USDX's refrain approach and calculates the first occurrence from BPM and GAP. Audio and video seek to the same time and play together; the video is rendered over the active roulette/grid cover, with the cover remaining visible if video playback fails. When a separate audio tag is present, its stream is volume-controlled and the video is muted to avoid doubled sound; otherwise, the video's own audio uses the preview settings. Streams are path-confined to the selected song folder and support byte ranges. Existing `[Directories]` `SongDir*` entries are preserved and selectable; a newly selected folder is appended using the first unused `SongDirN`.

The Audio settings expose microphone delay, A/V offset, boost and threshold, output buffer, game-volume sliders, input-device latency/channel assignments, and launcher preview mute/volume preferences. Player assignments support `Off` and players 1–12; duplicate player-to-channel assignments are rejected, and saved INI devices remain visible even when disconnected. Detected CPAL inputs can be appended to the selected config with their available channels (up to 64); the native backend verifies the device and channel range before writing `[Record]` `DeviceName[i]`, `Latency[i]`, and `ChannelX[i]` entries. Preview preferences are stored separately from the game's `[Sound] PreviewVolume` setting. Saving updates known settings while retaining unrelated INI keys. The Python backend continues to report that live device detection and level capture are unavailable.

The Party view offers Duo, Classic, and Tournament presets that save the selected player count and difficulty before launch. The launcher retains the existing `-configfile`, `-songpath`, and optional `-song` arguments. USDX has no Party-mode CLI switch in this checkout, so the binary opens its main menu; starting directly in a Party mode would require a native USDX startup hook that dispatches to the Party screen after initialization.

## CLI verification and limitations

`src/base/UCommandLine.pas` parses single-dash switches. This launcher uses:

- `-configfile <absolute-path>` — selects the config file.
- `-songpath <directory>` — adds a song directory.
- `-song <absolute-song-txt>` — starts the specified song directly. The source's built-in help describes this as singing that song and exiting.

The parser also handles switches including `-fullscreen`, `-window`, `-joypad`, `-split`, `-nosplit`, `-depth 16|32`, `-screens 1|2`, `-check-songs`, `-debug`, `-benchmark`, `-nolog`, `-scorefile`, and `-renderer`. `-language` and `-resolution` take numeric indices in the current implementation. The built-in help lists only a subset.

The source confirms these arguments, but this checkout has no built `game/ultrastardx` or `game/ultrastardx.exe`, so an executable launch could not be smoke-tested here. The launcher passes arguments as an array without a shell. The game opens in its own window; browser-based UI cannot minimize/focus it or close its own tab reliably. A Tauri/native wrapper would need a small child-process/window-focus hook to hide and restore the launcher. `-song` is the game-side single-song auto-exit path; automatically closing the launcher itself is not implemented.
