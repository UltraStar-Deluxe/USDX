# UltraStar Deluxe local launcher prototype

This dependency-free Python/HTML launcher scans `.txt` songs, shows a five-cover roulette or a grid with an optional muted `#VIDEO` preview in the active roulette cover, edits UltraStar config values, and starts the game as a separate process. Song metadata appears directly below the covers. Its home screen links to Normal, Party, Settings, and Stats views.

## Run

From the repository root:

```sh
python3 launcher/server.py
```

Open `http://127.0.0.1:8765`. The server binds to loopback only. Enter the song directory, executable and config file if the detected defaults are not correct. Launcher-only paths are stored in the user's config directory; game settings are written to the selected `config.ini`.

The scanner reads `#TITLE`, `#ARTIST`, `#GENRE`, `#YEAR`, `#BPM`, `#COVER`, and `#VIDEO`. It uses `#COVER` first, then `cover.*` and the song-text filename with common image extensions. A `#VIDEO` file is previewed muted when the browser supports its format; otherwise the cover remains visible. Existing `[Directories]` `SongDir*` entries are preserved; a missing selected folder is appended using the first unused `SongDirN`.

The Audio settings expose microphone delay, A/V offset, boost and threshold, output buffer, volume sliders, and saved input-device latency/channel assignments. Device and channel controls are limited to entries already present in the selected config. Saving updates known settings while retaining unrelated INI keys.

The Party view opens the game menu using the configured player count. There is no separate Party CLI switch in this launcher; it keeps the existing `-configfile`, `-songpath`, and optional `-song` arguments unchanged.

## CLI verification and limitations

`src/base/UCommandLine.pas` parses single-dash switches. This launcher uses:

- `-configfile <absolute-path>` — selects the config file.
- `-songpath <directory>` — adds a song directory.
- `-song <absolute-song-txt>` — starts the specified song directly. The source's built-in help describes this as singing that song and exiting.

The parser also handles switches including `-fullscreen`, `-window`, `-joypad`, `-split`, `-nosplit`, `-depth 16|32`, `-screens 1|2`, `-check-songs`, `-debug`, `-benchmark`, `-nolog`, `-scorefile`, and `-renderer`. `-language` and `-resolution` take numeric indices in the current implementation. The built-in help lists only a subset.

The source confirms these arguments, but this checkout has no built `game/ultrastardx` or `game/ultrastardx.exe`, so an executable launch could not be smoke-tested here. The launcher passes arguments as an array without a shell. The game opens in its own window; browser-based UI cannot minimize/focus it or close its own tab reliably. A Tauri/native wrapper would need a small child-process/window-focus hook to hide and restore the launcher. `-song` is the game-side single-song auto-exit path; automatically closing the launcher itself is not implemented.
