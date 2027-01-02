# Modern interface (theme `Rampenlicht`)

The program draws this interface itself: glass with blur and refraction, round corners, tilted covers, a stage with a light show, particles and a winner ceremony. No picture files are needed for that.

Switch it on with Options → Themes → `Rampenlicht`. The skins `Buehnenlicht`, `Nordlicht` and `Abendrot` only differ in the light colors. All other themes keep their look.

## Requirements

OpenGL 3 with framebuffer objects and RGBA16F textures. If the shaders cannot be compiled, `Error.log` contains "Modern interface not available" and the elements are drawn without the effects.

If the frame rate drops below about 42 frames per second, the stage reduces its own resolution.

## For theme and skin authors

- A theme uses the interface with `Renderer = Material` in its section `[Theme]`. Themes without this line are not affected.
- Every picture that a skin can set in `[Textures]` has a name. If the skin sets no picture for a name, the program draws the element as defined in `src/base/UMaterial.pas`. A skin can therefore replace single elements with its own pictures.
- `Color1` to `Color4` in the section `[Light]` set the light colors (`R G B`). In the song selection, while singing and in the winner ceremony the stage takes the colors of the cover.

## Structure of the code

| File | Purpose |
|---|---|
| `src/shaders`, `tools/shader2pas.py` | shaders and the script that writes them to `shaders.inc` |
| `src/base/URenderer_Material.inc` | connection to OpenGL |
| `src/base/UMaterial.pas` | which element gets which surface |
| `src/base/UStage.pas` | stage, reaction to the music, particles |
| `src/base/UPaint.pas` | drawing commands for the new views |
| `src/base/UPhoto.pas` | player photos |
| `src/base/UDraw_Modern.inc` | note lanes and notes |
| `src/screens/*_Modern.inc` | player selection, song selection, winner ceremony, high scores |
| `src/screens/UStatPaint.pas` | tiles and rows of the statistics |
| `src/media/UVideo.pas` (`SearchBars`, `FitVideo`) | detection of black bars and video format |
| `TMenu.Steer` in `src/menu/UMenu.pas` | arrow keys by position |
| `src/screens/UScreenSongFolder*` | song folders in front of the song selection |
| `src/menu/UMenuSelectSlide_Modern.inc` | settings: switch, values side by side, list, volume |
| `src/base/UWindow.pas` | window, fullscreen and Windows display scaling |

The color in Options → Themes sets the color of everything that is selected (`AccentColor` in `UThemes.pas`, `INK_ACCENT` in `UPaint.pas`).

The algorithms for pitch and scoring are unchanged. What changed around them is described below.

## Microphones (all themes)

**Loudspeakers are not singing.** `UMicGuard.pas` compares the level of each mic (200 to 3000 Hz) with what the mixer plays. Where no note is due the mic hears only the loudspeakers, the ratio of both levels is learned there (20 % quantile of the last 400 values, valid from 25 on). Under a note the mic has to be 3 times louder than this ratio lets expect, 1.8 times while somebody is singing already. As it is a ratio, a higher gain does not help. Without music before the first note and without pauses nothing can be learned, then everything above the threshold counts as before. The filter rests while the mics are played back.

**Gain.** `LearnGain` raises quiet singing above the threshold and keeps the loudspeakers below it.

**Delay.** `Ini.MicDelay` applies to all mics, `InputDeviceConfig[].Offset` is the difference of each device. "Calibrate microphones" plays test tones and looks for them in every recording; channels of one device (SingStar adapters) share the result. Half the window of the pitch detection (43 ms) is added, what the playback position already takes into account is subtracted.

**Picture and sound.** A mic cannot see the screen, so this needs a person: a ball crosses a line in time with a ticking. `TIni.SetAVDelay` moves the mic delay the other way, the singing stays in time.

Phones as microphones: `usdx_phone/README.md`.
