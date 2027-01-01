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

Pitch detection, timing, scoring and saving of results are unchanged. The database code only has additional read queries for high scores and statistics.
