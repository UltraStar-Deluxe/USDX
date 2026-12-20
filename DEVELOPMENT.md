[![License](https://img.shields.io/badge/license-GPLv2-blue.svg)](LICENSE)

# Welcome to UltraStar Deluxe (USDX) development!

The intention of this document is to introduce you to USDX development.

### Commits older than 2016
In 2016 the project was moved from SourceForge (SVN) to Github (git).
Generally, you don't need to look at commits that aren't in the git history, but sometimes you'll want to check something.
A git version of this SVN can be found in the [legacy-sourceforge-svn-mirror](https://github.com/UltraStar-Deluxe/legacy-sourceforge-svn-mirror) repository.

### General information:
- Freepascal 3.0.0 or later is required for development
- Please use CamelCase naming. Classes/Units/Types/Functions should start with a capital letter and constants/values/instances should start with small letters
- You can use Windows or Linux or macOS for development just fine. See readme.md for Linux / macOS install instructions.
- As soon as whatever you changed works somewhat and doesn't break much of general gameplay, please commit it to the  git code repository. If you work on bigger parts, please use a separate branch and commit your changes there often, so that your work in progress is visible. No one will judge you on work-in-progress code quality - we don't get paid for this so screw the other people if they complain ;-) .
- There is Github Actions continuous integration set up. It will email project members if build of the master branch or some other branch is broken. This is quite helpful because linux users and other more tech savy users tend to run the most recent code so that they can use all the neat new features. Please keep them happy by not breaking too much of general singstar-like karaoke gameplay on the master branch. 
- If you start working on something that is more then just a small code change, please create an issue in the git repository issue tracker for that and assign it to yourself, so the other developers don't touch it in the mean time.
- Please write somewhat reusable code and split big problems into smaller functions. :)
- If you have questions, feel free to ask them on Discord (https://discord.gg/qfS2b7VwDG) or on the Github issue tracker.
- Don't let anyone else tell you what to work on. Do what you like and be free!
Have fun and enjoy working on a game that easily can hit 5.000 downloads in a week. This is very rewarding work and you can learn a lot!

### Whitespace checks
- CI checks trailing whitespace in changed lines under `src` (excluding `src/lib` and `src/webSDK`).
- Local one-liner (same check as CI, with `origin/master` as base):
  `git --no-pager -c core.whitespace=blank-at-eol diff --no-ext-diff --color --check "$(git merge-base HEAD origin/master)" -- './src' ':!./src/lib' ':!./src/webSDK'`
- Make targets:
  `make whitespace-check` (fails on issues), `make whitespace-warn` (warning only).
- Normal build targets (`make`, `make debug`, `make release`, ...) now run `whitespace-warn` after the compile step.
- If your base branch is different, override it:
  `BASE_REF=origin/main make whitespace-check`

### About the engine / used libraries:
- **SDL2** is used as general framework for spawning the window, getting keyboard / other input, and getting microphone and speaker device lists stuff. SDL2 also gets the OpenGL context for the window for us, plays the audio and, on Windows (or with `--without-portaudio`), records the microphones.
- **OpenGL** is used for all the graphics drawing + rendering stuff. Currently, this is using OpenGL 2.0 and later or OpenGL ES 2.0 and later.
- **projectM** is used for visualisation.
- **ffmpeg** is used for decoding video and audio files.
- **OpenCV** videoio is used for getting images from the webcam.
- **sqlite** is used for creating and accessing databases to store song scores and already scanned songs. Remember that changing database setup will require adding an automatic upgrade script or resetting the database file for all users and loosing ist content.


### Where the game starts...:
At the end of the `ultrastardx.dpr` file is the program start. It calls the main function from the `src/base/UMain.pas` file, which does all the initialisation (creating the instances of the screen classes, setting up the window, OpenGL, audio and scanning the song folders for song .txt/.xml files).
After that, the game starts a while() in which it first cleans the screen, shows the last calculated new screen frame, checks for key-presses, calculates the next screen frame and then restarts the while until the user decided to close the game (->break). Everything is recalculated and freshly drawn for every single frame. (if you have some free time and know SDL2/OpenGL, feel free to improve this so that for example static background images are only sent once from system memory to graphics card memory and then drawn from there.) 
The logic code about how to handle key pressed events for each screen can be found in `src/screens/Uscreen[*].pas` (this will later on be split up into models, views and controllers by refactoring. Feel free to help)

### Where to find stuff:
- `UMain`: main game loop, fps limiter, game initialization, mouse + keyboard handling (which is then passed to the specific game screen UScreen...)
- `UGraphic`: initializes graphics stuff + much of the game initialization, gets OpenGL handle, sets up SDL window
- `UDraw`: draws the notes, lyrics, ...
- `UScreenEdit` + `UScreenEditSub`: songs editor stuff
- `USong`: reads + parses single song xml or txt files
- `USongs`: scans folders for song files to load, provides song filtering, category and sorting
- `UIni`: reads + writes settings form the config.ini file
- `UTheme`: loads all the theme files and processes them
- `UScreenOptions`...: displays the various game screens + handles mouse + keyboard input

## ModernUI: 4K readiness and UI backlog

### 4K rendering findings

- `UGraphic` uses a virtual render area of 800x600 and calculates `VertexW` and `VertexH` from the actual window size. At 3840x2160, those factors are 4.8 horizontally and 3.6 vertically. Verify the final viewport/projection before changing layout scaling; the coordinate-to-pixel factors are not equal.
- `UMenuText` applies the theme font family, style, and logical size. `UText.FONT_STYLES` maps style 1 to `Bold` and style 3 to `BoldHighRes`; `UText.BuildFonts` defaults an unspecified `MaxResolution` to 64.
- The ModernUI main heading (`ModernUI.ini`, `[MainText1]`) uses Inter (`Font=3`), `Style=3` (`BoldHighRes`), and `Size=54`. The regular, bold, and outline Inter styles previously used the 64 default; their ModernUI-only limits are now 256, while `BoldHighRes` is 512. These larger font variants disable eager glyph precaching to limit startup memory. The font path uses FreeType-generated scalable fonts and custom font mipmap levels, not a single pre-rendered bitmap-font atlas.
- Raster assets below native 4K output size include the 1920x1080 main-background fallback (the `@4k` entry selects the existing 3840x2160 background), 300x112 main-menu buttons for 150x56 logical units, and a 27x27 main icon assigned 25x23 logical units. OpenGL uses linear magnification, which smooths enlargement but cannot restore missing detail. Small flat panel/button textures are intended to stretch and do not need high-resolution replacements.
- `Blue.ini` keeps the original texture mapping as the fallback and may provide an optional `@4k` entry. The renderer also applies its configured texture-size limit, so high-resolution variants are reduced by the renderer when a device limit is lower.

### 4K asset and scaling strategy

1. **Typography first:** ModernUI's prominent heading now selects Inter `BoldHighRes` (style index 3); Inter's regular/bold/outline caps are 256 and the high-resolution bold cap is 512. Other font families and numeric theme keys remain unchanged.
2. **Separate layout scale from asset density:** keep logical theme coordinates and calculate raster density from the actual rendered pixel size of each element. Do not resize hover visuals independently of their hitboxes. Any viewport or aspect-ratio adjustment must apply the inverse transform in mouse-coordinate parsing so `ParseMouse` remains aligned.
3. **Add high-density theme assets selectively:** the skin loader now recognizes an optional `<TextureKey>@4k` entry at 3840px width or 2160px height and falls back to the original key if the variant is absent. ModernUI uses its existing 3840x2160 background for `MainBG@4k`; the regular 1920x1080 main background remains the fallback. The 256px Material Symbols PNGs are retained for icons; small flat-color textures and 300x112 main-button fills are not duplicated because they contain no fine artwork to recover.
4. **Use mipmaps for what they solve:** mipmaps improve minification, not enlargement. Validate magnified assets at native resolution; retain a lower-density fallback for devices with lower texture limits or constrained VRAM.
5. **Verify at 800x600, 1920x1080, and 3840x2160:** compare text and rounded edges at 100% scale, check the selected font style and fallback fonts, and test mouse clicks on button boundaries before and after hover/focus transitions. The asset selection changes no logical coordinates or `ParseMouse` mapping. Run the existing Linux and Windows CI builds and whitespace checks after implementation.

### Prioritized UI backlog

- [ ] **Stage 1 — 4K typography and assets:** implementation is in place; complete visual/input verification at the listed resolutions and run Linux/Windows builds. Preserve existing theme keys and low-resolution fallbacks.
- [ ] **Stage 2 — Pause menu:** audit and finish the pause overlay in `src/screens/controllers/UScreenSingController.pas` and its interaction with `src/screens/UScreenPopup.pas`. The controller already contains pause selection and song-restart paths; verify keyboard/mouse selection, resume timing, and restart resets for song time, beat timer, lyrics, scores, audio, and video. Check popup close/resume behavior and prevent duplicate or dangling streams.
- [ ] **Stage 3 — Start and loading screens:** modernize `src/screens/UScreenMain.pas` and `src/screens/UScreenLoading.pas`, coordinating with `src/base/UGraphic.pas` loading-screen setup. Keep song discovery/loading progress responsive and test both cold start and a populated song library.
- [ ] **Stage 4 — Party mode:** apply the shared visual system across `UScreenPartyOptions`, `UScreenPartyPlayer`, `UScreenPartyNewRound`, `UScreenPartyRounds`, `UScreenPartyScore`, and tournament screens. Verify Classic, Free, and Tournament flows, team/player counts, navigation, and score transitions.
- [ ] **Stage 5 — Avatars and multiplayer:** review avatar selection and rendering in `src/screens/UScreenName.pas`, `src/base/UAvatars.pas`, and party player screens. Check missing-avatar fallbacks, multiple players, avatar sizing, and stable input hitboxes.
