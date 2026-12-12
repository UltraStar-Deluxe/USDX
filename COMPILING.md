# Compiling
[Free Pascal](http://freepascal.org/) 3.0.0 or newer is required to compile UltraStar Deluxe. Using the newest version is suggested.
For linking and running the game, the following libraries are also required:
- SDL2, SDL2_image
- FFmpeg 4.0-9.0
- SQLite 3
- some fonts like DejaVu
- PortAudio (optional; an additional audio input the user can select, SDL is the default)
- Lua 5.1, 5.2, 5.3, 5.4, or 5.5
- OpenCV if you want webcam support
- projectM 4,x if you want audio visualisation support

## Compiling using make
### Install prequisites
#### Linux/BSD
Required libraries:
- Debian/Ubuntu: `git automake make gcc fpc libsdl2-image-dev libavformat-dev libavcodec-dev libavutil-dev libswresample-dev libswscale-dev libsqlite3-dev libfreetype6-dev portaudio19-dev libportmidi-dev liblua5.3-dev libopencv-videoio-dev fonts-dejavu`
- Fedora: `git automake make gcc fpc SDL2_image-devel ffmpeg-devel sqlite-devel freetype-devel portaudio-devel portmidi-devel lua-devel opencv-devel`
- Archlinux: see the dependencies in the [ultrastardx-git](https://aur.archlinux.org/packages/ultrastardx-git) AUR package

Optional libraries:
- [ProjectM](https://github.com/projectM-visualizer/projectm) visualization: You may need to compile this from source because 4.0 or later is required, but many distros still ship 2.x or 3.x
- Webcam: `g++ libopencv-dev` (Debian/Ubuntu)

#### MacOS (High Sierra and above)
- Install Homebrew. Follow instructions from [brew.sh](http://brew.sh)
- `brew install fpc` or get it from [freepascal.org](http://www.freepascal.org/down/i386/macosx.var)
- `xcode-select --install`
- `brew install sdl2 sdl2_image automake portaudio binutils sqlite freetype lua libtiff pkg-config ffmpeg opencv`

#### Windows using MSYS2
- Install [MSYS2](https://www.msys2.org). Use the UCRT64 environment
- Install [FPC](https://www.freepascal.org). Use the Win32 cross-to-Win64 installer so you get the Win64 RTL units.
- `pacman -S base-devel mingw-w64-ucrt-x86_64-toolchain mingw-w64-ucrt-x86_64-autotools mingw-w64-ucrt-x86_64-cmake mingw-w64-ucrt-x86_64-meson mingw-w64-ucrt-x86_64-ninja mingw-w64-ucrt-x86_64-git mingw-w64-ucrt-x86_64-ntldd mingw-w64-ucrt-x86_64-nasm patch`
- Add some information to `.bash_profile`:
  * Path to the cross compiler: `PATH="${PATH}:/c/FPC/3.2.2/bin/i386-win32"`
  * FPC config and base: `FPCCFG="/c/FPC/3.2.2/bin/i386-win32/fpc.cfg"` and `FPCDIR="/c/FPC/3.2.2"`

### Compile and run
- `git clone https://github.com/UltraStar-Deluxe/USDX`
- `cd USDX`
- Windows only: compile the DLLs with `make -C dists/windows install`
- `./autogen.sh`
- `./configure` (see optional flags below)
- `make` (on macOS: `make macos-standalone-app`)
- `./game/ultrastardx[.exe]` (on MacOS: `open "UltraStar Deluxe.app"`)

#### configure flags
* `--enable-debug`: Outputs warnings and errors from Error.log also to the console, and prints stacktraces when an EAccessViolation occurs.
* `--with-portaudio`: This is the default (if PortAudio is found). SDL audio input is always
  built in and is the default; PortAudio adds selectable audio inputs in Options » Record:
  WASAPI and ASIO on Windows (`dists/windows` builds PortAudio with the Steinberg ASIO SDK,
  see `game/LICENSE.asio-sdk.txt`), ALSA and JACK on Linux, Core Audio on macOS.
  If the selected input does not start, USDX falls back to SDL, then to the others.
* `--without-portaudio`: Build with SDL audio input only.
  SDL audio input supports newer platforms like PulseAudio and PipeWire.
  Opens each micophone soundcard with its native channel count and sample rate (if SDL is >= 2.0.16).
  With PulseAudio/PipeWire, channels beyond the first two only arrive separately
  if the device's channel layout matches SDL's: for 4 channels: FL FR FC LFE with
  SDL's pulseaudio driver, FL FR RL RR with its pipewire driver.
  Might fix issues experienced when using PortAudio on certain distributions.
* `--with-opencv`: Enable webcam support with OpenCV. By default, configure
  auto-detects OpenCV 3+ and disables webcam support if OpenCV is not found.
* `--without-opencv`: Build without webcam support even if OpenCV is installed.

## Compiling on Linux using flatpak-builder
- The manifest for our Flathub releases is in a different repository:
  *  `git clone --recurse-submodules https://github.com/flathub/eu.usdx.UltraStarDeluxe manifest-dir`
- The Flatpak manifest uses the org.freedesktop.Platform 23.08 runtime, which is available for the major architectures on the [Flathub](https://flathub.org/repo/flathub.flatpakrepo) remote. If it isn't available for your architecture, you can lower the version in the manifest. Below 23.08 you might want to add your own build of FFmpeg and dav1d for better file format support. For some architectures the runtime is not hosted by Flathub but can be downloaded from the [Freedesktop SDK](https://releases.freedesktop-sdk.io/freedesktop-sdk.flatpakrepo) remote.
- If you change the manifest to use a USDX source tree from your hard disk, the build has to be done outside of that tree since flatpak-builder will try to copy the whole source tree into the build directory. Also note that flatpak-builder will create a hidden directory `.flatpak-builder` in the directory it was called in where downloads and build results are cached.
- Assuming you can use the Flathub remote and you didn't already add it to your flatpak configuration, you can do it with
  * `flatpak remote-add --user flathub https://flathub.org/repo/flathub.flatpakrepo`
- Then building and installing the USDX flatpak is just a matter of
  * `flatpak-builder --user --install-deps-from=flathub --install build manifest-dir/eu.usdx.UltraStarDeluxe.yaml`
- The `.flatpak-builder` and `build` directories can be removed afterwards.
- Songs must be placed in `~/.var/app/eu.usdx.UltraStarDeluxe/.ultrastardx/songs`

# Windows installer
The CI does this for you, but if you need to do it manually:
- Create Windows portable version: zip the contents of the `game` directory
- Create Windows installer:
  * Install NSIS (also install the Graphics and Language components during setup)
  * Copy the DLLs from `game` to `installer/dependencies/dll`
  * `C:\...\makensis "installer/UltraStar Deluxe.nsi"` (this will take a while)
  * The .exe will be placed in `installer/dist`
