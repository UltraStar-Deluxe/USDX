#!/usr/bin/env bash

set -eo pipefail

if ! tput setaf 1 || ! tput bold || ! tput sgr0 ; then
	tput() { return 0 ; }
fi >/dev/null 2>/dev/null

root=$(pwd)

SRC="$root/deps"
mkdir -p "$SRC"
export SHELL=/bin/bash
ARCH=$(uname -m)
export PREFIX="$root/prefix/$ARCH"
export PATH="$PREFIX/bin:$PATH"
export LD_LIBRARY_PATH="$PREFIX/lib:$LD_LIBRARY_PATH"
PKG_CONFIG_PATH="$PREFIX/lib/pkgconfig:$PREFIX/share/pkgconfig:$PKG_CONFIG_PATH"
export CMAKE_PREFIX_PATH="$PREFIX:$CMAKE_PREFIX_PATH"
[ -f /.dockerenv ] && export PPC_CONFIG_PATH="$PREFIX/etc"

export LDFLAGS="-Wl,-z,now -Wl,-z,relro -L$PREFIX/lib"
export CPPFLAGS="-I$PREFIX/include"
export CFLAGS="-O2 $CPPFLAGS"
export CXXFLAGS="$CFLAGS"

export CC="gcc"
export CXX="g++"


# multicore compilation
makearg="-j$(nproc)"

hide() {
	echo "Silently executing $@"
	if ! "$@" > "$SRC/build.log" 2>&1 ; then
		cat "$SRC/build.log"
		exit 1
	fi
}

start_build() {
	[ -d "$SRC/$1" ] || return 1
	du -s "$PREFIX"
	date
	cd "$SRC/$1"
	if [ $# -gt 1 ] ; then
		shift
	fi
	tput setaf 2 && tput bold
	echo "==> Building $*"
	tput sgr0
	hash -r
}

activate_python() {
	if [ -e "$PREFIX/bin/activate" ] && [ -z "$VIRTUAL_ENV" ] ; then
		source "$PREFIX/bin/activate"
	fi
}

activate_python

will_install_python3_module() {
	if ! [ -x "$PREFIX/bin/python3" ] ; then
		python3 -m venv "$PREFIX"
	fi
	activate_python
}

clean_prefix() {
	tput setaf 2 && tput bold
	echo "==> Cleaning prefix"
	tput sgr0
	rm -rf "$PREFIX"
	mkdir -pv $PREFIX/{etc,bin,include,lib}
}

getver() {
	set -- `"$@" | tr '\n' ' ' | sed 's/\([^0-9[:space:]][0-9]*\|[[:space:]]\)*\(\<[0-9\.]\+\).*/\2/;s/\./ /g'` 0 0 0
	echo $(($1 * 1000000 + $2 * 1000 + $3))
}


task_cmake() {
	if ! start_build cmake ; then
		if [ `getver cmake3 --version` -gt `getver cmake --version` ] ; then
			ln -sv `which cmake3` "$PREFIX/bin/cmake"
		fi
		return 0
	fi
	rm -rf build
	mkdir -p build
	cd build
	hide ../bootstrap --parallel=$(nproc) --prefix="$PREFIX" -- -DCMAKE_INSTALL_LIBDIR:PATH="lib"
	hide make $makearg
	hide make install
	cd ..
	rm -r build
}

task_projectm() {
	start_build projectm projectm || return 0

	# This patch backports GCC 4.9 compatibility so that ProjectM can compile on Debian Jessie
	# When the AppImage OS is upgraded to a later release, the patch can be deleted
	patch -p1 < $root/projectM-gcc-4.9.patch

	# USDX defaults to the GLES renderer on ARM, and projectM 4.0 can only be built for either GL or GLES
	local gles=OFF
	[ "$ARCH" != "aarch64" ] || gles=ON

	cmake -DCMAKE_INSTALL_PREFIX="$PREFIX" -DCMAKE_BUILD_TYPE=Release -DENABLE_PLAYLIST=OFF -DENABLE_GLES=$gles
	make $makearg
	make install
	ln -s "$(pkg-config --variable=pcfiledir gl)/gl.pc" $PREFIX/lib/pkgconfig/opengl.pc
}

task_desktop_file_utils() {
	start_build desktop-file-utils || return 0
	CC="$CC" CXX="$CXX" meson setup --prefix "$PREFIX" --libdir=lib build
	ninja -C build $makearg
	ninja -C build install
	rm -Rf build
}

task_AppImageKit() {
	start_build AppImageKit || return 0
	patch -p1 < $root/appimagekit-deps.patch
	! pkg-config --exists libarchive || EXTRA_CMAKE_FLAGS="-DUSE_SYSTEM_LIBARCHIVE=ON"
	rm -rf build
	mkdir -p build
	cd build
	cmake \
		-DCMAKE_INSTALL_PREFIX="$PREFIX" \
		-DCMAKE_BUILD_TYPE="Release" \
		-DBUILD_TESTING=OFF \
		-DAPPIMAGEKIT_PACKAGE_DEBS=OFF \
		$EXTRA_CMAKE_FLAGS \
		..
	make $makearg
	make install
	cd ..
	unset EXTRA_CMAKE_FLAGS
	rm -fR build
}

task_libpng() {
	start_build libpng || return 0
	./configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" \
		--disable-static
	make $makearg
	make install
	hide make distclean
}

task_libwebp() {
	start_build libwebp || return 0
	./configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" \
		--disable-static --disable-libwebpmux --disable-gl --disable-sdl \
		--disable-png --disable-jpeg --disable-tiff --disable-gif --disable-wic
	make $makearg
	make install
	hide make distclean
}

task_wayland() {
	start_build wayland Wayland || return 0
	PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" meson setup --prefix "$PREFIX" --libdir=lib -Ddocumentation=false -Dtests=false -Ddtd_validation=false build
	ninja -C build $makearg
	ninja -C build install
	rm -Rf build
}

task_wayland_protocols() {
	start_build wayland-protocols || return 0
	PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" meson setup --prefix "$PREFIX" --libdir=lib -Dtests=false build
	ninja -C build $makearg
	ninja -C build install
	rm -Rf build
}

task_pulseaudio() {
	start_build pulseaudio || return 0
	mkdir -p $PREFIX/include/pulse $PREFIX/lib/pkgconfig
	cp src/pulse/*.h $PREFIX/include/pulse
	PA_API_VERSION=$(sed -n 's/^[[:space:]]*pa_api_version[[:space:]]*=[[:space:]]*//p' meson.build)
	cat > $PREFIX/include/pulse/version.h <<EOF
#ifndef fooversionhfoo
#define fooversionhfoo
#define PA_API_VERSION $PA_API_VERSION
#endif
EOF
	true | $CC -shared -o $PREFIX/lib/libpulse.so.0 -Wl,-soname,libpulse.so.0 -x c -
	ln -s libpulse.so.0 $PREFIX/lib/libpulse.so
	PA_VERSION=$(cat .tarball-version)
	sed -e "s:@prefix@:$PREFIX:;s:@exec_prefix@:$PREFIX:;s:@libdir@:$PREFIX/lib:;s:@includedir@:$PREFIX/include:;s:@PACKAGE_VERSION@:$PA_VERSION:;s:@PTHREAD_LIBS@:-pthread:;/^Libs.private/d;/^Requires:/d" < libpulse.pc.in > $PREFIX/lib/pkgconfig/libpulse.pc
}

task_pipewire() {
	start_build pipewire || return 0
	mkdir -p $PREFIX/include/pipewire/extensions $PREFIX/lib/pkgconfig
	cp src/pipewire/*.h $PREFIX/include/pipewire
	cp src/pipewire/extensions/*.h $PREFIX/include/pipewire/extensions
	cp -r spa/include/spa $PREFIX/include
	cp -r pipewire-jack/jack $PREFIX/include
	touch $PREFIX/include/pipewire/version.h
	true | $CC -shared -o $PREFIX/lib/libpipewire-0.3.so.0 -Wl,-soname,libpipewire-0.3.so.0 -x c -
	ln -s libpipewire-0.3.so.0 $PREFIX/lib/libpipewire-0.3.so
	true | $CC -shared -o $PREFIX/lib/libjack.so.0 -Wl,-soname,libjack.so.0 -x c -
	ln -s libjack.so.0 $PREFIX/lib/libjack.so
	PW_VERSION=$(sed -n "s/.*version[[:space:]]*:[[:space:]]*'\\([^']*\\)'.*/\1/p" meson.build | head -n1)
	cat > $PREFIX/lib/pkgconfig/libpipewire-0.3.pc <<EOF
Name: libpipewire
Description: stuff
Version: $PW_VERSION
Libs: -L$PREFIX/lib -lpipewire-0.3
Cflags: -I$PREFIX/include -D_REENTRANT
EOF
	cat > $PREFIX/lib/pkgconfig/jack.pc <<EOF
Name: jack
Description: stuff
Version: 1.9.17
Libs: -L$PREFIX/lib -ljack
Cflags: -I$PREFIX/include -D_REENTRANT
EOF
}

task_xkbcommon() {
	start_build xkbcommon || return 0
	mkdir -p $PREFIX/include/xkbcommon $PREFIX/lib/pkgconfig
	cp include/xkbcommon/*.h $PREFIX/include/xkbcommon
	true | $CC -shared -o $PREFIX/lib/libxkbcommon.so.0 -Wl,-soname,libxkbcommon.so.0 -x c -
	ln -s libxkbcommon.so.0 $PREFIX/lib/libxkbcommon.so
	XKBC_VERSION=$(sed -n "s/.*version[[:space:]]*:[[:space:]]*'\\([^']*\\)'.*/\1/p" meson.build | head -n1)
	cat > $PREFIX/lib/pkgconfig/xkbcommon.pc <<EOF
Name: xkbcommon
Description: stuff
Version: $XKBC_VERSION
Libs: -L$PREFIX/lib -lxkbcommon
Cflags: -I$PREFIX/include
EOF
}

task_sdl2() {
	start_build SDL2 || return 0
	bash ./autogen.sh
	sed -i 's/GBM_BO_USE_CURSOR\>/&_64X64/g' src/video/kmsdrm/SDL_kmsdrmmouse.c
	mkdir -p build
	cd build
	../configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" CFLAGS="$CFLAGS -std=gnu99" \
		--disable-arts --disable-esd --disable-nas \
		--disable-sndio --enable-pulseaudio-shared --enable-pulseaudio \
		--enable-pipewire --enable-pipewire-shared \
		--enable-jack --enable-jack-shared \
		--enable-video-opengl --disable-video-opengles1 \
		--enable-video-wayland --enable-wayland-shared \
		--enable-video-kmsdrm --enable-kmsdrm-shared \
		--disable-video-vulkan \
		--enable-x11-shared --disable-ibus --disable-fcitx --disable-ime \
		--disable-rpath
	make $makearg
	make install
	hide make distclean
}

task_libjpeg_turbo() {
	start_build libjpeg-turbo || return 0
	rm -rf build
	mkdir -p build
	cd build
	cmake \
		-DCMAKE_CACHEFILE_DIR="$(pwd)/out" \
		-DCMAKE_INSTALL_PREFIX="$PREFIX" \
		-DCMAKE_INSTALL_LIBDIR:PATH="lib" \
		-DCMAKE_BUILD_TYPE="Release" \
		-DCMAKE_C_FLAGS="$CFLAGS" \
		-DCMAKE_SHARED_LINKER_FLAGS="$LDFLAGS" \
		-DWITH_TURBOJPEG=OFF \
		-DWITH_JAVA=OFF \
		-DWITH_ARITH_ENC=OFF \
		-DWITH_MEM_SRCDST=OFF \
		-DENABLE_SHARED=ON \
		-DENABLE_STATIC=OFF \
		..
	make $makearg
	make install
	cd ..
	rm -r build
}

task_sdl2_image() {
	start_build SDL2_image || return 0
	bash ./autogen.sh
	./configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" \
		--disable-static --disable-jpg-shared --disable-png-shared --disable-webp-shared --disable-tif-shared --disable-tif --disable-stb-image
	make $makearg
	make install
	hide make distclean
}

task_sqlite() {
	start_build sqlite SQLite || return 0
	./configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" \
		--disable-static
	make $makearg
	make install
	hide make distclean
}

task_portaudio() {
	start_build portaudio PortAudio || return 0
	./configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" \
		--without-jack --disable-static
	make $makearg
	make install
	hide make distclean
}

task_portmidi() {
	start_build portmidi PortMidi || return 0
	cd "$SRC"
	find portmidi/ portmidi-debian/patches/ -type f | while read a ; do
		tr -d '\r' < "$a" > t
		cat t >$a
	done
	rm t
	cd portmidi/portmidi
	while read a ; do
		patch -l -N -r - -p1 < ../../portmidi-debian/patches/$a || true
	done < ../../portmidi-debian/patches/series
	rm -rf build
	mkdir -p build
	cd build
	cmake \
		-DCMAKE_CACHEFILE_DIR="$(pwd)/out" \
		-DCMAKE_INSTALL_PREFIX="$PREFIX" \
		-DCMAKE_INSTALL_LIBDIR:PATH="lib" \
		-DCMAKE_BUILD_TYPE="Release" \
		-DCMAKE_C_FLAGS="$CFLAGS" \
		-DCMAKE_CXX_FLAGS="$CXXFLAGS" \
		-DDCMAKE_SHARED_LINKER_FLAGS="$LDFLAGS" \
		..
	make $makearg portmidi-dynamic
	make -C pm_dylib install
	cd ..
	rm -r build
}

task_nasm() {
	start_build nasm NASM || return 0
	./configure --prefix="$PREFIX" CC="$CC" CXX="$CXX"
	hide make $makearg
	hide make install
	hide make distclean
}

task_openssl() {
	start_build openssl OpenSSL || return 0
	CC="$CC" CXX="$CXX" ./config --prefix="$PREFIX" no-hw threads shared zlib-dynamic
	hide make $makearg
	hide make install_sw install_ssldirs
	hide make distclean
}

task_python() {
	start_build python Python || return 0
	./configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX"
	hide make $makearg
	hide make install
	hide make distclean
}

task_ninja() {
	start_build ninja || return 0
	mkdir -p build
	cd build
	if cmake \
		-DCMAKE_CACHEFILE_DIR="$(pwd)/out" \
		-DCMAKE_INSTALL_PREFIX="$PREFIX" \
		-DCMAKE_INSTALL_LIBDIR:PATH="lib" \
		-DCMAKE_BUILD_TYPE="Release" \
		-DCMAKE_C_FLAGS="$CFLAGS" \
		-DCMAKE_SHARED_LINKER_FLAGS="$LDFLAGS" \
		..
	then
		hide make $makearg
		hide make install
		cd ..
	else
		cd ..
		./configure.py --bootstrap
		mv ninja "$PREFIX/bin"
		rm build.ninja
		find -name '*.pyc' | xargs rm
	fi
	rm -r build
}

task_meson() {
	start_build meson || return 0
	will_install_python3_module
	pip3 install .
}

task_dav1d() {
	start_build dav1d || return 0
	CC="$CC" CXX="$CXX" meson setup --prefix "$PREFIX" --libdir=lib -Denable_tools=false -Denable_tests=false build
	ninja -C build $makearg
	ninja -C build install
	rm -Rf build
}

task_nv_codec_headers() {
	start_build nv-codec-headers || return 0
	make PREFIX="$PREFIX" install
}

# only needed to build libva, the AppImage uses the system's libdrm (see scan_libs.py)
task_libdrm() {
	start_build libdrm || return 0
	CC="$CC" CXX="$CXX" meson setup --prefix "$PREFIX" --libdir=lib -Dauto_features=disabled -Dtests=false build
	ninja -C build $makearg
	ninja -C build install
	rm -Rf build
}

# DRM backend only (FFmpeg is built without X11). It loads the VA-API driver
# from the system, searched in the folders Debian/Ubuntu, Fedora/openSUSE and Arch use.
# gcc 4.9 defaults to C89.
task_libva() {
	start_build libva || return 0
	PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX" meson setup --prefix "$PREFIX" --libdir=lib -Dc_std=gnu99 -Dwith_x11=no -Dwith_glx=no -Dwith_wayland=no \
		-Ddriverdir="/usr/lib/$ARCH-linux-gnu/dri:/usr/lib64/dri:/usr/lib/dri" build
	ninja -C build $makearg
	ninja -C build install
	rm -Rf build
}

task_ffmpeg() {
	start_build ffmpeg FFmpeg || return 0
	# disable libdrm, currently only useful on devices that can use Rockchip MPP codecs
	PKG_CONFIG_PATH="$PKG_CONFIG_PATH" \
	./configure --prefix="$PREFIX" \
		--cc="$CC" \
		--cxx="$CXX" \
		--enable-gpl \
		--disable-static \
		--enable-shared \
		--enable-libdav1d \
		--disable-programs \
		--disable-doc \
		--disable-encoders \
		--disable-xlib \
		--disable-libxcb \
		--disable-libxcb-shm \
		--disable-libx264 \
		--disable-libx265 \
		--disable-libdrm \
		--disable-network \
		--disable-debug \
		--disable-indevs \
		--disable-outdevs \
		--disable-muxers \
		--disable-bsfs \
		--disable-filters \
		--disable-protocols \
		--disable-lzma \
		--disable-bzlib \
		--enable-vaapi \
		--enable-ffnvcodec \
		--disable-vdpau
	make $makearg
	make install
	hide make distclean
}

# task_fpc() {
# 	arch=$(uname -m)
# 	tput setaf 2 && tput bold
# 	echo "==> Installing fpc for $arch"
# 	cd "$SRC/fpc-$arch"
# 	tput sgr0
# 	printf "$PREFIX\nn\nn\nn" | ./install.sh
# 	"$PREFIX/lib/fpc/3.0.4/samplecfg" "$PREFIX/lib/fpc/3.0.4" "$PREFIX/etc"
# }

task_patchelf() {
	start_build patchelf PatchELF || return 0
	./configure --prefix="$PREFIX" PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CC="$CC" CXX="$CXX"
	hide make $makearg
	hide make install
	hide make distclean
}

task_lua() {
	start_build lua Lua || return 0
	eval `make pc | grep ^version=`
	patch -p1 < $root/lua-relocatable.patch
	make INSTALL_TOP="$PREFIX" MYCFLAGS="-DLUA_COMPAT_5_3 -DLUA_COMPAT_5_2 -DLUA_COMPAT_5_1 $CFLAGS -fPIC" LUA_A="liblua.so.$version" AR="\$(CC) -shared -ldl -lm -Wl,-soname,liblua.so.${version%.*} -o" RANLIB=true ALL='$(LUA_A)' linux $makearg
	make INSTALL_TOP="$PREFIX" TO_LIB="liblua.so.$version" INSTALL_EXEC=true INSTALL_BIN= install
	ln -s liblua.so.$version "$PREFIX/lib/liblua.so.${version%.*}"
	ln -s liblua.so.$version "$PREFIX/lib/liblua.so"
	mkdir -p $PREFIX/lib/pkgconfig
	make -s INSTALL_TOP="$PREFIX" pc > "$PREFIX/lib/pkgconfig/lua.pc"
	cat >> "$PREFIX/lib/pkgconfig/lua.pc" <<"EOF"
Name: Lua
Description: An Extensible Language
Version: ${version}
Requires:
Libs: -L${libdir} -llua
Cflags: -I${includedir}
EOF
	make clean
}

task_opencv() {
	start_build opencv OpenCV || return 0
	EXTRA_CMAKE_FLAGS=
	rm -rf build
	mkdir -p build
	cd build
	cmake \
		-DCMAKE_CACHEFILE_DIR="$(pwd)/out" \
		-DCMAKE_INSTALL_PREFIX="$PREFIX" \
		-DCMAKE_INSTALL_LIBDIR:PATH="lib" \
		-DCMAKE_BUILD_TYPE="Release" \
		-DDCMAKE_SHARED_LINKER_FLAGS="$LDFLAGS" \
		-DOPENCV_GENERATE_PKGCONFIG=ON \
		-DWITH_IPP=OFF \
		-DBUILD_TESTS=OFF \
		-DBUILD_opencv_apps=OFF \
		-DBUILD_opencv_calib3d=OFF \
		-DBUILD_opencv_dnn=OFF \
		-DBUILD_opencv_features2d=OFF \
		-DBUILD_opencv_flann=OFF \
		-DBUILD_opencv_gapi=OFF \
		-DBUILD_opencv_highgui=OFF \
		-DBUILD_opencv_java_bindings_generator=OFF \
		-DBUILD_opencv_ml=OFF \
		-DBUILD_opencv_objdetect=OFF \
		-DBUILD_opencv_photo=OFF \
		-DBUILD_opencv_python2=OFF \
		-DBUILD_opencv_python_bindings_generator=OFF \
		-DBUILD_opencv_python_tests=OFF \
		-DBUILD_opencv_stitching=OFF \
		-DBUILD_opencv_ts=OFF \
		-DBUILD_opencv_video=OFF \
		-DCV_TRACE=OFF \
		-DWITH_PROTOBUF=OFF \
		-DWITH_FFMPEG=OFF \
		-DWITH_ADE=OFF \
		-DWITH_QUIRC=OFF \
		-DWITH_GTK=OFF \
		-DWITH_TIFF=OFF \
		-DWITH_WEBP=OFF \
		-DWITH_JASPER=OFF \
		-DWITH_OPENJPEG=OFF \
		-DWITH_PNG=OFF \
		-DWITH_OPENEXR=OFF \
		-DWITH_GDAL=OFF \
		-DWITH_GDCM=OFF \
		-DWITH_IMGCODEC_HDR=OFF \
		-DWITH_IMGCODEC_SUNRASTER=OFF \
		-DWITH_IMGCODEC_PXM=OFF \
		-DWITH_IMGCODEC_PFM=OFF \
		$EXTRA_CMAKE_FLAGS \
		..
	make $makearg
	make install
	cd ..
	rm -r build
}

task_usdx() {
	start_build ../../.. UltraStar Deluxe
	local OUTPUT="$root/build/$ARCH"
	bash ./autogen.sh
	./configure --prefix=/usr PKG_CONFIG_PATH="$PKG_CONFIG_PATH" CMAKE_PREFIX_PATH="$CMAKE_PREFIX_PATH" CC="$CC" CXX="$CXX" --enable-debug --with-portaudio --with-libprojectM
	sleep 1
	make LDFLAGS="-O2 --sort-common --as-needed -z relro" INSTALL_DATADIR="../share/ultrastardx"
	rm -rf "$OUTPUT"
	make DESTDIR="$OUTPUT/" install
	ln -s "usr/share/icons/hicolor/256x256/apps/ultrastardx.png" "$OUTPUT/.DirIcon"
	ln -s "usr/share/icons/hicolor/scalable/apps/ultrastardx.svg" "$OUTPUT/ultrastardx.svg"
	ln -s "usr/share/applications/ultrastardx.desktop" "$OUTPUT/"
	appdata="$OUTPUT/usr/share/metainfo/ultrastardx.appdata.xml"
	version=`git describe --tags --match='v*' || true`
	if [ -n "$version" ] ; then
		version=${version#v}
		case "$version" in
		*-*-g*)	t=development ;;
		*)      t=stable
		esac
		if ! grep -q "version=\"$version\"" "$appdata" ; then
			set -- `git log -n 1 --pretty=format:%ci`
			release="<release version=\"$version\" type=\"$t\" date=\"$1T$2${3:0:3}:${3:3}\" />"
			if grep -q '<releases>' "$appdata" ; then
				sed -i 's%\([[:space:]]*\)<releases>%&\n\1  '"$release%" "$appdata"
			else
				sed -i 's%\([[:space:]]*\)</component>%\1  <releases>'"$release"'</releases>\n&%' "$appdata"
			fi
		fi
	fi
	ln -s usr/bin/ultrastardx "$OUTPUT/AppRun"
	make clean
}

# START OF BUILD PROCESS

if [ "$1" == "all_deps" ]; then
	tput setaf 2 && tput bold
	echo "==> Building all dependencies"
	tput sgr0

	clean_prefix
	echo

	echo
	task_cmake
	echo
	task_ninja
	task_openssl
	echo
	task_python
	echo
	task_meson
	echo
	task_desktop_file_utils
	echo
	task_AppImageKit
	echo
	task_nasm
	echo

	task_libjpeg_turbo
	echo
	task_libpng
	echo
	task_libwebp
	echo

	task_wayland
	echo
	task_wayland_protocols
	echo
	task_pulseaudio
	echo
	task_pipewire
	echo
	task_xkbcommon
	echo
	task_sdl2
	echo
	task_sdl2_image
	echo

	task_sqlite
	echo
	task_portaudio
	echo
	task_portmidi
	echo

	task_lua
	echo

	task_dav1d
	echo
	task_nv_codec_headers
	echo
	task_libdrm
	echo
	task_libva
	echo
	task_ffmpeg

	# if [ -f /.dockerenv ]; then
	# 	echo
	# 	task_fpc
	# fi

	echo
	task_patchelf

	echo
	task_opencv
	echo
	task_projectm

	touch "$PREFIX/built_libs"

elif [ ! -z "$1" ]; then
	if [ "$(type -t "task_$1")" = "function" ]; then
		"task_$1"
	else
		tput setaf 1 && tput bold
		echo "==> Error: Task '$1' does not exist"
		tput sgr0
	fi
else
	echo "Usage: ./tasks.sh <task|all_deps>"
fi
