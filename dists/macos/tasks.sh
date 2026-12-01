#!/usr/bin/env bash

set -e

if ! tput setaf 1 || ! tput bold || ! tput sgr0 ; then
	tput() { return 0 ; }
fi >/dev/null 2>/dev/null

root=$(pwd)

SRC="$root/deps"
mkdir -p "$SRC"
export SHELL=/bin/bash
HOST_ARCH=$(uname -m)
if [[ -z $ARCH ]]; then
	ARCH=$HOST_ARCH
fi

if [[ -z $MACOSX_DEPLOYMENT_TARGET ]]; then
	if [[ $ARCH == "arm64" ]]; then
		MACOSX_DEPLOYMENT_TARGET=11.0
	else
		MACOSX_DEPLOYMENT_TARGET=11.0
	fi
fi
export MACOSX_DEPLOYMENT_TARGET
export PREFIX="$root/prefix/$ARCH"
mkdir -p "$PREFIX"
export PATH="$PREFIX/bin:$PATH"
PKG_CONFIG_LIBDIR="$PREFIX/lib/pkgconfig"
shopt -s extglob

export CC=clang
export CXX=clang++
export CFLAGS="-O2 -arch $ARCH -mmacosx-version-min=$MACOSX_DEPLOYMENT_TARGET"
export CXXFLAGS="$CFLAGS"

CMAKE_DEFAULT_OPTIONS=(
"-G" "Ninja"
"-DCMAKE_BUILD_TYPE=None"
"-DCMAKE_INSTALL_PREFIX=$PREFIX"
"-DCMAKE_INSTALL_NAME_DIR=$PREFIX/lib"
"-DCMAKE_BUILD_WITH_INSTALL_RPATH=ON"
"-DCMAKE_PREFIX_PATH=$PREFIX"
"-DCMAKE_C_FLAGS=$CFLAGS"
"-DCMAKE_CXX_FLAGS=$CXXFLAGS"
"-DCMAKE_OSX_ARCHITECTURES=$ARCH"
"-DCMAKE_SYSTEM_PROCESSOR=$ARCH"
"-DCMAKE_SYSTEM_NAME=Darwin"
"-DCMAKE_OSX_DEPLOYMENT_TARGET=$MACOSX_DEPLOYMENT_TARGET"
"-DBUILD_SHARED_LIBS=ON"
"-Wno-author"
)

CONFIGURE_DEFAULT_OPTIONS=(
"--prefix=$PREFIX"
"--disable-static"
"--enable-shared"
)

# multicore compilation
makearg="-j$(sysctl -n hw.logicalcpu)"

declare -a deps

# Dependencies
deps+=('openssl,https://github.com/openssl/openssl/releases/download/openssl-3.5.9/openssl-3.5.9.tar.gz,603f5602e2eef00d77fbd429d34dcd5822bb301757a1bc9cdb24c670f1eb859a')
deps+=('SDL3,https://github.com/libsdl-org/SDL/releases/download/release-3.4.18/SDL3-3.4.18.tar.gz,9c75cf16330322c217dedd2e0609f1124f1b54b8633e763467b4684d0f4334a3')
deps+=('SDL2_compat,https://github.com/libsdl-org/sdl2-compat/releases/download/release-2.32.74/sdl2-compat-2.32.74.tar.gz,ec68abde77e2e459c8abc4f9587b8976b5d2a657b2bfda2fb3a079b0f8924588')
deps+=('SDL2_image,https://www.libsdl.org/projects/SDL_image/release/SDL2_image-2.8.12.tar.gz,393f5efb50536ec13ca4f4affb69cc9966d3c3f969e6c5e701faddf9f9785381')
deps+=('sqlite,https://sqlite.org/2026/sqlite-autoconf-3530100.tar.gz,83e6b2020a034e9a7ad4a72feea59e1ad52f162e09cbd26735a3ffb98359fc4f')
deps+=('freetype,https://download-mirror.savannah.gnu.org/releases/freetype/freetype-2.14.3.tar.xz,36bc4f1cc413335368ee656c42afca65c5a3987e8768cc28cf11ba775e785a5f')
deps+=('dav1d,https://downloads.videolan.org/pub/videolan/dav1d/1.5.4/dav1d-1.5.4.tar.xz,686616b7c69eb88d44459391ab25cac13b6647a3b288835c5784e71c1514a5c5')
deps+=('ffmpeg,https://ffmpeg.org/releases/ffmpeg-9.0.2.tar.xz,8c3850283eb25fa026482078a04051e0be17347b09ef81a0849bec15a96e002e')
deps+=('lua,https://www.lua.org/ftp/lua-5.5.1.tar.gz,1c4b4068d67061f2a2231ad2b5422e77acea1487ea9890f6320af614f4373dce')
deps+=('libwebp,https://storage.googleapis.com/downloads.webmproject.org/releases/webp/libwebp-1.6.0.tar.gz,e4ab7009bf0629fd11982d4c2aa83964cf244cffba7347ecd39019a9e38c4564')
deps+=('portaudio,https://github.com/PortAudio/portaudio/archive/refs/tags/v19.7.0.tar.gz,5af29ba58bbdbb7bbcefaaecc77ec8fc413f0db6f4c4e286c40c3e1b83174fa0')
PROJECTM_VERSION=4.1.8
deps+=('projectm',https://github.com/projectM-visualizer/projectm/releases/download/v$PROJECTM_VERSION/libprojectM-$PROJECTM_VERSION.tar.gz,f72135e8b8e5fd807f908537255b41ac7ba4830309265e830cb756535487239e)
deps+=('opencv,https://github.com/opencv/opencv/archive/refs/tags/5.0.0.tar.gz,b0528f5a1d379d59d4701cb28c36e22214cc51cf64594e5b56f2d3e6c0233095')

unset MAKEFLAGS # this interferes with some build systems

clean_prefix() {
	tput setaf 2 && tput bold
	echo "==> Cleaning prefix"
	tput sgr0
	rm -rf "$PREFIX"
	mkdir -pv $PREFIX/{etc,bin,include,lib}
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

task_openssl() {
	start_build openssl OpenSSL || return 1
	local target=darwin64-x86_64-cc
	if [[ $ARCH == arm64 ]]; then target=darwin64-arm64-cc; fi
	./Configure "$target" no-shared no-tests --prefix="$PREFIX/openssl" --libdir=lib
	make "$makearg" build_libs
	make install_dev
	install -m 644 LICENSE.txt "$PREFIX/openssl/LICENSE.txt"
}

task_libwebp() {
	start_build libwebp || return 0
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DWEBP_BUILD_ANIM_UTILS=OFF \
		-DWEBP_BUILD_CWEBP=OFF \
		-DWEBP_BUILD_DWEBP=OFF \
		-DWEBP_BUILD_GIF2WEBP=OFF \
		-DWEBP_BUILD_IMG2WEBP=OFF \
		-DWEBP_BUILD_VWEBP=OFF \
		-DWEBP_BUILD_WEBPINFO=OFF \
		-DWEBP_BUILD_LIBWEBPMUX=OFF \
		-DWEBP_BUILD_WEBPMUX=OFF \
		-DWEBP_BUILD_EXTRAS=OFF
	cmake --build build --target install --parallel
	rm -rf build
}

task_sdl3() {
	start_build SDL3 || return 0
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DSDL_TEST_LIBRARY=OFF
	cmake --build build --target install --parallel
	rm -rf build
}

task_sdl2_compat() {
	start_build SDL2_compat || return 0
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DSDL2COMPAT_TESTS=OFF \
		-DSDL2COMPAT_INSTALL=ON \
		-DSDL2COMPAT_X11=OFF
	cmake --build build --target install --parallel
	rm -rf build
	ln -s $PREFIX/lib/pkgconfig/sdl2-compat.pc $PREFIX/lib/pkgconfig/sdl2.pc
}

task_sdl2_image() {
	start_build SDL2_image || return 0
	patch -p1 < $root/sdl2_image-1-no-webp-anim.patch
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DSDL2IMAGE_BACKEND_STB=OFF \
		-DSDL2IMAGE_BACKEND_IMAGEIO=ON \
		-DSDL2IMAGE_JPG_SHARED=OFF \
		-DSDL2IMAGE_PNG_SHARED=OFF \
		-DSDL2IMAGE_WEBP_SHARED=OFF \
		-DSDL2IMAGE_AVIF=OFF \
		-DSDL2IMAGE_BMP=OFF \
		-DSDL2IMAGE_GIF=OFF \
		-DSDL2IMAGE_JXL=OFF \
		-DSDL2IMAGE_LBM=OFF \
		-DSDL2IMAGE_PCX=OFF \
		-DSDL2IMAGE_PNM=OFF \
		-DSDL2IMAGE_SVG=OFF \
		-DSDL2IMAGE_TGA=OFF \
		-DSDL2IMAGE_TIF=OFF \
		-DSDL2IMAGE_XCF=OFF \
		-DSDL2IMAGE_XPM=OFF \
		-DSDL2IMAGE_XV=OFF \
		-DSDL2IMAGE_QOI=OFF \
		-DSDL2IMAGE_SAMPLES=OFF
	cmake --build build --target install --parallel
	rm -rf build
}

task_sqlite() {
	start_build sqlite SQLite || return 0
	./configure "${CONFIGURE_DEFAULT_OPTIONS[@]}" LDFLAGS="-arch $ARCH"
	make $makearg
	make install
	make distclean
}

task_freetype() {
	start_build freetype || return 0
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DFT_DISABLE_HARFBUZZ=ON \
		-DFT_DISABLE_BROTLI=ON \
		-DFT_DISABLE_PNG=ON \
		-DFT_DISABLE_BZIP2=ON \
		-DFT_DISABLE_ZLIB=ON
	cmake --build build --target install --parallel
	rm -rf build
}

task_portaudio() {
	start_build portaudio || return 0
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DCMAKE_POLICY_VERSION_MINIMUM=3.5
	cmake --build build --target install --parallel
	rm -rf build
	ln -s $PREFIX/lib/libportaudio.dylib $PREFIX/lib/libportaudio.2.dylib
}

task_dav1d() {
	start_build dav1d || return 0
	local CROSS_SETUP=
	if [[ $ARCH != $TARGET_CPU ]]; then
		echo -e "[binaries]
c = ['clang', '-arch', '$ARCH']
ar = 'ar'
strip = 'strip'
nasm = 'nasm'

[host_machine]
system = 'darwin'
cpu_family = '$ARCH'
cpu = '$ARCH'
endian = 'little'" > cross_setup.txt
		CROSS_SETUP="--cross-file cross_setup.txt"
	fi
	meson setup --prefix "$PREFIX" --libdir=lib -Denable_tools=false -Denable_tests=false $CROSS_SETUP build
	meson install -C build
	rm -rf build
	rm -f cross_setup.txt
}

task_ffmpeg() {
	start_build ffmpeg FFmpeg || return 0
	export PKG_CONFIG_PATH=$PREFIX/lib/pkgconfig
	if [[ $ARCH != $HOST_ARCH ]]; then
		local CROSS_SETUP=(
			"--enable-cross-compile"
			"--arch=$ARCH"
			"--cc=clang -arch $ARCH"
			"--as=clang -arch $ARCH"
		)
	fi

	./configure \
		"${CONFIGURE_DEFAULT_OPTIONS[@]}" \
		--disable-avfilter \
		--disable-avdevice \
		--disable-doc \
		--enable-libdav1d \
		--disable-sdl2 \
		--disable-libvmaf \
		--disable-libaom \
		--enable-version3 \
		--disable-programs \
		--disable-doc \
		--disable-encoders \
		--disable-iconv \
		--disable-xlib \
		--disable-libxcb \
		--disable-libxcb-shm \
		--disable-libx264 \
		--disable-libx265 \
		--disable-vaapi \
		--disable-network \
		--disable-indevs \
		--disable-outdevs \
		--disable-muxers \
		--disable-bsfs \
		--disable-filters \
		--disable-protocols \
		--disable-lzma \
		--disable-bzlib \
		"${CROSS_SETUP[@]}"
	make $makearg
	make install
	make distclean
}

task_lua() {
	start_build lua Lua || return 0
	eval `make pc | grep ^version=`
	IFS=. read -r lua_major lua_minor lua_patch <<< "$version"
	make -s INSTALL_TOP="$PREFIX" pc > "$PREFIX/lib/pkgconfig/lua$lua_major.$lua_minor.pc"
	local lua_sources=(src/!(lua|luac).c)
	clang $CFLAGS -shared -o $PREFIX/lib/liblua$lua_major.$lua_minor.dylib "${lua_sources[@]}"
	cp src/lua.h src/luaconf.h $PREFIX/include
	echo -e "Name: Lua
Description: An Extensible Language
Version: ${version}
Requires:
Libs: -L\${libdir} -llua$lua_major.$lua_minor -lm
Cflags: -I\${includedir}
" >> "$PREFIX/lib/pkgconfig/lua$lua_major.$lua_minor.pc"
rm -f src/*.o
ln -s $PREFIX/lib/liblua$lua_major.$lua_minor.dylib $PREFIX/lib/liblua.dylib
}

task_opencv() {
	start_build opencv OpenCV || return 0
	# Note: OpenCV does not support CMake build type None
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DCMAKE_BUILD_TYPE=Release \
		-DBUILD_LIST=core,flann,geometry,imgproc,imgcodecs,videoio \
		-DWITH_AVFOUNDATION=ON \
		-DWITH_ZLIB=ON \
		-DBUILD_DOCS=OFF \
		-DBUILD_EXAMPLES=OFF \
		-DBUILD_TESTS=OFF \
		-DBUILD_PERF_TESTS=OFF \
		-DBUILD_opencv_apps=OFF \
		-DWITH_FFMPEG=OFF \
		-DWITH_GSTREAMER=OFF \
		-DWITH_JPEG=OFF \
		-DWITH_AVIF=OFF \
		-DWITH_PNG=OFF \
		-DWITH_TIFF=OFF \
		-DWITH_WEBP=OFF \
		-DWITH_OPENEXR=OFF \
		-DWITH_OPENGL=OFF \
		-DWITH_QT=OFF \
		-DWITH_GTK=OFF \
		-DWITH_IPP=OFF \
		-DCMAKE_VERBOSE=ON \
		-DOPENCV_GENERATE_PKGCONFIG=ON \
		-DOPENCV_BIN_INSTALL_PATH=bin \
		-DOPENCV_LIB_INSTALL_PATH=lib \
		-DOPENCV_CONFIG_INSTALL_PATH=lib/cmake/OpenCV
	cmake --build build --target install --parallel
	rm -rf build
}

task_projectm() {
	start_build projectm ProjectM || return 0
	cmake -S . -B build \
		"${CMAKE_DEFAULT_OPTIONS[@]}" \
		-DENABLE_PLAYLIST=OFF
	cmake --build build --target install --parallel
	echo -e "prefix=$PREFIX
libdir=\${prefix}/lib
includedir=\${prefix}/include
Name: ProjectM
Description: projectM Music Visualizer
Version: $PROJECTM_VERSION
Libs: -L\${libdir} -lprojectM-4
Cflags: -I\${includedir}
" > $PREFIX/lib/pkgconfig/projectM-4.pc
	rm -rf build
}

task_dl() {
	for i in "${deps[@]}"; do
		IFS=',' read -a dep <<< "$i"
		name="${dep[0]}"
		extract=yes
		case "$name" in //*)
			name=${name#//}
			extract=no
		esac
		url="${dep[1]}"
		hashA="${dep[2]}"
		filename="${url%/download}"
		bname="$(basename "$filename")"
		case "$filename" in
		*.zip)
			mkdir -p "deps/dl"
			hashB="$(sha256sum "deps/dl/$bname" 2> /dev/null | awk '{print $1}')"
			if [ ! -f "deps/dl/$bname" ] || [ "$hashA" != "$hashB" ]; then
				echo "Downloading $name from $url"
				curl -s -S -L "$url" -o "deps/dl/$bname"
				hashB="$(sha256sum "deps/dl/$bname" 2> /dev/null | awk '{print $1}')"
				if [ "$hashA" != "$hashB" ]; then
					echo "Hashes doesn't match!" "$hashA" "$hashB"
					exit 1
				fi
			fi
			[ $extract = yes ] || continue
			mkdir -p "deps/$name.tmp"
			echo "Extracting $name"
			unzip -q "deps/dl/$bname" -d "deps/$name.tmp"
			# rm "deps/dl/$bname"
			rm -rf "deps/$name"
			mkdir -p "deps/$name"
			mv "deps/$name.tmp/"* "deps/$name"
			rmdir "deps/$name.tmp"
			;;

		*.tar|*.tar.gz|*.tar.xz|*.tar.bz2|*.tgz)
			case "$filename" in
			*xz)	compressor=J ;;
			*bz2)	compressor=j ;;
			*gz)	compressor=z ;;
			*tgz)	compressor=z ;;
			*)	compressor= ;;
			esac
			mkdir -p "deps/dl"
			hashB="$(sha256sum "deps/dl/$bname" 2> /dev/null | awk '{print $1}')"
			if [ ! -f "deps/dl/$bname" ] || [ "$hashA" != "$hashB" ]; then
				echo "Downloading $name from $url"
				curl -s -S -L "$url" -o "deps/dl/$bname"
				hashB="$(sha256sum "deps/dl/$bname" 2> /dev/null | awk '{print $1}')"
				if [ "$hashA" != "$hashB" ]; then
					echo "Hashes doesn't match!" "$hashA" "$hashB"
					exit 1
				fi
			fi
			[ $extract = yes ] || continue
			echo "Extracting $name"
			rm -rf "deps/$name"
			mkdir -p "deps/$name"
			tar -x${compressor}f "deps/dl/$bname" -C "deps/$name" --strip-components=1
			;;

		*)
			mkdir -p deps
			hashB="$(sha256sum "deps/$name" 2> /dev/null | awk '{print $1}')"
			if [ ! -f "deps/$name" ] || [ "$hashA" != "$hashB" ]; then
				echo "Downloading $name from $url"
				curl -s -S -L "$url" -o "deps/$name"
				hashB="$(sha256sum "deps/$name" 2> /dev/null | awk '{print $1}')"
				if [ "$hashA" != "$hashB" ]; then
					echo "Hashes doesn't match!" "$hashA" "$hashB"
					exit 1
				fi
			fi
			echo "Extracting $name"
			chmod +x "deps/$name"
			;;
		esac
	done
}
if [ "$1" == "all_deps" ]; then
	tput setaf 2 && tput bold
	echo "==> Building all dependencies"
	tput sgr0

	clean_prefix
	echo

	task_openssl
	echo
	task_libwebp
	echo
	task_sdl3
	echo
	task_sdl2_compat
	echo
	task_sdl2_image
	echo
	task_sqlite
	echo
	task_dav1d
	echo
	task_portaudio
	echo
	task_ffmpeg
	echo
	task_lua
	echo
	task_freetype
	echo
	task_opencv
	echo
	task_projectm
	echo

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