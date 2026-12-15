#!/usr/bin/env bash

set -eo pipefail

while true ; do
	case "$1" in
	--dockerfile)
		only_dockerfile=1
		shift
		;;
	--use-existing=*)
		use_existing="${1#*=}"
		shift
		;;
	*)
		break
		;;
	esac
done

targetarch="${ARCH-$(uname -m)}"

if [ "$targetarch" == "x86_64" ]; then
	imagename="usdx/buildenv:jessie"
	from="debian/eol:jessie"
	fpcpackage="https://downloads.freepascal.org/fpc/dist/3.2.2/x86_64-linux/fpc-3.2.2.x86_64-linux.tar"
	fpcsha256="5adac308a5534b6a76446d8311fc340747cbb7edeaacfe6b651493ff3fe31e83"
	prefixcmd="linux64"
	platform="linux/amd64"
	extrapkgs=""
elif [ "$targetarch" == "aarch64" ]; then
	imagename="usdx/buildenv:jessie-aarch64"
	from="debian/eol:jessie"
	fpcpackage="https://downloads.freepascal.org/fpc/dist/3.2.2/aarch64-linux/fpc-3.2.2.aarch64-linux.tar"
	fpcsha256="b39470f9b6b5b82f50fc8680a5da37d2834f2129c65c24c5628a80894d565451"
	prefixcmd="linux64"
	platform="linux/arm64"
	# projectM is built with GLES on aarch64
	extrapkgs="libgles2-mesa-dev"
else
	echo "Unsupported architecture: $targetarch"
	exit 1
fi

replacements="
	s!%%from%%!$from!g;
	s!%%fpcpackage%%!$fpcpackage!g;
	s!%%fpcsha256%%!$fpcsha256!g;
	s!%%extrapkgs%%!$extrapkgs!g;
"

if [ "$only_dockerfile" = 1 ] ; then
	sed -r "$replacements" Dockerfile.in
	exit 0
fi

SUDO=
if docker -v > /dev/null && ! docker version >/dev/null 2>&1 ; then
	echo Assuming sudo has to be used to be able to connect to Docker daemon
	SUDO=sudo
fi

if [ -z "$use_existing" ] ; then
	sed -r "$replacements" Dockerfile.in | $SUDO docker build --platform "$platform" --force-rm=true --rm -t "$imagename" -
else
	imagename="$use_existing"
fi

$SUDO docker run --rm -it --platform "$platform" \
	-v "$(realpath ../..):/src" \
	-v "/etc/passwd:/etc/passwd:ro" \
	-v "/etc/group:/etc/group:ro" \
	--user $(id -u):$(id -g) \
	-e "TERM=$TERM" \
	-e "PS1=[\u@$(tput setaf 6)$(tput bold)\h:$(uname -m)$(tput sgr0) \W]\$ " \
	-h "usdxbuilder" \
	-w /src/dists/linux \
	"$imagename" \
	"$prefixcmd" "$@"
