#!/usr/bin/env bash

set -e

FPC_VERSION=3.2.4
FPC_TAG="${FPC_VERSION//./_}" # Periods replaced with underscore per FPC convention
FPC_SHA256=d740b5ee5ea8afad263e88f9db27885ab9c228f1f02829695f4c2f9ee866b2b0

if [[ -z $DEPLOYMENT_TARGET_ARM64 ]]; then
    DEPLOYMENT_TARGET_ARM64=11.0
fi
if [[ -z $DEPLOYMENT_TARGET_X86_64 ]]; then
    DEPLOYMENT_TARGET_X86_64=11.0
fi
if [[ -z $INSTALL_PREFIX ]]; then
    INSTALL_PREFIX=$HOME/fpc
fi

# Download and extract FPC source
curl -L -O --output-dir $TMPDIR https://gitlab.com/freepascal.org/fpc/source/-/archive/release_$FPC_TAG/source-release_$FPC_TAG.tar.gz?ref_type=tags
echo "$FPC_SHA256 $TMPDIR/source-release_$FPC_TAG.tar.gz" | sha256sum -c -
tar -xf $TMPDIR/source-release_$FPC_TAG.tar.gz -C $TMPDIR
SOURCE_DIR=$TMPDIR/source-release_$FPC_TAG

# Clean installation prefix
rm -rf $INSTALL_PREFIX

# Build Apple Silicon compiler
make -C $SOURCE_DIR distclean all OPT="-XR$(xcrun --show-sdk-path) -WM$DEPLOYMENT_TARGET_ARM64"
make -C $SOURCE_DIR install INSTALL_PREFIX=$INSTALL_PREFIX
ln -s $INSTALL_PREFIX/lib/fpc/$FPC_VERSION/ppca64 $INSTALL_PREFIX/bin/ppca64

# Build x86_64 cross compiler
make -C $SOURCE_DIR distclean all OPT="-XR$(xcrun --show-sdk-path) -WM$DEPLOYMENT_TARGET_X86_64 -dFPC_SOFT_FPUX80" OS_TARGET=darwin CPU_TARGET=x86_64
make -C $SOURCE_DIR crossinstall OS_TARGET=darwin CPU_TARGET=x86_64 INSTALL_PREFIX=$INSTALL_PREFIX
ln -s $INSTALL_PREFIX/lib/fpc/$FPC_VERSION/ppcrossx64 $INSTALL_PREFIX/bin/ppcx64

# Generate fpc.cfg
mkdir -p $INSTALL_PREFIX/etc
$INSTALL_PREFIX/bin/fpcmkcfg -d basepath=$INSTALL_PREFIX/lib/fpc/\$fpcversion -o $INSTALL_PREFIX/etc/fpc.cfg

# Cleanup
rm -rf $SOURCE_DIR
rm -f $TMPDIR/source-release_$FPC_TAG.tar.gz
