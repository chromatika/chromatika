#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
export ANDROID_HOME=${ANDROID_HOME:-${ANDROID_SDK_ROOT:?}}
export ANDROID_NDK_ROOT=${1:-$ANDROID_HOME/ndk/27.3.13750724}
export CASTLE_ENGINE_PATH=$PWD/castle-engine-output/engine
tools=$CASTLE_ENGINE_PATH/tools
export PATH="$PWD/castle-engine-output/toolchain/bin:$tools/build-tool:$PATH"
test -x castle-engine-output/toolchain/bin/fpc
mkdir -p "$tools/build-tool/data/android/services"
cp -r vendor/castle-engine/{src,castle-fpc.cfg,castle-fpc-messages.cfg} "$CASTLE_ENGINE_PATH/"
cp -r vendor/castle-engine/tools/common-code "$tools/"
cp -r vendor/castle-engine/tools/build-tool/{code,embedded_images,embedded_templates,castle_engine.dpr,castle-engine_compile.sh} "$tools/build-tool/"
cp -r vendor/castle-engine/tools/build-tool/data/{*.pas,standalone,default_launch_images} "$tools/build-tool/data/"
cp -r vendor/castle-engine/tools/build-tool/data/android/{integrated,library_template_integrated.lpr} "$tools/build-tool/data/android/"
cp -r android/chromatika_picker "$tools/build-tool/data/android/services/"

# The PNG profiles trigger CGE's prebuilt Android service automatically.
# Use the engine's Pascal decoder for these assets instead.
sed -i 's/^  Result := Manifest.Dependencies;$/  Result := Manifest.Dependencies - [depPng];/' \
    "$tools/build-tool/code/toolproject.pas"

# Stop after generating the Gradle project. CGE otherwise selects a debug
# package when no release signing credentials are present.
sed -i -e '/^  CalculateSigningProperties(PackageMode);$/d' \
    -e 's/^  RunGradle(PackageMode);$/  Exit;/' "$tools/build-tool/code/toolandroid.pas"
(
    cd "$CASTLE_ENGINE_PATH"
    ./tools/build-tool/castle-engine_compile.sh
)
mkdir -p castle-engine-output/release
cp -r code data icon.png chromatika_gestures.dpr CastleEngineManifest.xml castle-engine-output/release/
cd castle-engine-output/release
castle-engine package --target=android --mode=release --compiler-option=-dCASTLE_DISABLE_LIBPNG
cd castle-engine-output/android/project
# All native code is built by FPC. The default CMake project has no targets.
sed -i -e '/^        externalNativeBuild {/,/^        }/d' \
    -e '/^    externalNativeBuild {/,/^    }/d' \
    -e '/^android {$/a\    packaging.jniLibs.useLegacyPackaging = true' app/build.gradle
gradle assembleRelease
cp app/build/outputs/apk/release/app-release-unsigned.apk ../../../../chromatika-unsigned.apk
