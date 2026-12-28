# Chromatika

Chromatika applies four film-inspired colour profiles to photos. Select **Open** to choose
a photo using the system picker. The app starts with a bundled photograph.
Previews are limited to 1600 pixels on the long side. Tap a thumbnail to
apply the corresponding profile. Selecting another photo keeps the current
profile and resets the rotation and zoom.

Pinch to zoom from 1× to 5× and drag to pan. Lift one finger after a pinch
to continue panning. Hold for half a second to see the original, then
release to return to the selected profile. Double-tap to fit the image.
Rotate turns the image clockwise by 90°, keeping the zoom and the centre
of the crop where the image bounds allow.

On Android, choose Chromatika from another app's **Share** or **Open with**
menu to edit a single image. **Save** writes a full-resolution image to
`Pictures/Chromatika` on Android 10 and later. On older devices, choose a
destination in the system file picker. **Share** creates a temporary image
and opens Android's share sheet. Both actions apply the selected profile
and rotation to the whole image. Images with an alpha channel are exported
as PNG; other images are exported as JPEG. Exports keep the capture date
when available and omit location data. If a capture date has no time zone,
Chromatika uses the photo's indexed capture time or the device's time zone.
Zoom and pan affect only the preview.
The original photo must remain available until export finishes.

On desktop, use `+` and `-` to zoom, drag with the left mouse button to pan,
hold the button to compare, and double-click to fit. Select **Save** to
export the full image as PNG or JPEG.

## Building an unsigned Android APK

Use an x86-64 Linux host with Free Pascal 3.2.2, GCC, libc development files,
GNU Make, patch and GNU binutils for `arm-linux-gnueabi` and `aarch64-linux-gnu`.
Set `ANDROID_HOME` to an Android SDK with platform 36, Build Tools 36.0.0
and NDK 27.3.13750724. Put JDK 21 and Gradle 9.8.2 on `PATH`.

From the `android-fpc` branch, use a dedicated FPC checkout. The cross-compiler
build patches the Android runtime for shared library startup.

```sh
git submodule update --init --depth 1
git clone --depth 1 --branch release_3_2_2 https://gitlab.com/freepascal.org/fpc/source.git ../fpc-3.2.2
./build-scripts/cross.sh ../fpc-3.2.2
./build-scripts/android.sh
```

The output is `castle-engine-output/chromatika-unsigned.apk` for ARMv7 and
ARM64 devices running Android 7.0 or later.

## Desktop

With the Castle Game Engine build tool on `PATH`, run:

```sh
castle-engine compile --mode=debug --fast
./chromatika_gestures
```

## Tests

The gesture tests run independently of the rendering engine:

```sh
mkdir -p castle-engine-output/tests
fpc -Cr -Co -Fucode -FUcastle-engine-output/tests -FEcastle-engine-output/tests tests/gestures.pas
./castle-engine-output/tests/gestures
```

## Licences

Chromatika's source code is licensed under the [GNU General Public License, version 3](LICENSE).
See [Castle Game Engine](vendor/castle-engine/COPYING.md) for the engine license.

The four film colour profiles by **norayr** are licensed under
[CC BY-NC-SA 4.0](data/CC-BY-NC-SA-4.0.txt) with an
[additional permission for photography](data/PROFILE-LICENSE.txt).
You can use them for paid assignments and sell your finished photographs
without crediting Chromatika or sharing your photos under the same licence.
Commercial redistribution of the profiles themselves requires separate
permission from norayr.
