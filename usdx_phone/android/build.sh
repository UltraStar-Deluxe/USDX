#!/usr/bin/env bash
# Baut die Android-App (APK) von usdx_phone – ohne Android Studio, ohne Gradle, ohne Fremdbibliotheken.
#
# Voraussetzungen (Ubuntu/Debian):
#   sudo apt install openjdk-21-jdk-headless aapt apksigner zipalign dalvik-exchange android-sdk-platform-23 zip
#
# Bestandteile der APK:
#   - Android-Hülle:  android/java (Activity mit WebView, Aufnahme, Tonversand), android/res (Symbol), AndroidManifest.xml
#   - Weboberfläche:  helfer/web → assets/www (dieselben Dateien wie im Browser)
#
# Ergebnis: dist/usdx_phone-<Version>.apk. Der Schlüssel zum Signieren gehört nicht ins Repository:
#   HM_KEYSTORE       Datei mit dem Schlüssel, zum Beispiel aus
#                     keytool -genkeypair -keystore app.keystore -alias handymikro -keyalg RSA -keysize 4096 -validity 20000
#   HM_KEYSTORE_PASS  Kennwort dazu
# Android installiert ein Update nur mit demselben Schlüssel.
#
# Übersetzt wird gegen die Android-23-Schnittstellen (im Paketmanager verfügbar); die App nutzt nur
# Funktionen, die es seit Android 7 gibt. Zielversion (targetSdk) ist Android 15 (API 35): Ab API 36 ruft
# Android die Zurück-Taste nur noch über eine neuere Schnittstelle auf, die android-23 nicht kennt.
# resources.arsc bleibt unkomprimiert (-0 arsc) – Pflicht für Apps mit Zielversion ab Android 11.
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
AND="$ROOT/android"
BUILD="${BUILD_DIR:-$AND/.build}"
DIST="$ROOT/dist"
ANDROID_JAR="${ANDROID_JAR:-/usr/lib/android-sdk/platforms/android-23/android.jar}"
MIN_SDK=24
TARGET_SDK=35
KEYSTORE="${HM_KEYSTORE:?Datei mit dem App-Schluessel angeben, siehe Kopf dieser Datei}"
KS_PASS="${HM_KEYSTORE_PASS:?Kennwort des Schluessels angeben}"
KS_ALIAS="handymikro"

for tool in javac aapt dalvik-exchange zipalign apksigner; do
  command -v "$tool" >/dev/null 2>&1 || { echo "Werkzeug fehlt: $tool (siehe Kopf dieser Datei)"; exit 1; }
done
[ -f "$ANDROID_JAR" ] || { echo "android.jar fehlt: $ANDROID_JAR (Paket android-sdk-platform-23)"; exit 1; }

[ -f "$KEYSTORE" ] || { echo "App-Schlüssel fehlt: $KEYSTORE"; exit 1; }

VERSION="$(sed -n 's/^const version = "\(.*\)"/\1/p' "$ROOT/helfer/main.go")"
IFS=. read -r MAJ MIN PAT <<<"$VERSION"
VERSION_CODE=$((MAJ * 10000 + MIN * 100 + PAT))
APK="$DIST/usdx_phone-$VERSION.apk"
echo "== usdx_phone $VERSION (versionCode $VERSION_CODE)"

rm -rf "$BUILD"; mkdir -p "$BUILD/classes" "$BUILD/assets" "$DIST"

echo "== Weboberfläche kopieren"
mkdir -p "$BUILD/assets/www"; cp -r "$ROOT/helfer/web/." "$BUILD/assets/www/"; rm -f "$BUILD"/assets/www/einstellungen.* "$BUILD/assets/www/aufnahme.js"

echo "== Java übersetzen"
mkdir -p "$BUILD/gen"
aapt package -f -m -J "$BUILD/gen" -M "$AND/AndroidManifest.xml" -S "$AND/res" -I "$ANDROID_JAR"
javac -nowarn -Xlint:-options -source 8 -target 8 -bootclasspath "$ANDROID_JAR" -d "$BUILD/classes" \
  $(find "$AND/java" "$BUILD/gen" -name '*.java')
dalvik-exchange --dex --min-sdk-version=$MIN_SDK --output="$BUILD/classes.dex" "$BUILD/classes"

echo "== Paketieren"
aapt package -f -0 arsc -M "$AND/AndroidManifest.xml" -S "$AND/res" -A "$BUILD/assets" -I "$ANDROID_JAR" \
  --min-sdk-version $MIN_SDK --target-sdk-version $TARGET_SDK --version-code $VERSION_CODE --version-name "$VERSION" \
  -F "$BUILD/unsigned.apk"
(cd "$BUILD" && aapt add unsigned.apk classes.dex >/dev/null
 unzip -oq unsigned.apk AndroidManifest.xml && python3 "$AND/manifest.py" AndroidManifest.xml && zip -q unsigned.apk AndroidManifest.xml)
aapt dump xmltree "$BUILD/unsigned.apk" AndroidManifest.xml | grep -q '(0x01010599)=(type 0x10)0x90' || { echo "Dienstart fehlt im Manifest"; exit 1; }
zipalign -f 4 "$BUILD/unsigned.apk" "$BUILD/aligned.apk"

echo "== Signieren"
apksigner sign --ks "$KEYSTORE" --ks-pass "pass:$KS_PASS" --ks-key-alias "$KS_ALIAS" \
  --min-sdk-version $MIN_SDK --out "$APK" "$BUILD/aligned.apk"
rm -f "$APK.idsig"

echo "== Prüfen"
apksigner verify --print-certs --min-sdk-version $MIN_SDK "$APK" > "$BUILD/zertifikat.txt"
aapt dump badging "$APK" | grep -E "^(package|sdkVersion|targetSdkVersion|uses-permission|application-label:|launchable-activity)"
unzip -l "$APK" > "$BUILD/inhalt.txt"
for f in assets/www/index.html assets/www/app.js classes.dex resources.arsc; do
  grep -q " $f\$" "$BUILD/inhalt.txt" || { echo "Fehlt in der APK: $f"; exit 1; }
done
echo "== fertig: $APK ($(du -h "$APK" | cut -f1))"
