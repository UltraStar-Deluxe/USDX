#!/usr/bin/env bash
# usdx_phone bauen und prüfen. Alles Weitere: README.md
#   ./bauen.sh pruefen                       Go-Prüfungen, Oberfläche in Chromium, Ton der App
#   ./bauen.sh alles                         Windows-Programm und Android-App nach dist/
# Voraussetzungen: Go ab 1.27, Python 3 mit playwright und websockets, JDK, libandroid-json-org-java, Werkzeuge aus android/build.sh
set -euo pipefail
W=$(cd "$(dirname "$0")" && pwd); V=$(sed -n 's/^const version = "\(.*\)"/\1/p' "$W/helfer/main.go"); D=$W/dist
alles() {
  mkdir -p "$D"; (cd "$W/helfer" && GOOS=windows GOARCH=amd64 CGO_ENABLED=0 go build -trimpath -ldflags "-s -w -H windowsgui" -o "$D/usdx_phone.exe" .)
  bash "$W/android/build.sh"
}
case "${1:-}" in
  pruefen)
    (cd "$W/helfer" && go vet ./... && go test ./...)
    python3 "$W/tests/pruefstand/oberflaeche.py" "$(mktemp -d)"
    unshare -n bash -c "ip link set lo up; ip link add hm type veth peer name hm2; ip addr add 192.168.77.1/24 brd + dev hm; ip link set hm up; ip link set hm2 up; python3 '$W/tests/pruefstand/app_ton.py'" ;;
  alles) alles ;;
  *) sed -n 2,5p "$0" ;;
esac
