// usdx_phone – Telefone als Mikrofone für UltraStar Deluxe.
//
// Dieses Hilfsprogramm nimmt den Ton der Telefone entgegen (Browser über HTTPS, Android-App über UDP),
// ordnet ihn der Uhr des PCs zu und reicht ihn an das Spiel weiter. Das Spiel startet und beendet es.
package main

import (
	"fmt"
	"io"
	"os"
	"path/filepath"
	"strconv"
)

const version = "1.4.4"

func main() {
	prog, err := os.Executable()
	if err != nil {
		prog = os.Args[0]
	}
	if len(os.Args) > 1 && os.Args[1] == "--spiel" {
		umziehen(filepath.Dir(prog))
	}
	ordner := filepath.Join(filepath.Dir(prog), "data")
	if !beschreibbar(ordner) { // z. B. Installation unter C:\\Programme
		if k, err := os.UserConfigDir(); err == nil {
			ordner = filepath.Join(k, "usdx_phone")
			datenUmziehen(filepath.Join(k, "HandyMikro"), ordner)
			os.MkdirAll(ordner, 0o700)
		}
	}
	protokollOeffnen(ordner)
	appDatei = filepath.Join(filepath.Dir(prog), "usdx_phone.apk")

	z := &zentrale{aus: &spielausgabe{w: os.Stdout}, einst: ladeEinstellungen(ordner), telefone: map[token]*telefon{}}
	z.ziel = z.einst.FunkPegel
	z.stand.schwelle, z.stand.lage, z.stand.bilder = 0.1, "menue", map[string]string{}

	// Ohne Spiel (Doppelklick, Test): im Fenster melden statt Blöcke auszugeben
	allein := len(os.Args) > 1 && os.Args[1] == "--allein"
	if len(os.Args) < 2 || (os.Args[1] != "--spiel" && !allein) {
		fmt.Println("usdx_phone", version, "wird von UltraStar Deluxe gestartet. Zum Testen ohne Spiel: --allein")
		return
	}
	if allein {
		z.aus.w = io.Discard
	}
	melde("usdx_phone %s startet", version)
	if err := z.starten(ordner); err != nil {
		melde("Start fehlgeschlagen: %v", err)
		z.aus.zeile("fehler", err.Error())
		fmt.Fprintln(os.Stderr, err)
		if !allein {
			io.Copy(io.Discard, os.Stdin)
		}
		os.Exit(1)
	}
	z.aus.zeile("hallo", version, strconv.Itoa(protokoll), strconv.Itoa(z.http))
	go z.adresseMelden(ordner)
	if allein {
		fmt.Println("usdx_phone läuft:", z.adresse(), "  Einstellungen:", fmt.Sprintf("http://localhost:%d/einstellungen", z.http))
		select {}
	}
	z.spielLesen(os.Stdin)
	melde("Spiel beendet, usdx_phone endet")
}

func beschreibbar(ordner string) bool {
	if os.MkdirAll(ordner, 0o700) != nil {
		return false
	}
	p := filepath.Join(ordner, "probe.tmp")
	if os.WriteFile(p, nil, 0o600) != nil {
		return false
	}
	os.Remove(p)
	return true
}
