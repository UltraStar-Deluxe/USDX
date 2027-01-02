package main

import (
	"os"
	"path/filepath"
)

// umziehen übernimmt die Daten der Fassungen bis 1.3.9, als das Modul noch handymikro hieß: gemerkte Telefone,
// gemessene Latenzen, PIN und Zertifikat. Danach entfernt es die alten Programmdateien, die beim Kopieren einer
// neuen Fassung über den Spielordner liegen bleiben. Fremde Dateien bleiben stehen, ein Fehler hält nichts auf.
func umziehen(modul string) {
	alt, neu := filepath.Join(filepath.Dir(modul), "handymikro"), filepath.Join(modul, "data")
	datenUmziehen(filepath.Join(alt, "data"), neu)
	spiel := filepath.Dir(filepath.Dir(modul))
	for _, f := range []string{"handymikro.exe", "handymikro.apk", "abgleich.wav"} {
		os.Remove(filepath.Join(alt, f))
	}
	if _, err := os.Stat(filepath.Join(spiel, "usdx_phone-Firewall.cmd")); err == nil {
		os.Remove(filepath.Join(spiel, "HandyMikro-Firewall.cmd"))
	}
	os.Remove(alt) // gelingt nur, wenn der Ordner leer ist
}

// datenUmziehen verschiebt jede Datei, die es am neuen Ort noch nicht gibt.
func datenUmziehen(alt, neu string) {
	liste, err := os.ReadDir(alt)
	if err != nil || os.MkdirAll(neu, 0o700) != nil {
		return
	}
	for _, e := range liste {
		ziel := e.Name()
		if ziel == "handymikro.log" {
			ziel = "usdx_phone.log"
		}
		von, nach := filepath.Join(alt, e.Name()), filepath.Join(neu, ziel)
		if _, err := os.Stat(nach); e.Type().IsRegular() && os.IsNotExist(err) {
			os.Rename(von, nach)
		}
	}
	os.Remove(alt)
}
