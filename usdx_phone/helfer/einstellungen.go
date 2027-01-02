package main

import (
	"crypto/rand"
	"encoding/json"
	"fmt"
	"log"
	"math/big"
	"os"
	"path/filepath"
	"regexp"
	"sync"
	"time"
)

// Einstellungen liegen als eine JSON-Datei im Unterordner daten. Unbekannte Felder werden
// verworfen, fehlende ergänzt – ältere Dateien laufen dadurch ohne Umbau weiter.
type konfig struct {
	Port      int                  `json:"port"`                // HTTP und UDP; HTTPS liegt eins darüber
	Pin       string               `json:"pin"`                 // leer = ohne PIN
	Telefone  map[string]geraetCfg `json:"telefone"`            // gemerkte Telefone
	FunkPegel float64              `json:"funkPegel,omitempty"` // Lautstärke der Funkmikrofone beim Singen, 0..1
}

// geraetCfg gehört zu einem Telefon und bleibt über Sitzungen erhalten.
type geraetCfg struct {
	Name      string  `json:"name"`
	Gesicht   string  `json:"gesicht"`
	Platz     int     `json:"platz"`
	Pegel     float64 `json:"pegel"`
	PegelHand bool    `json:"pegelHand,omitempty"` // wahr = von Hand eingestellt, Automatik aus
	Abgleich  *int    `json:"abgleich,omitempty"`  // gemessene Korrektur in ms
	Justage   int     `json:"justage,omitempty"`   // von Hand, kommt zu Abgleich oder Schätzung hinzu
	Quelle    string  `json:"quelle,omitempty"`    // funk = gegen Funkmikrofon, lautsprecher = ohne
	Zuletzt   string  `json:"zuletzt"`
}

const standardPort = 8050

// maxJustage begrenzt die Justage von Hand auf ± so viele ms.
const maxJustage = 300

var (
	pinMuster = regexp.MustCompile(`^(\d{4,8})?$`)
	md5Muster = regexp.MustCompile(`^[0-9A-F]{32}$`)
	idMuster  = regexp.MustCompile(`^[0-9a-zA-Z-]{8,64}$`)
)

type einstellungen struct {
	sync.Mutex
	konfig
	datei string
}

func (k *konfig) pruefen() error {
	if k.Port == 0 {
		k.Port = standardPort
	}
	if k.Port < 1024 || k.Port > 65000 {
		return fmt.Errorf("Port %d liegt nicht zwischen 1024 und 65000", k.Port)
	}
	if !pinMuster.MatchString(k.Pin) {
		return fmt.Errorf("Die PIN braucht 4 bis 8 Ziffern")
	}
	if !(k.FunkPegel >= 0.2 && k.FunkPegel <= 0.8) {
		k.FunkPegel = 0
	}
	if k.Telefone == nil {
		k.Telefone = map[string]geraetCfg{}
	}
	for id, g := range k.Telefone {
		if !idMuster.MatchString(id) {
			delete(k.Telefone, id)
			continue
		}
		g.Name = saeubern(g.Name, 24)
		if !md5Muster.MatchString(g.Gesicht) {
			g.Gesicht = ""
		}
		if g.Platz < 0 || g.Platz > plaetze {
			g.Platz = 0
		}
		if !(g.Pegel >= minPegel && g.Pegel <= maxPegel) {
			g.Pegel = 1
		}
		if g.Abgleich != nil && abs(*g.Abgleich) > 500 {
			g.Abgleich = nil
		}
		if abs(g.Justage) > maxJustage {
			g.Justage = 0
		}
		k.Telefone[id] = g
	}
	return nil
}

func ladeEinstellungen(ordner string) *einstellungen {
	e := &einstellungen{datei: filepath.Join(ordner, "einstellungen.json")}
	b, err := os.ReadFile(e.datei)
	if err == nil {
		err = json.Unmarshal(b, &e.konfig)
		if err == nil {
			err = e.pruefen()
		}
		if err != nil {
			// Beschädigte Datei aufheben und mit Standardwerten weiterarbeiten.
			melde("Einstellungen unlesbar (%v), Standardwerte gelten", err)
			os.Rename(e.datei, e.datei+".defekt")
			e.konfig = konfig{}
		}
	}
	e.pruefen()
	return e
}

// sichern schreibt die Datei; der Aufrufer hält die Sperre.
func (e *einstellungen) sichern() {
	// Höchstens 60 Telefone merken, die ältesten fallen heraus.
	for len(e.Telefone) > 60 {
		alt, wann := "", "z"
		for id, g := range e.Telefone {
			if g.Zuletzt < wann {
				alt, wann = id, g.Zuletzt
			}
		}
		delete(e.Telefone, alt)
	}
	b, _ := json.MarshalIndent(e.konfig, "", "  ")
	if err := schreibeDatei(e.datei, b); err != nil {
		melde("Einstellungen nicht gespeichert: %v", err)
	}
}

func (e *einstellungen) geraet(id string) geraetCfg {
	e.Lock()
	defer e.Unlock()
	g, da := e.Telefone[id]
	if !da {
		g.Pegel = 1
	}
	return g
}

func (e *einstellungen) merke(id string, aendern func(*geraetCfg)) {
	e.Lock()
	defer e.Unlock()
	g, da := e.Telefone[id]
	if !da {
		g.Pegel = 1
	}
	aendern(&g)
	g.Zuletzt = time.Now().Format("2006-01-02 15:04")
	e.Telefone[id] = g
	e.sichern()
}

func (e *einstellungen) pin() string {
	e.Lock()
	defer e.Unlock()
	return e.Pin
}

// schreibeDatei ersetzt eine Datei in einem Schritt, damit nach einem Absturz keine halbe übrig bleibt.
func schreibeDatei(pfad string, b []byte) error {
	neu := pfad + ".neu"
	if err := os.WriteFile(neu, b, 0o600); err != nil {
		return err
	}
	return os.Rename(neu, pfad)
}

func neuePin() string {
	n, _ := rand.Int(rand.Reader, big.NewInt(10000))
	return fmt.Sprintf("%04d", n)
}

// saeubern entfernt Steuerzeichen und kürzt auf n Zeichen.
func saeubern(s string, n int) string {
	aus := make([]rune, 0, n)
	for _, r := range s {
		if len(aus) == n {
			break
		}
		if r >= ' ' && r != 0x7F && r != 0xFFFD {
			aus = append(aus, r)
		}
	}
	return string(aus)
}

// melde schreibt ins Protokoll daten/usdx_phone.log (Standardausgabe gehört dem Spiel).
func melde(f string, a ...any) { log.Printf(f, a...) }

func protokollOeffnen(ordner string) {
	pfad := filepath.Join(ordner, "usdx_phone.log")
	if i, err := os.Stat(pfad); err == nil && i.Size() > 1<<20 {
		os.Rename(pfad, pfad+".alt")
	}
	if f, err := os.OpenFile(pfad, os.O_CREATE|os.O_APPEND|os.O_WRONLY, 0o600); err == nil {
		log.SetOutput(f)
	}
}
