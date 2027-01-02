package main

import (
	"bufio"
	"encoding/binary"
	"io"
	"strconv"
	"strings"
	"sync"
)

// Verbindung zum Spiel über Standardein- und -ausgabe. Das Spiel startet das Hilfsprogramm;
// endet das Spiel, schließt sich die Eingabe und das Hilfsprogramm beendet sich ebenfalls.
//
// An das Spiel gehen Blöcke: 'H' 'M', Art, Platz (1 Byte je), Länge (4 Byte, little endian), Inhalt.
//   Art 1  Ton: Abtastnummer (8 Byte) und 16-Bit-Werte, 48 kHz
//   Art 2  Textzeile, Felder durch Tabulator getrennt
// Vom Spiel kommen nur Textzeilen.

const (
	protokoll = 1 // erhöhen, wenn Spiel und Hilfsprogramm nicht mehr zusammenpassen
	plaetze   = 6
)

type spielausgabe struct {
	sync.Mutex
	w io.Writer
}

func (s *spielausgabe) rahmen(art, platz byte, inhalt []byte) {
	b := make([]byte, 8, 8+len(inhalt))
	b[0], b[1], b[2], b[3] = 'H', 'M', art, platz
	binary.LittleEndian.PutUint32(b[4:], uint32(len(inhalt)))
	s.Lock()
	defer s.Unlock()
	s.w.Write(append(b, inhalt...))
}

func (s *spielausgabe) ton(platz int, start int64, w []int16) {
	b := make([]byte, 8+2*len(w))
	binary.LittleEndian.PutUint64(b, uint64(start))
	for i, v := range w {
		binary.LittleEndian.PutUint16(b[8+2*i:], uint16(v))
	}
	s.rahmen(1, byte(platz), b)
}

func (s *spielausgabe) zeile(felder ...string) {
	for i := range felder {
		felder[i] = strings.NewReplacer("\t", " ", "\n", " ", "\r", " ").Replace(felder[i])
	}
	s.rahmen(2, 0, []byte(strings.Join(felder, "\t")))
}

type vorlage struct {
	Name    string `json:"name"`
	Gesicht string `json:"gesicht"`
}

type spieler struct {
	Name    string `json:"name"`
	Gesicht string `json:"gesicht"`
	Farbe   string `json:"farbe"`
}

// spielstand ist alles, was das Hilfsprogramm vom Spiel weiß.
type spielstand struct {
	vorlagen  []vorlage
	gesichter []string          // Reihenfolge für die Auswahl
	bilder    map[string]string // MD5 → Dateipfad
	spieler   [plaetze]spieler
	anzahl    int // im Spiel eingestellte Spielerzahl
	lage      string
	imLied    [plaetze]string // Kennung des Telefons je Platz bei Liedbeginn
	interpret string
	titel     string
	schwelle  float64
	toleranz  [plaetze]int
	noten     [][][4]int   // je Gesangsspur: Beginn und Länge in ms, Ton, Art (0 frei, 1 normal, 2 gold, 3 Rap, 4 Rap gold)
	texte     [][][]string // je Gesangsspur die Zeilen mit ihren Silben, Silben in der Reihenfolge der Noten
}

func zahl(s string) int { n, _ := strconv.Atoi(s); return n }

// spielLesen verarbeitet die Zeilen des Spiels, bis es endet.
func (z *zentrale) spielLesen(r io.Reader) {
	sc := bufio.NewScanner(r)
	sc.Buffer(make([]byte, 64<<10), 1<<20)
	for sc.Scan() {
		z.spielZeile(strings.Split(strings.TrimRight(sc.Text(), "\r"), "\t"))
	}
}

func (z *zentrale) spielZeile(f []string) {
	z.Lock()
	defer z.Unlock()
	at := func(i int) string {
		if i < len(f) {
			return f[i]
		}
		return ""
	}
	sp := &z.stand
	switch f[0] {
	case "hallo":
		if at(2) != strconv.Itoa(protokoll) {
			melde("Spiel spricht Protokoll %s, erwartet %d", at(2), protokoll)
		}
		sp.schwelle, _ = strconv.ParseFloat(at(3), 64)
	case "listen": // neue Listen folgen
		sp.vorlagen, sp.gesichter, sp.bilder = nil, nil, map[string]string{}
	case "vorlage":
		if at(1) != "" {
			sp.vorlagen = append(sp.vorlagen, vorlage{at(1), at(2)})
		}
	case "gesicht":
		if md5Muster.MatchString(at(1)) && len(sp.gesichter) < 500 {
			sp.gesichter = append(sp.gesichter, at(1))
			sp.bilder[at(1)] = at(2)
		}
	case "listenende":
		z.anAlle(z.listen())
	case "spieler":
		if p := zahl(at(1)); p >= 1 && p <= plaetze {
			sp.spieler[p-1] = spieler{at(2), at(3), at(4)}
		}
	case "anzahl":
		z.wechselPruefen()
		z.anzahlSetzen(zahl(at(1)))
		z.plaetzeMelden()
	case "schwelle":
		sp.schwelle, _ = strconv.ParseFloat(at(1), 64)
		z.anAlle(z.lagebild())
	case "lage":
		sang, singt := z.gesperrt(), at(1) == "singen" || at(1) == "pause"
		if sang != singt {
			z.liedWechsel(singt)
		}
		sp.lage, sp.interpret, sp.titel = at(1), at(2), at(3)
		z.anAlle(z.lagebild())
		if sang != singt {
			z.sperren(singt)
		}
	case "punkte": // Platz, Punkte, Zeilenwertung 0..8 oder -1
		if t := z.aufPlatz(zahl(at(1))); t != nil {
			t.senden(obj{"a": "punkte", "punkte": zahl(at(2)), "zeile": zahl(at(3))})
		}
	case "ton": // Platz, Sollton, gesungener Ton, Treffer
		if t := z.aufPlatz(zahl(at(1))); t != nil {
			t.senden(obj{"a": "ton", "soll": zahl(at(2)), "ist": zahl(at(3)), "treffer": at(4) == "1",
				"t": zahl(at(5)), "d": zahl(at(6))})
		}
	case "texte": // je Spur ein Feld, kommt vor den Noten
		sp.texte = nil
		for _, f := range f[1:] {
			sp.texte = append(sp.texte, texteLesen(f))
		}
	case "noten": // je Spur ein Feld
		sp.noten = nil
		for _, f := range f[1:] {
			sp.noten = append(sp.noten, notenLesen(f))
		}
		for _, t := range z.telefone {
			z.notenSenden(t)
		}
	case "toleranz": // je Platz Halbtöne, die neben der Note noch als Treffer zählen
		for i := range sp.toleranz {
			sp.toleranz[i] = zahl(at(i + 1))
		}
	case "zeit": // Stelle im Lied und Mikrofonverzögerung des Spiels, beides in ms
		z.stelle = liedstelle{float64(zahl(at(1))), float64(zahl(at(2))), jetzt()}
		for _, t := range z.telefone {
			t.senden(obj{"a": "zeit", "ms": zahl(at(1)), "zurueck": t.zaehltFuer(zahl(at(2)))})
		}
	case "funkpegel": // Platz, Spitze in Tausendsteln: Lautstärke eines Funkmikrofons beim Singen
		if v := zahl(at(2)); v >= 0 && v <= 1000 {
			z.funk.neu(float64(v) / 1000)
		}
	case "messung": // Platz, Stand der vom Telefon gewünschten Laufzeitmessung
		if t := z.aufPlatz(zahl(at(1))); t != nil {
			t.senden(obj{"a": "messung", "stand": at(2)})
		}
	case "echo": // Platz, 1 = das Telefon nimmt unter den Noten nur die Lautsprecher auf
		if t := z.aufPlatz(zahl(at(1))); t != nil {
			t.senden(obj{"a": "echo", "an": at(2) == "1"})
		}
	case "mikverschoben": // ms: Ohne Funkmikrofon gemessene Telefone zählen ab der Mikrofonverzögerung des Spiels
		d := zahl(at(1))
		z.einst.Lock()
		for id, g := range z.einst.Telefone {
			if g.Abgleich != nil && g.Quelle == "lautsprecher" {
				neu := *g.Abgleich - d
				g.Abgleich = &neu
				z.einst.Telefone[id] = g
			}
		}
		z.einst.sichern()
		z.einst.Unlock()
		for _, t := range z.telefone {
			if t.abgleich != nil && t.abglQuelle == "lautsprecher" {
				neu := *t.abgleich - d
				t.abgleich = &neu
				z.verzugMelden(t, true)
				z.netzMelden(t)
			}
		}
	case "justage": // Platz, ms
		if t := z.aufPlatz(zahl(at(1))); t != nil {
			z.justieren(t, zahl(at(2)))
		}
	case "abgleich": // Platz, Korrektur in ms, Quelle
		if t := z.aufPlatz(zahl(at(1))); t != nil {
			ms, quelle := zahl(at(2)), at(3)
			z.einst.merke(t.id, func(g *geraetCfg) { g.Abgleich, g.Quelle = &ms, quelle })
			t.abgleich, t.abglQuelle = &ms, quelle
			z.justieren(t, 0) // die Messung erfasst alles, eine alte Justage gilt nicht mehr
			t.senden(obj{"a": "abgleich", "ms": ms})
		}
	}
}

func notenLesen(s string) [][4]int {
	liste := [][4]int{}
	for _, teil := range strings.Split(s, ";") {
		if w := strings.Split(teil, ","); len(w) == 4 {
			liste = append(liste, [4]int{zahl(w[0]), zahl(w[1]), zahl(w[2]), zahl(w[3])})
		}
	}
	return liste
}

// texteLesen trennt eine Spur in Zeilen (Trennzeichen 30) und Silben (jede endet mit Zeichen 31).
func texteLesen(s string) [][]string {
	zeilen := [][]string{}
	for _, z := range strings.Split(s, "\x1e") {
		if silben := strings.Split(z, "\x1f"); len(silben) > 1 {
			zeilen = append(zeilen, silben[:len(silben)-1])
		}
	}
	return zeilen
}

// notenSenden schickt einem Telefon Noten und Text seiner Spur. Im Duett singen ungerade Plätze die erste, gerade die zweite.
func (z *zentrale) notenSenden(t *telefon) {
	if n := len(z.stand.noten); n > 0 {
		p := max(0, t.platz-1)
		o := obj{"a": "noten", "noten": z.stand.noten[p%n], "toleranz": z.stand.toleranz[p]}
		if len(z.stand.texte) == n {
			o["texte"] = z.stand.texte[p%n]
		}
		t.senden(o)
	}
}
