package main

import (
	"bytes"
	"encoding/binary"
	"math"
	"math/rand"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

// Sinus mit ungenauer Uhr und falscher Rate: Zeitlage und Tonhöhe müssen stimmen, ohne Sprünge.
func TestStromHaeltZeitUndTon(t *testing.T) {
	const rate, f = 24000, 440.0
	drift := 1.0002 // Telefon läuft 200 ppm zu schnell
	var s strom
	aus := map[int64]int16{}
	const n = 480
	for b := 0; b < 1500; b++ {
		ein := make([]int16, n)
		beginn := 5e6 + float64(b*n)/(rate*drift)*1e6
		for i := range ein {
			ein[i] = int16(20000 * math.Sin(2*math.Pi*f*(beginn/1e6+float64(i)/(rate*drift))))
		}
		start, w := s.block(uint32(b), beginn+rand.Float64()*3000, rate, ein, 1)
		for i, v := range w {
			aus[start+int64(i)] = v
		}
	}
	// Phase am Ende gegen den wahren Zeitverlauf vergleichen
	var beste float64
	var besteV int
	for v := -96; v <= 96; v++ {
		var sum float64
		for i := int64(0); i < 9600; i++ {
			k := int64(5*48000+30*48000-20000) + i
			sum += float64(aus[k]) * math.Sin(2*math.Pi*f*float64(k+int64(v))/48000)
		}
		if sum > beste {
			beste, besteV = sum, v
		}
	}
	if ms := math.Abs(float64(besteV)) / 48; ms > 2 && math.Abs(ms-1000/f) > 2 {
		t.Fatalf("Zeitlage %d Werte daneben", besteV)
	}
	if beste < 0.95*20000*9600/2 {
		t.Fatalf("Ton verfälscht, Übereinstimmung nur %.2f", beste/(20000*9600/2))
	}
}

func TestStromFuelltLueckeNach(t *testing.T) {
	var s strom
	ein := func(v int16) []int16 { return bytesWiederholt(v, 240) }
	var starts [6]int64
	for l := uint32(0); l < 6; l++ {
		if l == 2 {
			continue
		}
		starts[l], _ = s.block(l, float64(l)*10000, 24000, ein(int16(l)), 1)
	}
	if !s.fehlt(2) {
		t.Fatal("Lücke nicht bemerkt")
	}
	st, w := s.block(2, 0, 24000, ein(2), 1)
	if d := st - (starts[1] + 480); d < -8 || d > 8 || len(w) != 480 {
		t.Fatalf("Nachgereichtes Paket liegt %d Werte daneben, Länge %d", d, len(w))
	}
	if s.fehlt(2) || s.verluste != 0 {
		t.Fatal("Lücke gilt weiter als offen")
	}
	if _, w := s.block(2, 0, 24000, ein(2), 1); w == nil {
		t.Skip()
	}
}

func bytesWiederholt(v int16, n int) []int16 {
	a := make([]int16, n)
	for i := range a {
		a[i] = v
	}
	return a
}

func TestUhrabgleich(t *testing.T) {
	const wahr = 123456789.0
	var u uhrabgleich
	var daneben []float64 // µs, über viele Abläufe mit festen Startwerten: Zufall allein lässt die Prüfung nicht kippen
	for lauf := int64(0); lauf < 400; lauf++ {
		r := rand.New(rand.NewSource(lauf))
		u = uhrabgleich{}
		for i := 0; i < 200; i++ {
			h0 := float64(i) * 1e6
			hin, zurueck := 2000+r.ExpFloat64()*20000, 2000+r.ExpFloat64()*20000
			p1 := h0 + hin + wahr
			u.neu(h0, p1, p1+100, h0+hin+100+zurueck)
		}
		b, ok := u.beste()
		if !ok {
			t.Fatal("kein Abgleich")
		}
		daneben = append(daneben, math.Abs(b.versatz-wahr))
	}
	slices.Sort(daneben)
	if daneben[200] > 2000 || daneben[380] > 4000 || daneben[399] > 10000 {
		t.Fatalf("Versatz daneben: Mitte %.0f, 95 %% %.0f, schlimmstens %.0f µs", daneben[200], daneben[380], daneben[399])
	}
	u.neu(1, 5, 4, 9) // unsinnige Werte ändern nichts
	u.neu(10, 5, 6, 1)
	if len(u.proben) > 32 {
		t.Fatal("alte Proben bleiben liegen")
	}
}

func TestVerzugGrenzen(t *testing.T) {
	var v verspaetung
	if v.verzug() != 120 {
		t.Fatal("Startwert")
	}
	for i := 0; i < 3000; i++ {
		v.neu(30 + rand.Float64()*20)
	}
	if w := v.verzug(); w < 70 || w > 80 {
		t.Fatalf("Verzug %d", w)
	}
	for i := 0; i < 3000; i++ {
		v.neu(900)
	}
	if v.verzug() != 350 {
		t.Fatal("Obergrenze")
	}
}

func TestTonpaketeUnsinn(t *testing.T) {
	z := &zentrale{aus: &spielausgabe{w: &bytes.Buffer{}}, telefone: map[token]*telefon{}}
	te := &telefon{z: z, mikro: true, platz: 1, pegel: 1, post: make(chan []byte, 4)}
	z.telefone[te.tok] = te
	te.uhr.neu(0, 0, 0, 0)
	z.einst = ladeEinstellungen(t.TempDir())
	r := rand.New(rand.NewSource(1))
	for i := 0; i < 20000; i++ {
		b := make([]byte, r.Intn(200))
		r.Read(b)
		if len(b) > 20 {
			b[0], b[1] = 'H', 1
			if i%2 == 0 {
				binary.LittleEndian.PutUint32(b[14:], 24000)
				binary.LittleEndian.PutUint16(b[18:], uint16(r.Intn(100)))
				binary.LittleEndian.PutUint64(b[6:], u64(r.Float64()*1e9))
			}
		}
		z.ton(te, b)
	}
}

func FuzzQR(f *testing.F) {
	f.Add("http://192.168.178.20:8050/?pin=1234")
	f.Fuzz(func(t *testing.T, s string) { qrCode(s) })
}

// Leises Handy, lautes Funkmikrofon: Die Automatik muss angleichen, ohne den Hintergrund hörbar zu machen.
func TestPegelautomatik(t *testing.T) {
	z := &zentrale{aus: &spielausgabe{w: &bytes.Buffer{}}, telefone: map[token]*telefon{}, einst: ladeEinstellungen(t.TempDir())}
	te := &telefon{z: z, id: "pruefung-1", aktiv: true, pegel: 1, post: make(chan []byte, 400)}
	z.telefone[te.tok] = te
	z.stand.schwelle = 0.1
	z.liedWechsel(true)
	z.stand.lage = "singen"
	block := func(v float64) []int16 { return bytesWiederholt(int16(v*32768), 240) }
	r := rand.New(rand.NewSource(3))
	for s := 0; s < 60; s++ {
		for i := 0; i < 100; i++ {
			v, f := 0.005, 0.02 // Atempause mit etwas Musik im Raum
			if s%4 != 3 {
				v, f = 0.05*(0.7+0.3*r.Float64()), 0.5*(0.7+0.3*r.Float64())
			}
			te.laut.hoere(block(v), 24000)
			if i%10 == 0 {
				z.funk.neu(f)
			}
		}
		z.pegelTakt(te)
	}
	if a := 0.05 * te.pegel; a < 0.45 || a > 0.9 || 0.005*te.pegel >= 0.1 {
		t.Fatalf("Gesang kommt mit %.2f an, Verstärkung %.1f", a, te.pegel)
	}
	z.liedWechsel(false)
	if z.ziel < 0.4 || z.ziel > 0.55 || z.einst.Telefone["pruefung-1"].Pegel < 5 {
		t.Fatalf("Ziel %.2f, gemerkt %+v", z.ziel, z.einst.Telefone)
	}
	// Nur Hintergrund: nichts anheben. Von Hand: nichts ändern.
	vor := te.pegel
	z.liedWechsel(true)
	for i := 0; i < 3000; i++ {
		te.laut.hoere(block(0.006), 24000)
	}
	z.pegelTakt(te)
	if te.pegel != vor {
		t.Fatal("Hintergrund verändert den Pegel")
	}
	if v := verstaerkung(0.03, 0.02, 0.01, 0.5, 0.1); v*0.01 >= 0.1 {
		t.Fatalf("Hintergrund käme über die Schwelle (%.1f)", v)
	}
	// Einpegeln auf Knopfdruck
	te.pegelHand, te.einpegeln = true, 1
	for i := 0; i < 400; i++ {
		te.probe.hoere(block(0.1), 24000)
	}
	z.pegelTakt(te)
	if a := 0.1 * te.pegel; a < 0.6 || a > 1.1 || te.pegelHand {
		t.Fatalf("Einpegeln ergibt %.2f", a)
	}
}

// Handy dicht am Mund, lauter Refrain, leise Strophe, Musik im Raum: Die leisen Stellen müssen über die Schwelle,
// die Musik in den Pausen darunter. Bis 1.4.0 senkte die Automatik hier auf -7 dB, leise Stellen gingen verloren.
func TestPegelLeiseStellen(t *testing.T) {
	for _, f := range []struct{ laut, leise, raum float64 }{{1, 0.13, 0.03}, {1, 0.06, 0.02}, {0.2, 0.03, 0.008}, {0.9, 0.3, 0.12}} {
		z := &zentrale{aus: &spielausgabe{w: &bytes.Buffer{}}, telefone: map[token]*telefon{}, einst: ladeEinstellungen(t.TempDir())}
		te := &telefon{z: z, id: "pruefung-1", platz: 1, aktiv: true, pegel: 1, noten: lautheit{gross: notenFenster}, post: make(chan []byte, 4000)}
		z.telefone[te.tok] = te
		z.stand.schwelle = 0.1
		noten := [][4]int{} // Zeilen aus 2 s Gesang und 2,5 s Pause
		for s := 0; s < 180000; s += 4500 {
			noten = append(noten, [4]int{s, 900, 0, 1}, [4]int{s + 1000, 1000, 0, 1})
		}
		z.stand.noten = [][][4]int{noten}
		z.liedWechsel(true)
		z.stand.lage = "singen"
		r, um, zuLeise := rand.New(rand.NewSource(3)), 1e6, 0
		for ms := 0; ms < 180000; ms += 10 {
			z.stelle = liedstelle{float64(ms), 0, um + float64(ms)*1000}
			v := f.raum * (0.4 + 0.6*r.Float64())
			if ms%4500 < 2000 {
				if v = f.leise; ms/30000%2 == 1 { // halbe Minute Strophe, halbe Minute Refrain
					v = f.laut
				}
				v *= 0.85 + 0.15*r.Float64()
				if ms > 20000 && v*te.pegel < 0.1 {
					zuLeise++
				}
			} else if ms > 20000 && ms%4500 > 2800 && v*te.pegel >= 0.1 {
				t.Fatalf("%+v: Musik kommt bei %d s über die Schwelle, Pegel %.2f", f, ms/1000, te.pegel)
			}
			if w := te.laut.hoere(bytesWiederholt(int16(v*32767), 240), 24000); w >= 0 {
				z.einordnen(te, um+float64(ms)*1000, w)
			}
			if ms%1000 == 0 {
				z.pegelTakt(te)
			}
		}
		if zuLeise > 0 {
			t.Errorf("%+v: %d von 18000 Blöcken zu leise, Pegel %.2f", f, zuLeise, te.pegel)
		}
		t.Logf("%+v: Pegel %.2f, leise kommt mit %.2f an", f, te.pegel, f.leise*te.pegel)
	}
}

// Ein von Hand hochgedrehter Pegel darf die Lautsprecher nicht über die Schwelle heben.
func TestPegelDeckel(t *testing.T) {
	z := &zentrale{aus: &spielausgabe{w: &bytes.Buffer{}}, telefone: map[token]*telefon{}, einst: ladeEinstellungen(t.TempDir())}
	te := &telefon{z: z, id: "pruefung-1", platz: 1, aktiv: true, pegel: 10, pegelHand: true, post: make(chan []byte, 40)}
	z.stand.schwelle, z.stand.lage = 0.1, "singen"
	for i := 0; i < 60; i++ {
		te.pausen.neu(0.03)
		te.noten.neu(0.035)
	}
	for i := 0; i < 30; i++ {
		z.pegelTakt(te)
	}
	if te.pegel*0.03 >= 0.1 || !te.pegelHand || len(te.post) != 1 {
		t.Fatalf("Pegel %.1f, %d Meldungen", te.pegel, len(te.post))
	}
	// leiser Gesang, doppelt so laut wie die Lautsprecher, bleibt hörbar
	te.allesVergessen()
	te.pegel = 10
	for i := 0; i < 60; i++ {
		te.pausen.neu(0.03)
		te.noten.neu(0.065)
	}
	for i := 0; i < 30; i++ {
		z.pegelTakt(te)
	}
	if te.pegel*0.065 < 0.12 {
		t.Fatalf("Gesang käme mit %.2f an", te.pegel*0.065)
	}
}

// Funkmikrofone mit Rauschsperre liefern in Pausen reine Stille, der Zielpegel muss trotzdem gelernt werden.
func TestFunkpegelMitRauschsperre(t *testing.T) {
	z := &zentrale{aus: &spielausgabe{w: &bytes.Buffer{}}, telefone: map[token]*telefon{}, einst: ladeEinstellungen(t.TempDir())}
	z.spielZeile([]string{"lage", "singen", "", ""})
	for i := 0; i < 250; i++ {
		z.spielZeile([]string{"funkpegel", "1", []string{"620", "0"}[i/20%2]})
	}
	z.spielZeile([]string{"lage", "menue", "", ""})
	if z.ziel < 0.6 || z.ziel > 0.64 || z.einst.FunkPegel != 0.62 {
		t.Fatalf("Ziel %.2f, gemerkt %.2f", z.ziel, z.einst.FunkPegel)
	}
}

// Wechselt der PC den Spieler, gibt das Telefon den Platz frei und holt ihn sich nicht von selbst zurück.
func TestSpielerwechselLoestTelefon(t *testing.T) {
	aus := &bytes.Buffer{}
	z := &zentrale{aus: &spielausgabe{w: aus}, telefone: map[token]*telefon{}, einst: ladeEinstellungen(t.TempDir())}
	spiel := func(name string) {
		z.spielZeile([]string{"spieler", "2", name, "", "#ffffff"})
		z.spielZeile([]string{"anzahl", "3"})
	}
	spiel("Player2")
	te, _ := z.anmelden(nachricht{ID: "aaaaaaaaaaaaaaaaaaaaaaaa"})
	z.verarbeiten(te, nachricht{A: "spieler", Name: "Anna"})
	z.verarbeiten(te, nachricht{A: "platz", Platz: 2})
	z.spielZeile([]string{"anzahl", "3"}) // das Spiel hat den Namen noch nicht übernommen
	if te.platz != 2 {
		t.Fatal("vor der Übernahme gelöst")
	}
	spiel("Anna")
	te.aktiv = true
	z.spielZeile([]string{"lage", "singen", "", ""})
	spiel("Ben")
	if te.platz != 2 {
		t.Fatal("im Lied gelöst")
	}
	spiel("Anna")
	z.spielZeile([]string{"lage", "menue", "", ""})
	aus.Reset()
	spiel("Ben")
	if te.platz != 0 || te.aktiv && z.aufPlatz(2) != nil || !strings.Contains(aus.String(), "platz\t2\t0") {
		t.Fatalf("Platz %d, gemeldet %q", te.platz, aus.String())
	}
	spiel("Ben")
	z.abmelden(te)
	if te, _ = z.anmelden(nachricht{ID: te.id}); te.platz != 0 {
		t.Fatal("Platz von selbst zurückgeholt")
	}
	z.verarbeiten(te, nachricht{A: "platz", Platz: 2})
	if te.platz != 2 {
		t.Fatal("neue Wahl nicht möglich")
	}
}

// Daten aus plugins/handymikro ziehen um, vorhandene neue Dateien und fremde Dateien bleiben unberührt.
func TestUmzug(t *testing.T) {
	spiel := t.TempDir()
	modul, alt := filepath.Join(spiel, "plugins", "usdx_phone"), filepath.Join(spiel, "plugins", "handymikro")
	lege := func(p, inhalt string) {
		os.MkdirAll(filepath.Dir(p), 0o700)
		os.WriteFile(p, []byte(inhalt), 0o600)
	}
	ist := func(p string) string { b, _ := os.ReadFile(p); return string(b) }
	lege(filepath.Join(alt, "handymikro.exe"), "x")
	lege(filepath.Join(alt, "data", "einstellungen.json"), "alt")
	lege(filepath.Join(alt, "data", "handymikro.log"), "log")
	lege(filepath.Join(spiel, "HandyMikro-Firewall.cmd"), "x")
	lege(filepath.Join(spiel, "usdx_phone-Firewall.cmd"), "x")
	umziehen(modul)
	if ist(filepath.Join(modul, "data", "einstellungen.json")) != "alt" || ist(filepath.Join(modul, "data", "usdx_phone.log")) != "log" {
		t.Fatal("Daten nicht übernommen")
	}
	if _, err := os.Stat(alt); err == nil {
		t.Fatal("alter Ordner noch da")
	}
	if _, err := os.Stat(filepath.Join(spiel, "HandyMikro-Firewall.cmd")); err == nil {
		t.Fatal("alte Firewall-Datei noch da")
	}
	umziehen(modul) // ohne alten Ordner
	lege(filepath.Join(alt, "data", "einstellungen.json"), "zweite")
	lege(filepath.Join(alt, "eigenes.txt"), "x")
	umziehen(modul)
	if ist(filepath.Join(modul, "data", "einstellungen.json")) != "alt" || ist(filepath.Join(alt, "eigenes.txt")) != "x" {
		t.Fatal("Vorhandenes überschrieben oder Fremdes gelöscht")
	}
}

// Spiel, Hilfsprogramm, Oberfläche und App haben eine gemeinsame Version.
func TestGemeinsameVersion(t *testing.T) {
	for datei, muster := range map[string]string{
		"web/app.js":                 "const VERSIONEN = [\n  ['" + version + "'",
	} {
		if b, err := os.ReadFile(datei); err != nil || !strings.Contains(string(b), muster) {
			t.Errorf("%s gehört nicht zu Version %s (%v)", datei, version, err)
		}
	}
}

// Liedtext: Zeilen und Silben je Spur, leere Silben bleiben erhalten, damit sie zu den Noten passen.
func TestTexteLesen(t *testing.T) {
	z := texteLesen("Im \x1fGold\x1f\x1f\x1e\x1eTö\x1fne~\x1f")
	if len(z) != 2 || len(z[0]) != 3 || z[0][0] != "Im " || z[0][2] != "" || z[1][1] != "ne~" {
		t.Fatalf("%q", z)
	}
}

// Während eines Lieds bleiben Platz und Name fest, danach bekommt ein wartendes Telefon seinen Platz.
func TestSperreImLied(t *testing.T) {
	z := &zentrale{aus: &spielausgabe{w: &bytes.Buffer{}}, telefone: map[token]*telefon{}, einst: ladeEinstellungen(t.TempDir())}
	z.spielZeile([]string{"anzahl", "3"})
	neu := func(id string) *telefon {
		te, f := z.anmelden(nachricht{ID: id})
		if f != "" {
			t.Fatal(f)
		}
		return te
	}
	a, b := neu("aaaaaaaaaaaaaaaaaaaaaaaa"), "bbbbbbbbbbbbbbbbbbbbbbbb"
	z.verarbeiten(a, nachricht{A: "platz", Platz: 1})
	z.verarbeiten(a, nachricht{A: "spieler", Name: "Anna"})
	z.einst.merke(b, func(g *geraetCfg) { g.Platz = 2 })
	z.spielZeile([]string{"lage", "singen", "", ""})
	z.verarbeiten(a, nachricht{A: "platz", Platz: 3})
	z.verarbeiten(a, nachricht{A: "spieler", Name: "Falsch"})
	if a.platz != 1 || a.name != "Anna" {
		t.Fatalf("im Lied geändert: P%d %s", a.platz, a.name)
	}
	z.spielZeile([]string{"lage", "pause", "", ""})
	tb := neu(b)
	if z.spielZeile([]string{"anzahl", "3"}); tb.platz != 0 {
		t.Fatal("neues Telefon bekam im Lied einen Platz")
	}
	z.abmelden(a)
	if a = neu(a.id); a.platz != 1 {
		t.Fatalf("nach Abbruch P%d statt P1", a.platz)
	}
	z.spielZeile([]string{"lage", "menue", "", ""})
	if tb.platz != 2 || a.platz != 1 {
		t.Fatalf("nach dem Lied P%d und P%d", a.platz, tb.platz)
	}
}
