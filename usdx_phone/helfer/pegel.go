package main

import (
	"math"
	"slices"
)

// Pegelautomatik. Handymikrofone liefern je nach Gerät sehr unterschiedliche Lautstärken. Das Spiel wertet
// einen Ton nur, wenn er die Ansprechschwelle überschreitet, lauter bringt keine Punkte. Maßstab ist deshalb
// der leise Gesang: Er soll deutlich über der Schwelle liegen, der Hintergrund darunter. Was gesungen und was
// Hintergrund ist, sagen die Noten des Lieds. Sehr lauter Gesang wird beim Verstärken sanft begrenzt.

const (
	minPegel, maxPegel = 0.25, 16.0 // −12 bis +24 dB
	zielStandard       = 0.45       // solange noch kein Funkmikrofon gemessen wurde
	fensterZahl        = 300        // 30 s zu je 100 ms
	notenFenster       = 900        // 90 s Gesang, damit eine laute Stelle die leise davor nicht verdrängt
	leiseAbstand       = 2.5        // leiser Gesang soll so weit über der Schwelle liegen (8 dB)
	leiseUnter         = 0.25       // so viel leiser als üblich sind leise Stellen (-12 dB), solange nicht gemessen
	genugLaut          = 15         // erst ab 1,5 s Gesang urteilen
	einpegelDauer      = 5          // s
)

// lautheit merkt sich die letzten Spitzenwerte (0..1) in Fenstern von 100 ms.
type lautheit struct {
	werte  []float64
	gross  int // Anzahl der Fenster, 0 = fensterZahl
	i      int
	spitze int
	n      int
}

func (l *lautheit) neu(v float64) {
	gross := l.gross
	if gross == 0 {
		gross = fensterZahl
	}
	if len(l.werte) < gross {
		l.werte = append(l.werte, v)
		return
	}
	l.werte[l.i] = v
	l.i = (l.i + 1) % gross
}

// hoere gibt den Spitzenwert zurück, sobald ein Fenster voll ist, sonst -1.
func (l *lautheit) hoere(ein []int16, rate int) float64 {
	for _, w := range ein {
		l.spitze = max(l.spitze, abs(int(w)))
	}
	if l.n += len(ein); l.n >= rate/10 {
		v := float64(l.spitze) / 32768
		l.neu(v)
		l.spitze, l.n = 0, 0
		return v
	}
	return -1
}

func (l *lautheit) leeren() { *l = lautheit{gross: l.gross} }

// anteil liefert den Wert, unter dem der Anteil a (0..1) der Werte liegt. s ist sortiert und nicht leer.
func anteil(s []float64, a float64) float64 { return s[int(a*float64(len(s)-1))] }

// gesang liefert die typische Lautstärke beim Singen und die Ruhelautstärke. ok ist falsch, solange
// sich Gesang nicht deutlich (10 dB) vom Hintergrund abhebt.
func (l *lautheit) gesang() (laut, ruhe float64, ok bool) {
	if len(l.werte) < genugLaut {
		return 0, 0, false
	}
	s := slices.Clone(l.werte)
	slices.Sort(s)
	ruhe = s[len(s)/20]
	ab, _ := slices.BinarySearch(s, math.Max(0.003, 3*ruhe))
	s = s[ab:]
	if len(s) < genugLaut {
		return 0, ruhe, false
	}
	return s[len(s)*8/10], ruhe, true
}

// verstaerkung berechnet den Pegel: laut kommt mindestens auf ziel, leise deutlich über die Schwelle, ruhe
// bleibt darunter. Muss es sich entscheiden, geht hörbarer Gesang vor.
func verstaerkung(laut, leise, ruhe, ziel, schwelle float64) float64 {
	laut, leise = math.Max(laut, 1e-4), math.Max(leise, 1e-4)
	v := math.Min(math.Max(ziel/laut, leiseAbstand*schwelle/leise), 2/laut)
	if ruhe > 0 && schwelle > 0 {
		v = math.Min(v, math.Max(0.7*schwelle/ruhe, 1.3*schwelle/leise))
	}
	return math.Max(minPegel, math.Min(maxPegel, v))
}

// Stelle im Lied, zuletzt vom Spiel gemeldet
type liedstelle struct {
	ms, mikro float64
	um        float64 // µs der PC-Uhr
}

// einordnen sortiert ein Fenster von 100 ms, das bei ende (µs der PC-Uhr) aufhört: unter einer Note oder Pause.
func (z *zentrale) einordnen(t *telefon, ende, v float64) {
	n := len(z.stand.noten)
	if z.stand.lage != "singen" || t.platz == 0 || n == 0 || z.stelle.um == 0 || ende-z.stelle.um > 2e6 {
		return
	}
	// Stelle, für die der Ton in der Mitte des Fensters zählt, siehe zaehltFuer
	ms := int(z.stelle.ms+(ende-z.stelle.um)/1000) - 50 - t.zaehltFuer(int(z.stelle.mikro))
	pause := true
	for _, k := range z.stand.noten[(t.platz-1)%n] {
		if ms >= k[0]+50 && ms <= k[0]+k[1]-20 {
			t.noten.neu(v)
			return
		}
		// Vor und nach den Noten wird eingeatmet, zu früh eingesetzt oder nachgehalten
		if ms > k[0]-500 && ms < k[0]+k[1]+800 {
			pause = false
		}
	}
	if pause {
		t.pausen.neu(v)
	}
}

// nachNoten liefert lauten und leisen Gesang sowie den Hintergrund nach den Noten des Lieds.
func (t *telefon) nachNoten() (laut, leise, ruhe float64, ok bool) {
	if len(t.pausen.werte) >= 10 {
		s := slices.Clone(t.pausen.werte)
		slices.Sort(s)
		ruhe = anteil(s, 0.8)
	} else {
		_, ruhe, _ = t.laut.gesang()
	}
	s := slices.Clone(t.noten.werte)
	slices.Sort(s)
	// Unter einer Note ohne Stimme liegt nur Hintergrund
	ab, _ := slices.BinarySearch(s, math.Max(0.003, 1.6*ruhe))
	if s = s[ab:]; len(s) < genugLaut {
		return 0, 0, ruhe, false
	}
	laut, leise = anteil(s, 0.8), anteil(s, 0.15)
	return laut, leise, ruhe, laut >= 2*ruhe
}

// pegelZiel ist die Lautstärke der Funkmikrofone beim Singen, zuletzt gemessen oder gemerkt.
func (z *zentrale) pegelZiel() float64 {
	if z.ziel == 0 {
		return zielStandard
	}
	return z.ziel
}

// pegelTakt läuft einmal je Sekunde und Telefon.
func (z *zentrale) pegelTakt(t *telefon) {
	if t.einpegeln > 0 {
		if t.einpegeln--; t.einpegeln > 0 {
			return
		}
		s := slices.Clone(t.probe.werte)
		slices.Sort(s)
		if len(s) < genugLaut || s[len(s)*7/10] < 0.003 {
			t.senden(obj{"a": "einpegeln", "ok": false})
			return
		}
		t.pegel, t.pegelHand = verstaerkung(s[len(s)*7/10], leiseUnter*s[len(s)*7/10], 0, z.pegelZiel(), z.stand.schwelle), false
		t.allesVergessen()
		z.pegelMerken(t)
		t.senden(obj{"a": "einpegeln", "ok": true})
		return
	}
	if !t.aktiv || z.stand.lage != "singen" {
		return
	}
	laut, leise, ruhe, ok := t.nachNoten()
	if t.pegelHand {
		z.deckeln(t, leise, ruhe, ok)
		return
	}
	if len(z.stand.noten) == 0 { // Spiel ohne Notenmeldung
		laut, ruhe, ok = t.laut.gesang()
		leise = leiseUnter * laut
	}
	if !ok {
		return
	}
	// In kleinen Schritten nachführen, damit keine Zeile anders bewertet wird als die vorige
	v := verstaerkung(laut, leise, ruhe, z.pegelZiel(), z.stand.schwelle) / t.pegel
	if v > 1.1 || v < 0.9 {
		schritt := 1.25
		if v > 2 {
			schritt = 1.7 // weit daneben: in wenigen Sekunden hörbar werden
		}
		t.pegel *= math.Max(0.85, math.Min(schritt, v))
	}
	t.pegelZiel = math.Min(0.92, math.Max(z.pegelZiel(), laut*t.pegel))
}

// deckeln begrenzt auch einen von Hand eingestellten Pegel, wenn das Telefon in den Pausen die Lautsprecher
// über die Ansprechschwelle hebt. Leiser, aber echter Gesang bleibt dabei hörbar.
func (z *zentrale) deckeln(t *telefon, leise, ruhe float64, gesang bool) {
	if len(t.pausen.werte) < 20 || ruhe <= 0 || z.stand.schwelle <= 0 {
		return
	}
	grenze := 0.9 * z.stand.schwelle / ruhe
	if gesang {
		grenze = math.Max(grenze, 1.3*z.stand.schwelle/leise)
	}
	if grenze = math.Max(grenze, minPegel); t.pegel > 1.05*grenze {
		t.pegel = math.Max(grenze, 0.8*t.pegel)
		if !t.gedeckelt {
			t.gedeckelt = true
			t.senden(obj{"a": "hinweis", "text": "Pegel gesenkt: Das Telefon hat die Lautsprecher mit aufgenommen."})
		}
	}
}

func (t *telefon) allesVergessen() {
	t.laut.leeren()
	t.noten.leeren()
	t.pausen.leeren()
	t.pegelZiel, t.gedeckelt = 0, false
}

func (z *zentrale) pegelMerken(t *telefon) {
	z.einst.merke(t.id, func(g *geraetCfg) { g.Pegel, g.PegelHand = math.Round(t.pegel*100)/100, t.pegelHand })
}

// liedWechsel: Zu Beginn neu zuhören, am Ende das Gelernte merken.
func (z *zentrale) liedWechsel(beginnt bool) {
	if beginnt {
		z.funk.leeren()
	} else if laut, _, ok := z.funk.gesang(); ok {
		z.ziel = math.Max(0.2, math.Min(0.8, laut))
		z.einst.Lock()
		z.einst.FunkPegel = math.Round(z.ziel*1000) / 1000
		z.einst.sichern()
		z.einst.Unlock()
	}
	for _, t := range z.telefone {
		if beginnt {
			t.allesVergessen()
		} else if !t.pegelHand {
			z.pegelMerken(t)
		}
	}
}
