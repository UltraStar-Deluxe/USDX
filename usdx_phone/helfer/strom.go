package main

import (
	"math"
	"slices"
)

// Ausgabe an das Spiel: immer 48 kHz, 16 Bit, mono. Eine Abtastnummer n steht für den
// Zeitpunkt n/48000 s der gemeinsamen Uhr. Das Spiel kann dadurch jeden Ton seinem
// Aufnahmezeitpunkt zuordnen – die Laufzeit im WLAN spielt für die Wertung keine Rolle.
const zielRate = 48000

// ---------------------------------------------------------------- Uhrabgleich

// uhrabgleich schätzt den Versatz zwischen Telefon- und PC-Uhr (Verfahren wie NTP):
// Gewertet wird nur die Messung mit der kürzesten Laufzeit der letzten 30 Sekunden,
// denn sie ist am wenigsten durch Warteschlangen im WLAN verfälscht.
type uhrabgleich struct {
	proben []uhrprobe
}

type uhrprobe struct{ zeit, laufzeit, versatz float64 }

// neu verarbeitet eine Messung: PC sendet h0, Telefon empfängt p1 und antwortet p2, PC empfängt h3.
func (u *uhrabgleich) neu(h0, p1, p2, h3 float64) {
	rtt := (h3 - h0) - (p2 - p1)
	if rtt < 0 || rtt > 2e6 || p2 < p1 {
		return
	}
	gueltig := u.proben[:0]
	for _, p := range u.proben {
		if h3-p.zeit < 30e6 {
			gueltig = append(gueltig, p)
		}
	}
	u.proben = append(gueltig, uhrprobe{h3, rtt, ((p1 - h0) + (p2 - h3)) / 2})
}

func (u *uhrabgleich) beste() (uhrprobe, bool) {
	if len(u.proben) == 0 {
		return uhrprobe{}, false
	}
	b := u.proben[0]
	for _, p := range u.proben {
		if p.laufzeit < b.laufzeit {
			b = p
		}
	}
	return b, true
}

// ---------------------------------------------------------------- Tonstrom

// strom macht aus den Paketen eines Telefons einen lückenlosen 48-kHz-Strom.
// Kleine Abweichungen (Uhrendrift, ungenaue Zeitstempel) gleicht er durch eine unhörbare
// Tempoänderung von höchstens 0,4 % aus. Sprünge würden die Tonerkennung stören.
type strom struct {
	laeuft   bool
	pos      float64 // nächste Ausgabeposition (Abtastnummer)
	phase    float64 // Leseposition innerhalb des nächsten Blocks
	pegel    float64 // zuletzt angewandte Verstärkung
	letzter  float64 // letzter Abtastwert des vorigen Blocks
	fehler   float64 // geglättete Abweichung in Abtastwerten
	ausser   int     // Blöcke in Folge mit großer Abweichung
	lfd      uint32  // höchste verarbeitete Paketnummer
	laenge   float64 // Ausgabelänge eines Blocks, für nachgereichte Pakete
	verluste int
	pakete   int
	offen    []uint32 // zuletzt vermisste Paketnummern
}

const (
	sprungGrenze = zielRate * 60 / 1000 // ab 60 ms Abweichung wird neu aufgesetzt
	maxTempo     = 0.004
)

// block wandelt ein Paket um. beginn ist der Aufnahmezeitpunkt des ersten Werts in µs der PC-Uhr.
// Ergebnis: Abtastnummer des ersten Ausgabewerts und die Werte; nil, wenn das Paket veraltet ist.
func (s *strom) block(lfd uint32, beginn float64, rate int, ein []int16, pegel float64) (int64, []int16) {
	if len(ein) == 0 || rate < 8000 || rate > 96000 {
		return 0, nil
	}
	soll := beginn * zielRate / 1e6
	faktor := float64(zielRate) / float64(rate)
	if s.laeuft {
		abstand := int32(lfd - s.lfd)
		if abstand <= 0 {
			// Nachgereichtes Paket (Kopie nach Verlust): an seine alte Stelle schreiben.
			if abstand == 0 || abstand < -10 {
				return 0, nil
			}
			for i, l := range s.offen {
				if l == lfd {
					s.offen = append(s.offen[:i], s.offen[i+1:]...)
					s.verluste--
					break
				}
			}
			start := s.pos - float64(1-abstand)*s.laenge
			aus := umrechnen(ein, rate, pegel)
			return int64(math.Round(start)), aus
		}
		if abstand > 1 {
			s.verluste += int(abstand - 1)
			for l := lfd - uint32(min(abstand-1, 8)); l != lfd; l++ {
				s.offen = append(s.offen, l)
			}
			s.offen = s.offen[max(0, len(s.offen)-8):]
			s.pos += float64(abstand-1) * s.laenge
			s.phase, s.letzter = 0, float64(ein[0])
		}
	}
	s.pakete++
	abw := soll - s.pos
	if s.laeuft && math.Abs(abw) > sprungGrenze {
		s.ausser++
	} else {
		s.ausser = 0
	}
	if !s.laeuft || s.ausser > 10 {
		s.laeuft, s.ausser = true, 0
		s.pos, s.fehler, s.phase, s.letzter = soll, 0, 0, float64(ein[0])
	} else if s.ausser == 0 {
		s.fehler += 0.05 * (abw - s.fehler)
	}
	s.lfd = lfd
	tempo := s.fehler / (2 * zielRate) // Abweichung innerhalb von etwa 2 s abbauen
	tempo = math.Max(-maxTempo, math.Min(maxTempo, tempo))
	schritt := 1 / (faktor * (1 + tempo))

	start := int64(math.Round(s.pos))
	aus := make([]int16, 0, int(float64(len(ein))*faktor)+4)
	// phase zählt ab dem letzten Wert des vorigen Blocks: 0 = letzter, 1 = ein[0]
	n := float64(len(ein))
	von := s.pegel // Änderungen gleitend über den Block, ein Sprung würde knacken
	if von == 0 {
		von = pegel
	}
	s.pegel = pegel
	for s.phase < n {
		i := int(s.phase)
		a := s.letzter
		if i > 0 {
			a = float64(ein[i-1])
		}
		b := float64(ein[i])
		f := s.phase - float64(i)
		aus = append(aus, begrenzen((a+(b-a)*f)*(von+(pegel-von)*s.phase/n)))
		s.phase += schritt
	}
	s.phase -= n
	s.letzter = float64(ein[len(ein)-1])
	s.pos += float64(len(aus))
	s.laenge = float64(len(ein)) * faktor
	return start, aus
}

func (s *strom) fehlt(lfd uint32) bool { return slices.Contains(s.offen, lfd) }

// verlustProzent bezieht sich auf die letzten Minuten; alte Zahlen laufen langsam aus.
func (s *strom) verlustProzent() int {
	if s.pakete > 6000 {
		s.pakete, s.verluste = s.pakete/2, s.verluste/2
	}
	if s.pakete == 0 {
		return 0
	}
	return max(0, s.verluste) * 100 / (s.pakete + max(0, s.verluste))
}

func umrechnen(ein []int16, rate int, pegel float64) []int16 {
	n := len(ein) * zielRate / rate
	aus := make([]int16, n)
	for i := range aus {
		p := float64(i) * float64(rate) / zielRate
		k := int(p)
		a, b := float64(ein[k]), float64(ein[min(k+1, len(ein)-1)])
		aus[i] = begrenzen((a + (b-a)*(p-float64(k))) * pegel)
	}
	return aus
}

// begrenzen staucht Spitzen über 70 % weich, statt sie abzuschneiden: Die Tonhöhe bleibt auch bei lautem Gesang erkennbar.
func begrenzen(v float64) int16 {
	const knie = 0.7 * 32767
	if a := math.Abs(v); a > knie {
		v = math.Copysign(knie+(32767-knie)*math.Tanh((a-knie)/(32767-knie)), v)
	}
	return int16(math.Round(v))
}

// ---------------------------------------------------------------- Verspätung

// verspaetung führt Buch, wie lange nach der Aufnahme die Töne beim Spiel ankommen.
type verspaetung struct {
	werte []float64 // Ringspeicher in ms
	i     int
}

func (v *verspaetung) neu(ms float64) {
	if len(v.werte) < 1000 {
		v.werte = append(v.werte, ms)
		return
	}
	v.werte[v.i] = ms
	v.i = (v.i + 1) % len(v.werte)
}

// anteil liefert den Wert, unter dem der Anteil q aller Messungen liegt.
func (v *verspaetung) anteil(q float64) float64 {
	if len(v.werte) == 0 {
		return 0
	}
	s := append([]float64(nil), v.werte...)
	slices.Sort(s)
	return s[min(len(s)-1, int(q*float64(len(s))))]
}

// verzug ist die Wartezeit, nach der praktisch alle Töne da sind: 98 % aller Pakete plus Reserve.
func (v *verspaetung) verzug() int {
	if len(v.werte) < 25 {
		return 120
	}
	return int(math.Max(50, math.Min(350, math.Ceil((v.anteil(0.98)+25)/10)*10)))
}
