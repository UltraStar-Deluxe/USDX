package main

import (
	"crypto/rand"
	"crypto/tls"
	"encoding/binary"
	"encoding/json"
	"fmt"
	"math"
	"net"
	"strconv"
	"sync"
	"sync/atomic"
	"time"
)

// zentrale verbindet Telefone und Spiel. Alle Felder sind durch die eine Sperre geschützt.
type zentrale struct {
	sync.Mutex
	aus      *spielausgabe
	einst    *einstellungen
	stand    spielstand
	telefone map[token]*telefon
	udp      *net.UDPConn
	http     int
	https    int
	fehlPin  int
	pinPause time.Time
	funk     lautheit // Funkmikrofone beim Singen
	ziel     float64  // daraus abgeleitete Ziellautstärke, 0 = unbekannt
	stelle   liedstelle
	cert     atomic.Pointer[tls.Certificate]
}

type token [8]byte
type obj map[string]any

const (
	maxTelefone = 12
	// Annahmen ohne Messung, in ms: Ein Funkmikrofon liefert den Ton etwa 35 ms nach dem Singen.
	// Browser kennen die Verzögerung ihres Mikrofons nicht; üblich sind etwa 40 ms.
	funkAnnahme    = 35
	browserAnnahme = 40
	stillNach      = 1200 * time.Millisecond // ohne Ton gilt der Platz als unbesetzt
)

type telefon struct {
	z          *zentrale
	id         string
	art        string // app oder browser
	name       string
	gesicht    string
	platz      int  // 1..Spielerzahl, 0 = keiner
	wunsch     int  // zuletzt gewählter Platz, gilt wieder, sobald es ihn im Spiel gibt
	imSpiel    bool // das Spiel zeigt auf dem Platz den Namen dieses Telefons
	tok        token
	post       chan []byte // Nachrichten an das Telefon
	zu         chan struct{}
	zuEinmal   sync.Once
	uhr        uhrabgleich
	strom      strom
	spaet      verspaetung
	pegel      float64
	pegelHand  bool     // Automatik aus
	laut       lautheit // für die Automatik beim Singen
	noten      lautheit // davon unter einer Note
	pausen     lautheit // davon in Gesangspausen
	pegelZiel  float64  // dahin stellt die Automatik lauten Gesang, 0 = wie Funkmikrofon
	gedeckelt  bool     // in diesem Lied schon gemeldet, dass der Pegel gesenkt wurde
	verstaerkt int      // dem Spiel gemeldete Verstärkung in %
	probe      lautheit // für „Jetzt einpegeln“
	einpegeln  int      // verbleibende s
	abgleich   *int
	abglQuelle string
	justage    int // ms von Hand, je Telefon gemerkt
	mikro      bool
	tonZeit    time.Time
	verzug     int // zuletzt gemeldete Wartezeit
	gemeldet   int // zuletzt gemeldeter Versatz
	aktiv      bool
	udpZiel    *net.UDPAddr
	taktZeit   time.Time // letzte Anfrage auf dem Ersatzweg
}

func (t *telefon) senden(o obj) {
	b, _ := json.Marshal(o)
	select {
	case t.post <- b:
	default: // Telefon liest nicht mehr: lieber Nachrichten verwerfen als das Spiel aufhalten
	}
}

func (t *telefon) trennen() { t.zuEinmal.Do(func() { close(t.zu) }) }

func (z *zentrale) aufPlatz(p int) *telefon {
	for _, t := range z.telefone {
		if t.platz == p && p > 0 {
			return t
		}
	}
	return nil
}

func (z *zentrale) anAlle(o obj) {
	for _, t := range z.telefone {
		t.senden(o)
	}
}

func (z *zentrale) listen() obj {
	return obj{"a": "listen", "vorlagen": z.stand.vorlagen, "gesichter": z.stand.gesichter}
}

func (z *zentrale) lagebild() obj {
	return obj{"a": "lage", "lage": z.stand.lage, "interpret": z.stand.interpret, "titel": z.stand.titel, "schwelle": z.stand.schwelle}
}

func (z *zentrale) plaetzeMelden() {
	liste := make([]obj, plaetze)
	for i := range liste {
		s := z.stand.spieler[i]
		o := obj{"name": s.Name, "gesicht": s.Gesicht, "farbe": s.Farbe, "telefon": ""}
		if t := z.aufPlatz(i + 1); t != nil {
			o["telefon"], o["wer"], o["gesicht"] = t.id, t.name, t.gesicht
		}
		liste[i] = o
	}
	z.anAlle(obj{"a": "plaetze", "plaetze": liste, "anzahl": z.stand.anzahl})
}

// versatz ist die Zeit in ms, die das Spiel bei diesem Telefon länger warten muss als beim Funkmikrofon.
func (t *telefon) versatz() int {
	if t.abgleich != nil {
		return t.verzug + *t.abgleich + t.justage
	}
	v := t.verzug - funkAnnahme + t.justage
	if t.art == "browser" {
		v += browserAnnahme
	}
	return v
}

// zaehltFuer sagt, um wie viele ms eine Note zurückliegt, für die jetzt gesungener Ton gewertet wird. Das Spiel
// wertet um mikro+versatz später, der Ton stammt dann aber schon von vor verzug ms. Am Handy ist das die Lage des Strichs.
func (t *telefon) zaehltFuer(mikro int) int {
	return mikro + t.versatz() - t.verzug
}

// Angezeigt wird überall versatz ohne die WLAN-Wartezeit: gemessene (sonst geschätzte) Latenz gegenüber dem Funkmikrofon plus Justage.

// verzugMelden gibt dem Spiel Wartezeit und Versatz eines Telefons bekannt.
func (z *zentrale) verzugMelden(t *telefon, immer bool) {
	v := t.spaet.verzug()
	// Kleine Schwankungen nicht weitergeben.
	if immer || v > t.verzug || v < t.verzug-20 {
		t.verzug = v
	}
	if t.platz == 0 || !t.aktiv || (!immer && t.versatz() == t.gemeldet) {
		return
	}
	t.gemeldet = t.versatz()
	gemessen := "0"
	if t.abgleich != nil {
		gemessen = "1"
	}
	z.aus.zeile("platz", strconv.Itoa(t.platz), "1", t.name, t.gesicht, strconv.Itoa(t.verzug), strconv.Itoa(t.versatz()), gemessen, t.art, strconv.Itoa(t.justage))
}

// justieren übernimmt die Justage von Hand, gleich ob sie vom Telefon oder aus dem Spiel kommt.
func (z *zentrale) justieren(t *telefon, ms int) {
	t.justage = max(-maxJustage, min(maxJustage, ms))
	z.einst.merke(t.id, func(g *geraetCfg) { g.Justage = t.justage })
	z.verzugMelden(t, true)
	z.netzMelden(t)
}

// netzMelden zeigt dem Telefon Verbindungsgüte und seinen eigenen Laufzeitausgleich.
func (z *zentrale) netzMelden(t *telefon) {
	p, _ := t.uhr.beste()
	t.senden(obj{"a": "netz", "laufzeit": int(p.laufzeit / 1000), "verzug": t.verzug, "verluste": t.strom.verlustProzent(),
		"abgleich": t.abgleich, "justage": t.justage, "latenz": t.versatz() - t.verzug, "aktiv": t.aktiv,
		"pegel": t.pegel, "automatik": !t.pegelHand, "ziel": math.Max(z.pegelZiel(), t.pegelZiel), "einpegeln": t.einpegeln})
}

func (z *zentrale) platzFrei(p int) {
	if p > 0 {
		z.aus.zeile("platz", strconv.Itoa(p), "0")
	}
}

// anmelden nimmt ein Telefon auf. Meldet sich dasselbe Gerät erneut, ersetzt die neue Verbindung die alte.
func (z *zentrale) anmelden(n nachricht) (*telefon, string) {
	z.Lock()
	defer z.Unlock()
	if !idMuster.MatchString(n.ID) {
		return nil, "Ungültige Gerätekennung"
	}
	if pin := z.einst.pin(); pin != "" && !gleich(n.Pin, pin) {
		if time.Now().Before(z.pinPause) {
			return nil, "Zu viele falsche PINs, bitte kurz warten"
		}
		if n.Pin != "" {
			if z.fehlPin++; z.fehlPin >= 10 {
				z.fehlPin, z.pinPause = 0, time.Now().Add(time.Minute)
			}
		}
		return nil, "pin"
	}
	g := z.einst.geraet(n.ID)
	t := &telefon{z: z, id: n.ID, art: "browser", name: g.Name, gesicht: g.Gesicht, pegel: g.Pegel, pegelHand: g.PegelHand, noten: lautheit{gross: notenFenster},
		abgleich: g.Abgleich, abglQuelle: g.Quelle, justage: g.Justage, post: make(chan []byte, 64), zu: make(chan struct{}), verzug: 120}
	if n.Art == "app" {
		t.art = "app"
	}
	wunsch, war := g.Platz, 0
	for tok, alt := range z.telefone {
		if alt.id == n.ID {
			if alt.platz > 0 {
				wunsch, war = alt.platz, alt.platz
			}
			t.spaet, t.uhr = alt.spaet, alt.uhr
			delete(z.telefone, tok)
			alt.trennen()
			if alt.aktiv {
				z.platzFrei(alt.platz)
			}
		}
	}
	if len(z.telefone) >= maxTelefone {
		return nil, "Es sind schon zu viele Telefone verbunden"
	}
	rand.Read(t.tok[:])
	t.wunsch = wunsch
	// während eines Lieds nur zurück auf den Platz, den dieses Telefon bei Liedbeginn hatte
	frei := !z.gesperrt() || war == wunsch || (wunsch > 0 && wunsch <= plaetze && z.stand.imLied[wunsch-1] == t.id)
	if frei && wunsch > 0 && wunsch <= z.stand.anzahl && z.aufPlatz(wunsch) == nil && (war == wunsch || z.passt(t)) {
		t.platz = wunsch
		t.imSpiel = z.stand.spieler[wunsch-1].Name == t.name
	}
	z.telefone[t.tok] = t
	melde("%s verbunden (%s), Platz %d", t.name, t.art, t.platz)
	t.senden(obj{"a": "willkommen", "version": version, "token": fmt.Sprintf("%x", t.tok[:]), "udp": z.http,
		"platz": t.platz, "name": t.name, "gesicht": t.gesicht, "pegel": t.pegel, "app": appVorhanden()})
	t.senden(z.listen())
	t.senden(z.lagebild())
	z.notenSenden(t)
	z.plaetzeMelden()
	return t, ""
}

// gesperrt: Während eines Lieds bleiben Plätze, Namen und Gesichter, wie sie bei Liedbeginn waren.
func (z *zentrale) gesperrt() bool { return z.stand.lage == "singen" || z.stand.lage == "pause" }

// sperren merkt sich bei Liedbeginn, wer wo singt, und gibt am Liedende wartenden Telefonen ihren Platz.
func (z *zentrale) sperren(singt bool) {
	z.stand.imLied = [plaetze]string{}
	for _, t := range z.telefone {
		if singt && t.platz > 0 {
			z.stand.imLied[t.platz-1] = t.id
		}
		if t.platz > 0 {
			t.ichMelden() // nicht bestätigte Eingaben am Telefon verwerfen
		}
	}
	if !singt {
		z.wechselPruefen()
		z.anzahlSetzen(z.stand.anzahl)
		z.plaetzeMelden()
	}
}

func (t *telefon) ichMelden() { t.senden(obj{"a": "ich", "name": t.name, "gesicht": t.gesicht}) }

func (z *zentrale) abmelden(t *telefon) {
	t.trennen()
	z.Lock()
	defer z.Unlock()
	if z.telefone[t.tok] != t {
		return
	}
	delete(z.telefone, t.tok)
	if t.aktiv {
		z.platzFrei(t.platz)
	}
	melde("%s getrennt", t.name)
	z.plaetzeMelden()
}

const sperrText = "Während des Lieds lassen sich Platz und Spieler nicht ändern."

// nachricht ist alles, was ein Telefon als Text schicken kann.
type nachricht struct {
	A       string  `json:"a"`
	ID      string  `json:"id"`
	Art     string  `json:"art"`
	Pin     string  `json:"pin"`
	Platz   int     `json:"platz"`
	Name    string  `json:"name"`
	Gesicht string  `json:"gesicht"`
	Pegel   float64 `json:"pegel"`
	An      bool    `json:"an"`
	Ms      int     `json:"ms"`
	H0      float64 `json:"h0"`
	P1      float64 `json:"p1"`
	P2      float64 `json:"p2"`
}

func (z *zentrale) verarbeiten(t *telefon, n nachricht) {
	empfangen := jetzt()
	z.Lock()
	defer z.Unlock()
	switch n.A {
	case "pong":
		t.uhr.neu(n.H0, n.P1, n.P2, empfangen)
	case "platz":
		// Die Spielerzahl bestimmt allein der PC
		if n.Platz < 1 || n.Platz > z.stand.anzahl || n.Platz == t.platz {
			return
		}
		if z.gesperrt() {
			t.senden(obj{"a": "hinweis", "text": sperrText})
			return
		}
		if anderer := z.aufPlatz(n.Platz); anderer != nil {
			t.senden(obj{"a": "hinweis", "text": fmt.Sprintf("Platz %d hat schon %s.", n.Platz, anderer.name)})
			return
		}
		t.wunsch = n.Platz
		z.einst.merke(t.id, func(g *geraetCfg) { g.Platz = n.Platz })
		z.setzen(t, n.Platz)
		z.plaetzeMelden()
	case "spieler":
		// Wer erst während des Lieds dazukommt, hat noch keinen Platz und darf sich schon eintragen
		if z.gesperrt() && t.platz > 0 {
			if saeubern(n.Name, 24) != t.name || n.Gesicht != t.gesicht {
				t.senden(obj{"a": "hinweis", "text": sperrText})
				t.ichMelden()
			}
			return
		}
		t.name = saeubern(n.Name, 24)
		t.imSpiel = t.platz > 0 && z.stand.spieler[t.platz-1].Name == t.name
		if t.gesicht = ""; md5Muster.MatchString(n.Gesicht) {
			t.gesicht = n.Gesicht
		}
		z.einst.merke(t.id, func(g *geraetCfg) { g.Name, g.Gesicht = t.name, t.gesicht })
		z.spielerMelden(t)
		z.plaetzeMelden()
	case "pegel":
		if n.Pegel >= minPegel && n.Pegel <= maxPegel {
			t.pegel, t.pegelHand, t.einpegeln = n.Pegel, true, 0
			z.pegelMerken(t)
			z.netzMelden(t)
		}
	case "automatik":
		t.pegelHand = !n.An
		z.pegelMerken(t)
		z.netzMelden(t)
	case "einpegeln":
		if t.aktiv {
			t.probe.leeren()
			t.einpegeln = einpegelDauer + 1
			z.netzMelden(t)
		}
	case "messen": // Laufzeitmessung vom Telefon aus starten, das Spiel antwortet mit "messung"
		if t.platz > 0 && t.aktiv {
			z.aus.zeile("messen", strconv.Itoa(t.platz))
		} else {
			t.senden(obj{"a": "messung", "stand": "mikro"})
		}
	case "justage":
		z.justieren(t, n.Ms)
	case "mikro":
		t.mikro = n.An
		if !n.An && t.aktiv {
			t.aktiv = false
			z.platzFrei(t.platz)
		}
	}
}

// setzen gibt einem Telefon einen Platz, 0 = keinen.
func (z *zentrale) setzen(t *telefon, platz int) {
	if t.aktiv {
		z.platzFrei(t.platz)
	}
	t.platz = platz
	t.senden(obj{"a": "platz", "platz": platz})
	if platz > 0 {
		t.imSpiel = z.stand.spieler[platz-1].Name == t.name
		z.notenSenden(t)
		z.spielerMelden(t)
		z.verzugMelden(t, true)
	}
}

// passt: Von selbst kommt ein Telefon nur auf seinen Platz zurück, wenn dort inzwischen niemand anderes singt.
func (z *zentrale) passt(t *telefon) bool {
	n := z.stand.spieler[t.wunsch-1].Name
	return n == "" || n == t.name
}

// wechselPruefen: Steht am PC auf dem Platz eines Telefons jetzt ein anderer Spieler, verliert das Telefon den Platz
// und zeigt wieder die Auswahl. Im Spiel gilt dann das dort eingestellte Mikrofon. Ein Name, den das Telefon gerade
// erst geschickt hat, zählt erst, wenn das Spiel ihn übernommen hat.
func (z *zentrale) wechselPruefen() {
	if z.gesperrt() {
		return
	}
	for _, t := range z.telefone {
		if t.platz == 0 {
			continue
		}
		if neu := z.stand.spieler[t.platz-1].Name; neu == t.name {
			t.imSpiel = true
		} else if t.imSpiel {
			alt := t.platz
			t.wunsch, t.imSpiel = 0, false
			z.einst.merke(t.id, func(g *geraetCfg) { g.Platz = 0 })
			z.setzen(t, 0)
			t.senden(obj{"a": "abgeloest", "platz": alt, "name": neu})
			melde("P%d: %s statt %s, Telefon gelöst", alt, neu, t.name)
		}
	}
}

// anzahlSetzen übernimmt die Spielerzahl vom PC. Telefone auf weggefallenen Plätzen verlieren ihn
// und bekommen ihn zurück, sobald es ihn wieder gibt (zum Beispiel nach einer Partyrunde).
func (z *zentrale) anzahlSetzen(n int) {
	z.stand.anzahl = max(0, min(plaetze, n))
	for _, t := range z.telefone {
		if t.platz > z.stand.anzahl {
			z.setzen(t, 0)
		}
	}
	for _, t := range z.telefone {
		if t.platz == 0 && t.wunsch > 0 && t.wunsch <= z.stand.anzahl && z.aufPlatz(t.wunsch) == nil && z.passt(t) &&
			(!z.gesperrt() || z.stand.imLied[t.wunsch-1] == t.id) {
			z.setzen(t, t.wunsch)
		}
	}
}

// spielerMelden trägt Name und Gesicht im Spiel ein.
func (z *zentrale) spielerMelden(t *telefon) {
	if t.platz > 0 && t.name != "" {
		z.aus.zeile("spieler", strconv.Itoa(t.platz), t.name, t.gesicht)
	}
}

// Tonpaket: 'H', 1, Paketnummer (4), Aufnahmezeit in µs der Telefonuhr (8, float64), Rate (4),
// Anzahl (2), Werte. Danach kann die Kopie eines früheren Pakets folgen: Paketnummer (4), Anzahl (2), Werte.
const tonkopf = 20

func (z *zentrale) ton(t *telefon, b []byte) {
	if len(b) < tonkopf || b[0] != 'H' || b[1] != 1 {
		return
	}
	le := binary.LittleEndian
	lfd, zeit, rate, n := le.Uint32(b[2:]), f64(b[6:]), int(le.Uint32(b[14:])), int(le.Uint16(b[18:]))
	if len(b) < tonkopf+2*n || n > 4800 || zeit != zeit || zeit < 0 || zeit > 1e16 {
		return
	}
	werte := func(b []byte, n int) []int16 {
		w := make([]int16, n)
		for i := range w {
			w[i] = int16(le.Uint16(b[2*i:]))
		}
		return w
	}
	z.Lock()
	defer z.Unlock()
	probe, ok := t.uhr.beste()
	if !ok || !t.mikro || z.telefone[t.tok] != t {
		return // ohne Uhrabgleich ist der Ton nicht einzuordnen
	}
	beginn := zeit - probe.versatz
	roh := werte(b[tonkopf:], n)
	if rate >= 8000 {
		if v := t.laut.hoere(roh, rate); v >= 0 {
			z.einordnen(t, beginn+float64(n)*1e6/float64(rate), v)
		}
		if t.einpegeln > 0 && t.einpegeln <= einpegelDauer {
			t.probe.hoere(roh, rate)
		}
	}
	start, aus := t.strom.block(lfd, beginn, rate, roh, t.pegel)
	rest := b[tonkopf+2*n:]
	if aus != nil {
		t.tonZeit = time.Now()
		t.spaet.neu(jetzt()/1000 - float64(start+int64(len(aus)))*1000/zielRate)
		if t.platz > 0 {
			if !t.aktiv {
				t.aktiv, t.verstaerkt = true, 0
				z.spielerMelden(t)
				z.verzugMelden(t, true)
			}
			z.aus.ton(t.platz, start, aus)
		}
	}
	if len(rest) >= 6 {
		alt, m := le.Uint32(rest), int(le.Uint16(rest[4:]))
		if len(rest) >= 6+2*m && int32(alt-t.strom.lfd) < 0 && t.strom.fehlt(alt) {
			if start, aus := t.strom.block(alt, 0, rate, werte(rest[6:], m), t.pegel); aus != nil && t.platz > 0 {
				z.aus.ton(t.platz, start, aus)
			}
		}
	}
}

// verstaerkungMelden: Das Spiel vergleicht den Ton mit dem der Lautsprecher und muss dafür die Verstärkung kennen.
func (z *zentrale) verstaerkungMelden(t *telefon) {
	if v := int(math.Round(t.pegel * 100)); t.aktiv && t.platz > 0 && v != t.verstaerkt {
		t.verstaerkt = v
		z.aus.zeile("verstaerkung", strconv.Itoa(t.platz), strconv.Itoa(v))
	}
}

// takt läuft einmal je Sekunde: Uhrabgleich anstoßen, Verzug melden, verstummte Telefone erkennen.
func (z *zentrale) takt() {
	for i := 0; ; i++ {
		time.Sleep(250 * time.Millisecond)
		z.Lock()
		for _, t := range z.telefone {
			z.verstaerkungMelden(t)
			if t.aktiv && time.Since(t.tonZeit) > stillNach {
				t.aktiv = false
				z.platzFrei(t.platz)
			}
			// Am Anfang viermal je Sekunde messen, danach einmal
			if i%4 == 0 || len(t.uhr.proben) < 12 {
				z.uhrFragen(t)
			}
			if i%4 == 0 {
				z.verzugMelden(t, false)
				z.pegelTakt(t)
				z.netzMelden(t)
			}
		}
		z.Unlock()
	}
}

func (z *zentrale) uhrFragen(t *telefon) {
	if t.udpZiel != nil && z.udp != nil {
		// Die App misst über denselben Weg wie der Ton.
		b := append([]byte{'H', 2}, t.tok[:]...)
		z.udp.WriteToUDP(binary.LittleEndian.AppendUint64(b, u64(jetzt())), t.udpZiel)
		return
	}
	if t.art == "browser" {
		t.senden(obj{"a": "ping", "h0": jetzt()})
	}
}
