package main

import (
	"crypto/subtle"
	"crypto/tls"
	"embed"
	"encoding/binary"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"io"
	"io/fs"
	"log"
	"math"
	"net"
	"net/http"
	"net/url"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"
)

//go:embed web
var webDateien embed.FS

var (
	appDatei   string // usdx_phone.apk neben dem Programm, falls vorhanden
	appKennung = "HandyMikroApp/"
)

func f64(b []byte) float64 { return math.Float64frombits(binary.LittleEndian.Uint64(b)) }
func u64(f float64) uint64 { return math.Float64bits(f) }

func appVorhanden() bool { _, err := os.Stat(appDatei); return err == nil }

// eigeneAdressen liefert die IPv4-Adressen im Heimnetz, die wahrscheinlichste zuerst.
func eigeneAdressen() []net.IP {
	var liste []net.IP
	// Adresse, über die der PC ins Netz geht (es wird nichts gesendet)
	if c, err := net.Dial("udp4", "192.0.2.1:9"); err == nil {
		liste = append(liste, c.LocalAddr().(*net.UDPAddr).IP)
		c.Close()
	}
	karten, _ := net.Interfaces()
	for _, k := range karten {
		if k.Flags&net.FlagUp == 0 || k.Flags&net.FlagLoopback != 0 {
			continue
		}
		adr, _ := k.Addrs()
		for _, a := range adr {
			if n, ok := a.(*net.IPNet); ok && n.IP.To4() != nil && heimnetz(n.IP) && !n.IP.IsLinkLocalUnicast() {
				doppelt := false
				for _, ip := range liste {
					doppelt = doppelt || ip.Equal(n.IP)
				}
				if !doppelt {
					liste = append(liste, n.IP)
				}
			}
		}
	}
	return liste
}

// heimnetz: nur Geräte aus privaten Netzen dürfen sich verbinden.
func heimnetz(ip net.IP) bool { return ip.IsPrivate() || ip.IsLoopback() || ip.IsLinkLocalUnicast() }

func gegenstelle(r *http.Request) net.IP {
	h, _, _ := net.SplitHostPort(r.RemoteAddr)
	if i := strings.IndexByte(h, '%'); i >= 0 {
		h = h[:i]
	}
	return net.ParseIP(h)
}

// schutz prüft jede Anfrage: nur Heimnetz, nur Aufruf über IP-Adresse (gegen DNS-Rebinding).
func schutz(h http.Handler) http.Handler {
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		host := r.Host
		if n, _, err := net.SplitHostPort(host); err == nil {
			host = n
		}
		if ip := gegenstelle(r); ip == nil || !heimnetz(ip) || (net.ParseIP(host) == nil && host != "localhost") {
			http.Error(w, "Nur im Heimnetz erreichbar", http.StatusForbidden)
			return
		}
		k := w.Header()
		k.Set("X-Content-Type-Options", "nosniff")
		k.Set("Referrer-Policy", "no-referrer")
		k.Set("Cache-Control", "no-cache")
		k.Set("Content-Security-Policy", "default-src 'self'; img-src 'self' data:; style-src 'self'; script-src 'self'; connect-src 'self' wss://"+
			r.Host+"; frame-ancestors 'none'; base-uri 'none'; form-action 'none'")
		h.ServeHTTP(w, r)
	})
}

// herkunftOK: Browser schicken bei WebSocket und POST ihre Herkunft mit. Fremde Seiten werden abgewiesen.
// Die App läuft ohne Webherkunft und weist sich über ihre Kennung aus, die eine Webseite nicht setzen kann.
func herkunftOK(r *http.Request) bool {
	o := r.Header.Get("Origin")
	if o == "" || o == "null" || o == "file://" {
		return strings.Contains(r.UserAgent(), appKennung)
	}
	u, err := url.Parse(o)
	return err == nil && u.Host == r.Host
}

func (z *zentrale) wege(sicher bool) http.Handler {
	m := http.NewServeMux()
	web, _ := fs.Sub(webDateien, "web")
	dateien := http.FileServerFS(web)
	m.HandleFunc("GET /", func(w http.ResponseWriter, r *http.Request) {
		if !sicher && r.URL.Path == "/" {
			// Mikrofon gibt der Browser nur auf verschlüsselten Seiten frei.
			h, _, err := net.SplitHostPort(r.Host)
			if err != nil {
				h = r.Host
			}
			ziel := "https://" + net.JoinHostPort(h, strconv.Itoa(z.https)) + "/"
			if q := r.URL.RawQuery; q != "" {
				ziel += "?" + q
			}
			http.Redirect(w, r, ziel, http.StatusFound)
			return
		}
		dateien.ServeHTTP(w, r)
	})
	m.HandleFunc("GET /ws", z.wsBedienen)
	m.HandleFunc("GET /gesicht/{md5}", z.gesicht)
	m.HandleFunc("GET /app", func(w http.ResponseWriter, r *http.Request) {
		if !appVorhanden() {
			http.NotFound(w, r)
			return
		}
		w.Header().Set("Content-Type", "application/vnd.android.package-archive")
		w.Header().Set("Content-Disposition", `attachment; filename="usdx_phone.apk"`)
		http.ServeFile(w, r, appDatei)
	})
	if sicher {
		m.HandleFunc("POST /takt", z.taktBedienen)
	}
	z.verwaltungWege(m)
	return schutz(m)
}

func (z *zentrale) gesicht(w http.ResponseWriter, r *http.Request) {
	z.Lock()
	pfad := z.stand.bilder[r.PathValue("md5")]
	z.Unlock()
	art := map[string]string{".jpg": "image/jpeg", ".jpeg": "image/jpeg", ".png": "image/png", ".webp": "image/webp"}[strings.ToLower(filepath.Ext(pfad))]
	if art == "" {
		http.NotFound(w, r)
		return
	}
	w.Header().Set("Content-Type", art)
	w.Header().Set("Cache-Control", "private, max-age=86400")
	http.ServeFile(w, r, pfad)
}

func (z *zentrale) wsBedienen(w http.ResponseWriter, r *http.Request) {
	if !herkunftOK(r) {
		http.Error(w, "Fremde Herkunft", http.StatusForbidden)
		return
	}
	v, err := wsAnnehmen(w, r)
	if err != nil {
		return
	}
	defer v.schliessen()
	_, b, err := v.lesen()
	var n nachricht
	if err != nil || json.Unmarshal(b, &n) != nil || n.A != "hallo" {
		return
	}
	t, fehler := z.anmelden(n)
	if t == nil {
		a, _ := json.Marshal(obj{"a": "fehler", "text": fehler})
		v.senden(1, a)
		return
	}
	defer z.abmelden(t)
	go func() {
		// Lebenszeichen: Die App schickt den Ton über UDP, hier käme sonst minutenlang nichts an.
		puls := time.NewTicker(4 * time.Second)
		defer puls.Stop()
		for {
			select {
			case <-puls.C:
				if v.senden(9, nil) != nil {
					v.schliessen()
					return
				}
			case b := <-t.post:
				if v.senden(1, b) != nil {
					v.schliessen()
					return
				}
			case <-t.zu:
				b, _ := json.Marshal(obj{"a": "ersetzt"})
				v.senden(1, b)
				v.schliessen()
				return
			}
		}
	}()
	for {
		binaer, b, err := v.lesen()
		if err != nil {
			return
		}
		if binaer {
			z.ton(t, b)
			continue
		}
		var n nachricht
		if json.Unmarshal(b, &n) == nil {
			z.verarbeiten(t, n)
		}
	}
}

// taktBedienen ist der Ersatzweg für Browser, die WebSockets mit selbst ausgestelltem Zertifikat
// ablehnen (iPhone, iPad). Das Telefon schickt alle 40 ms eine Anfrage: Textnachrichten und Ton hin,
// wartende Nachrichten zurück. Aufbau: je Eintrag Art (1 Byte, 1 = Text, 2 = Ton), Länge (4 Byte), Inhalt.
func (z *zentrale) taktBedienen(w http.ResponseWriter, r *http.Request) {
	if !herkunftOK(r) {
		http.Error(w, "Fremde Herkunft", http.StatusForbidden)
		return
	}
	b, err := io.ReadAll(http.MaxBytesReader(w, r.Body, 256<<10))
	if err != nil {
		http.Error(w, "Anfrage zu groß", http.StatusRequestEntityTooLarge)
		return
	}
	w.Header().Set("Content-Type", "application/json")
	tk, _ := hex.DecodeString(r.URL.Query().Get("sitzung"))
	var t *telefon
	if len(tk) == 8 {
		z.Lock()
		t = z.telefone[token(tk)]
		z.Unlock()
		if t == nil {
			io.WriteString(w, `[{"a":"ersetzt"}]`)
			return
		}
	}
	for len(b) >= 5 {
		art, n := b[0], int(binary.LittleEndian.Uint32(b[1:]))
		if n < 0 || n > len(b)-5 {
			break
		}
		teil := b[5 : 5+n]
		b = b[5+n:]
		if art == 2 {
			if t != nil {
				z.ton(t, teil)
			}
			continue
		}
		var na nachricht
		if json.Unmarshal(teil, &na) != nil {
			continue
		}
		if t == nil {
			var fehler string
			if na.A != "hallo" {
				break
			}
			if t, fehler = z.anmelden(na); t == nil {
				json.NewEncoder(w).Encode([]obj{{"a": "fehler", "text": fehler}})
				return
			}
			go z.taktWache(t)
			continue
		}
		z.verarbeiten(t, na)
	}
	if t == nil {
		io.WriteString(w, "[]")
		return
	}
	z.Lock()
	t.taktZeit = time.Now()
	z.Unlock()
	aus := []json.RawMessage{}
	for len(aus) < 40 {
		select {
		case m := <-t.post:
			aus = append(aus, m)
			continue
		default:
		}
		break
	}
	json.NewEncoder(w).Encode(aus)
}

// taktWache meldet ein Telefon ab, das keine Anfragen mehr schickt.
func (z *zentrale) taktWache(t *telefon) {
	for {
		select {
		case <-t.zu:
			return
		case <-time.After(2 * time.Second):
			z.Lock()
			still := !t.taktZeit.IsZero() && time.Since(t.taktZeit) > 8*time.Second
			z.Unlock()
			if still {
				z.abmelden(t)
				return
			}
		}
	}
}

// udpBedienen nimmt den Ton der App an und beantwortet ihre Suche nach dem PC.
func (z *zentrale) udpBedienen() {
	name, _ := os.Hostname()
	b := make([]byte, 2048)
	for {
		n, von, err := z.udp.ReadFromUDP(b)
		if err != nil {
			// Windows meldet hier auch „Gegenstelle nicht erreichbar“ früherer Sendungen.
			if strings.Contains(err.Error(), "closed") {
				return
			}
			continue
		}
		if !heimnetz(von.IP) {
			continue
		}
		p := b[:n]
		if string(p) == "HANDYMIKRO?" {
			a, _ := json.Marshal(obj{"handymikro": version, "name": name, "port": z.http, "pin": z.einst.pin() != ""})
			z.udp.WriteToUDP(a, von)
			continue
		}
		if n < 11 || p[0] != 'U' {
			continue
		}
		z.Lock()
		t := z.telefone[token(p[1:9])]
		if t != nil && t.udpZiel.String() != von.String() {
			t.udpZiel = von
		}
		z.Unlock()
		if t == nil || p[9] != 'H' {
			continue
		}
		switch p[10] {
		case 1:
			z.ton(t, p[9:])
		case 3:
			if n >= 11+24 {
				empfangen := jetzt()
				z.Lock()
				t.uhr.neu(f64(p[11:]), f64(p[19:]), f64(p[27:]), empfangen)
				z.Unlock()
			}
		}
	}
}

// starten öffnet die Anschlüsse. Ist der gewünschte Port belegt, werden die nächsten versucht.
func (z *zentrale) starten(ordner string) error {
	z.einst.Lock()
	port := z.einst.Port
	z.einst.Unlock()
	var hl, sl net.Listener
	var err error
	for p := port; p < port+20; p += 2 {
		if hl, err = net.Listen("tcp4", fmt.Sprintf(":%d", p)); err != nil {
			continue
		}
		if sl, err = net.Listen("tcp4", fmt.Sprintf(":%d", p+1)); err != nil {
			hl.Close()
			continue
		}
		if z.udp, err = net.ListenUDP("udp4", &net.UDPAddr{Port: p}); err != nil {
			hl.Close()
			sl.Close()
			continue
		}
		z.http, z.https = p, p+1
		break
	}
	if err != nil {
		return fmt.Errorf("kein freier Anschluss ab %d: %w", port, err)
	}
	z.udp.SetReadBuffer(1 << 20)
	cert, err := zertifikat(ordner, append(eigeneAdressen(), net.IPv4(127, 0, 0, 1)))
	if err != nil {
		return err
	}
	z.cert.Store(&cert)
	still := log.New(io.Discard, "", 0) // abgelehnte Zertifikatswarnungen nicht protokollieren
	server := func(h http.Handler) *http.Server {
		return &http.Server{Handler: h, ReadHeaderTimeout: 10 * time.Second, IdleTimeout: 60 * time.Second, MaxHeaderBytes: 16 << 10, ErrorLog: still}
	}
	s := server(z.wege(true))
	s.TLSConfig = &tls.Config{MinVersion: tls.VersionTLS12, GetCertificate: func(*tls.ClientHelloInfo) (*tls.Certificate, error) { return z.cert.Load(), nil }}
	go server(z.wege(false)).Serve(hl)
	go s.ServeTLS(sl, "", "")
	go z.udpBedienen()
	go z.takt()
	return nil
}

func (z *zentrale) adresse() string {
	ips := eigeneAdressen()
	if len(ips) == 0 {
		return ""
	}
	return fmt.Sprintf("http://%s:%d", ips[0], z.http)
}

// adresseMelden schickt Adresse und QR-Code ans Spiel, erneut nach einem Netzwechsel.
func (z *zentrale) adresseMelden(ordner string) {
	alt := "-"
	for ; ; time.Sleep(3 * time.Second) {
		a, pin := z.adresse(), z.einst.pin()
		if a+pin == alt {
			continue
		}
		if alt != "-" {
			if c, err := zertifikat(ordner, append(eigeneAdressen(), net.IPv4(127, 0, 0, 1))); err == nil {
				z.cert.Store(&c)
			}
		}
		alt = a + pin
		z.aus.zeile("adresse", a, pin)
		if a == "" {
			continue
		}
		ziel := a + "/"
		if pin != "" {
			ziel += "?pin=" + pin
		}
		m, err := qrCode(ziel)
		if err != nil {
			continue
		}
		felder := []string{"qr"}
		for _, z := range m {
			var s strings.Builder
			for _, d := range z {
				s.WriteByte("01"[btoi(d)])
			}
			felder = append(felder, s.String())
		}
		z.aus.zeile(felder...)
		melde("Erreichbar unter %s", a)
	}
}

func btoi(b bool) int {
	if b {
		return 1
	}
	return 0
}

func gleich(a, b string) bool { return subtle.ConstantTimeCompare([]byte(a), []byte(b)) == 1 }
