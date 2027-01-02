package main

import (
	"encoding/json"
	"io"
	"net/http"
	"sort"
)

// Verwaltungsseite am PC: http://localhost:<Port>/einstellungen. Nur vom PC selbst erreichbar.

func nurHier(h http.HandlerFunc) http.HandlerFunc {
	return func(w http.ResponseWriter, r *http.Request) {
		if ip := gegenstelle(r); ip == nil || !ip.IsLoopback() || (r.Method != http.MethodGet && !herkunftOK(r)) {
			http.Error(w, "Nur am PC selbst erreichbar", http.StatusForbidden)
			return
		}
		h(w, r)
	}
}

func (z *zentrale) verwaltungWege(m *http.ServeMux) {
	m.HandleFunc("GET /einstellungen", nurHier(func(w http.ResponseWriter, r *http.Request) {
		b, _ := webDateien.ReadFile("web/einstellungen.html")
		w.Header().Set("Content-Type", "text/html; charset=utf-8")
		w.Write(b)
	}))
	m.HandleFunc("GET /api/stand", nurHier(func(w http.ResponseWriter, r *http.Request) {
		z.Lock()
		liste := []obj{}
		for _, t := range z.telefone {
			p, _ := t.uhr.beste()
			liste = append(liste, obj{"name": t.name, "art": t.art, "platz": t.platz, "aktiv": t.aktiv, "laufzeit": int(p.laufzeit / 1000),
				"verzug": t.verzug, "versatz": t.versatz(), "abgleich": t.abgleich, "quelle": t.abglQuelle, "justage": t.justage, "verluste": t.strom.verlustProzent()})
		}
		z.Unlock()
		sort.Slice(liste, func(i, j int) bool { return liste[i]["platz"].(int) < liste[j]["platz"].(int) })
		z.einst.Lock()
		antwort := obj{"version": version, "adresse": z.adresse(), "port": z.einst.Port, "aktiverPort": z.http, "pin": z.einst.Pin,
			"gemerkt": len(z.einst.Telefone), "telefone": liste}
		z.einst.Unlock()
		if a := antwort["adresse"].(string); a != "" {
			ziel := a + "/"
			if p := antwort["pin"].(string); p != "" {
				ziel += "?pin=" + p
			}
			antwort["qr"], _ = qrCode(ziel)
		}
		schreibeJSON(w, antwort)
	}))
	m.HandleFunc("POST /api/einstellungen", nurHier(func(w http.ResponseWriter, r *http.Request) {
		var n struct {
			Port    *int    `json:"port"`
			Pin     *string `json:"pin"`
			NeuePin bool    `json:"neuePin"`
		}
		if json.NewDecoder(http.MaxBytesReader(w, r.Body, 4096)).Decode(&n) != nil {
			http.Error(w, "Eingabe unlesbar", http.StatusBadRequest)
			return
		}
		z.einst.Lock()
		defer z.einst.Unlock()
		k := z.einst.konfig
		if n.Port != nil {
			k.Port = *n.Port
		}
		if n.Pin != nil {
			k.Pin = *n.Pin
		}
		if n.NeuePin {
			k.Pin = neuePin()
		}
		if err := k.pruefen(); err != nil {
			http.Error(w, err.Error(), http.StatusBadRequest)
			return
		}
		z.einst.konfig = k
		z.einst.sichern()
		schreibeJSON(w, obj{"pin": k.Pin, "port": k.Port})
	}))
	m.HandleFunc("GET /api/sicherung", nurHier(func(w http.ResponseWriter, r *http.Request) {
		z.einst.Lock()
		defer z.einst.Unlock()
		w.Header().Set("Content-Disposition", `attachment; filename="usdx_phone-einstellungen.json"`)
		schreibeJSON(w, obj{"handymikro": version, "einstellungen": z.einst.konfig})
	}))
	m.HandleFunc("POST /api/sicherung", nurHier(func(w http.ResponseWriter, r *http.Request) {
		b, err := io.ReadAll(http.MaxBytesReader(w, r.Body, 1<<20))
		var n struct {
			HandyMikro    string  `json:"handymikro"`
			Einstellungen *konfig `json:"einstellungen"`
		}
		if err != nil || json.Unmarshal(b, &n) != nil || n.HandyMikro == "" || n.Einstellungen == nil {
			http.Error(w, "Das ist keine Sicherung der Handy-Einstellungen", http.StatusBadRequest)
			return
		}
		if err := n.Einstellungen.pruefen(); err != nil {
			http.Error(w, err.Error(), http.StatusBadRequest)
			return
		}
		z.einst.Lock()
		defer z.einst.Unlock()
		z.einst.konfig = *n.Einstellungen
		z.einst.sichern()
		schreibeJSON(w, obj{"telefone": len(z.einst.Telefone)})
	}))
}

func schreibeJSON(w http.ResponseWriter, o obj) {
	w.Header().Set("Content-Type", "application/json; charset=utf-8")
	json.NewEncoder(w).Encode(o)
}
