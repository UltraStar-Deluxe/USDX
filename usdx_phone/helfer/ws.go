package main

import (
	"bufio"
	"crypto/sha1"
	"encoding/base64"
	"encoding/binary"
	"errors"
	"io"
	"net"
	"net/http"
	"strings"
	"sync"
	"time"
)

// Kleiner WebSocket-Server nach RFC 6455 – nur was die Telefone brauchen.

const wsMax = 64 << 10 // größte angenommene Nachricht

type wsVerbindung struct {
	c      net.Conn
	r      *bufio.Reader
	schutz sync.Mutex
}

func wsAnnehmen(w http.ResponseWriter, r *http.Request) (*wsVerbindung, error) {
	if !strings.EqualFold(r.Header.Get("Upgrade"), "websocket") || r.Header.Get("Sec-WebSocket-Version") != "13" ||
		r.Header.Get("Sec-WebSocket-Key") == "" {
		http.Error(w, "Hier wird ein WebSocket erwartet.", http.StatusBadRequest)
		return nil, errors.New("kein WebSocket")
	}
	h, ok := w.(http.Hijacker)
	if !ok {
		http.Error(w, "Nicht unterstützt", http.StatusInternalServerError)
		return nil, errors.New("Hijack nicht möglich")
	}
	c, puffer, err := h.Hijack()
	if err != nil {
		return nil, err
	}
	c.SetDeadline(time.Time{})
	sum := sha1.Sum([]byte(r.Header.Get("Sec-WebSocket-Key") + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))
	io.WriteString(c, "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: "+
		base64.StdEncoding.EncodeToString(sum[:])+"\r\n\r\n")
	return &wsVerbindung{c: c, r: puffer.Reader}, nil
}

// lesen liefert die nächste vollständige Nachricht. Kontrollrahmen beantwortet es selbst.
func (v *wsVerbindung) lesen() (binaer bool, daten []byte, err error) {
	var art byte
	for {
		v.c.SetReadDeadline(time.Now().Add(15 * time.Second))
		var k [2]byte
		if _, err = io.ReadFull(v.r, k[:]); err != nil {
			return
		}
		ende, op, n := k[0]&0x80 != 0, k[0]&15, uint64(k[1]&0x7F)
		if k[1]&0x80 == 0 || k[0]&0x70 != 0 {
			return false, nil, errors.New("ungültiger Rahmen")
		}
		if n == 126 {
			var b [2]byte
			_, err = io.ReadFull(v.r, b[:])
			n = uint64(binary.BigEndian.Uint16(b[:]))
		} else if n == 127 {
			var b [8]byte
			_, err = io.ReadFull(v.r, b[:])
			n = binary.BigEndian.Uint64(b[:])
		}
		if err != nil {
			return
		}
		if n > wsMax || uint64(len(daten))+n > wsMax || (op >= 8 && (n > 125 || !ende)) {
			return false, nil, errors.New("Nachricht zu groß")
		}
		var m [4]byte
		if _, err = io.ReadFull(v.r, m[:]); err != nil {
			return
		}
		teil := make([]byte, n)
		if _, err = io.ReadFull(v.r, teil); err != nil {
			return
		}
		for i := range teil {
			teil[i] ^= m[i&3]
		}
		switch op {
		case 8:
			v.senden(8, nil)
			return false, nil, io.EOF
		case 9:
			v.senden(10, teil)
			continue
		case 10:
			continue
		case 1, 2:
			if art != 0 {
				return false, nil, errors.New("unerwarteter Rahmen")
			}
			art = op
		case 0:
			if art == 0 {
				return false, nil, errors.New("unerwartete Fortsetzung")
			}
		default:
			return false, nil, errors.New("unbekannter Rahmen")
		}
		daten = append(daten, teil...)
		if ende {
			return art == 2, daten, nil
		}
	}
}

func (v *wsVerbindung) senden(op byte, d []byte) error {
	v.schutz.Lock()
	defer v.schutz.Unlock()
	k := []byte{0x80 | op}
	switch {
	case len(d) < 126:
		k = append(k, byte(len(d)))
	case len(d) < 65536:
		k = binary.BigEndian.AppendUint16(append(k, 126), uint16(len(d)))
	default:
		k = binary.BigEndian.AppendUint64(append(k, 127), uint64(len(d)))
	}
	v.c.SetWriteDeadline(time.Now().Add(5 * time.Second))
	_, err := v.c.Write(append(k, d...))
	return err
}

func (v *wsVerbindung) schliessen() { v.c.Close() }
