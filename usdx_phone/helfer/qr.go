package main

import "errors"

// QR-Code nach ISO/IEC 18004: Byte-Modus, Fehlerkorrektur M, Versionen 1 bis 10 (bis 213 Zeichen).

var qrBloecke = [11][5]int{ // je Version: EC-Codewörter je Block, Blöcke Gruppe 1, Daten, Blöcke Gruppe 2, Daten
	{}, {10, 1, 16, 0, 0}, {16, 1, 28, 0, 0}, {26, 1, 44, 0, 0}, {18, 2, 32, 0, 0}, {24, 2, 43, 0, 0},
	{16, 4, 27, 0, 0}, {18, 4, 31, 0, 0}, {22, 2, 38, 2, 39}, {22, 3, 36, 2, 37}, {26, 4, 43, 1, 44},
}
var qrAusrichtung = [11][]int{{}, {}, {6, 18}, {6, 22}, {6, 26}, {6, 30}, {6, 34}, {6, 22, 38}, {6, 24, 42}, {6, 26, 46}, {6, 28, 50}}

var gfExp, gfLog = func() (e [512]byte, l [256]byte) {
	x := 1
	for i := 0; i < 255; i++ {
		e[i], e[i+255] = byte(x), byte(x)
		l[x] = byte(i)
		if x <<= 1; x > 255 {
			x ^= 0x11d
		}
	}
	return
}()

func gfMal(a, b byte) byte {
	if a == 0 || b == 0 {
		return 0
	}
	return gfExp[int(gfLog[a])+int(gfLog[b])]
}

func rsPruef(daten []byte, n int) []byte {
	gen := []byte{1}
	for i := 0; i < n; i++ {
		neu := make([]byte, len(gen)+1)
		for j, g := range gen {
			neu[j] ^= g
			neu[j+1] ^= gfMal(g, gfExp[i])
		}
		gen = neu
	}
	rest := make([]byte, len(daten)+n)
	copy(rest, daten)
	for i := range daten {
		if f := rest[i]; f != 0 {
			for j, g := range gen {
				rest[i+j] ^= gfMal(g, f)
			}
		}
	}
	return rest[len(daten):]
}

// qrCode liefert die Module zeilenweise; true = dunkel.
func qrCode(text string) ([][]bool, error) {
	ver, kap := 0, 0
	for v := 1; v <= 10; v++ {
		b := qrBloecke[v]
		kap = b[1]*b[2] + b[3]*b[4]
		kopf := 12
		if v >= 10 {
			kopf = 20
		}
		if len(text)*8+kopf <= kap*8 {
			ver = v
			break
		}
	}
	if ver == 0 {
		return nil, errors.New("Text zu lang für den QR-Code")
	}
	// Datenbits
	var bits []bool
	leg := func(w, n int) {
		for i := n - 1; i >= 0; i-- {
			bits = append(bits, w>>i&1 == 1)
		}
	}
	leg(4, 4)
	if ver >= 10 {
		leg(len(text), 16)
	} else {
		leg(len(text), 8)
	}
	for i := 0; i < len(text); i++ {
		leg(int(text[i]), 8)
	}
	for i := 0; i < 4 && len(bits) < kap*8; i++ {
		bits = append(bits, false)
	}
	for len(bits)%8 != 0 {
		bits = append(bits, false)
	}
	daten := make([]byte, 0, kap)
	for i := 0; i < len(bits); i += 8 {
		var b byte
		for j := 0; j < 8; j++ {
			if bits[i+j] {
				b |= 128 >> j
			}
		}
		daten = append(daten, b)
	}
	for f := byte(0xEC); len(daten) < kap; f ^= 0xEC ^ 0x11 {
		daten = append(daten, f)
	}
	// Blöcke verschachteln
	b := qrBloecke[ver]
	var dat, pruef [][]byte
	p := 0
	for g := 0; g < 2; g++ {
		for i := 0; i < b[1+2*g]; i++ {
			d := daten[p : p+b[2+2*g]]
			p += b[2+2*g]
			dat = append(dat, d)
			pruef = append(pruef, rsPruef(d, b[0]))
		}
	}
	var folge []byte
	for i := 0; i < max(b[2], b[4]); i++ {
		for _, d := range dat {
			if i < len(d) {
				folge = append(folge, d[i])
			}
		}
	}
	for i := 0; i < b[0]; i++ {
		for _, d := range pruef {
			folge = append(folge, d[i])
		}
	}
	// Matrix
	n := 17 + 4*ver
	m, fest := matrix(n), matrix(n)
	setz := func(z, s int, w bool) {
		if z >= 0 && s >= 0 && z < n && s < n {
			m[z][s], fest[z][s] = w, true
		}
	}
	for _, e := range [][2]int{{0, 0}, {0, n - 7}, {n - 7, 0}} {
		for z := -1; z <= 7; z++ {
			for s := -1; s <= 7; s++ {
				r := max(abs(z-3), abs(s-3))
				setz(e[0]+z, e[1]+s, r != 2 && r != 4)
			}
		}
	}
	for i := 8; i < n-8; i++ {
		setz(6, i, i%2 == 0)
		setz(i, 6, i%2 == 0)
	}
	for _, z := range qrAusrichtung[ver] {
		for _, s := range qrAusrichtung[ver] {
			if fest[z][s] && (z == 6 && s == 6 || z == 6 && s == n-7 || z == n-7 && s == 6) {
				continue
			}
			for y := -2; y <= 2; y++ {
				for x := -2; x <= 2; x++ {
					setz(z+y, s+x, max(abs(y), abs(x)) != 1)
				}
			}
		}
	}
	format := func(maske int) {
		d := maske // Fehlerkorrektur M = 00
		r := d
		for i := 0; i < 10; i++ {
			r = r<<1 ^ (r>>9)*0x537
		}
		w := (d<<10 | r) ^ 0x5412
		bit := func(i int) bool { return w>>i&1 == 1 }
		for i := 0; i <= 5; i++ {
			setz(i, 8, bit(i))
		}
		setz(7, 8, bit(6))
		setz(8, 8, bit(7))
		setz(8, 7, bit(8))
		for i := 9; i < 15; i++ {
			setz(8, 14-i, bit(i))
		}
		for i := 0; i < 8; i++ {
			setz(8, n-1-i, bit(i))
		}
		for i := 8; i < 15; i++ {
			setz(n-15+i, 8, bit(i))
		}
		setz(n-8, 8, true)
	}
	format(0)
	if ver >= 7 {
		r := ver
		for i := 0; i < 12; i++ {
			r = r<<1 ^ (r>>11)*0x1F25
		}
		w := ver<<12 | r
		for i := 0; i < 18; i++ {
			setz(i/3, n-11+i%3, w>>i&1 == 1)
			setz(n-11+i%3, i/3, w>>i&1 == 1)
		}
	}
	// Daten im Zickzack
	i := 0
	for rechts := n - 1; rechts >= 1; rechts -= 2 {
		if rechts == 6 {
			rechts = 5
		}
		for k := 0; k < n; k++ {
			z := k
			if (rechts+1)&2 == 0 {
				z = n - 1 - k
			}
			for j := 0; j < 2; j++ {
				if s := rechts - j; !fest[z][s] && i < len(folge)*8 {
					m[z][s] = folge[i/8]>>(7-i%8)&1 == 1
					i++
				}
			}
		}
	}
	// beste Maske
	masken := []func(z, s int) bool{
		func(z, s int) bool { return (z+s)%2 == 0 }, func(z, s int) bool { return z%2 == 0 },
		func(z, s int) bool { return s%3 == 0 }, func(z, s int) bool { return (z+s)%3 == 0 },
		func(z, s int) bool { return (z/2+s/3)%2 == 0 }, func(z, s int) bool { return z*s%2+z*s%3 == 0 },
		func(z, s int) bool { return (z*s%2+z*s%3)%2 == 0 }, func(z, s int) bool { return ((z+s)%2+z*s%3)%2 == 0 },
	}
	kippe := func(f func(z, s int) bool) {
		for z := range m {
			for s := range m {
				if !fest[z][s] && f(z, s) {
					m[z][s] = !m[z][s]
				}
			}
		}
	}
	beste, wert := 0, 1<<30
	for k, f := range masken {
		kippe(f)
		format(k)
		if w := qrStrafe(m); w < wert {
			beste, wert = k, w
		}
		kippe(f)
	}
	kippe(masken[beste])
	format(beste)
	return m, nil
}

func qrStrafe(m [][]bool) int {
	n, w, dunkel := len(m), 0, 0
	for a := 0; a < 2; a++ {
		for z := 0; z < n; z++ {
			lauf := 0
			var muster int
			for s := 0; s < n; s++ {
				at := func(k int) bool {
					if a == 0 {
						return m[z][k]
					}
					return m[k][z]
				}
				if s > 0 && at(s) == at(s-1) {
					lauf++
				} else {
					lauf = 1
				}
				if lauf == 5 {
					w += 3
				} else if lauf > 5 {
					w++
				}
				muster = muster << 1 & 0x7FF
				if at(s) {
					muster |= 1
					if a == 0 {
						dunkel++
					}
				}
				if s >= 10 && (muster == 0x5D0 || muster == 0x05D) {
					w += 40
				}
			}
		}
	}
	for z := 1; z < n; z++ {
		for s := 1; s < n; s++ {
			if m[z][s] == m[z-1][s] && m[z][s] == m[z][s-1] && m[z][s] == m[z-1][s-1] {
				w += 3
			}
		}
	}
	return w + abs(dunkel*20-n*n*10)/(n*n)*10
}

func matrix(n int) [][]bool {
	m := make([][]bool, n)
	for i := range m {
		m[i] = make([]bool, n)
	}
	return m
}

func abs(a int) int {
	if a < 0 {
		return -a
	}
	return a
}
