package main

import (
	"syscall"
	"unsafe"
)

// Gemeinsame Zeitbasis mit dem Spiel: Beide lesen den QueryPerformanceCounter.
// Er läuft in allen Prozessen desselben PCs gleich, das Spiel nutzt ihn über SDL.
var (
	kernel32 = syscall.NewLazyDLL("kernel32.dll")
	qpc      = kernel32.NewProc("QueryPerformanceCounter")
	qpf      = kernel32.NewProc("QueryPerformanceFrequency")
	qpFreq   = func() float64 {
		var f int64
		qpf.Call(uintptr(unsafe.Pointer(&f)))
		if f <= 0 {
			f = 10_000_000
		}
		return float64(f)
	}()
)

// jetzt liefert die aktuelle Zeit in Mikrosekunden.
func jetzt() float64 {
	var c int64
	qpc.Call(uintptr(unsafe.Pointer(&c)))
	return float64(c) * 1e6 / qpFreq
}
