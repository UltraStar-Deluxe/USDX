package main

import (
	"syscall"
	"unsafe"
)

// Gemeinsame Zeitbasis mit dem Spiel: SDL2 liest unter Linux CLOCK_MONOTONIC_RAW (4).
func jetzt() float64 {
	var ts syscall.Timespec
	syscall.Syscall(syscall.SYS_CLOCK_GETTIME, 4, uintptr(unsafe.Pointer(&ts)), 0)
	return float64(ts.Sec)*1e6 + float64(ts.Nsec)/1e3
}
