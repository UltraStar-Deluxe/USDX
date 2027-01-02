#!/usr/bin/env python3
"""Trägt android:foregroundServiceType in das übersetzte Manifest ein.

aapt kennt mit den Schnittstellen von Android 6 das Attribut nicht (es kam mit Android 10). Im Manifest steht es
deshalb unter dem sonst unbenutzten Namen android:priority. Android erkennt Attribute an ihrer Nummer, hier wird
nur diese Nummer ausgetauscht. Aufruf: manifest.py AndroidManifest.xml (binär)
"""
import struct, sys
ALT, NEU = 0x0101001C, 0x01010599
b = bytearray(open(sys.argv[1], "rb").read())
p, nummern = 8, None
while p < len(b):
    art, kopf, lang = struct.unpack_from("<HHI", b, p)
    if art == 0x0180:                                # Zuordnung Name -> Nummer
        nummern = [struct.unpack_from("<I", b, q)[0] for q in range(p + kopf, p + lang, 4)]
        if nummern.count(ALT) != 1:
            sys.exit("manifest.py: android:priority nicht genau einmal gefunden")
        stelle = nummern.index(ALT)
        struct.pack_into("<I", b, p + kopf + 4 * stelle, NEU)
        nummern[stelle] = NEU
    elif art == 0x0102:                              # Elementbeginn: Attribute müssen nach Nummer sortiert bleiben
        ab, groesse, zahl = struct.unpack_from("<HHH", b, p + kopf + 8)
        namen = [struct.unpack_from("<I", b, p + kopf + ab + i * groesse + 4)[0] for i in range(zahl)]
        n = [nummern[k] for k in namen if k < len(nummern)]
        if n != sorted(n):
            sys.exit("manifest.py: Attribute nicht mehr sortiert, foregroundServiceType muss die höchste Nummer haben")
    p += lang
open(sys.argv[1], "wb").write(b)
