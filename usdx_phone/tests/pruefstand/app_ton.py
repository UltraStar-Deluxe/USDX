"""Prüft Aufnahme, Uhrabgleich und Suche der Android-App: Die echten Klassen Mikrofon und Netz laufen auf dem PC mit
nachgestelltem Mikrofon gegen das echte Hilfsprogramm. Gemessen wird, wo die Zeitmarken im Spiel ankommen."""
import asyncio, json, struct, subprocess, tempfile, threading, time, sys
from pathlib import Path
import websockets
W = Path(__file__).resolve().parents[2]; tmp = Path(tempfile.mkdtemp()); P = W / 'tests/pruefstand/android'
subprocess.run(['go', 'build', '-o', tmp / 'hm', '.'], cwd=W / 'helfer', check=True)
CP = '/usr/share/java/json-android.jar'  # Paket libandroid-json-org-java
subprocess.run(['javac', '-nowarn', '-cp', CP, '-d', tmp / 'k', *map(str, P.rglob('*.java')), *[str(W / f'android/java/de/vodel/handymikro/{n}.java') for n in ('Mikrofon', 'Netz')]], check=True, stderr=subprocess.DEVNULL)
hm = subprocess.Popen([tmp / 'hm', '--spiel'], stdin=subprocess.PIPE, stdout=subprocess.PIPE); ton, zeilen = [], []
def lesen():
    while (k := hm.stdout.read(8)):
        n = struct.unpack('<I', k[4:])[0]; b = hm.stdout.read(n)
        if k[2] == 1: ton.append((time.monotonic(), struct.unpack('<q', b[:8])[0], struct.unpack(f'<{(n-8)//2}h', b[8:])))
        else: zeilen.append(b.decode().split('\t'))
threading.Thread(target=lesen, daemon=True).start()
hm.stdin.write(b'hallo\t1.0\t1\t0.1\nlisten\nlistenende\nanzahl\t6\n'); hm.stdin.flush(); time.sleep(.5); port = int(zeilen[0][3])
async def lauf(schalter):
    ton.clear()
    async with websockets.connect(f'ws://127.0.0.1:{port}/ws', user_agent_header='Test HandyMikroApp/1.0.0') as ws:
        await ws.send(json.dumps(dict(a='hallo', id='pruefstand-java-app', art='app'))); w = json.loads(await ws.recv())
        for o in (dict(a='platz', platz=2), dict(a='spieler', name='App', gesicht=''), dict(a='mikro', an=True)): await ws.send(json.dumps(o))
        p = await asyncio.create_subprocess_exec('java', *schalter, '-cp', f'{tmp}/k:{CP}', 'de.vodel.handymikro.Pruefung', str(port), w['token'], '14', stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
        async def leer():
            async for _ in ws: pass
        l = asyncio.ensure_future(leer()); aus = (await p.communicate())[0].decode(); l.cancel()
    return aus
schlecht = []
def pruefe(n, ok, z=''): print('ok  ' if ok else 'FEHL', n, z); schlecht.extend([] if ok else [n])
for name, sch in (('mit Gerätezeitstempel', []), ('ohne Gerätezeitstempel', ['-DohneStempel=true'])):
    aus = asyncio.run(lauf(sch)); z = aus.split(); beginn = int(z[z.index('BEGINN') + 1])
    pruefe('PC im Netz gefunden', str(port) in aus.split('\n')[0], aus.split('\n')[0][:120]); pruefe('Adresse außerhalb des Heimnetzes abgelehnt', 'FREMD abgelehnt' in aus)
    marken, alt = [], -1e9; spaet = ton[len(ton) // 2:]
    for _, a, v in spaet:
        for i, x in enumerate(v):
            if abs(x) > 14000 and a + i - alt > 12000: marken.append(a + i)
            if abs(x) > 14000: alt = a + i
    marken = marken[1:]
    print('    Uhrzeile', [x for x in zeilen if x[0] == 'uhr'][-1:] , 'Marken', len(marken))
    # Abtastnummer n steht für n/48000 s der PC-Uhr. Java misst mit MONOTONIC, das Hilfsprogramm mit MONOTONIC_RAW.
    uhr = min((time.clock_gettime(time.CLOCK_MONOTONIC_RAW) - time.clock_gettime(time.CLOCK_MONOTONIC) for _ in range(9)), key=abs) * 1e6
    ab = [((m / 48000 * 1e6 - uhr - beginn) / 1000 + 250) % 500 - 250 for m in marken]
    netto = [(t * 48000 - a - len(v)) / 48 for t, a, v in spaet]
    print('    Abstand der Marken ms', [round((b - a) / 48, 2) for a, b in zip(marken, marken[1:])][:6], 'Lage', [round(x, 2) for x in ab][:4], 'Ankunft nach Aufnahme ms (Median, roh)', round(sorted(netto)[len(netto) // 2], 1))
    lage = sorted(ab)[len(ab) // 2]; grenze = 3 if not sch else 25  # ohne Gerätestempel bleibt die Pufferzeit des Mikrofons (hier 20 ms), die der Abgleich im Spiel misst
    pruefe(f'Aufnahmezeit getroffen {name}', -1 < lage < grenze, f'{lage:.2f} ms daneben')
    pruefe(f'Zeitmarken gleichmäßig {name}', all(abs((b - a) / 48 - 500) < 1 for a, b in zip(marken, marken[1:])) and len(marken) > 5)
    s = [x for _, _, v in spaet for x in v]; f = sum(1 for i in range(1, len(s)) if s[i-1] < 0 <= s[i]) / len(s) * 48000
    pruefe('Tonhöhe', abs(f - 440) < 2, f'{f:.1f} Hz')
hm.stdin.close(); sys.exit(bool(schlecht))
