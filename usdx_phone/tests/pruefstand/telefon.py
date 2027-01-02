"""Simuliertes Telefon: nimmt vom Pulse-Monitor auf und schickt den Ton mit einstellbarer
Verzögerung, Schwankung und Verlust. Die Telefonuhr geht falsch und läuft zu schnell."""
import argparse, asyncio, json, random, socket, ssl, struct, subprocess, sys, threading, time
import websockets
a = argparse.ArgumentParser()
a.add_argument('--platz', type=int, default=3); a.add_argument('--name', default='Test'); a.add_argument('--art', default='app')
a.add_argument('--ms', type=float, default=40); a.add_argument('--schwankung', type=float, default=15); a.add_argument('--verlust', type=float, default=0)
a.add_argument('--fehlzeit', type=float, default=0, help='ms, um die der Zeitstempel zu spät liegt (Browser)')
a.add_argument('--gesicht', default=''); a.add_argument('--port', type=int, default=8050); a.add_argument('--quelle', default='laut.monitor')
a.add_argument('--laut', type=float, default=1, help='Faktor auf die Aufnahme, leises Mikrofon = 0.1'); a.add_argument('--messen', type=float, default=0, help='nach so vielen Sekunden Laufzeit messen lassen')
a = a.parse_args()
# Startwert und Drift der Telefonuhr
VERSATZ, GANG = 7.7e9, 1.00006
uhr = lambda: time.clock_gettime(time.CLOCK_MONOTONIC_RAW) * 1e6 * GANG + VERSATZ
RATE = 24000; N = RATE // 100

async def main():
    app = a.art == 'app'
    if app: url, kw = f'ws://127.0.0.1:{a.port}/ws', dict(user_agent_header='Test HandyMikroApp/1.0.0')
    else:
        ctx = ssl.create_default_context(); ctx.check_hostname = False; ctx.verify_mode = ssl.CERT_NONE
        url, kw = f'wss://127.0.0.1:{a.port+1}/ws', dict(ssl=ctx, origin=f'https://127.0.0.1:{a.port+1}')
    async with websockets.connect(url, **kw) as ws:
        await ws.send(json.dumps(dict(a='hallo', id=f'pruefstand-{a.name}-{a.art}', art=a.art)))
        loop = asyncio.get_running_loop()
        udp = socket.socket(socket.AF_INET, socket.SOCK_DGRAM); udp.connect(('127.0.0.1', a.port)); udp.setblocking(False)
        w = json.loads(await ws.recv()); assert w['a'] == 'willkommen', w
        tok = bytes.fromhex(w['token'])
        netz = lambda: (a.ms + random.expovariate(1 / max(a.schwankung, .01))) / 1000
        await ws.send(json.dumps(dict(a='platz', platz=a.platz)))
        await ws.send(json.dumps(dict(a='spieler', name=a.name, gesicht=a.gesicht)))
        await ws.send(json.dumps(dict(a='mikro', an=True)))
        def ab(b): udp.send(b)
        def pong(h0):
            p1 = uhr()
            def antwort():
                p2 = uhr()
                if app: loop.call_later(netz(), ab, b'U' + tok + b'H\x03' + struct.pack('<ddd', h0, p1, p2))
                else: loop.call_later(netz(), lambda: asyncio.ensure_future(ws.send(json.dumps(dict(a='pong', h0=h0, p1=p1, p2=p2)))))
            antwort()
        if app:
            ab(b'U' + tok + b'H\x04')
            def lesen():
                b = udp.recv(200)
                if b[1] == 2: loop.call_later(netz(), pong, struct.unpack('<d', b[10:18])[0])
            loop.add_reader(udp, lesen)
        p = await asyncio.create_subprocess_exec('parec', f'--device={a.quelle}', '--latency-msec=10', f'--rate={RATE}', '--channels=1', '--format=s16le', stdout=subprocess.PIPE)
        async def senden():
            lfd, basis, alte = 0, [], []
            while True:
                b = await p.stdout.readexactly(2 * N)
                if a.laut != 1: b = struct.pack(f'<{N}h', *(int(v * a.laut) for v in struct.unpack(f'<{N}h', b)))
                t = uhr(); basis.append(t - (lfd + 1) * N / RATE * 1e6 * GANG); basis = basis[-1000:]
                beginn = min(basis) + lfd * N / RATE * 1e6 * GANG + a.fehlzeit * 1000
                pk = b'H\x01' + struct.pack('<IdIH', lfd, beginn, RATE, N) + b
                if app:
                    alte.append(b)
                    if len(alte) > 3: pk += struct.pack('<IH', lfd - 3, N) + alte[-4]; alte = alte[-4:]
                    if random.random() >= a.verlust: loop.call_later(netz(), ab, b'U' + tok + pk)
                else: schlange.put_nowait((loop.time() + netz(), pk))
                lfd += 1
        schlange = asyncio.Queue()
        async def tcp():   # TCP hält die Reihenfolge ein
            while True:
                wann, pk = await schlange.get()
                await asyncio.sleep(max(0, wann - loop.time())); await ws.send(pk)
        for f in (senden(), tcp()): asyncio.ensure_future(f)
        if a.messen: loop.call_later(a.messen, lambda: asyncio.ensure_future(ws.send(json.dumps(dict(a='messen')))))
        async for m in ws:
            o = json.loads(m)
            if o['a'] == 'noten': print('noten', len(o['noten']), o['noten'][:3], 'toleranz', o.get('toleranz'), 'Text', len(o.get('texte', [])), 'Zeilen', sum(map(len, o.get('texte', []))), 'Silben', o.get('texte', [])[:2], flush=True)
            if o['a'] == 'ping': loop.call_later(netz(), pong, o['h0'])
            elif o['a'] in ('punkte', 'netz', 'abgleich', 'hinweis', 'lage', 'fehler', 'ton', 'messung', 'platz', 'zeit', 'abgeloest'): print(json.dumps(o), flush=True)
asyncio.run(main())
