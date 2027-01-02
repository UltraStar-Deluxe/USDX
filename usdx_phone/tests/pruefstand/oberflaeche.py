"""Prüft die Telefonoberfläche in Chromium gegen das echte Hilfsprogramm mit einem nachgestellten Spiel.
Browserweg (WebSocket), Ersatzweg (Anfragen) und Android-Oberfläche mit nachgestellter Brücke. Aufruf: oberflaeche.py <Bilderordner>"""
import json, math, os, shutil, struct, subprocess, sys, tempfile, threading, time, wave
from pathlib import Path
from playwright.sync_api import sync_playwright
WURZEL = Path(__file__).resolve().parents[2]; BILDER = Path(sys.argv[1]); BILDER.mkdir(exist_ok=True, parents=True)
AVATARE = Path(os.environ.get('AVATARE', WURZEL.parent / 'game/avatars'))
tmp = Path(tempfile.mkdtemp()); HZ = 440
subprocess.run(['go', 'build', '-o', tmp / 'hm', '.'], cwd=WURZEL / 'helfer', check=True)
w = wave.open(str(tmp / 'ton.wav'), 'wb'); w.setnchannels(1); w.setsampwidth(2); w.setframerate(48000)
w.writeframes(b''.join(struct.pack('<h', int(12000 * math.sin(2 * math.pi * HZ * i / 48000))) for i in range(48000 * 5))); w.close()
(tmp / 'usdx_phone.apk').write_bytes(b'PK'); hm = subprocess.Popen([tmp / 'hm', '--spiel'], stdin=subprocess.PIPE, stdout=subprocess.PIPE)
ton, zeilen = {}, []
def lesen():
    while (k := hm.stdout.read(8)):
        n = struct.unpack('<I', k[4:])[0]; b = hm.stdout.read(n)
        if k[2] == 1: ton.setdefault(k[3], []).append((struct.unpack('<q', b[:8])[0], struct.unpack(f'<{(n-8)//2}h', b[8:])))
        else: zeilen.append(b.decode().split('\t'))
threading.Thread(target=lesen, daemon=True).start()
def spiel(*f): hm.stdin.write(('\t'.join(map(str, f)) + '\n').encode()); hm.stdin.flush()
def warte(was, s=8):
    e = time.time() + s
    while time.time() < e:
        if (r := was()): return r
        time.sleep(.05)
    raise AssertionError('Zeit abgelaufen')
warte(lambda: zeilen); port = int(zeilen[0][3]); print('Hilfsprogramm', zeilen[0])
import hashlib
bilder = [p for p in sorted(AVATARE.iterdir()) if p.suffix in ('.jpg', '.png')][:14]
md5 = [hashlib.md5(p.read_bytes()).hexdigest().upper() for p in bilder]
spiel('hallo', '1.0', 1, 0.1); spiel('listen')
for i, n in enumerate(['Matthias', 'Anna', 'Ben', 'Clara']): spiel('vorlage', n, md5[8 + i] if i else '')
for m, p in zip(md5, bilder): spiel('gesicht', m, p)
spiel('listenende')
for i, f in enumerate(['1684FF', 'FF2546', '0DDC7C', 'FFD21F', 'FF8A1F', 'FF5FB0']): spiel('spieler', i + 1, '', '', '#' + f)
spiel('anzahl', 4)
def frequenz(p):
    """Tonhöhe aus dem fortlaufenden Strom des Platzes (Nulldurchgänge der letzten Sekunde)"""
    s = []; naechste = None; luecken = 0
    for a, v in ton[p][-60:]:
        if naechste is not None and a != naechste: luecken += 1
        naechste = a + len(v); s += v
    d = sum(1 for i in range(1, len(s)) if s[i - 1] < 0 <= s[i])
    return d / len(s) * 48000, luecken
fehler = []
def pruefe(was, ok, zusatz=''):
    print(('ok   ' if ok else 'FEHL ') + was, zusatz); fehler.extend([] if ok else [was])
def ueberlauf(s): return s.evaluate("document.documentElement.scrollWidth>innerWidth||document.documentElement.scrollHeight>innerHeight")
NOTEN = [(k * 90, (7 if i % 3 else 11) * 90, [0, 4, 7, 5, 2][i % 5], 2 if i % 4 == 2 else 0 if i == 9 else 1) for i, k in enumerate(range(0, 2000, 13))]
SILBEN = ['Wir ', 'tan', 'zen ', 'durch ', 'die ', 'Nacht, ', 'bis ', 'der ', 'Mor', 'gen ', 'lacht']
TEXT = '\x1e'.join(''.join(SILBEN[(z * 5 + i) % 11] + '\x1f' for i in range(7 if z % 3 else 12)) for z in range(0, 20))
start = [0]
def lied(): start[0] = time.time(); spiel('toleranz', 1, 1, 1, 1, 1, 1); spiel('texte', TEXT); spiel('noten', ';'.join(','.join(map(str, n)) for n in NOTEN))
def melodie(p, ende):
    """singt den Takt von vor 180 ms, jede sechste Note daneben, wie es das Spiel meldet"""
    k = int((time.time() - start[0]) * 1000 / 90) - 2
    while time.time() < ende:
        ms = int((time.time() - start[0]) * 1000); spiel('zeit', ms, 140)
        while k * 90 < ms - 180:
            n = next((n for n in NOTEN if n[0] <= k * 90 < n[0] + n[1]), None)
            if n: f = (n[0] // 90) % 6 == 1; spiel('ton', p, n[2], n[2] + (3 if f else 0), int(not f), k * 90, 90)
            k += 1
        time.sleep(.08)
NATIV = """window.HandyMikroNativ={rufe:[],erlaubt:false,suchen(){this.rufe.push('suchen');setTimeout(()=>nativGefunden([{name:'WOHNZIMMER-PC',ip:'127.0.0.1',port:%d}]),900)},
 mikroErlaubt(){return this.erlaubt},mikroFragen(){this.erlaubt=true;setTimeout(()=>nativMikro(true),50)},start(i,p,t){this.rufe.push(['start',i,p,t]);return ''},halten(v){this.rufe.push(['halten',v])},stopp(){this.rufe.push('stopp')},stumm(s){this.rufe.push(['stumm',s])},pegel(){return .5}};""" % port
with sync_playwright() as pw:
    br = pw.chromium.launch(args=['--use-fake-device-for-media-stream', '--use-fake-ui-for-media-stream', f'--use-file-for-fake-audio-capture={tmp}/ton.wav', '--no-proxy-server', '--allow-file-access-from-files'])
    def seite(b=390, h=844, **k):
        c = br.new_context(viewport=dict(width=b, height=h), device_scale_factor=2, ignore_https_errors=True, permissions=['microphone'], color_scheme=k.pop('schema', 'dark'), has_touch=True, **k)
        s = c.new_page(); s.set_default_timeout(8000)
        s.on('pageerror', lambda e: fehler.append(f'JS {e}')); s.on('console', lambda m: m.type == 'error' and fehler.append(f'Konsole {m.text}'))
        return s
    # ---- Browserweg
    s = seite(); s.goto(f'http://127.0.0.1:{port}/'); pruefe('Umleitung auf die gesicherte Seite', s.url.startswith('https://'), s.url)
    s.wait_for_selector('#plaetze button'); s.screenshot(path=BILDER / '1-wahl-leer.png')
    s.click('#plaetze button:nth-child(3)'); s.click('.kopfwahl:nth-child(2)'); s.wait_for_selector('#los:not([disabled])'); s.wait_for_timeout(400)
    s.screenshot(path=BILDER / '2-wahl.png'); pruefe('Auswahl ohne Rollen', not ueberlauf(s))
    s.click('#gesicht'); s.wait_for_timeout(300); s.screenshot(path=BILDER / '3-gesichter.png'); s.click('#gesicht')
    s.click('#los'); s.wait_for_selector('#seite-singen:not([hidden])'); warte(lambda: len(ton.get(3, [])) > 100)
    s.screenshot(path=BILDER / '4-bereit.png')
    f, l = frequenz(3); pruefe('Ton über WebSocket', abs(f - HZ) < 3 and l == 0, f'{f:.1f} Hz, {l} Lücken')
    pruefe('Spieler ans Spiel gemeldet', any('Anna' in z for z in zeilen), [z for z in zeilen if 'Anna' in z][-1:])
    spiel('lage', 'singen', 'Prüfstand', 'Lichter der Stadt'); lied(); melodie(3, time.time() + 5.2); spiel('punkte', 3, 4870, 8); s.wait_for_timeout(120)
    s.screenshot(path=BILDER / '5-singen.png'); a, z, tn, lv = s.evaluate('[liedZeit(), liedUhr.zurueck, tonJetzt(), live.slice(-8)]'); a -= (time.time() - start[0]) * 1000 - z; pruefe('Notenband läuft mit dem Lied', abs(a) < 60, f'{a:.0f} ms')
    pl = [q for q in zeilen if q[0] == 'platz' and q[1] == '3' and q[2] == '1'][-1]; pruefe('Strich rechnet die Latenz dieses Handys ein', abs(z - (140 + int(pl[6]) - int(pl[5]))) <= 1, z)
    pruefe('Ton im Browser erkannt (A)', tn == 9, tn); pruefe('Sofortanzeige folgt dem Strich', len(lv) == 8 and all((q['ist'] - 9) % 12 in (0, 10, 2) or q['ist'] == -99 for q in lv) and lv[-1]['t'] - lv[0]['t'] < 900, lv[-2:]); pruefe('Punkte angezeigt', s.inner_text('#punkte') == '4.870'); pruefe('Singen ohne Rollen', not ueberlauf(s))
    tx = s.evaluate('zustand.texte.map(z=>[z.silben.length,z.von,z.bis])'); pruefe('Liedtext gehört zu den Noten', len(tx) == 20 and tx[0] == [12, NOTEN[0][0], NOTEN[11][0] + NOTEN[11][1]] and tx[1][1] == NOTEN[12][0] and s.is_visible('#text'), tx[:2])
    n = len(ton[3]); s.click('#stumm'); time.sleep(.6); n = len(ton[3]); time.sleep(.6); pruefe('Stumm hält den Ton an', len(ton[3]) - n < 3, len(ton[3]) - n); s.click('#stumm')
    # ---- Während des Lieds ist alles gesperrt
    vorher = len(zeilen); s.click('#ich-platz'); pruefe('Im Lied: Auswahl bleibt zu', s.is_visible('#seite-singen') and 'nicht ändern' in s.inner_text('#meldung'))
    s.evaluate("senden({a:'platz',platz:5});senden({a:'spieler',name:'Falsch',gesicht:''})"); s.wait_for_timeout(300)
    pruefe('Im Lied: Hilfsprogramm lehnt ab', not any(z[0] == 'spieler' and z[2] != 'Anna' or z[0] == 'platz' and z[1] == '5' for z in zeilen[vorher:]) and s.inner_text('#ich-name') == 'Anna', zeilen[vorher:][-3:])
    x = seite(); x.goto(f'https://127.0.0.1:{port+1}/'); x.wait_for_selector('#plaetze button'); pruefe('Im Lied: neues Handy muss warten', x.locator('#plaetze button:disabled').count() == 4 and 'Danach' in x.inner_text('#platzhinweis') and x.is_disabled('#los'))
    x.screenshot(path=BILDER / '5-gesperrt.png'); x.context.close()
    s.reload(); s.wait_for_selector('#los:not([disabled])'); pruefe('Im Lied: nach Abbruch zurück auf P3', s.evaluate('zustand.platz') == 3 and s.is_disabled('#name')); s.click('#los'); s.wait_for_selector('#seite-singen:not([hidden])')
    spiel('lage', 'menue', '', ''); s.wait_for_timeout(200)
    # ---- Zurück im Browser
    s.click('#ich-platz'); pruefe('Platz antippen öffnet die Auswahl', s.is_visible('#seite-wahl')); s.evaluate('history.back()'); s.wait_for_timeout(300); pruefe('Browser: Zurück führt zum Singen', s.is_visible('#seite-singen'))
    # ---- Latenz je Handy
    platz = lambda p: [z for z in zeilen if z[0] == 'platz' and z[1] == str(p) and z[2] == '1'][-1]
    wert = lambda p: (lambda v: ('+' if v > 0 else '−' if v < 0 else '') + f'{abs(v)} ms')(int(platz(p)[6]) - int(platz(p)[5]))  # eingestellte Latenz wie in der Anzeige
    s.wait_for_timeout(1100); vor = platz(3); pruefe('Empfangsbalken an', s.get_attribute('#status', 'data-balken') in '1234', s.get_attribute('#status', 'data-balken'))
    s.click('#zahnrad'); s.wait_for_timeout(200); s.screenshot(path=BILDER / '5-latenz.png')
    for _ in range(3): s.click('#spaeter')
    s.wait_for_timeout(300); nach = platz(3); pruefe('Justage kommt im Spiel an', int(nach[9]) == 15 and int(nach[6]) - int(nach[5]) == int(vor[6]) - int(vor[5]) + 15, (vor[5:], nach[5:]))
    spiel('justage', 3, -20); s.wait_for_timeout(300); pruefe('Justage aus dem Spiel erscheint am Handy', s.inner_text('#lz-wert') == wert(3) and int(platz(3)[9]) == -20 and '−20 ms von Hand' in s.inner_text('#lz-herkunft'), s.inner_text('#lz-wert'))
    s.click('#messen'); warte(lambda: any(z[0] == 'messen' and z[1] == '3' for z in zeilen)); spiel('messung', 3, 'laeuft'); s.wait_for_timeout(200); pruefe('Messung läuft', 'leise' in s.inner_text('#messtext') and s.is_disabled('#messen'))
    spiel('abgleich', 3, 7, 'funk'); spiel('messung', 3, 'fertig'); s.wait_for_timeout(300)
    pruefe('Messung vom Handy aus', s.inner_text('#lz-wert') == '+7 ms' and s.inner_text('#lz-herkunft') == 'Gemessen' and platz(3)[7] == '1' and platz(3)[9] == '0' and 'gespeichert' in s.inner_text('#messtext'), platz(3)[5:])
    s.click('[data-teil=wlan]'); s.wait_for_timeout(200); s.screenshot(path=BILDER / '5-verbindung.png'); s.click('[data-teil=latenz]')
    s.click('#spaeter'); s.click('#opt-zu'); s.reload(); s.wait_for_selector('#los:not([disabled])'); s.click('#los'); s.wait_for_timeout(1500)
    pruefe('Justage bleibt nach neuem Verbinden', platz(3)[9] == '5', platz(3)[5:])
    # ---- Pegel: leiser stellen, dann gleicht die Automatik an (Prüfton 12000 = 0,37; gleichmäßig lauter Gesang kommt nahe an die Aussteuerung, damit 12 dB leisere Stellen noch zählen)
    laut = lambda: max(max(v) for _, v in ton[3][-20:]) / 32768
    for _ in range(4): s.click('#leiser')
    s.wait_for_timeout(600); leise = laut(); pruefe('Von Hand leiser, Auto aus', leise < .2 and s.get_attribute('#auto', 'aria-pressed') == 'false', f'{leise:.2f}')
    spiel('lage', 'menue', '', ''); s.wait_for_timeout(200); s.click('#auto'); s.wait_for_timeout(1200); s.screenshot(path=BILDER / '5-einpegeln.png'); s.wait_for_timeout(6000)
    pruefe('Auto gleicht an', .75 < laut() <= 1 and s.get_attribute('#auto', 'aria-pressed') == 'true', f'{laut():.2f}'); s.wait_for_timeout(1500); s.screenshot(path=BILDER / '5-auto.png')
    # ---- weitere Größen
    # Auch bei hell eingestelltem System nur das dunkle Design
    for name, b, h, schema in [('quer', 844, 390, 'dark'), ('klein', 360, 594, 'dark'), ('tablet', 820, 1180, 'dark'), ('hell', 390, 844, 'light')]:
        x = seite(b, h, schema=schema, **(dict(user_agent='Mozilla/5.0 (Linux; Android 15) Chrome/140 Mobile') if name in ('klein', 'quer', 'hell') else {})); spiel('lage', 'menue', '', ''); x.goto(f'https://127.0.0.1:{port+1}/'); x.wait_for_selector('#plaetze button'); x.click('#plaetze button:nth-child(4)'); x.click('.kopfwahl:nth-child(4)'); x.wait_for_timeout(300)
        x.screenshot(path=BILDER / f'6-{name}-wahl.png'); pruefe(f'{name}: Auswahl ohne Seitenrollen', not ueberlauf(x))
        pruefe(f'{name}: nichts überlappt', x.evaluate('''(()=>{const r=e=>e.getBoundingClientRect(),los=r(document.getElementById('los'));
          for(const id of ['name','gesicht','vorlagen','plaetze','platzhinweis']){const a=r(document.getElementById(id));if(a.bottom>los.top+.5&&a.top<los.bottom&&a.right>los.left&&a.left<los.right)return id}
          const k=[...document.querySelectorAll('header > *')].filter(e=>!e.hidden&&r(e).width).map(r);for(let i=1;i<k.length;i++)if(k[i].left<k[i-1].right-.5)return 'Kopfzeile '+i;return k.at(-1).right>innerWidth?'Kopfzeile rechts':''})()''') == '')
        x.click('#los'); x.wait_for_selector('#seite-singen:not([hidden])'); spiel('lage', 'singen', 'Prüfstand', 'Lichter der Stadt'); lied(); melodie(4, time.time() + 2.8); spiel('punkte', 4, 2310, 6); x.wait_for_timeout(100)
        x.screenshot(path=BILDER / f'6-{name}-singen.png'); pruefe(f'{name}: Singen ohne Seitenrollen', not ueberlauf(x))
        x.wait_for_timeout(900); x.click('#zahnrad'); x.wait_for_timeout(150); x.screenshot(path=BILDER / f'6-{name}-latenz.png')
        passt = "(()=>{const d=document.getElementById('optionen');return d.scrollHeight<=d.clientHeight+1&&d.scrollWidth<=d.clientWidth+1})()"
        pruefe(f'{name}: Optionen ohne Rollen', x.evaluate(passt)); pruefe(f'{name}: eigener Wert je Handy', x.inner_text('#lz-wert') == wert(4), x.inner_text('#lz-wert')); x.click('[data-teil=wlan]'); pruefe(f'{name}: Verbindung ohne Rollen', x.evaluate(passt)); x.click('#opt-zu')
        if name == 'hell': pruefe('Immer dunkles Design, kein Umschalter', x.locator('#hell').count() == 0 and x.evaluate("getComputedStyle(document.documentElement).colorScheme") == 'dark')
        if name == 'quer': x.click('#version'); x.wait_for_timeout(200); x.screenshot(path=BILDER / '7-versionen.png')
        x.context.close(); time.sleep(.3)
    # ---- Spielerzahl bestimmt der PC
    spiel('lage', 'menue', '', '')
    x = seite(); spiel('anzahl', 2); x.goto(f'https://127.0.0.1:{port+1}/'); x.wait_for_selector('#plaetze button'); pruefe('Nur zwei Plätze bei zwei Spielern', x.locator('#plaetze button').count() == 2)
    x.screenshot(path=BILDER / '6-zwei-wahl.png'); n = len(zeilen); x.evaluate("senden({a:'platz',platz:5})"); x.wait_for_timeout(300); pruefe('Platz 5 abgelehnt', not any(z[1] == '5' for z in zeilen[n:] if z[0] in ('platz', 'spieler')))
    s.wait_for_timeout(200); pruefe('P3 verliert den Platz', s.is_visible('#seite-wahl')); spiel('anzahl', 6); s.wait_for_timeout(400); pruefe('P3 bekommt ihn zurück', s.is_visible('#seite-singen') and s.inner_text('#ich-platz') == 'P3'); x.context.close()
    for n in ('Anna', 'Ben'): spiel('spieler', 3, n, '', '#0DDC7C'); spiel('anzahl', 6); s.wait_for_timeout(300)
    pruefe('Spielerwechsel am PC: zurück in die Auswahl, Platz frei', s.is_visible('#seite-wahl') and 'P3 singt jetzt Ben' in s.inner_text('#meldung') and s.is_disabled('#los') and ['platz', '3', '0'] in [z[:3] for z in zeilen[-8:]], zeilen[-3:]); s.screenshot(path=BILDER / '7-wechsel.png')
    s.click('#plaetze button:nth-child(3)'); s.wait_for_selector('#los:not([disabled])'); s.click('#los'); s.wait_for_timeout(1500); pruefe('Danach neu beitreten', s.is_visible('#seite-singen') and platz(3)[3] == 'Anna')
    # ---- Ersatzweg ohne WebSocket (iPhone)
    ton.pop(5, 0); x = seite(); x.add_init_script("window.WebSocket=class{constructor(){setTimeout(()=>this.onclose&&this.onclose(),50)}close(){}send(){}}")
    x.goto(f'https://127.0.0.1:{port+1}/'); x.wait_for_selector('#plaetze button'); x.click('#plaetze button:nth-child(5)'); x.fill('#name', 'Ben'); x.press('#name', 'Enter'); x.click('#los'); x.wait_for_selector('#seite-singen:not([hidden])')
    warte(lambda: len(ton.get(5, [])) > 150); f, l = frequenz(5); pruefe('Ton über den Ersatzweg', abs(f - HZ) < 3 and l == 0, f'{f:.1f} Hz, {l} Lücken'); x.context.close()
    # ---- Oberfläche der App
    x = seite(user_agent='Test HandyMikroApp/1.0.0'); x.add_init_script(NATIV); x.goto(f"file://{WURZEL}/helfer/web/index.html"); x.wait_for_timeout(300); x.screenshot(path=BILDER / '8-app-suche.png')
    x.wait_for_selector('#seite-wahl:not([hidden])'); x.click('#plaetze button:nth-child(6)'); x.click('.kopfwahl:nth-child(3)'); x.click('#los'); x.wait_for_selector('#seite-singen:not([hidden])'); x.wait_for_timeout(300); x.screenshot(path=BILDER / '9-app-singen.png')
    r = x.evaluate("HandyMikroNativ.rufe"); st = [q for q in r if q[0] == 'start']; pruefe('App startet Tonversand', bool(st) and st[0][1] == '127.0.0.1' and st[0][2] == port and len(st[0][3]) == 16, st)
    pruefe('App hält die Verbindung im Hintergrund', ['halten', True] in r)
    x.click('#ich'); pruefe('Tippen auf das Gesicht öffnet die Auswahl', x.is_visible('#seite-wahl')); pruefe('Zurück führt zum Singen', x.evaluate('nativRueck()') is True and x.is_visible('#seite-singen'))
    pruefe('Beenden erst beim zweiten Zurück', x.evaluate('nativRueck()') is True and x.is_visible('#seite-singen') and x.evaluate('nativRueck()') is False); x.context.close()
    # ---- Einstellungen am PC
    x = seite(1280, 800); x.goto(f'http://localhost:{port}/einstellungen'); x.wait_for_timeout(1200); x.screenshot(path=BILDER / '10-einstellungen.png'); pruefe('Einstellungen ohne Querrollen', x.evaluate('document.documentElement.scrollWidth<=innerWidth'))
    s.context.close(); br.close()
hm.stdin.close(); hm.wait(5); pruefe('Hilfsprogramm endet mit dem Spiel', hm.returncode == 0)
shutil.rmtree(tmp); print('\n'.join(['Fehler:'] + [str(f) for f in fehler]) if fehler else 'alles bestanden'); sys.exit(bool(fehler))
