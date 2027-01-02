'use strict';
// usdx_phone – Oberfläche für Browser und Android-App.
// In der App übernimmt die native Seite (window.HandyMikroNativ) Aufnahme, Tonversand und PC-Suche,
// im Browser läuft die Aufnahme über den AudioWorklet und der Ton geht über dieselbe Verbindung.

const VERSIONEN = [
  ['1.4.4', '02.01.2027', ['Spiel: Farbe der Auswahl einstellbar']],
  ['1.4.3', '02.01.2027', ['Hinweis, wenn nur die Lautsprecher zu hören sind', 'Spiel: Mikrofone einmessen, Lautsprecher zählen nicht als Gesang, Bild und Ton abgleichen']],
  ['1.4.2', '02.01.2027', ['Spiel: neue Siegerkrone']],
  ['1.4.1', '02.01.2027', ['App: Verbindung und Mikrofon laufen weiter, wenn der Bildschirm ausgeht oder eine andere App vorn ist. „Zurück“ oder „Beenden“ in der Benachrichtigung beendet sie', 'Pegel-Automatik richtet sich nach leisen Stellen, damit sie vollständig erkannt werden', 'Dehnungszeichen ~ erscheinen nicht mehr im Liedtext', 'Spiel: J öffnet bei den Songordnern zuerst nur das Suchfeld']],
  ['1.4.0', '02.01.2027', ['Modul heißt jetzt usdx_phone, Einstellungen und gemessene Latenzen bleiben erhalten', 'Spiel: Suche mit J auch in der Ordnerauswahl']],
  ['1.3.9', '02.01.2027', ['Liedtext unter den Noten: gesungene und nächste Zeile, mit Laufbalken wie im Spiel', 'Wechselt am PC der Spieler, gibt das Handy den Platz frei und zeigt wieder die Auswahl', 'Handy und Spiel haben dieselbe Versionsnummer', 'Spiel: Suche mit J findet Lieder in allen Songordnern', 'Spiel: Fenster und Vollbild neu umgesetzt, Alt+Enter wechselt zuverlässig']],
  ['1.3.8', '02.01.2027', ['Spiel: QR-Code oben rechts auf allen Bildschirmen', 'Spiel: Cover-Karussell kleiner und mittig']],
  ['1.3.7', '02.01.2027', ['Spiel: Editor und Hilfefenster im Stil des Spiels, Hilfe auf Deutsch']],
  ['1.3.6', '02.01.2027', ['Spiel: Songordner als Cover-Karussell, Einstellungen klar lesbar']],
  ['1.3.5', '01.01.2027', ['Spiel: Ergebnisse aus älteren Datenbanken werden übernommen']],
  ['1.3.4', '01.01.2027', ['Während eines Lieds sind Platz, Name und Gesicht gesperrt', 'Nur noch das dunkle Design von Rampenlicht, helle Darstellung und Umschalter entfallen']],
  ['1.3.3', '01.01.2027', ['Latenz zeigt den wirklich eingestellten Wert: Nach der Messung steht das Ergebnis zwischen − und +', 'Messen und Beitreten auch in der Songauswahl']],
  ['1.3.2', '01.01.2027', ['Android-App mit neuem Signaturschlüssel: eine ältere App einmal deinstallieren, dann neu installieren']],
  ['1.3.1', '01.01.2027', ['Strich liegt genau dort, wo Deine Stimme gerade zählt, Latenz dieses Handys eingerechnet', 'Browser zeigt den gesungenen Ton sofort am Strich, die Wertung des Spiels folgt']],
  ['1.3.0', '01.01.2027', ['Empfangsbalken zeigt die Verbindung, Optionen hinter dem Zahnrad', 'Latenz vom Handy aus automatisch messen oder von Hand einstellen', 'Pegel mit Auto-Knopf: gleicht sich beim Singen an die Funkmikrofone an', 'Noten laufen von rechts auf die Mitte zu, der Strich zeigt den Abtastzeitpunkt', 'Tippen auf Gesicht oder Platz öffnet die Auswahl, Zurück führt wieder zum Singen', 'Nur die am PC eingestellten Plätze sind wählbar', 'App-Download oben, nichts überlappt mehr auf kleinen Bildschirmen']],
  ['1.2.0', '01.01.2027', ['Teil von UltraStar Rampenlicht, Oberfläche im gleichen Stil', 'Laufzeit je Handy einzeln justierbar, am Handy und im Spiel', 'Alle Spieler der Liste wählbar, nicht nur die ersten zwölf']],
  ['1.1.0', '01.01.2027', ['Spiel: getrennte Mikrofone verbinden sich von selbst wieder', 'Spiel: Auswahl eines Songordners']],
  ['1.0.0', '01.01.2027', ['Spiel: erste Ausgabe von UltraStar Rampenlicht']],
];
const $ = id => document.getElementById(id);
const nativ = window.HandyMikroNativ || null;
const merker = { // Browser können das Speichern verweigern (privater Modus)
  lies(k) { try { return localStorage.getItem(k); } catch { return null; } },
  setz(k, v) { try { localStorage.setItem(k, v); } catch { /* gilt dann nur bis zum Schließen */ } },
};
const zustand = { platz: 0, name: '', gesicht: '', pegel: 1, justage: 0, automatik: true, ziel: 0.45, vorlagen: [], gesichter: [], plaetze: [], anzahl: 0, lage: 'menue', schwelle: 0.1, noten: [], texte: [], toleranz: 0, singt: false, stumm: false, pin: '' };
let id = merker.lies('id');
if (!id) {
  id = Array.from(crypto.getRandomValues(new Uint8Array(12)), b => b.toString(16).padStart(2, '0')).join('');
  merker.setz('id', id);
}
// Während eines Lieds bleiben Platz, Name und Gesicht fest, das Hilfsprogramm lehnt Änderungen ebenfalls ab
const gesperrt = () => zustand.lage === 'singen' || zustand.lage === 'pause';
const SPERRTEXT = 'Während des Lieds lassen sich Platz und Spieler nicht ändern.';
const jetzt = () => performance.now() * 1000; // µs

// ---------------------------------------------------------------- Anzeige

function el(art, eigen = {}, ...kinder) {
  const e = document.createElement(art);
  for (const [k, v] of Object.entries(eigen)) k in e ? e[k] = v : e.setAttribute(k, v);
  e.append(...kinder);
  return e;
}
let basis = ''; // Adresse des PCs, im Browser leer (gleiche Herkunft)
const bildUrl = md5 => /^[0-9A-F]{32}$/.test(md5) ? `url("${basis}/gesicht/${md5}")` : '';
function bild(e, md5, name) {
  e.style.backgroundImage = bildUrl(md5);
  e.textContent = md5 ? '' : (name || '?').trim().charAt(0).toUpperCase();
}
function seite(name) {
  setTimeout(zeichneStatus);
  for (const s of ['verbinden', 'pin', 'wahl', 'singen']) $('seite-' + s).hidden = s !== name;
}
let meldungZeit;
function meldung(text, dauer = 0) {
  $('meldung').textContent = text || '';
  $('meldung').hidden = !text;
  clearTimeout(meldungZeit);
  if (text && dauer) meldungZeit = setTimeout(() => meldung(''), dauer);
}
// Lesbare Schrift auf der Platzfarbe
function aufFarbe(hex) {
  const [r, g, b] = [1, 3, 5].map(i => (parseInt(hex.slice(i, i + 2), 16) / 255) ** 2.2);
  return 0.2126 * r + 0.7152 * g + 0.0722 * b > 0.18 ? '#0b0f13' : '#ffffff';
}
const farbe = i => /^#[0-9a-f]{6}$/i.test(zustand.plaetze[i]?.farbe) ? zustand.plaetze[i].farbe : ['#1684ff', '#ff2546', '#0ddc7c', '#ffd21f', '#ff8a1f', '#ff5fb0'][i];

function zeichneWahl() {
  $('plaetze').style.setProperty('--spalten', zustand.anzahl === 4 ? 2 : Math.max(1, Math.min(3, zustand.anzahl)));
  $('plaetze').replaceChildren(...Array.from({ length: zustand.anzahl }, (_, i) => {
    const p = zustand.plaetze[i] || {}, fremd = p.telefon && p.telefon !== id, meiner = zustand.platz === i + 1;
    const b = el('button', { type: 'button', className: 'platz', role: 'radio', disabled: !!fremd || gesperrt(), 'aria-checked': String(meiner) },
      el('b', { textContent: 'P' + (i + 1) }), el('span', { textContent: fremd ? p.wer || 'besetzt' : meiner ? 'Dein Platz' : 'frei' }));
    b.style.setProperty('--f', farbe(i));
    b.style.setProperty('--auf', aufFarbe(farbe(i)));
    b.onclick = () => senden({ a: 'platz', platz: i + 1 });
    return b;
  }));
  if (zustand.platz) {
    document.documentElement.style.setProperty('--platz', farbe(zustand.platz - 1));
    document.documentElement.style.setProperty('--aufplatz', aufFarbe(farbe(zustand.platz - 1)));
  }
  const voll = zustand.plaetze.slice(0, zustand.anzahl).every(p => p.telefon && p.telefon !== id);
  $('platzhinweis').textContent = gesperrt() ? (zustand.platz ? SPERRTEXT : 'Gerade läuft ein Lied. Danach kannst Du einsteigen.') : !zustand.platz && voll ? 'Alle Plätze sind belegt. Mehr Spieler stellst Du am PC unter „Wer singt?“ ein.'
    : zustand.platz === 1 || zustand.platz === 2 ? 'Ersetzt hier das Funkmikrofon.' : 'Mehr Plätze: am PC unter „Wer singt?“.';
  // ohne Platz darf man sich auch während des Lieds schon eintragen
  const festgelegt = gesperrt() && zustand.platz > 0;
  $('name').disabled = $('gesicht').disabled = festgelegt;
  if (festgelegt) $('gesichter').hidden = true;
  $('vorlagen').replaceChildren(...zustand.vorlagen.map(v => {
    const k = el('span', { className: 'bild' });
    bild(k, v.gesicht, v.name);
    const b = el('button', { type: 'button', className: 'kopfwahl', disabled: festgelegt, 'aria-pressed': String(v.name === zustand.name) }, k, el('span', { textContent: v.name }));
    b.onclick = () => { zustand.name = v.name; zustand.gesicht = v.gesicht; ichMelden(); };
    return b;
  }));
  if (document.activeElement !== $('name')) $('name').value = zustand.name;
  bild($('gesicht'), zustand.gesicht, zustand.name);
  if (!$('gesichter').hidden) zeichneGesichter();
  $('los').disabled = !zustand.platz || !zustand.name.trim();
  $('los').textContent = !zustand.platz ? (gesperrt() ? 'Warten bis zum Liedende' : 'Erst einen Platz wählen') : !zustand.name.trim() ? 'Erst einen Namen wählen' : zustand.singt ? 'Weiter' : 'Mitsingen';
  bild($('ich-gesicht'), zustand.gesicht, zustand.name);
  $('ich-name').textContent = zustand.name;
  $('ich-platz').textContent = 'P' + zustand.platz;
}
function zeichneGesichter() {
  $('gesichter').replaceChildren(...['', ...zustand.gesichter].map(g => {
    const b = el('button', { type: 'button', 'aria-label': g ? 'Dieses Gesicht' : 'Kein Gesicht', 'aria-pressed': String(g === zustand.gesicht) });
    bild(b, g, zustand.name);
    b.onclick = () => { zustand.gesicht = g; $('gesichter').hidden = true; ichMelden(); };
    return b;
  }));
}
function ichMelden() {
  if (gesperrt() && zustand.platz) return;
  senden({ a: 'spieler', name: zustand.name.trim(), gesicht: zustand.gesicht });
  zeichneWahl();
}
function zeichneLage() {
  const singt = gesperrt();
  $('lied').textContent = singt ? `${zustand.interpret} – ${zustand.titel}` : 'Bereit';
  $('warten').textContent = zustand.lage === 'pause' ? 'Pause' : 'Wähle am Bildschirm ein Lied.';
  $('warten').hidden = zustand.lage === 'singen';
  $('schwelle').style.left = zustand.schwelle * 100 + '%';
}

// Stelle im Lied: Das Spiel meldet sie fünfmal je Sekunde. Maßgeblich ist die Meldung mit der kürzesten Laufzeit,
// dazwischen läuft die Uhr des Telefons. Kleine Korrekturen gehen gleitend ein, damit die Noten nicht ruckeln.
const liedUhr = { proben: [], versatz: null, steht: 0, zuletzt: 0, zurueck: 0 }; // zurueck: so weit liegt die Note zurück, für die jetzt Gesungenes zählt
function liedZeitMelden(ms) {
  const t = performance.now(), v = t - ms, u = liedUhr;
  if (u.proben.length && Math.abs(v - Math.min(...u.proben.map(p => p[1]))) > 400) { u.proben = []; u.versatz = null; }
  u.proben.push([t, v]);
  while (t - u.proben[0][0] > 6000) u.proben.shift();
  u.zuletzt = t;
}
function liedZeit() {
  const u = liedUhr, t = performance.now();
  if (!u.proben.length) return null;
  if (zustand.lage === 'pause' || t - u.zuletzt > 1500) return u.steht;
  const ziel = Math.min(...u.proben.map(p => p[1]));
  u.versatz = u.versatz === null ? ziel : u.versatz + Math.max(-1, Math.min(1, ziel - u.versatz));
  return u.steht = t - u.versatz - u.zurueck;
}

// Notenlaufband: Die Mitte ist der Abtastzeitpunkt. Rechts kommen die Noten, links liegt das Gesungene.
const verlauf = [], SICHT = 2500; // ms je Seite
let tonMitte = null, tonSpanne = 14;

// Sofortanzeige im Browser: derselbe Tonvergleich wie im Spiel (49 Halbtöne ab C2, Fenster 85 ms) auf den eigenen
// Aufnahmewerten. Sie überbrückt nur die Zeit, bis die Wertung des Spiels eintrifft, Punkte vergibt allein das Spiel.
const live = [], hoer = { ring: new Int16Array(4096), i: 0, rate: 24000, zuletzt: 0 };
function hoeren(w, rate) { hoer.rate = rate; for (const v of w) hoer.ring[hoer.i++ & 4095] = v; }
function tonJetzt() {
  const n = 2048, x = new Float32Array(n);
  if (hoer.i < n || zustand.stumm) return null;
  let max = 0;
  for (let k = 0; k < n; k++) { const v = hoer.ring[(hoer.i - n + k) & 4095]; x[k] = v; if (Math.abs(v) > max) max = Math.abs(v); }
  if (max / 32768 * zustand.pegel < zustand.schwelle) return null;
  let best = Infinity, ton = 0;
  for (let h = 0; h < 49; h++) {
    const f = hoer.rate / (440 * 2 ** ((h - 33) / 12)), d = Math.floor(f), b = f - d;
    let s = 0;
    for (let k = 0; k < n; k++) s += Math.abs((1 - b) * x[(k + d) & (n - 1)] + b * x[(k + d + 1) & (n - 1)] - x[k]);
    if (s <= best) { best = s; ton = h; }
  }
  return ton % 12;
}
function liveMessen(lied) {
  const t = performance.now();
  if (nativ || t - hoer.zuletzt < 40) return;
  hoer.zuletzt = t;
  let ton = tonJetzt();
  const note = zustand.noten.find(n => lied >= n[0] && lied < n[0] + n[1]);
  // wie im Spiel: ohne Note keine Anzeige, sonst in die Oktave der Note holen, knapp daneben gilt als getroffen
  if (ton !== null && note) {
    while (ton - note[2] > 6) ton -= 12;
    while (ton - note[2] < -6) ton += 12;
    const treffer = Math.abs(ton - note[2]) <= zustand.toleranz || note[3] > 2;
    live.push({ t: lied, ist: treffer ? note[2] : ton, treffer });
  } else live.push({ t: lied, ist: -99, treffer: false });
  while (live.length && live[0].t < lied - 1500) live.shift();
}
const hell = f => '#' + [1, 3, 5].map(i => Math.round(255 - (255 - parseInt(f.slice(i, i + 2), 16)) * 0.45).toString(16).padStart(2, '0')).join('');
function zeichneNoten() {
  const c = $('noten'), d = devicePixelRatio || 1, b = Math.round(c.clientWidth * d), h = Math.round(c.clientHeight * d);
  if (c.width !== b || c.height !== h) { c.width = b; c.height = h; }
  const x = c.getContext('2d'), stil = getComputedStyle(document.documentElement);
  x.clearRect(0, 0, b, h);
  const jetztLied = zustand.lage === 'singen' || zustand.lage === 'pause' ? liedZeit() : null;
  if (jetztLied === null) return;
  const wert = n => stil.getPropertyValue(n).trim(), ton = wert('--platz'), kante = wert('--leise'), kern = wert('--linie'), GOLD = '#ffc933';
  const px = ms => b / 2 + (ms - jetztLied) / SICHT * b / 2;
  const sichtbar = zustand.noten.filter(n => n[0] + n[1] > jetztLied - SICHT - 200 && n[0] < jetztLied + SICHT + 200);
  // Höhenlage folgt weich den sichtbaren Noten
  if (sichtbar.length) {
    const t = sichtbar.map(n => n[2]), lo = Math.min(...t), hi = Math.max(...t), m = (lo + hi) / 2, s = Math.max(14, hi - lo + 6);
    if (tonMitte === null) { tonMitte = m; tonSpanne = s; }
    tonMitte += (m - tonMitte) * 0.06; tonSpanne += (s - tonSpanne) * 0.06;
  }
  const dick = Math.min(26 * d, Math.max(11 * d, h / tonSpanne * 0.9));
  const y = t => Math.max(dick, Math.min(h - dick, h / 2 - (t - (tonMitte ?? 0)) / tonSpanne * h * 0.84));
  // Röhren wie im Spiel: dunkles Glas mit heller Kante für die Vorgabe, leuchtende Füllung für den Gesang
  const roehre = (x1, x2, m, k) => { x.beginPath(); const w = Math.max(k, x2 - x1); if (x.roundRect) x.roundRect(x1, m - k / 2, w, k, k / 2); else x.rect(x1, m - k / 2, w, k); };
  for (const [s, l, t, art] of sichtbar) {
    const gold = art === 2 || art === 4;
    x.globalAlpha = art === 0 ? 0.45 : 1;
    roehre(px(s), px(s + l) - 2 * d, y(t), dick);
    x.fillStyle = gold ? 'rgba(255,201,51,.22)' : kern; x.fill();
    x.lineWidth = 1.5 * d; x.strokeStyle = gold ? GOLD : kante;
    if (gold) { x.shadowColor = GOLD; x.shadowBlur = dick * 0.5; }
    x.stroke(); x.shadowBlur = 0;
  }
  x.globalAlpha = 1;
  // Abtastzeitpunkt
  const g0 = x.createLinearGradient(0, 0, 0, h);
  g0.addColorStop(0, 'transparent'); g0.addColorStop(0.15, wert('--text')); g0.addColorStop(0.85, wert('--text')); g0.addColorStop(1, 'transparent');
  x.globalAlpha = 0.45; x.fillStyle = g0; x.fillRect(b / 2 - d, 0, 2 * d, h); x.globalAlpha = 1;
  // Gesungenes: aufeinanderfolgende Takte mit gleichem Ton sind ein Stück
  const stueck = (x1, x2, v) => {
    const m = y(v.ist), dk = v.treffer ? dick * 0.66 : dick * 0.38, f = hell(ton);
    roehre(x1, x2, m, dk);
    const g = x.createLinearGradient(0, m - dk / 2, 0, m + dk / 2);
    g.addColorStop(0, f); g.addColorStop(0.45, ton); g.addColorStop(1, ton);
    x.globalAlpha = v.treffer ? 1 : 0.5; x.fillStyle = g;
    if (v.treffer) { x.shadowColor = ton; x.shadowBlur = dk * 0.9; }
    x.fill(); x.shadowBlur = 0; x.globalAlpha = 1;
  };
  while (verlauf.length && verlauf[0].t < jetztLied - SICHT - 1000) verlauf.shift();
  let gewertetBis = -Infinity;
  for (let i = 0; i < verlauf.length;) {
    const v = verlauf[i]; let k = i + 1, ende = v.t + v.d;
    while (k < verlauf.length && verlauf[k].ist === v.ist && verlauf[k].treffer === v.treffer && verlauf[k].soll === v.soll && Math.abs(verlauf[k].t - ende) < 5) ende = verlauf[k].t + verlauf[k++].d;
    i = k;
    gewertetBis = Math.max(gewertetBis, ende);
    if (v.ist > -99) stueck(px(v.t), px(ende), v);
  }
  // Noch nicht gewertet: selbst erkannter Ton bis an den Strich
  if (zustand.lage === 'singen') liveMessen(jetztLied);
  for (let i = 0; i < live.length;) {
    const v = live[i]; let k = i + 1;
    while (k < live.length && live[k].ist === v.ist && live[k].treffer === v.treffer) k++;
    const von = Math.max(v.t, gewertetBis, jetztLied - 600), bis = k < live.length ? live[k].t : jetztLied;
    i = k;
    if (v.ist > -99 && bis > von) stueck(Math.min(px(von), px(bis) - dick * 0.5), px(bis), v);
  }
}
// Liedtext unter den Noten: oben die gesungene Zeile, darunter die nächste. Zeit wie beim Notenlaufband, der
// Laufbalken steht also auf der Silbe, die gerade am Strich liegt. Die Silben gehören der Reihe nach zu den Noten.
const VORLAUF = 5000; // ms, so lange läuft der Lichtschweif vor dem Einsatz auf den Text zu
function textZeilen(noten, texte) {
  let i = 0;
  const zeilen = texte.map(silben => silben.map(text => { const n = noten[i++] || [0, 0, 0, 1]; return { text: text.replace(/~/g, ''), von: n[0], bis: n[0] + n[1], schraeg: n[3] === 0 }; }));
  return zeilen.map((silben, k) => ({ silben, von: silben[0].von, bis: silben.at(-1).bis, davor: k ? zeilen[k - 1].at(-1).bis : -Infinity }));
}
const schrift = (s, px) => `${s.schraeg ? 'italic ' : ''}600 ${px}px Montserrat, system-ui, sans-serif`;
// Breite der Silben bei einer Schriftgröße, zu lange Zeilen werden kleiner
function textMasse(x, z, px, platz) {
  if (z.fuer === px + '/' + platz) return z;
  const breiten = g => z.silben.map(s => { x.font = schrift(s, g); return x.measureText(s.text).width; });
  let b = breiten(px), summe = b.reduce((a, v) => a + v, 0);
  z.px = px;
  if (summe > platz) { z.px = px * platz / summe; b = breiten(z.px); summe = b.reduce((a, v) => a + v, 0); }
  let l = -summe / 2;
  z.silben.forEach((s, i) => { s.x = l; s.b = b[i]; l += b[i]; });
  return Object.assign(z, { fuer: px + '/' + platz, links: -summe / 2, rechts: summe / 2 });
}
function zeichneText() {
  const c = $('text'), zeilen = zustand.texte, imLied = zustand.lage === 'singen' || zustand.lage === 'pause';
  c.hidden = !imLied || !zeilen.length;
  const t = c.hidden ? null : liedZeit();
  if (c.hidden) return;
  const d = devicePixelRatio || 1, b = Math.round(c.clientWidth * d), h = Math.round(c.clientHeight * d);
  if (c.width !== b || c.height !== h) { c.width = b; c.height = h; }
  const x = c.getContext('2d');
  x.clearRect(0, 0, b, h);
  if (t === null) return;
  const k = zeilen.findIndex(z => t < z.bis + 120);
  if (k < 0) return;
  const stil = getComputedStyle(document.documentElement), farbe = stil.getPropertyValue('--platz').trim(), px = Math.min(27 * d, h * 0.34), platz = b - 28 * d;
  x.textBaseline = 'middle'; x.textAlign = 'left';
  const schreibe = (z, y, f) => { x.fillStyle = f; for (const s of z.silben) { x.font = schrift(s, z.px); x.fillText(s.text, b / 2 + s.x, y); } };
  const z = textMasse(x, zeilen[k], px, platz), y1 = h * 0.31, hoch = h * 0.42;
  schreibe(z, y1, '#fff');
  // So weit ist die Zeile gesungen
  let kopf = z.links;
  for (const s of z.silben) if (t >= s.von) kopf = s.x + s.b * Math.min(1, (t - s.von) / Math.max(1, s.bis - s.von));
  if (t >= z.von) {
    x.save(); x.beginPath(); x.rect(0, 0, b / 2 + kopf, h); x.clip();
    x.shadowColor = farbe; x.shadowBlur = 10 * d; schreibe(z, y1, hell(farbe)); x.restore();
    if (t < z.bis) schweif(x, b / 2 + kopf, y1, 46 * d, hoch, farbe, 0.9);
  } else {
    const vorlauf = Math.min(VORLAUF, z.von - z.davor), rest = z.von - t;
    if (vorlauf > 700 && rest < vorlauf) schweif(x, (b / 2 + z.links) * (1 - rest / vorlauf), y1, b * 0.3, hoch, farbe, 1);
  }
  if (zeilen[k + 1]) { x.globalAlpha = 0.62; schreibe(textMasse(x, zeilen[k + 1], Math.min(px * 0.86, z.px * 0.94), platz), h * 0.73, '#dfe9ef'); x.globalAlpha = 1; }
}
// Lichtschweif mit hellem Kopf bei rechts
function schweif(x, rechts, mitte, lang, hoch, farbe, a) {
  const g = x.createLinearGradient(rechts - lang, 0, rechts, 0), d = devicePixelRatio || 1;
  g.addColorStop(0, farbe + '00'); g.addColorStop(1, farbe + '90');
  x.globalAlpha = a; x.fillStyle = g; x.fillRect(rechts - lang, mitte - hoch / 2, lang, hoch);
  x.shadowColor = farbe; x.shadowBlur = 12 * d; x.fillStyle = '#fff'; x.fillRect(rechts - 1.5 * d, mitte - hoch / 2, 3 * d, hoch);
  x.shadowBlur = 0; x.globalAlpha = 1;
}
let spitze = 0, letztePegel = 0, zuLeiseSeit = 0;
function bild60() {
  if (!$('seite-singen').hidden) {
    const p = zustand.stumm ? 0 : Math.min(1, (nativ ? nativ.pegel() : aufnahme.spitze) * zustand.pegel);
    if (!nativ) aufnahme.spitze *= 0.8;
    const t = performance.now();
    spitze = Math.max(p, spitze - (t - letztePegel) / 700);
    letztePegel = t;
    $('pegel').style.clipPath = `inset(0 ${(1 - spitze) * 100}% 0 0 round 10px)`;
    if (p >= zustand.schwelle) zuLeiseSeit = t;
const ein = zustand.netz?.einpegeln || 0;
    $('pegeltext').textContent = zustand.stumm ? 'Mikrofon ist stumm' : zustand.echo && zustand.lage === 'singen' ? 'Nur die Lautsprecher zu hören: näher ans Mikrofon' : ein ? `Jetzt laut singen … ${Math.min(5, ein)}` : p > 0.98 && !zustand.automatik ? 'Zu laut: unempfindlicher stellen' : t - zuLeiseSeit > 1500 ? 'Der Strich muss beim Singen überschritten werden' : `Gut hörbar, ${db(zustand.pegel)}${zustand.automatik ? ' automatisch' : ''}`;
    zeichneNoten();
    zeichneText();
  }
  requestAnimationFrame(bild60);
}

// ---------------------------------------------------------------- Verbindung

let leitung = null, wsGing = false, wiederUm = 0, ersetzt = false;
function senden(o) { leitung?.text(JSON.stringify(o)); }

function empfangen(o) {
  switch (o.a) {
    case 'willkommen':
      nativ?.halten?.(true); // ab jetzt auch bei ausgeschaltetem Bildschirm
      wiederUm = 0;
      meldung('');
      Object.assign(zustand, { platz: o.platz, name: o.name || zustand.name, gesicht: o.gesicht || zustand.gesicht, pegel: o.pegel });
      if (nativ && o.version && o.version !== VERSIONEN[0][0]) meldung(`Neue App-Version ${o.version}: im Browser ${basis}/app öffnen und installieren.`, 9000);
      zustand.token = o.token;
      zustand.udp = o.udp;
      $('appholen').hidden = !o.app || !!nativ || !/Android/.test(navigator.userAgent);
      zeichneWahl();
      if (zustand.singt) { tonStarten(); seite(zustand.platz ? 'singen' : 'wahl'); } else seite('wahl');
      break;
    case 'listen': zustand.vorlagen = o.vorlagen || []; zustand.gesichter = o.gesichter || []; zeichneWahl(); break;
    case 'plaetze': zustand.plaetze = o.plaetze; zustand.anzahl = o.anzahl; zeichneWahl(); zeichneLage(); break;
    case 'platz':
      if (zustand.singt && !o.platz) { seite('wahl'); meldung('Deinen Platz gibt es im Spiel gerade nicht mehr.', 5000); }
      if (zustand.singt && o.platz && !zustand.platz) { meldung(''); seite('singen'); }
      zustand.platz = o.platz; zeichneWahl(); zeichneLage(); break;
    case 'abgeloest': // am PC singt auf dem Platz jetzt jemand anderes
      tonBeenden(); seite('wahl'); zeichneWahl();
      meldung(`Auf P${o.platz} singt jetzt ${o.name || 'jemand anderes'}. Zum Mitsingen Platz und Spieler neu wählen.`, 8000); break;
    case 'lage':
      if (o.lage === 'singen' && zustand.lage !== 'singen' && zustand.lage !== 'pause') { $('punkte').textContent = '0'; verlauf.length = 0; liedUhr.proben = []; liedUhr.versatz = null; }
      Object.assign(zustand, { lage: o.lage, interpret: o.interpret, titel: o.titel, schwelle: o.schwelle || 0.1 });
      zeichneLage();
      // wer gerade noch in der Auswahl ist, kommt beim Liedbeginn von selbst zum Singen
      if (gesperrt() && zustand.singt && zustand.platz && !$('seite-wahl').hidden) seite('singen');
      zeichneWahl();
      break;
    case 'ich': $('name').blur(); Object.assign(zustand, { name: o.name || zustand.name, gesicht: o.gesicht || '' }); zeichneWahl(); break;
    case 'punkte':
      $('punkte').textContent = o.punkte.toLocaleString('de-DE');
      if (o.zeile >= 0) {
        $('wertung').textContent = ['Daneben', 'Schwach', 'Schwach', 'Geht so', 'Ganz gut', 'Gut', 'Super', 'Spitze', 'Perfekt!'][o.zeile];
        $('wertung').classList.add('an');
        setTimeout(() => $('wertung').classList.remove('an'), 900);
      }
      break;
    case 'ton': if (o.d > 0) verlauf.push(o); break;
    case 'noten': zustand.noten = o.noten || []; zustand.texte = textZeilen(zustand.noten, o.texte || []); zustand.toleranz = o.toleranz || 0; verlauf.length = live.length = 0; tonMitte = null; break;
    case 'zeit': liedZeitMelden(o.ms); liedUhr.zurueck = o.zurueck || 0; break;
    case 'ping': { const p1 = jetzt(); senden({ a: 'pong', h0: o.h0, p1, p2: jetzt() }); break; }
    case 'netz':
      zustand.netz = o;
      Object.assign(zustand, { justage: o.justage, pegel: o.pegel, automatik: o.automatik, ziel: o.ziel });
      zeichneStatus(); zeichneOptionen(); zeichnePegel();
      break;
    case 'abgleich': break; // der neue Stand kommt mit 'netz', das Ergebnis mit 'messung'
    case 'messung': messung = o.stand; if (!$('optionen').open) meldung(MESSUNG[messung] || '', 4000); zeichneOptionen(); break;
    case 'einpegeln': meldung(o.ok ? 'Pegel eingestellt' : 'Nichts gehört. Tippe auf „Auto“ und singe laut und gleichmäßig.', 4000); break;
    case 'hinweis': meldung(o.text, 4000); break;
    case 'echo': zustand.echo = o.an; break; // am Mikrofon kommt nur der Klang der Lautsprecher an
    case 'fehler':
      if (o.text === 'pin') { if (zustand.pin) meldung('Die PIN stimmt nicht', 4000); zustand.pin = ''; leitung = null; seite('pin'); $('pin').focus(); } else meldung(o.text);
      ersetzt = true;
      break;
    case 'ersetzt': ersetzt = true; meldung('Dieses Telefon ist in einem anderen Fenster verbunden.'); break;
  }
}

function verbinden() {
  ersetzt = false;
  const hallo = JSON.stringify({ a: 'hallo', id, art: nativ ? 'app' : 'browser', pin: zustand.pin });
  const url = nativ ? basis.replace('http', 'ws') + '/ws' : `wss://${location.host}/ws`;
  let ws, offen = false;
  try { ws = new WebSocket(url); } catch { return getrennt(); }
  ws.binaryType = 'arraybuffer';
  const frist = setTimeout(() => { if (!offen) ws.close(); }, 4000);
  const meine = { text: t => ws.readyState === 1 && ws.send(t), ton: b => { if (ws.readyState === 1 && ws.bufferedAmount < 40000) ws.send(b); }, zu: () => ws.close() };
  ws.onopen = () => { offen = wsGing = true; clearTimeout(frist); leitung = meine; ws.send(hallo); };
  ws.onmessage = e => empfangen(JSON.parse(e.data));
  ws.onclose = () => {
    clearTimeout(frist);
    if (leitung === meine) leitung = null;
    // iPhone und iPad lehnen WebSockets mit selbst ausgestelltem Zertifikat ab: Ersatzweg über Anfragen
    if (!offen && !wsGing && !nativ) return taktVerbinden(hallo);
    if (!ersetzt) getrennt();
  };
}
function getrennt() {
  nativ?.halten?.(false); // nach zehn Minuten ohne Spiel gibt die App auf
  zustand.netz = null; zustand.token = ''; zeichneStatus(); zeichneOptionen();
  meldung('Verbindung zum PC unterbrochen, neuer Versuch läuft …');
  if (nativ && !wsGing) { seite('verbinden'); meldung('Unter dieser Adresse antwortet UltraStar nicht.'); return; }
  setTimeout(verbinden, Math.min(4000, 400 * 2 ** wiederUm++));
}

// Ersatzweg: alle 40 ms eine Anfrage, Aufbau siehe taktBedienen in server.go
async function taktVerbinden(hallo) {
  const kodierer = new TextEncoder();
  let warten = [], laeuft = true, sitzung = '', fehler = 0;
  const rein = (art, b) => { const k = new Uint8Array(5 + b.length); k[0] = art; new DataView(k.buffer).setUint32(1, b.length, true); k.set(b, 5); warten.push(k); };
  leitung = { text: t => rein(1, kodierer.encode(t)), ton: b => { if (warten.length < 40) rein(2, new Uint8Array(b)); }, zu: () => { laeuft = false; } };
  const meine = leitung;
  meine.text(hallo);
  while (laeuft) {
    const t0 = performance.now(), teile = warten;
    warten = [];
    try {
      const a = await fetch('takt?sitzung=' + sitzung, { method: 'POST', body: new Blob(teile), signal: AbortSignal.timeout(5000) });
      if (!a.ok) throw new Error(a.status);
      for (const o of await a.json()) {
        if (o.a === 'willkommen') sitzung = o.token;
        if (o.a === 'ersetzt' || o.a === 'fehler') laeuft = false;
        empfangen(o);
      }
      fehler = 0;
    } catch {
      if (++fehler > 3) { laeuft = false; if (leitung === meine) leitung = null; return getrennt(); }
    }
    await new Promise(r => setTimeout(r, Math.max(5, (zustand.singt ? 40 : 200) - (performance.now() - t0))));
  }
  if (leitung === meine) leitung = null;
}

// ---------------------------------------------------------------- Aufnahme

const aufnahme = { spitze: 0, ctx: null, strom: null, lfd: 0, uhr: [] };
async function tonStarten() {
  if (nativ) {
    const fehler = nativ.start(basis.replace(/^http:\/\//, '').split(':')[0], zustand.udp, zustand.token);
    if (fehler) throw new Error(fehler);
    return mikroMelden();
  }
  if (!aufnahme.ctx) {
    if (!navigator.mediaDevices?.getUserMedia || !window.AudioWorkletNode) throw new Error('Dieser Browser kann kein Mikrofon übertragen. Nimm Chrome, Firefox oder Safari in aktueller Version.');
    // Alle Klangverbesserer aus: Sie verzögern und verfälschen die Tonhöhe.
    aufnahme.strom = await navigator.mediaDevices.getUserMedia({ audio: { echoCancellation: false, noiseSuppression: false, autoGainControl: false, channelCount: 1 } });
    const ctx = aufnahme.ctx = new AudioContext({ latencyHint: 'interactive' });
    await ctx.audioWorklet.addModule('aufnahme.js');
    const knoten = new AudioWorkletNode(ctx, 'aufnahme', { numberOfOutputs: 1 });
    knoten.port.onmessage = e => block(e.data, ctx.sampleRate);
    ctx.createMediaStreamSource(aufnahme.strom).connect(knoten).connect(ctx.destination); // Ausgang bleibt stumm, hält aber die Verarbeitung am Laufen
    await ctx.resume();
    ctx.onstatechange = () => { if (ctx.state !== 'running' && ctx.state !== 'closed' && !document.hidden) ctx.resume(); };
    aufnahme.strom.getAudioTracks()[0].onended = () => { meldung('Das Mikrofon wurde getrennt.'); tonBeenden(); seite('wahl'); };
  }
  mikroMelden();
}
function tonBeenden() {
  zustand.singt = false;
  if (nativ) nativ.stopp();
  aufnahme.strom?.getTracks().forEach(t => t.stop());
  aufnahme.ctx?.close();
  aufnahme.ctx = aufnahme.strom = null;
  aufnahme.uhr = [];
  mikroMelden();
}
const mikroMelden = () => senden({ a: 'mikro', an: zustand.singt && !zustand.stumm });

// Der Audio-Thread zählt nur Abtastwerte. Wann ein Wert wirklich aufgenommen wurde, ergibt sich aus dem
// frühesten Eintreffen der letzten 10 s: Spätere Blöcke wurden nur vom Browser aufgehalten.
function block({ start, ende, rate, b }, ctxRate) {
  const t = jetzt(), u = aufnahme.uhr;
  u.push([t, t - ende / ctxRate * 1e6]);
  while (u.length && t - u[0][0] > 1e7) u.shift();
  let null0 = Infinity;
  for (const e of u) if (e[1] < null0) null0 = e[1];
  const w = new Int16Array(b);
  let max = 0;
  for (const v of w) { const a = v < 0 ? -v : v; if (a > max) max = a; }
  aufnahme.spitze = Math.max(aufnahme.spitze, max / 32768);
  hoeren(w, rate);
  if (!leitung || !zustand.token || zustand.stumm) return;
  const p = new ArrayBuffer(20 + w.length * 2), d = new DataView(p);
  d.setUint8(0, 72); d.setUint8(1, 1);
  d.setUint32(2, aufnahme.lfd++, true);
  d.setFloat64(6, null0 + start / ctxRate * 1e6, true);
  d.setUint32(14, Math.round(rate), true);
  d.setUint16(18, w.length, true);
  new Int16Array(p, 20).set(w);
  leitung.ton(p);
}

let wach = null;
async function wachHalten() {
  try { if (!nativ && zustand.singt && !document.hidden) wach = await navigator.wakeLock?.request('screen'); } catch { /* Bildschirm darf dann ausgehen */ }
}

// ---------------------------------------------------------------- Bedienung

$('los').onclick = async () => {
  $('los').disabled = true;
  try {
    if (nativ && !nativ.mikroErlaubt()) { nativ.mikroFragen(); return; }
    zustand.singt = true;
    ichMelden();
    await tonStarten();
    wachHalten();
    zuLeiseSeit = performance.now();
    zeichneLage();
    seite('singen');
    meldung('');
  } catch (e) {
    zustand.singt = false;
    aufnahme.ctx?.close();
    aufnahme.ctx = null;
    meldung(e.name === 'NotAllowedError' ? 'Ohne Mikrofonfreigabe geht es nicht. Erlaube das Mikrofon in den Einstellungen des Browsers für diese Seite.' : e.name === 'NotFoundError' ? 'Kein Mikrofon gefunden.' : e.message);
  } finally { zeichneWahl(); }
};
$('stumm').onclick = () => {
  zustand.stumm = !zustand.stumm;
  $('stumm').setAttribute('aria-pressed', zustand.stumm);
  if (nativ) nativ.stumm(zustand.stumm);
  mikroMelden();
};
const mitZeichen = ms => (ms > 0 ? '+' : ms < 0 ? '−' : '') + Math.abs(ms) + ' ms';
// Justage von Hand: Der PC merkt sie sich je Telefon und antwortet sofort mit dem neuen Stand.
const justieren = ms => { zustand.justage = Math.max(-300, Math.min(300, ms)); zeichneOptionen(); senden({ a: 'justage', ms: zustand.justage }); };
$('frueher').onclick = () => justieren(zustand.justage - 5);
$('spaeter').onclick = () => justieren(zustand.justage + 5);

// ---------------------------------------------------------------- Optionen

const MESSUNG = {
  laeuft: 'Messung läuft, bitte leise sein …', fertig: 'Gemessen und für dieses Handy gespeichert.', fehl: 'Töne nicht gehört. Lautsprecher lauter stellen, Handy näher halten, wiederholen.',
  menue: 'Gehe im Spiel ins Hauptmenü, in die Spieler- oder Songauswahl.', besetzt: 'Gerade misst ein anderes Handy.', ton: 'Im Spielordner fehlt der Messton.', abbruch: 'Messung abgebrochen.', mikro: 'Tippe zuerst auf „Mitsingen“.',
};
let messung = '', letzterTeil = 'latenz';
const db = v => { const d = Math.round(20 * Math.log10(v)); return (d > 0 ? '+' : d < 0 ? '−' : '') + Math.abs(d) + ' dB'; };
// Balken wie am Telefon: aus Wartezeit und Paketverlust, 0 = getrennt
function zeichneStatus() {
  const n = zustand.netz, da = !!leitung && !!zustand.token, s = $('status');
  const b = !da || !n ? 0 : n.verluste > 10 || n.verzug > 300 ? 1 : n.verluste > 5 || n.verzug > 220 ? 2 : n.verluste > 1 || n.verzug > 140 ? 3 : 4;
  s.dataset.balken = b;
  s.toggleAttribute('data-aufbau', !b && $('seite-verbinden').hidden && $('seite-pin').hidden);
  const wort = ['Nicht verbunden', 'Sehr schwach', 'Schwach', 'Mittel', 'Gut'][b];
  s.setAttribute('aria-label', 'Verbindung: ' + wort);
  $('lz-status').textContent = da ? 'Verbunden' : 'Nicht verbunden';
  $('lz-pc').textContent = da ? (basis || location.origin).replace(/^https?:\/\//, '') : '–';
  $('lz-wlan').textContent = b ? wort : '–';
  $('lz-laufzeit').textContent = b ? n.laufzeit + ' ms' : '–';
  $('lz-verlust').textContent = b ? n.verluste + ' %' : '–';
  $('lz-ausgleich').textContent = b ? n.verzug + ' ms' : '–';
}
function zeichneOptionen() {
  const aktiv = zustand.singt && !zustand.stumm && !!zustand.netz?.aktiv;
  $('messen').disabled = !aktiv || messung === 'laeuft';
  $('messtext').textContent = messung ? MESSUNG[messung] || '' : aktiv ? 'Halte das Handy neben ein Funkmikrofon, Lautsprecher an.' : zustand.stumm ? 'Das Mikrofon ist stumm.' : MESSUNG.mikro;
  // eingestellt ist die gemessene (sonst geschätzte) Latenz plus die Justage von Hand, eine Messung setzt den Wert neu
  const n = zustand.netz;
  $('lz-wert').textContent = n ? mitZeichen(n.latenz - n.justage + zustand.justage) : '–';
  $('lz-herkunft').textContent = !n ? '' : (n.abgleich != null ? 'Gemessen' : 'Geschätzt, noch nicht gemessen') + (zustand.justage ? `, davon ${mitZeichen(zustand.justage)} von Hand` : '');
}
function teilZeigen(name) {
  letzterTeil = name;
  for (const b of document.querySelectorAll('.reiter button')) b.setAttribute('aria-selected', String(b.dataset.teil === name));
  for (const s of ['latenz', 'wlan']) $('teil-' + s).hidden = s !== name;
  zeichneOptionen(); zeichneStatus();
}
function optionen(teil) { if (messung !== 'laeuft') messung = ''; teilZeigen(teil); if (!$('optionen').open) $('optionen').showModal(); }
for (const b of document.querySelectorAll('.reiter button')) b.onclick = () => teilZeigen(b.dataset.teil);
$('zahnrad').onclick = () => optionen(letzterTeil);
$('status').onclick = () => optionen('wlan');
$('messen').onclick = () => { messung = 'laeuft'; senden({ a: 'messen' }); zeichneOptionen(); setTimeout(() => { if (messung === 'laeuft') { messung = 'fehl'; zeichneOptionen(); } }, 15000); };
$('opt-zu').onclick = () => $('optionen').close();
$('ich').onclick = () => { if (gesperrt()) return meldung(SPERRTEXT, 3000); zeichneWahl(); seite('wahl'); };
// Pegel von Hand in Schritten von 2 dB, das schaltet die Automatik ab
const stufe = d => {
  const neu = Math.max(-12, Math.min(24, Math.round(20 * Math.log10(zustand.pegel) / 2) * 2 + 2 * d));
  Object.assign(zustand, { pegel: 10 ** (neu / 20), automatik: false });
  senden({ a: 'pegel', pegel: Math.max(0.2512, Math.min(15.84, zustand.pegel)) });
  zeichnePegel();
};
// „Auto“ gleicht beim Singen laufend an. Außerhalb eines Lieds stellt es sofort nach 5 s Gesang ein.
function zeichnePegel() {
  $('auto').setAttribute('aria-pressed', String(zustand.automatik));
  $('ziel').style.left = zustand.ziel * 100 + '%';
}
$('auto').onclick = () => {
  zustand.automatik = !zustand.automatik;
  senden({ a: 'automatik', an: zustand.automatik });
  if (zustand.automatik && zustand.lage !== 'singen') senden({ a: 'einpegeln' });
  zeichnePegel();
};
$('leiser').onclick = () => stufe(-1);
$('lauter').onclick = () => stufe(1);
$('gesicht').onclick = () => { $('gesichter').hidden = !$('gesichter').hidden; zeichneWahl(); };
$('name').oninput = () => { zustand.name = $('name').value; $('los').disabled = !zustand.platz || !zustand.name.trim(); };
$('name').onchange = ichMelden;
$('name').onkeydown = e => { if (e.key === 'Enter') $('name').blur(); };
$('pinform').onsubmit = e => { e.preventDefault(); zustand.pin = $('pin').value.trim(); merker.setz('pin', zustand.pin); verbinden(); };

$('version').textContent = VERSIONEN[0][0];
$('version').onclick = () => {
  $('versionstext').replaceChildren(...VERSIONEN.flatMap(([v, tag, was]) => [el('h3', { textContent: `${v} vom ${tag}` }), el('ul', {}, ...was.map(w => el('li', { textContent: w })))]));
  $('versionen').showModal();
};
document.addEventListener('visibilitychange', () => {
  if (document.hidden) return;
  wachHalten();
  aufnahme.ctx?.resume();
});

// ---------------------------------------------------------------- Start

// Rückrufe der App
window.nativGefunden = liste => {
  $('gefunden').replaceChildren(...liste.map(g => {
    const b = el('button', { type: 'button', textContent: `${g.name} (${g.ip})` });
    b.onclick = () => zuPC(g.ip, g.port);
    return el('li', {}, b);
  }));
  if (!liste.length && !leitung && !$('seite-verbinden').hidden) setTimeout(() => nativ.suchen(), 1500);
  $('suchtext').textContent = liste.length ? 'Tippe auf Deinen PC.' : 'Noch nichts gefunden. Läuft UltraStar und ist das Telefon im selben WLAN?';
  const alt = merker.lies('pc');
  if (liste.length === 1 && !leitung && !zuPC.versucht || liste.some(g => g.ip === alt) && !zuPC.versucht) zuPC((liste.find(g => g.ip === alt) || liste[0]).ip, (liste.find(g => g.ip === alt) || liste[0]).port);
};
window.nativMikro = erlaubt => { if (erlaubt) $('los').click(); else meldung('Ohne Mikrofonfreigabe geht es nicht. Erlaube das Mikrofon in den App-Einstellungen von Android.'); zeichneWahl(); };
window.nativZurueck = () => { if (zustand.singt && leitung) tonStarten(); };
// Zurück-Taste: schließt Dialoge, führt aus der Auswahl zurück zum Singen und beendet erst nach Rückfrage
window.nativRueck = () => {
  if ($('optionen').open) { $('optionen').close(); return true; }
  if ($('versionen').open) { $('versionen').close(); return true; }
  if (!$('gesichter').hidden) { $('gesichter').hidden = true; return true; }
  if (!$('seite-wahl').hidden && zustand.singt && zustand.platz) { seite('singen'); return true; }
  // Beim Singen nie versehentlich beenden
  if (!$('seite-singen').hidden && performance.now() - rueckZeit > 2500) { rueckZeit = performance.now(); meldung('Zum Beenden noch einmal „Zurück“ tippen.', 2500); return true; }
  return false;
};
// Dasselbe im Browser: Ein Eintrag im Verlauf fängt die Zurück-Taste ab
let rueckZeit = -1e9;
if (!nativ) {
  history.pushState(1, '');
  addEventListener('popstate', () => { if (nativRueck()) history.pushState(1, ''); else history.back(); });
}
function zuPC(ip, port) {
  zuPC.versucht = true;
  merker.setz('pc', ip);
  basis = `http://${ip}:${port}`;
  wsGing = false;
  verbinden();
}
$('adressform').onsubmit = e => {
  e.preventDefault();
  const m = $('adresse').value.trim().replace(/^https?:\/\//, '').match(/^(\d{1,3}(?:\.\d{1,3}){3})(?::(\d+))?/);
  if (!m) return meldung('Die Adresse sieht so aus: 192.168.178.20:8050', 4000);
  zuPC(m[1], m[2] || 8050);
};
const q = new URLSearchParams(location.search).get('pin');
if (q) { merker.setz('pin', q); history.replaceState(null, '', location.pathname); }
zustand.pin = merker.lies('pin') || '';
if (nativ) { seite('verbinden'); nativ.suchen(); } else { meldung('Verbinde mit dem PC …'); verbinden(); }
requestAnimationFrame(bild60);
