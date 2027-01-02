'use strict';
const $ = id => document.getElementById(id);
let zeit;
function meldung(t) { $('meldung').textContent = t; $('meldung').hidden = false; clearTimeout(zeit); zeit = setTimeout(() => { $('meldung').hidden = true; }, 5000); }
async function anfrage(weg, daten) {
  const a = await fetch(weg, daten === undefined ? {} : { method: 'POST', body: typeof daten === 'string' ? daten : JSON.stringify(daten) });
  if (!a.ok) throw new Error((await a.text()).trim());
  return a.json();
}
function qr(m) {
  const c = $('qr'), n = m.length + 8;
  c.width = c.height = n;
  const x = c.getContext('2d');
  x.fillStyle = '#fff'; x.fillRect(0, 0, n, n); x.fillStyle = '#000';
  m.forEach((z, i) => z.forEach((d, j) => d && x.fillRect(j + 4, i + 4, 1, 1)));
}
async function laden() {
  try {
    const s = await anfrage('/api/stand');
    $('version').textContent = s.version;
    $('adresse').textContent = s.adresse || 'Kein Heimnetz gefunden';
    $('pintext').textContent = s.pin ? 'PIN ' + s.pin : 'Ohne PIN';
    if (s.qr) qr(s.qr);
    if (document.activeElement !== $('port')) $('port').value = s.port;
    $('gemerkt').textContent = `Enthält PIN, Port und ${s.gemerkt} gemerkte Telefone mit ihrem Abgleich.`;
    $('keine').hidden = s.telefone.length > 0;
    $('telefone').replaceChildren(...s.telefone.map(t => {
      const z = document.createElement('tr');
      for (const w of [t.platz ? 'P' + t.platz : '–', t.name || 'ohne Namen', t.art === 'app' ? 'App' : 'Browser', t.laufzeit + ' ms', t.verzug + ' ms',
        (t.versatz > 0 ? '+' : '') + t.versatz + ' ms' + (t.abgleich == null ? ' (geschätzt)' : ''), (t.justage > 0 ? '+' : '') + t.justage + ' ms', t.verluste + ' %']) z.append(Object.assign(document.createElement('td'), { textContent: w }));
      return z;
    }));
  } catch { meldung('Die Handy-Anbindung antwortet nicht. Läuft UltraStar noch?'); }
}
const tu = f => async e => { e?.preventDefault(); try { await f(); await laden(); } catch (x) { meldung(x.message); } };
$('pinneu').onclick = tu(() => anfrage('/api/einstellungen', { neuePin: true }));
$('pinweg').onclick = tu(() => anfrage('/api/einstellungen', { pin: '' }));
$('portform').onsubmit = tu(async () => { $('port').blur(); await anfrage('/api/einstellungen', { port: Number($('port').value) }); meldung('Gespeichert, gilt ab dem nächsten Start.'); });
$('export').onclick = () => { location.href = '/api/sicherung'; };
$('import').onclick = () => $('datei').click();
$('datei').onchange = tu(async () => { const t = await $('datei').files[0].text(); $('datei').value = ''; const a = await anfrage('/api/sicherung', t); meldung(`Übernommen: ${a.telefone} Telefone.`); });
laden();
setInterval(laden, 2000);
