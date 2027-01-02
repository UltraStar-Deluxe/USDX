"""Prüft ein Windows-Paket (ZIP) auf Vollständigkeit: paket.py PAKET.zip   (braucht pefile)
Alle DLLs samt verwendeter Funktionen vorhanden, alle Spielordner da, keine persönlichen Daten enthalten."""
import io, sys, zipfile, pefile
z = zipfile.ZipFile(sys.argv[1]); assert z.testzip() is None, 'ZIP beschädigt'
W = z.namelist()[0].split('/')[0] + '/'; echt = {n[len(W):]: n for n in z.namelist() if n.startswith(W) and n != W}; namen = list(echt); da = {n.lower(): n for n in namen if '/' not in n}; fehler = []
WIN = set('advapi32 crypt32 gdi32 imm32 kernel32 oleaut32 ole32 opengl32 setupapi shell32 user32 version winmm comdlg32 msvcrt ws2_32 bcrypt secur32 ntdll dxgi d3d11 shlwapi rpcrt4'.split())
lade = lambda n: pefile.PE(data=z.read(echt[n])); offen = [(da['ultrastardx.exe'])]; kennt = {}
while offen:
    f = offen.pop(); pe = lade(f)
    if pe.FILE_HEADER.Machine != 0x8664: fehler.append(f'{f} ist nicht 64 Bit')
    for e in getattr(pe, 'DIRECTORY_ENTRY_IMPORT', []) + getattr(pe, 'DIRECTORY_ENTRY_DELAY_IMPORT', []):
        k = e.dll.decode().lower()
        if k in da:
            if k not in kennt: kennt[k] = {s.name.decode() for s in lade(da[k]).DIRECTORY_ENTRY_EXPORT.symbols if s.name}; offen.append(da[k])
            fehler += [f'{f}: {i.name.decode()} fehlt in {k}' for i in e.imports if i.name and i.name.decode() not in kennt[k]]
        elif k.removesuffix('.dll') not in WIN and not k.startswith('api-ms-win-'): fehler.append(f'{f} braucht {k}, nicht im Paket')
for k in ('opencvwrapper.dll', 'projectm-4.dll'):   # keine Attrappen ausliefern
    if z.getinfo(echt[da[k]]).file_size < 200_000: fehler.append(f'{k} ist nur eine Attrappe')
for o in ('avatars', 'covers', 'fonts', 'languages', 'plugins', 'resources', 'sounds', 'themes', 'visuals'):
    if not any(n.startswith(o + '/') for n in namen): fehler.append(f'Ordner {o} fehlt')
for d in ('plugins/usdx_phone/usdx_phone.exe', 'plugins/usdx_phone/usdx_phone.apk', 'plugins/usdx_phone/abgleich.wav', 'themes/Rampenlicht.ini', 'Bedienung.md', 'usdx_phone-Firewall.cmd'):
    if d not in namen: fehler.append(f'{d} fehlt')
fehler += [f'persönliche Daten im Paket: {n}' for n in namen if n.lower() in ('config.ini', 'error.log') or n.lower().endswith('.db') or n.startswith('plugins/usdx_phone/data/') or (n.startswith('songs/') and n not in ('songs/', 'songs/Hinweis.txt')) or n.endswith('.keystore')]
print(len(namen), 'Dateien,', len(kennt), 'DLLs'); print('\n'.join(fehler) or 'Paket vollständig'); sys.exit(bool(fehler))
