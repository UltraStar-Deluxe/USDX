"""Erzeugt ein Prueflied (Töne = Noten der TXT) und den Prüfton abgleich.wav."""
import sys, wave, numpy as np
from pathlib import Path
R = 44100

def wav(pfad, x, rate=R):
    with wave.open(str(pfad), 'wb') as w:
        w.setnchannels(1); w.setsampwidth(2); w.setframerate(rate)
        w.writeframes((np.clip(x, -1, 1) * 32767).astype('<i2').tobytes())

def pruefton(pfad):
    t = np.arange(int(R * 0.06)) / R
    x = np.sin(2 * np.pi * (1500 * t + 4500 / (2 * 0.06) * t * t)) * (0.5 - 0.5 * np.cos(2 * np.pi * t / 0.06))
    wav(pfad, np.concatenate([x * 0.8, np.zeros(R // 20)]))

def lied(ordner, titel='Prueflied', sekunden=60):
    ordner = Path(ordner); ordner.mkdir(parents=True, exist_ok=True)
    bpm, gap = 300, 2000            # ein Beat = 50 ms
    beat = 60 / (bpm * 4)
    rng = np.random.default_rng(3)
    x = np.zeros(int(R * (sekunden + 3)))
    zeilen, b = [], 0
    while b * beat < sekunden - 4:
        anfang = b
        for _ in range(5):
            laenge, ton = int(rng.integers(3, 8)), int(rng.integers(0, 12))
            zeilen.append(f': {b} {laenge} {ton} la ')
            f = 261.63 * 2 ** (ton / 12)
            a, e = int(R * (gap / 1000 + b * beat)), int(R * (gap / 1000 + (b + laenge) * beat))
            t = np.arange(e - a) / R
            h = np.minimum(1, np.minimum(t, t[::-1]) / 0.004)
            x[a:e] += h * sum(0.35 / k * np.sin(2 * np.pi * f * k * t) for k in range(1, 6))
            b += laenge + int(rng.integers(0, 2))
        zeilen.append(f'- {b + 1}'); b += 6
    zeilen.pop()
    wav(ordner / 'lied.wav', x * 0.6)
    (ordner / 'lied.txt').write_text(f'#TITLE:{titel}\n#ARTIST:Test\n#AUDIO:lied.wav\n#MP3:lied.wav\n#BPM:{bpm}\n#GAP:{gap}\n' + '\n'.join(zeilen) + '\nE\n')

if __name__ == '__main__':
    lied(sys.argv[1]); pruefton(sys.argv[2])
