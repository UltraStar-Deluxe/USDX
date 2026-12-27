#!/usr/bin/env python3
"""
Simulador de una noche de karaoke, para probar la TV, el celu y el panel sin cantar.

- Levanta un servidor de PRUEBA aparte (puerto 8001 por defecto) con su propia cola y
  su propio ranking, en la carpeta "prueba". La noche real y USDX no se tocan.
- Hace de USDX: toma cada tema, "lo canta" en silencio unos segundos y devuelve un puntaje.
- Inventa invitados que se anotan, cantan bien, mal, cortan temas y se vuelven a anotar.

Uso:  python simular_noche.py                (valores por defecto)
      python simular_noche.py --cancion 15 --pausa 8 --temas 12 --lobby 20

La TV de prueba queda en  http://<ip>:8001/tv  y el panel en  /host  con el mismo PIN.
Para cortar: Ctrl+C.
"""

import argparse
import json
import os
import random
import shutil
import subprocess
import sys
import time
import urllib.error
import urllib.request

HERE = os.path.dirname(os.path.abspath(__file__))

NOMBRES = ["Juan", "Caro", "Sofi", "Martín", "Lu", "Nico", "Pedro", "Flor", "Tomi", "Agus",
           "Vale", "Fede", "Mica", "Santi", "Belu", "Rami", "Cami", "Lucho", "Pau", "Gonza"]


def log(msg):
    print(time.strftime("%H:%M:%S"), msg, flush=True)


class Prueba:
    def __init__(self, a):
        self.a = a
        self.base = f"http://127.0.0.1:{a.puerto}"
        self.dir = os.path.join(HERE, "prueba")
        with open(os.path.join(HERE, "config.json"), encoding="utf-8-sig") as f:
            self.cfg = json.load(f)
        self.pin = str(self.cfg.get("host_pin", "1234"))
        # cada invitado tiene su "nivel": algunos cantan bien, otros son un desastre
        self.invitados = {n: random.choice([2500, 4500, 6000, 7000, 8000, 9000])
                          for n in random.sample(NOMBRES, a.personas)}
        self.anotados = 0
        self.proc = None

    # ---------- servidor de prueba ----------
    def arrancar_servidor(self):
        if not self.a.continuar and os.path.isdir(self.dir):
            shutil.rmtree(self.dir)
        os.makedirs(self.dir, exist_ok=True)
        overrides = {
            "port": self.a.puerto, "queue_dir": self.dir, "intermission": self.a.pausa,
            "usdx_score_seconds": 2, "usdx_start_delay": 2, "result_screen_seconds": self.a.pausa,
            "sim_song_seconds": self.a.cancion, "auto": True,
        }
        env = dict(os.environ, KARAOKE_CONFIG_OVERRIDES=json.dumps(overrides))
        self.proc = subprocess.Popen([sys.executable, os.path.join(HERE, "server.py")], env=env, cwd=HERE)
        for _ in range(60):
            try:
                self.get("/api/state")
                return
            except OSError:
                time.sleep(0.5)
        raise SystemExit("No arrancó el servidor de prueba (¿el puerto está ocupado?)")

    def get(self, path):
        with urllib.request.urlopen(self.base + path, timeout=10) as r:
            return json.loads(r.read().decode("utf-8"))

    def post(self, path, body, host=False):
        req = urllib.request.Request(self.base + path, data=json.dumps(body).encode("utf-8"),
                                     headers={"Content-Type": "application/json", **({"X-Pin": self.pin} if host else {})})
        try:
            with urllib.request.urlopen(req, timeout=10) as r:
                return json.loads(r.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            return json.loads(e.read().decode("utf-8"))

    # ---------- invitados ----------
    def anotar(self, canciones):
        st = self.get("/api/state")
        ocupados = {e["names"][0] for e in st["queue"]} | ({st["current"]["names"][0]} if st["current"] else set())
        libres = [n for n in self.invitados if n not in ocupados]
        if not libres:
            return
        n = random.choice(libres)
        s = random.choice(canciones)
        r = self.post("/api/signup", {"name": n, "song_id": s["id"], "token": "sim-" + n})
        if r.get("ok"):
            self.anotados += 1
            log(f"📝 {n} se anota: {s['title']} — {s['artist']}")

    # ---------- USDX falso ----------
    def kfile(self, name):
        return os.path.join(self.dir, name)

    def usdx(self):
        """Si hay next.txt lo 'canta'. Devuelve True si cantó algo."""
        nxt = self.kfile("next.txt")
        if not os.path.exists(nxt):
            return False
        with open(nxt, encoding="utf-8") as f:
            kv = dict(l.rstrip("\r\n").split("=", 1) for l in f if "=" in l)
        time.sleep(2)                                   # cuenta regresiva de USDX
        os.replace(nxt, self.kfile("playing.txt"))
        name = kv.get("name1", "?")
        log(f"🎤 USDX: canta {name} — {kv.get('title')} ({self.a.cancion} s, en silencio)")
        cortado = random.random() < self.a.cortes
        time.sleep(self.a.cancion * (random.uniform(0.3, 0.7) if cortado else 1))
        nivel = self.invitados.get(name, 6000)
        puntaje = max(0, min(10000, int(random.gauss(nivel, 1200))))
        if cortado:
            puntaje = int(puntaje * random.uniform(0.2, 0.5))
        with open(self.kfile("result.txt"), "w", encoding="utf-8", newline="\r\n") as f:
            f.write(f"id={kv.get('id')}\nstatus={'partial' if cortado else 'ok'}\nplayers=1\n"
                    f"name1={name}\nscore1={puntaje}\n")
        try:
            os.remove(self.kfile("playing.txt"))
        except OSError:
            pass
        log(f"🏁 USDX: {name} {'cortó el tema' if cortado else 'terminó'} con {puntaje} puntos")
        return True

    def correr(self):
        self.arrancar_servidor()
        canciones = self.get("/api/songs")
        if not canciones:
            raise SystemExit("El servidor de prueba no encontró canciones (revisá usdx_dir / song_dirs en config.json)")
        ip = self.get("/api/state")["url"].rsplit(":", 1)[0]
        print()
        log(f"Servidor de PRUEBA en {ip}:{self.a.puerto}  (TV: {ip}:{self.a.puerto}/tv)")
        log(f"Invitados: {', '.join(f'{n} (nivel {v})' for n, v in self.invitados.items())}")
        print()
        if self.a.lobby:
            self.post("/api/host/open", {"value": False}, host=True)
            log(f"⏳ Karaoke 'sin iniciar' durante {self.a.lobby} s")
            time.sleep(self.a.lobby)
        self.post("/api/host/open", {"value": True}, host=True)
        log("🎉 Karaoke abierto")
        for _ in range(min(3, self.a.temas)):
            self.anotar(canciones)
            time.sleep(1)
        cantados = 0
        while cantados < self.a.temas:
            if self.usdx():
                cantados += 1
                # mientras tanto se anota gente nueva o repite alguien
                if self.anotados < self.a.temas and random.random() < 0.8:
                    self.anotar(canciones)
            else:
                st = self.get("/api/state")
                if not st["queue"] and not st["current"] and self.anotados < self.a.temas:
                    self.anotar(canciones)
                time.sleep(0.5)
        log(f"✅ Fin de la simulación: {cantados} temas. El servidor de prueba sigue prendido (Ctrl+C para cerrar).")
        self.proc.wait()


def main():
    ap = argparse.ArgumentParser(description="Simula una noche de karaoke sin cantar ni abrir USDX")
    ap.add_argument("--puerto", type=int, default=8001, help="puerto del servidor de prueba (8001)")
    ap.add_argument("--cancion", type=int, default=20, help="segundos que dura cada tema simulado (20)")
    ap.add_argument("--pausa", type=int, default=10, help="pausa entre cantantes en segundos (10)")
    ap.add_argument("--temas", type=int, default=10, help="cuántos temas cantar en total (10)")
    ap.add_argument("--personas", type=int, default=6, help="cuántos invitados inventar (6)")
    ap.add_argument("--cortes", type=float, default=0.12, help="probabilidad de cortar un tema (0.12)")
    ap.add_argument("--lobby", type=int, default=0, help="segundos en modo 'sin iniciar' antes de abrir (0)")
    ap.add_argument("--continuar", action="store_true", help="no borrar la noche de prueba anterior")
    a = ap.parse_args()
    a.personas = max(1, min(a.personas, len(NOMBRES)))
    p = Prueba(a)
    try:
        p.correr()
    except KeyboardInterrupt:
        pass
    finally:
        if p.proc:
            p.proc.terminate()


if __name__ == "__main__":
    main()
