#!/usr/bin/env python3
"""
Servidor de anotacion para karaoke con UltraStar Deluxe (version parcheada).

- La gente escanea el QR, pone su nombre y elige tema desde el celu.
- La pantalla /tv muestra el QR, quien canta, la cola y el ranking de la noche.
- El panel /host (con PIN) permite reordenar, sacar, pausar y saltear.
- Se comunica con USDX por archivos en la carpeta "karaoke" de USDX:
    next.txt    -> el servidor lo escribe con el proximo tema
    playing.txt -> USDX lo crea al tomar el tema
    result.txt  -> USDX lo escribe al terminar con el puntaje

Solo usa la libreria estandar de Python 3.8+. Arranque:  python server.py
"""

import gzip
import hashlib
import json
import os
import re
import socket
import sys
import threading
import time
import urllib.parse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

HERE = os.path.dirname(os.path.abspath(__file__))
STATIC = os.path.join(HERE, "static")
CONFIG_FILE = os.path.join(HERE, "config.json")

DEFAULT_CONFIG = {
    # Carpeta donde esta ultrastardx.exe. Vacio = la carpeta de arriba de esta.
    "usdx_dir": "",
    # Carpetas de canciones extra (ademas de <usdx_dir>/songs)
    "song_dirs": [],
    "port": 8000,
    # PIN del panel del anfitrion (/host)
    "host_pin": "1234",
    # Cuantos temas puede tener anotados a la vez cada persona
    "max_per_person": 1,
    # URL que va en el QR. Vacio = se detecta la IP de la PC en la red local.
    "public_url": "",
    # Arrancar con la cola en automatico
    "auto": True,
    # Duracion que se asume (segundos) cuando no se puede calcular la de un tema
    "default_duration": 210,
    # Segundos de pausa entre que termina un cantante y se le manda el proximo tema a USDX.
    # Durante la pausa la TV muestra la pantalla de "resultado + quien sigue". Se cambia desde /host.
    "intermission": 20,
    # Cuanto queda la pantalla de resultado si no hay nadie mas en la cola (segundos)
    "result_screen_seconds": 20,
    # Tiempos fijos de USDX (no cambiar salvo que se recompile el parche con otros valores)
    "usdx_score_seconds": 12,
    "usdx_start_delay": 6,
    # Calificaciones propias: [puntaje minimo, texto, emoji], de menor a mayor
    "ratings": [
        [0, "Desafinado nivel asado", "🔥"],
        [2010, "Le pusiste ganas", "😅"],
        [4010, "Cantante de ducha", "🚿"],
        [5010, "Ahí vamos", "👍"],
        [6010, "Promesa del barrio", "🌟"],
        [7510, "Para La Voz", "🎤"],
        [8510, "Estrella", "⭐"],
        [9510, "Leyenda", "👑"],
    ],
    # Wi-Fi de la fiesta: si pones el nombre de la red, la TV muestra un QR para conectarse.
    # wifi_security: "WPA" (lo normal), "WEP" o "nopass" (red abierta)
    "wifi_ssid": "",
    "wifi_password": "",
    "wifi_security": "WPA",
}


def load_config():
    cfg = dict(DEFAULT_CONFIG)
    if os.path.exists(CONFIG_FILE):
        with open(CONFIG_FILE, "r", encoding="utf-8-sig") as f:
            cfg.update(json.load(f))
    else:
        with open(CONFIG_FILE, "w", encoding="utf-8") as f:
            json.dump(DEFAULT_CONFIG, f, indent=2, ensure_ascii=False)
    # Ajustes extra por variable de entorno (los usa el simulador de pruebas)
    extra = os.environ.get("KARAOKE_CONFIG_OVERRIDES")
    if extra:
        cfg.update(json.loads(extra))
    if not cfg["usdx_dir"]:
        cfg["usdx_dir"] = os.path.dirname(HERE)
    return cfg


CFG = load_config()
USDX_DIR = os.path.abspath(CFG["usdx_dir"])
KDIR = os.path.abspath(CFG.get("queue_dir") or os.path.join(USDX_DIR, "karaoke"))
STATE_FILE = os.path.join(KDIR, "state.json")
os.makedirs(KDIR, exist_ok=True)

LOCK = threading.RLock()


# --------------------------------------------------------------------------
# Canciones
# --------------------------------------------------------------------------

SONGS = {}        # id -> dict
SONG_LIST = []    # lista ordenada para el front
SONG_JSON_GZ = b""


def read_text(path):
    with open(path, "rb") as f:
        raw = f.read()
    for enc in ("utf-8-sig", "cp1252", "latin-1"):
        try:
            return raw.decode(enc)
        except UnicodeDecodeError:
            pass
    return raw.decode("utf-8", "replace")


def _num(v, default=0.0):
    try:
        return float(str(v).strip().replace(",", "."))
    except (TypeError, ValueError):
        return default


def song_duration(head, last_beat):
    """Duracion aproximada en segundos: #END si existe, si no el final de la ultima nota."""
    start = _num(head.get("START"), 0.0)             # segundos
    if head.get("END"):
        end = _num(head.get("END"), 0.0) / 1000.0     # milisegundos
        if end > 0:
            return max(0, int(end - start))
    bpm = _num(head.get("BPM"), 0.0)
    if bpm <= 0 or last_beat <= 0:
        return None
    gap = _num(head.get("GAP"), 0.0) / 1000.0
    return max(0, int(gap + last_beat * 60.0 / (bpm * 4.0) + 3 - start))


def parse_song(path):
    try:
        text = read_text(path)
    except OSError:
        return None
    head = {}
    duet = False
    last_beat = 0
    base = 0
    relative = False
    for line in text.splitlines():
        s = line.strip()
        if not s:
            continue
        c = s[0]
        if c == "#" and ":" in s:
            k, v = s[1:].split(":", 1)
            head[k.strip().upper()] = v.strip()
            if k.strip().upper() == "RELATIVE":
                relative = v.strip().upper() == "YES"
        elif c in ":*FRG":
            parts = s[1:].split()
            try:
                last_beat = max(last_beat, base + int(parts[0]) + int(parts[1]))
            except (IndexError, ValueError):
                pass
        elif c == "-" and relative:
            parts = s[1:].split()
            if len(parts) >= 2:
                try:
                    base += int(parts[1])
                except ValueError:
                    pass
        elif c == "P" and re.fullmatch(r"P\s*2", s):
            duet = True
        elif c == "E":
            break
    if "TITLE" not in head or "ARTIST" not in head:
        return None
    if "DUETSINGERP2" in head or "P2" in head:
        duet = True
    sid = hashlib.sha1(os.path.normcase(path).encode("utf-8")).hexdigest()[:12]
    cover = head.get("COVER", "")
    cover_path = os.path.join(os.path.dirname(path), cover) if cover else ""
    if not (cover_path and os.path.isfile(cover_path)):
        cover_path = ""
        for fn in os.listdir(os.path.dirname(path)):
            low = fn.lower()
            if low.endswith((".jpg", ".jpeg", ".png")) and ("[co]" in low or "cover" in low):
                cover_path = os.path.join(os.path.dirname(path), fn)
                break
    return {
        "id": sid,
        "artist": head["ARTIST"],
        "title": head["TITLE"],
        "lang": head.get("LANGUAGE", ""),
        "genre": head.get("GENRE", ""),
        "year": head.get("YEAR", ""),
        "duet": duet,
        "duration": song_duration(head, last_beat),
        "file": path,
        "cover": cover_path,
    }


def scan_songs():
    global SONGS, SONG_LIST, SONG_JSON_GZ
    dirs = [os.path.join(USDX_DIR, "songs")] + list(CFG.get("song_dirs", []))
    found = {}
    for d in dirs:
        if not os.path.isdir(d):
            continue
        for root, _dirs, files in os.walk(d):
            for fn in files:
                if fn.lower().endswith(".txt"):
                    s = parse_song(os.path.join(root, fn))
                    if s:
                        found[s["id"]] = s
    lst = sorted(found.values(), key=lambda s: (s["artist"].lower(), s["title"].lower()))
    public = [{k: s[k] for k in ("id", "artist", "title", "lang", "genre", "year", "duet")}
              | {"hasCover": bool(s["cover"]), "duration": s["duration"]} for s in lst]
    data = gzip.compress(json.dumps(public, ensure_ascii=False).encode("utf-8"))
    with LOCK:
        SONGS, SONG_LIST, SONG_JSON_GZ = found, public, data
    print(f"[canciones] {len(found)} temas encontrados en: {', '.join(dirs)}")


# --------------------------------------------------------------------------
# Estado de la cola
# --------------------------------------------------------------------------

STATE = {
    "next_id": 1,
    "queue": [],     # entradas esperando
    "current": None, # entrada enviada a USDX (phase: sent | playing)
    "history": [],   # entradas terminadas con puntaje
    "auto": bool(CFG.get("auto", True)),
    "open": True,    # False = "karaoke sin iniciar": se ven temas y favoritos, no hay anotacion
    "intermission": None,  # None = usar config
    "pause": None,   # pausa entre cantantes: {"result_id", "since", "hold_until"}
}


def save_state():
    tmp = STATE_FILE + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(STATE, f, ensure_ascii=False)
    os.replace(tmp, STATE_FILE)


def load_state():
    if os.path.exists(STATE_FILE):
        try:
            with open(STATE_FILE, "r", encoding="utf-8") as f:
                saved = json.load(f)
            # solo lo que se usa hoy: los state.json viejos traen claves que ya no existen
            STATE.update({k: v for k, v in saved.items() if k in STATE})
        except (OSError, ValueError):
            pass


def norm(name):
    return " ".join(name.lower().split())


def active_entries():
    out = list(STATE["queue"])
    if STATE["current"]:
        out.append(STATE["current"])
    return out


def public_entry(e, with_token=False):
    s = SONGS.get(e["song_id"], {})
    d = {
        "id": e["id"],
        "names": e["names"],
        "song_id": e["song_id"],
        "artist": s.get("artist", e.get("artist", "?")),
        "title": s.get("title", e.get("title", "?")),
        "hasCover": bool(s.get("cover")),
        "duration": entry_duration(e),
    }
    for k in ("phase", "status", "scores"):
        if k in e:
            d[k] = e[k]
    if with_token:
        d["token"] = e.get("token", "")
    return d


def kfile(name):
    return os.path.join(KDIR, name)


def write_kv(name, pairs):
    tmp = kfile(name + ".tmp")
    with open(tmp, "w", encoding="utf-8", newline="\r\n") as f:
        for k, v in pairs:
            f.write(f"{k}={str(v).replace(chr(10), ' ').replace(chr(13), ' ')}\n")
    os.replace(tmp, kfile(name))


def read_kv(name):
    out = {}
    with open(kfile(name), "r", encoding="utf-8-sig", errors="replace") as f:
        for line in f:
            if "=" in line:
                k, v = line.rstrip("\r\n").split("=", 1)
                out[k.strip()] = v
    return out


def send_to_usdx(e):
    s = SONGS.get(e["song_id"])
    if not s:
        return False
    pairs = [("id", e["id"]), ("file", s["file"]), ("artist", s["artist"]),
             ("title", s["title"]), ("players", len(e["names"]))]
    for i, n in enumerate(e["names"], 1):
        pairs.append((f"name{i}", n))
    write_kv("next.txt", pairs)
    e["phase"] = "sent"
    e["sent_at"] = time.time()
    STATE["current"] = e
    print(f"[usdx] enviado #{e['id']}: {' y '.join(e['names'])} - {s['artist']} / {s['title']}")
    return True


def intermission_seconds():
    v = STATE.get("intermission")
    return int(v if v is not None else CFG.get("intermission", 20))


def stage_gap():
    """Segundos entre que termina un tema y empieza a sonar el siguiente."""
    usdx_back = int(CFG.get("usdx_score_seconds", 12)) + 1
    return max(intermission_seconds(), usdx_back) + int(CFG.get("usdx_start_delay", 6)) + 1


def rating_for(score, status="ok"):
    if status == "partial":
        return {"label": "Abandonó el escenario", "emoji": "🏃", "level": -1}
    best = None
    for i, (minimo, texto, emoji) in enumerate(CFG.get("ratings") or DEFAULT_CONFIG["ratings"]):
        if score >= minimo:
            best = {"label": texto, "emoji": emoji, "level": i}
    return best or {"label": "", "emoji": "", "level": 0}


def result_facts(h):
    """Datos para la pantalla de resultado."""
    pe = public_entry(h)
    score = max([sc["score"] for sc in h.get("scores", [])] or [0])
    name = h["names"][0] if h.get("names") else ""
    prev = [x for x in STATE["history"]
            if x is not h and x.get("ended", 0) < h.get("ended", 0) and x.get("status") in ("ok", "partial")
            and x.get("names") and norm(x["names"][0]) == norm(name)]
    prev_best = max([max([sc["score"] for sc in x.get("scores", [])] or [0]) for x in prev] or [0])
    board = leaderboard()
    pos = next((i + 1 for i, b in enumerate(board) if norm(b["name"]) == norm(name) and b["score"] == score), None)
    return {
        "id": h["id"], "name": name, "names": h.get("names", []),
        "title": pe["title"], "artist": pe["artist"], "song_id": h["song_id"], "hasCover": pe["hasCover"],
        "score": score, "status": h.get("status", "ok"),
        "rating": rating_for(score, h.get("status", "ok")),
        "times": len(prev) + 1,
        "prevBest": prev_best if prev else None,
        "position": pos,
        "isLeader": pos == 1,
    }


def tick():
    """Sincroniza con USDX. Corre cada segundo."""
    with LOCK:
        changed = False
        cur = STATE["current"]

        if os.path.exists(kfile("result.txt")):
            try:
                r = read_kv("result.txt")
            except OSError:
                r = None
            if r is not None:
                os.remove(kfile("result.txt"))
                rid = int(r.get("id", "0") or 0)
                scores = []
                for i in range(1, int(r.get("players", "0") or 0) + 1):
                    scores.append({"name": r.get(f"name{i}", ""),
                                   "score": int(r.get(f"score{i}", "0") or 0)})
                if cur and cur["id"] == rid:
                    cur = dict(cur)
                    cur["status"] = r.get("status", "ok")
                    cur["scores"] = scores
                    cur["ended"] = time.time()
                    cur.pop("phase", None)
                    STATE["history"].append(cur)
                    STATE["current"] = None
                    if cur["status"] in ("ok", "partial"):
                        now = time.time()
                        STATE["pause"] = {"result_id": rid, "since": now,
                                          "hold_until": now + intermission_seconds()}
                    print(f"[usdx] terminado #{rid} ({cur['status']}): {scores}")
                    changed = True
                cur = STATE["current"]

        if cur and cur.get("phase") == "sent" and os.path.exists(kfile("playing.txt")) \
                and not os.path.exists(kfile("next.txt")):
            cur["phase"] = "playing"
            cur["playing_at"] = time.time()
            STATE["pause"] = None
            changed = True

        pause = STATE.get("pause")
        if pause and STATE["current"] is None and not STATE["queue"] \
                and time.time() > pause["since"] + int(CFG.get("result_screen_seconds", 20)):
            STATE["pause"] = None
            changed = True
        holding = bool(pause) and time.time() < pause.get("hold_until", 0)

        if (cur is None and STATE["auto"] and STATE["open"] and STATE["queue"] and not holding
                and not os.path.exists(kfile("next.txt"))
                and not os.path.exists(kfile("playing.txt"))):
            while STATE["queue"]:
                e = STATE["queue"].pop(0)
                if send_to_usdx(e):
                    break
            changed = True

        if changed:
            save_state()


def tick_loop():
    while True:
        try:
            tick()
        except Exception as ex:  # no matar el loop por un error
            print("[error tick]", ex)
        time.sleep(1)


def leaderboard():
    best = {}
    for h in STATE["history"]:
        if h.get("status") not in ("ok", "partial"):
            continue
        for sc in h.get("scores", []):
            n = sc["name"]
            if not n or sc["score"] <= 0 or n.startswith("Jugador "):
                continue
            if sc["score"] > best.get(norm(n), {"score": -1})["score"]:
                pe = public_entry(h)
                best[norm(n)] = {"name": n, "score": sc["score"], "title": pe["title"], "artist": pe["artist"]}
    return sorted(best.values(), key=lambda x: -x["score"])[:10]


def entry_duration(e):
    if CFG.get("sim_song_seconds"):  # simulador: todos los temas duran lo mismo
        return int(CFG["sim_song_seconds"])
    s = SONGS.get(e["song_id"], {})
    d = s.get("duration")
    return int(d) if d else int(CFG.get("default_duration", 210))


def current_remaining():
    """Segundos hasta que el escenario quede libre para el proximo (0 si esta libre)."""
    cur = STATE["current"]
    if not cur:
        return 0
    overhead = stage_gap()
    dur = entry_duration(cur)
    if cur.get("phase") == "playing" and cur.get("playing_at"):
        elapsed = time.time() - cur["playing_at"]
        return max(0, int(dur + overhead - elapsed))
    return dur + overhead


def pause_view():
    """Pantalla entre cantantes: resultado del que termino + quien sigue + cuenta regresiva."""
    p = STATE.get("pause")
    if not p:
        return None
    h = next((x for x in reversed(STATE["history"]) if x["id"] == p["result_id"]), None)
    if not h:
        return None
    now = time.time()
    usdx_back = p["since"] + int(CFG.get("usdx_score_seconds", 12)) + 1
    start_delay = int(CFG.get("usdx_start_delay", 6)) + 1
    cur = STATE["current"]
    nxt = None
    starts_in = None
    if cur:  # ya se le mando a USDX, esperando que arranque
        nxt = public_entry(cur)
        starts_in = max(0, int(max(cur.get("sent_at", now), usdx_back) + start_delay - now))
    elif STATE["queue"]:
        nxt = public_entry(STATE["queue"][0])
        if STATE["auto"] and STATE["open"]:
            starts_in = max(0, int(max(p["hold_until"], usdx_back, now) + start_delay - now))
    return {"result": result_facts(h), "next": nxt, "startsIn": starts_in,
            "until": None if nxt else int(p["since"] + int(CFG.get("result_screen_seconds", 20)) - now)}


def snapshot(host=False):
    with LOCK:
        overhead = stage_gap()
        queue = []
        eta = current_remaining()
        if STATE["current"] is None and STATE.get("pause") and STATE["queue"]:
            pv = pause_view()
            eta = (pv or {}).get("startsIn") or 0
        for e in STATE["queue"]:
            pe = public_entry(e, host)
            pe["eta"] = eta
            queue.append(pe)
            eta += pe["duration"] + overhead
        cur = public_entry(STATE["current"], host) if STATE["current"] else None
        if cur:
            cur["remaining"] = current_remaining()
        return {
            "open": STATE["open"],
            "queue": queue,
            "current": cur,
            "recent": [public_entry(e) for e in STATE["history"][-6:]][::-1],
            "leaderboard": leaderboard(),
            "auto": STATE["auto"],
            "url": signup_url(),
            "maxPerPerson": CFG["max_per_person"],
            "songCount": len(SONG_LIST),
            "isHost": host,
            "pause": pause_view(),
            "intermission": intermission_seconds(),
            "wifi": ({"ssid": CFG["wifi_ssid"], "password": CFG.get("wifi_password", ""),
                      "security": CFG.get("wifi_security", "WPA") or "WPA"}
                     if CFG.get("wifi_ssid") else None),
        }


def local_ip():
    try:
        s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
        s.connect(("10.255.255.255", 1))
        ip = s.getsockname()[0]
        s.close()
        return ip
    except OSError:
        return "127.0.0.1"


def signup_url():
    return CFG["public_url"] or f"http://{local_ip()}:{CFG['port']}/"


# --------------------------------------------------------------------------
# Acciones
# --------------------------------------------------------------------------

class Err(Exception):
    pass


def clean_name(n):
    n = " ".join(str(n or "").split())[:24]
    return n


def do_signup(body):
    name = clean_name(body.get("name"))
    sid = str(body.get("song_id", ""))
    token = str(body.get("token", ""))[:64]
    if not name:
        raise Err("Poné tu nombre")
    if sid not in SONGS:
        raise Err("No encontré ese tema")
    with LOCK:
        if not STATE["open"] and token != "host":
            raise Err("El karaoke todavía no empezó. Guardalo en favoritos y anotate cuando arranque.")
        mine = [e for e in active_entries() if norm(name) in [norm(n) for n in e["names"][:1]]]
        if len(mine) >= CFG["max_per_person"]:
            raise Err("Ya estás anotado/a. Cuando cantes, te podés volver a anotar.")
        # un solo cantante por anotacion (un microfono); los duos los canta una persona
        names = [name]
        e = {"id": STATE["next_id"], "song_id": sid, "names": names,
             "token": token, "created": time.time()}
        STATE["next_id"] += 1
        STATE["queue"].append(e)
        save_state()
        return {"ok": True, "entry": public_entry(e), "position": len(STATE["queue"])}


def do_cancel(body):
    eid = int(body.get("id", 0))
    token = str(body.get("token", ""))
    with LOCK:
        for e in STATE["queue"]:
            if e["id"] == eid and token and e.get("token") == token:
                STATE["queue"].remove(e)
                save_state()
                return {"ok": True}
    raise Err("No se pudo cancelar")


def find_index(eid):
    for i, e in enumerate(STATE["queue"]):
        if e["id"] == eid:
            return i
    raise Err("No está en la cola")


def do_host(action, body):
    with LOCK:
        eid = int(body.get("id", 0) or 0)
        q = STATE["queue"]
        if action == "remove":
            q.pop(find_index(eid))
        elif action == "up":
            i = find_index(eid)
            if i > 0:
                q[i - 1], q[i] = q[i], q[i - 1]
        elif action == "down":
            i = find_index(eid)
            if i < len(q) - 1:
                q[i + 1], q[i] = q[i], q[i + 1]
        elif action == "top":
            q.insert(0, q.pop(find_index(eid)))
        elif action == "auto":
            STATE["auto"] = bool(body.get("value"))
        elif action == "open":
            STATE["open"] = bool(body.get("value"))
        elif action == "send_now":
            # manda ya el primero aunque la cola este en pausa o en la espera entre cantantes
            if STATE["current"]:
                raise Err("Ya hay un tema en curso")
            if not q:
                raise Err("La cola está vacía")
            if STATE.get("pause"):
                STATE["pause"]["hold_until"] = time.time()
            send_to_usdx(q.pop(0))
        elif action == "intermission":
            v = int(body.get("value", 20))
            if not 0 <= v <= 600:
                raise Err("Poné entre 0 y 600 segundos")
            STATE["intermission"] = v
            if STATE.get("pause"):
                STATE["pause"]["hold_until"] = STATE["pause"]["since"] + v
        elif action == "skip_pause":
            if STATE.get("pause"):
                STATE["pause"]["hold_until"] = time.time()
                if not q and not STATE["current"]:
                    STATE["pause"] = None
        elif action == "unsend":
            # devuelve a la cola un tema que USDX todavia no tomo
            cur = STATE["current"]
            if not cur:
                raise Err("No hay nada enviado")
            if os.path.exists(kfile("next.txt")):
                os.remove(kfile("next.txt"))
                cur.pop("phase", None)
                q.insert(0, cur)
                STATE["current"] = None
            else:
                raise Err("USDX ya lo tomó: cortalo con Escape en USDX")
        elif action == "release":
            # destrabar si USDX se cerro a mitad de un tema
            for f in ("next.txt", "playing.txt"):
                if os.path.exists(kfile(f)):
                    os.remove(kfile(f))
            STATE["current"] = None
        elif action == "add":
            return do_signup(dict(body, token="host"))
        elif action == "rescan":
            scan_songs()
        elif action == "clear_history":
            STATE["history"] = []
        else:
            raise Err("Acción desconocida")
        save_state()
        return {"ok": True}


# --------------------------------------------------------------------------
# HTTP
# --------------------------------------------------------------------------

MIME = {".html": "text/html; charset=utf-8", ".js": "application/javascript; charset=utf-8",
        ".css": "text/css; charset=utf-8", ".png": "image/png", ".jpg": "image/jpeg",
        ".jpeg": "image/jpeg", ".svg": "image/svg+xml"}


class Handler(BaseHTTPRequestHandler):
    server_version = "KaraokeQueue/1.0"

    def log_message(self, fmt, *args):
        pass

    def send(self, code, data, ctype="application/json; charset=utf-8", gz=False, cache=None):
        if isinstance(data, (dict, list)):
            data = json.dumps(data, ensure_ascii=False).encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", ctype)
        if gz:
            self.send_header("Content-Encoding", "gzip")
        self.send_header("Cache-Control", cache or "no-store")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def body(self):
        n = int(self.headers.get("Content-Length", 0) or 0)
        if n > 100_000:
            raise Err("Pedido demasiado grande")
        raw = self.rfile.read(n) if n else b"{}"
        try:
            return json.loads(raw.decode("utf-8"))
        except ValueError:
            raise Err("JSON inválido")

    def static(self, name):
        path = os.path.join(STATIC, name)
        if not os.path.isfile(path):
            return self.send(404, {"error": "no existe"})
        with open(path, "rb") as f:
            self.send(200, f.read(), MIME.get(os.path.splitext(name)[1], "application/octet-stream"))

    def is_host(self):
        return self.headers.get("X-Pin", "") == str(CFG["host_pin"])

    def do_GET(self):
        u = urllib.parse.urlparse(self.path)
        p = u.path
        if p in ("/", "/index.html"):
            return self.static("index.html")
        if p == "/tv":
            return self.static("tv.html")
        if p == "/host":
            return self.static("host.html")
        if p in ("/qrcode.js", "/app.css"):
            return self.static(p[1:])
        if p == "/api/songs":
            with LOCK:
                data = SONG_JSON_GZ
            if "gzip" in self.headers.get("Accept-Encoding", ""):
                return self.send(200, data, gz=True, cache="max-age=60")
            return self.send(200, gzip.decompress(data), cache="max-age=60")
        if p == "/api/state":
            host = self.is_host()
            return self.send(200, snapshot(host))
        if p.startswith("/cover/"):
            s = SONGS.get(p[7:])
            if s and s["cover"] and os.path.isfile(s["cover"]):
                with open(s["cover"], "rb") as f:
                    return self.send(200, f.read(), MIME.get(os.path.splitext(s["cover"])[1].lower(),
                                                              "image/jpeg"), cache="max-age=86400")
            return self.send(404, {"error": "sin tapa"})
        self.send(404, {"error": "no existe"})

    def do_POST(self):
        p = urllib.parse.urlparse(self.path).path
        try:
            b = self.body()
            if p == "/api/signup":
                return self.send(200, do_signup(b))
            if p == "/api/cancel":
                return self.send(200, do_cancel(b))
            if p.startswith("/api/host/"):
                if not self.is_host():
                    return self.send(403, {"error": "PIN incorrecto"})
                return self.send(200, do_host(p[10:], b))
            self.send(404, {"error": "no existe"})
        except Err as ex:
            self.send(400, {"error": str(ex)})


def main():
    load_state()
    # al arrancar: si quedo un tema "enviado" que USDX nunca tomo, devolverlo a la cola
    with LOCK:
        cur = STATE["current"]
        if cur and not os.path.exists(kfile("next.txt")) and not os.path.exists(kfile("playing.txt")):
            cur.pop("phase", None)
            STATE["queue"].insert(0, cur)
            STATE["current"] = None
    scan_songs()
    threading.Thread(target=tick_loop, daemon=True).start()
    srv = ThreadingHTTPServer(("0.0.0.0", int(CFG["port"])), Handler)
    print()
    print("  Karaoke listo")
    print(f"  Carpeta USDX : {USDX_DIR}")
    print(f"  Cola         : {KDIR}")
    print(f"  Anotarse     : {signup_url()}")
    print(f"  Pantalla TV  : {signup_url()}tv")
    print(f"  Anfitrion    : {signup_url()}host   (PIN {CFG['host_pin']})")
    print()
    try:
        srv.serve_forever()
    except KeyboardInterrupt:
        pass


if __name__ == "__main__":
    if sys.version_info < (3, 9):
        print("Necesitás Python 3.9 o más nuevo")
        sys.exit(1)
    main()
