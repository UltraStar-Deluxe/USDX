#!/usr/bin/env python3
"""Loopback-only local web launcher for UltraStar Deluxe."""

from __future__ import annotations

import json
import math
import mimetypes
import os
import re
import subprocess
import sys
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import parse_qs, quote, unquote, urlparse


ROOT = Path(__file__).resolve().parents[1]
PUBLIC_DIR = Path(__file__).resolve().parent / "public"
MAX_REQUEST_BYTES = 64 * 1024
MAX_SONG_TEXT_BYTES = 2 * 1024 * 1024
MAX_SONGS = 20_000
MAX_VISIBLE_WARNINGS = 25
PLAYERS = {"1", "2", "3", "4", "6"}
DIFFICULTIES = {"Easy", "Medium", "Hard"}
FULLSCREEN_MODES = {"Off", "On", "Borderless"}
MIC_BOOST_OPTIONS = {"Off", "+6dB", "+12dB", "+18dB"}
THRESHOLD_OPTIONS = {"5%", "10%", "15%", "20%", "25%", "30%", "40%", "60%"}
AUDIO_OUTPUT_BUFFER_OPTIONS = {"Auto", "256", "512", "1024", "2048", "4096", "8192", "16384", "32768", "65536"}
VOLUME_DEFAULTS = {
    "AudioVolume": 100,
    "VocalsVolume": 100,
    "SfxVolume": 100,
    "BackgroundMusicVolume": 40,
    "PreviewVolume": 30,
}
DEFAULT_PREVIEW_VOLUME = 0.65
IMAGE_EXTENSIONS = (".jpg", ".jpeg", ".png", ".webp")
VIDEO_EXTENSIONS = (".avi", ".divx", ".m2v", ".mkv", ".mov", ".mp4", ".mpeg", ".mpg", ".ts", ".webm", ".wmv")
AUDIO_EXTENSIONS = (".aac", ".aif", ".aiff", ".flac", ".m4a", ".mp3", ".oga", ".ogg", ".opus", ".wav")
PROCESS_LOCK = threading.Lock()
GAME_PROCESS: subprocess.Popen[bytes] | None = None
GAME_STATUS: dict[str, object] | None = None
ACTIVE_SONG_DIRECTORY: Path | None = None


class LauncherError(Exception):
    def __init__(self, status: int, message: str):
        super().__init__(message)
        self.status = status


def launcher_data_dir() -> Path:
    override = os.environ.get("USDX_LAUNCHER_HOME")
    if override:
        return Path(override).expanduser().resolve()
    if os.name == "nt":
        base = Path(os.environ.get("APPDATA", Path.home() / "AppData" / "Roaming"))
    elif sys.platform == "darwin":
        base = Path.home() / "Library" / "Application Support"
    else:
        base = Path(os.environ.get("XDG_CONFIG_HOME", Path.home() / ".config"))
    return base / "usdx-launcher"


def default_config_path() -> Path:
    portable = ROOT / "game" / "config.ini"
    if portable.is_file():
        return portable.resolve()
    if os.name == "nt":
        base = Path(os.environ.get("APPDATA", Path.home() / "AppData" / "Roaming"))
        return base / "ultrastardx" / "config.ini"
    if sys.platform == "darwin":
        return Path.home() / "Library" / "Application Support" / "UltraStar Deluxe" / "config.ini"
    return Path.home() / ".ultrastardx" / "config.ini"


def default_executable_path() -> Path:
    filename = "ultrastardx.exe" if os.name == "nt" else "ultrastardx"
    return ROOT / "game" / filename


def resolve_user_path(value: object, label: str) -> Path:
    if not isinstance(value, str) or not value.strip():
        raise LauncherError(400, f"{label} is required.")
    expanded = os.path.expandvars(os.path.expanduser(value.strip()))
    result = Path(expanded)
    if not result.is_absolute():
        result = ROOT / result
    return result.resolve()


def parse_ini(text: str) -> dict[str, dict[str, str]]:
    sections: dict[str, dict[str, str]] = {}
    section = ""
    for line in text.splitlines():
        stripped = line.strip()
        if not stripped or stripped.startswith((";", "#")):
            continue
        section_match = re.fullmatch(r"\[\s*(.*?)\s*\]", stripped)
        if section_match:
            section = section_match.group(1).casefold()
            sections.setdefault(section, {})
            continue
        if "=" not in line:
            continue
        key, value = line.split("=", 1)
        sections.setdefault(section, {})[key.strip().casefold()] = value.strip()
    return sections


def ini_value(sections: dict[str, dict[str, str]], section: str, key: str, default: str) -> str:
    return sections.get(section.casefold(), {}).get(key.casefold(), default)


def parse_config_integer(value: str, default: int) -> int:
    try:
        return int(value.strip())
    except ValueError:
        return default


def parse_config_volume(value: str, default: int) -> int:
    normalized = value.strip()
    if normalized.casefold() == "off":
        return 0
    if normalized.endswith("%"):
        normalized = normalized[:-1].strip()
    result = parse_config_integer(normalized, default)
    return min(max(result, 0), 100)


def input_device_configs(sections: dict[str, dict[str, str]]) -> list[dict[str, object]]:
    record = sections.get("record", {})
    devices: dict[int, dict[str, object]] = {}
    for key, name in record.items():
        match = re.fullmatch(r"devicename\[(\d+)\]", key, re.IGNORECASE)
        if match and int(match.group(1)) > 0:
            device_index = int(match.group(1))
            latency_key = f"latency[{device_index}]"
            devices[device_index] = {
                "index": device_index,
                "name": name,
                "latency": parse_config_integer(record[latency_key], -1) if latency_key in record else None,
                "latencyPresent": latency_key in record,
                "channels": [],
            }

    for key, value in record.items():
        match = re.fullmatch(r"channel(\d+)\[(\d+)\]", key, re.IGNORECASE)
        if not match:
            continue
        channel_index, device_index = int(match.group(1)), int(match.group(2))
        if channel_index <= 0 or device_index not in devices:
            continue
        player_number = parse_config_integer(value, 0)
        channels = devices[device_index]["channels"]
        assert isinstance(channels, list)
        channels.append({
            "index": channel_index,
            "player": player_number if 0 <= player_number <= 12 else 0,
        })

    result = list(devices.values())
    for device in result:
        channels = device["channels"]
        assert isinstance(channels, list)
        channels.sort(key=lambda channel: int(channel["index"]))
    return sorted(result, key=lambda device: int(device["index"]))


def read_audio_settings(sections: dict[str, dict[str, str]]) -> dict[str, object]:
    sound = sections.get("sound", {})
    record = sections.get("record", {})
    mic_boost = record.get("micboost", "Off")
    threshold = record.get("threshold", "10%")
    output_buffer = sound.get("audiooutputbuffersize", "Auto")
    return {
        "micDelay": parse_config_integer(ini_value(sections, "Game", "MicDelay", "140"), 140),
        "avDelay": parse_config_integer(ini_value(sections, "Game", "AVDelay", "0"), 0),
        "micBoost": mic_boost if mic_boost in MIC_BOOST_OPTIONS else "Off",
        "threshold": threshold if threshold in THRESHOLD_OPTIONS else "10%",
        "audioOutputBufferSize": output_buffer if output_buffer in AUDIO_OUTPUT_BUFFER_OPTIONS else "Auto",
        "volumes": {
            key[0].lower() + key[1:]: parse_config_volume(sound.get(key.casefold(), ""), default)
            for key, default in VOLUME_DEFAULTS.items()
        },
        "devices": input_device_configs(sections),
    }


def audio_integer(value: object, label: str, minimum: int | None = None, maximum: int | None = None) -> int:
    if isinstance(value, bool):
        raise LauncherError(400, f"{label} must be an integer.")
    try:
        result = int(value)
    except (TypeError, ValueError) as error:
        raise LauncherError(400, f"{label} must be an integer.") from error
    if isinstance(value, float) and not value.is_integer():
        raise LauncherError(400, f"{label} must be an integer.")
    if minimum is not None and result < minimum:
        raise LauncherError(400, f"{label} must be at least {minimum}.")
    if maximum is not None and result > maximum:
        raise LauncherError(400, f"{label} must be at most {maximum}.")
    return result


def apply_audio_settings(text: str, payload: object) -> str:
    if payload is None:
        return text
    if not isinstance(payload, dict):
        raise LauncherError(400, "Audio settings payload must be an object.")

    sections = parse_ini(text)
    mic_delay = audio_integer(payload.get("micDelay", 140), "Mic delay", minimum=0)
    av_delay = audio_integer(payload.get("avDelay", 0), "AV delay")
    mic_boost = payload.get("micBoost", "Off")
    threshold = payload.get("threshold", "10%")
    output_buffer = payload.get("audioOutputBufferSize", "Auto")
    if (
        not isinstance(mic_boost, str)
        or mic_boost not in MIC_BOOST_OPTIONS
        or not isinstance(threshold, str)
        or threshold not in THRESHOLD_OPTIONS
    ):
        raise LauncherError(400, "Microphone settings are invalid.")
    if not isinstance(output_buffer, str) or output_buffer not in AUDIO_OUTPUT_BUFFER_OPTIONS:
        raise LauncherError(400, "Audio output buffer setting is invalid.")

    text = set_ini_value(text, "Game", "MicDelay", str(mic_delay))
    text = set_ini_value(text, "Game", "AVDelay", str(av_delay))
    text = set_ini_value(text, "Record", "MicBoost", str(mic_boost))
    text = set_ini_value(text, "Record", "Threshold", str(threshold))
    text = set_ini_value(text, "Sound", "AudioOutputBufferSize", str(output_buffer))

    volumes = payload.get("volumes", {})
    if not isinstance(volumes, dict):
        raise LauncherError(400, "Audio volumes payload must be an object.")
    volume_keys = {key[0].lower() + key[1:]: key for key in VOLUME_DEFAULTS}
    for field, config_key in volume_keys.items():
        if field in volumes:
            value = audio_integer(volumes[field], config_key, minimum=0, maximum=100)
            text = set_ini_value(text, "Sound", config_key, str(value))

    configured_devices = {int(device["index"]): device for device in input_device_configs(sections)}
    assignments = {
        device_index: {
            int(channel["index"]): int(channel["player"])
            for channel in device["channels"]
        }
        for device_index, device in configured_devices.items()
    }
    devices = payload.get("devices", [])
    if not isinstance(devices, list):
        raise LauncherError(400, "Input devices payload must be a list.")
    updated_devices: set[int] = set()
    for device in devices:
        if not isinstance(device, dict):
            raise LauncherError(400, "Input device settings must be objects.")
        device_index = audio_integer(device.get("index"), "Input device index", minimum=1)
        configured = configured_devices.get(device_index)
        if configured is None or device_index in updated_devices:
            raise LauncherError(400, "Input device is not present in the config.")
        updated_devices.add(device_index)

        if device.get("latency") is not None and configured["latencyPresent"]:
            latency = audio_integer(device["latency"], "Input device latency")
            text = set_ini_value(text, "Record", f"Latency[{device_index}]", str(latency))

        configured_channels = {
            int(channel["index"]): channel for channel in configured["channels"]
        }
        channels = device.get("channels", [])
        if not isinstance(channels, list):
            raise LauncherError(400, "Input channel settings must be a list.")
        updated_channels: set[int] = set()
        for channel in channels:
            if not isinstance(channel, dict):
                raise LauncherError(400, "Input channel settings must be objects.")
            channel_index = audio_integer(channel.get("index"), "Input channel index", minimum=1)
            player = audio_integer(channel.get("player"), "Assigned player", minimum=0, maximum=12)
            if channel_index not in configured_channels or channel_index in updated_channels:
                raise LauncherError(400, "Input channel is not present in the config.")
            updated_channels.add(channel_index)
            assignments[device_index][channel_index] = player
            text = set_ini_value(
                text,
                "Record",
                f"Channel{channel_index}[{device_index}]",
                str(player),
            )

    assigned_players: dict[int, tuple[int, int]] = {}
    for device_index, channels in assignments.items():
        for channel_index, player in channels.items():
            if player == 0:
                continue
            if player in assigned_players:
                raise LauncherError(
                    400,
                    f"Spieler {player} ist mehr als einem Mikrofonkanal zugewiesen.",
                )
            assigned_players[player] = (device_index, channel_index)
    return text


def input_device_status() -> dict[str, object]:
    state = get_state()
    settings = state["settings"]
    assert isinstance(settings, dict)
    audio = settings["audio"]
    assert isinstance(audio, dict)
    return {
        "devices": audio["devices"],
        "source": "config",
        "levelAvailable": False,
        "message": "Dieses Backend kann gespeicherte Mikrofonzuordnungen lesen, aber keine aktiven Geräte oder Live-Pegel erkennen.",
    }


def microphone_test_status(payload: object) -> dict[str, object]:
    if not isinstance(payload, dict):
        raise LauncherError(400, "Microphone test payload must be an object.")
    device_index = audio_integer(payload.get("deviceIndex"), "Input device index", minimum=1)
    channel_index = audio_integer(payload.get("channelIndex"), "Input channel index", minimum=1)
    devices = input_device_status()["devices"]
    assert isinstance(devices, list)
    device = next((item for item in devices if item["index"] == device_index), None)
    if device is None or not any(channel["index"] == channel_index for channel in device["channels"]):
        raise LauncherError(404, "Input device channel is not present in the saved config.")
    return {
        "supported": False,
        "running": False,
        "message": "Der Live-Mikrofontest ist im Python-Backend nicht verfügbar.",
    }


def window_focus_status() -> dict[str, object]:
    return {
        "supported": False,
        "focused": False,
        "message": "Das Python-Backend kann keine Browserfenster fokussieren.",
    }


def set_ini_value(text: str, section: str, key: str, value: str) -> str:
    newline = "\r\n" if "\r\n" in text else "\n"
    had_final_newline = not text or text.endswith(("\n", "\r"))
    lines = text.splitlines()
    section_pattern = re.compile(r"^\s*\[\s*" + re.escape(section) + r"\s*\]\s*$", re.IGNORECASE)
    key_pattern = re.compile(r"^\s*" + re.escape(key) + r"\s*=", re.IGNORECASE)
    start = next((i for i, line in enumerate(lines) if section_pattern.match(line)), -1)

    if start < 0:
        if lines and lines[-1].strip():
            lines.append("")
        lines.extend([f"[{section}]", f"{key}={value}"])
    else:
        end = next(
            (i for i in range(start + 1, len(lines)) if re.match(r"^\s*\[.*\]\s*$", lines[i])),
            len(lines),
        )
        matches = [i for i in range(start + 1, end) if key_pattern.match(lines[i])]
        if matches:
            for index in matches:
                lines[index] = f"{key}={value}"
        else:
            lines.insert(end, f"{key}={value}")

    return newline.join(lines) + (newline if had_final_newline else "")


def add_song_directory(text: str, directory: Path) -> str:
    sections = parse_ini(text)
    configured = sections.get("directories", {})
    used_indices: set[int] = set()
    target = os.path.normcase(os.path.normpath(str(directory)))

    for key, value in configured.items():
        match = re.fullmatch(r"songdir(\d*)", key, re.IGNORECASE)
        if not match:
            continue
        suffix = match.group(1)
        if suffix.isdigit():
            used_indices.add(int(suffix))
        existing = Path(os.path.expanduser(value))
        if not existing.is_absolute():
            existing = ROOT / existing
        if os.path.normcase(os.path.normpath(str(existing.resolve()))) == target:
            return text

    index = 1
    while index in used_indices:
        index += 1
    return set_ini_value(text, "Directories", f"SongDir{index}", str(directory))


def configured_song_directory(sections: dict[str, dict[str, str]]) -> str | None:
    directories = configured_song_directories(sections)
    for directory in directories:
        if directory["exists"]:
            return str(directory["path"])
    return str(directories[0]["path"]) if directories else None


def configured_song_directories(sections: dict[str, dict[str, str]]) -> list[dict[str, object]]:
    configured = sections.get("directories", {})
    entries: list[tuple[int, dict[str, object]]] = []
    for key, value in configured.items():
        match = re.fullmatch(r"songdir(\d*)", key, re.IGNORECASE)
        if match:
            suffix = match.group(1)
            candidate = Path(os.path.expandvars(os.path.expanduser(value)))
            if not candidate.is_absolute():
                candidate = ROOT / candidate
            try:
                path = candidate.resolve()
                exists = path.is_dir()
            except (OSError, RuntimeError):
                path = candidate
                exists = False
            entries.append((
                int(suffix) if suffix.isdigit() else 0,
                {
                    "key": f"SongDir{suffix}",
                    "value": value,
                    "path": str(path),
                    "exists": exists,
                },
            ))
    return [entry for _, entry in sorted(entries, key=lambda item: item[0])]


def parse_song_header(text: str) -> dict[str, str]:
    tags: dict[str, str] = {}
    for line in text.lstrip("\ufeff").splitlines():
        if not line.startswith("#"):
            break
        key, separator, value = line[1:].partition(":")
        if separator:
            tags[key.strip().upper()] = value.strip()
    return tags


def preview_start_seconds(tags: dict[str, str], contents: str) -> float | None:
    try:
        explicit_start = float(tags.get("PREVIEWSTART", ""))
    except ValueError:
        explicit_start = 0.0
    if math.isfinite(explicit_start) and explicit_start > 0:
        return explicit_start

    def time_from_beat(beat: int) -> float | None:
        try:
            bpm = float(tags.get("BPM", ""))
            gap = float(tags.get("GAP", "0"))
        except ValueError:
            return None
        if not math.isfinite(bpm) or bpm <= 0 or not math.isfinite(gap):
            return None
        seconds = gap / 1000 + beat * 60 / bpm
        return max(0.0, seconds) if math.isfinite(seconds) else None

    try:
        medley_start_beat = int(tags.get("MEDLEYSTARTBEAT", ""))
    except ValueError:
        medley_start_beat = None
    if medley_start_beat is not None:
        start = time_from_beat(medley_start_beat)
        if start is not None:
            return start

    if (
        tags.get("RELATIVE", "").casefold() == "yes"
        or tags.get("CALCMEDLEY", "").casefold() == "off"
    ):
        return None

    note_lines = [line for line in contents.splitlines() if line and line[0] in ":F*RGP"]
    if not note_lines or note_lines[0][0] == "P":
        return None

    lines: list[tuple[str, int | None]] = []
    sentence = ""
    first_beat: int | None = None
    has_notes = False
    for line in contents.splitlines():
        if line.startswith("-"):
            if has_notes:
                lines.append((sentence, first_beat))
            sentence = ""
            first_beat = None
            has_notes = False
            continue
        if not line or line[0] not in ":F*RG":
            continue
        match = re.match(r"^([:*FRG])\s+(-?\d+)\s+-?\d+\s+-?\d+(?:[ \t]+(.*))?$", line)
        if not match:
            continue
        note_type, beat_text, lyric = match.groups()
        beat = int(beat_text)
        if first_beat is None:
            first_beat = beat
        has_notes = True
        if note_type != "F":
            sentence += lyric or ""
    if has_notes:
        lines.append((sentence, first_beat))

    best_start = -1
    best_length = 0
    line_count = len(lines)
    for start in range(line_count - 1):
        for repeated_at in range(start + 1, line_count):
            if lines[start][0] != lines[repeated_at][0]:
                continue
            max_length = min(line_count - 1 - repeated_at, repeated_at - start - 1)
            end = 0
            for offset in range(1, max_length + 1):
                if lines[start + offset][0] == lines[repeated_at + offset][0]:
                    end = offset
                else:
                    break
            length = end + 1
            if length > best_length:
                best_start = start
                best_length = length

    if best_length <= 3 or best_start < 0:
        return None
    first_refrain_beat = lines[best_start][1]
    return time_from_beat(first_refrain_beat) if first_refrain_beat is not None else None


def read_preview_preferences(saved: dict[str, str]) -> dict[str, float | bool]:
    try:
        volume = float(saved.get("previewVolume", str(DEFAULT_PREVIEW_VOLUME)))
    except ValueError as error:
        raise LauncherError(500, "Stored preview volume is invalid.") from error
    if not math.isfinite(volume) or not 0 <= volume <= 1:
        raise LauncherError(500, "Stored preview volume is outside the supported range.")
    muted = saved.get("previewMuted", "false").casefold()
    if muted not in {"true", "false"}:
        raise LauncherError(500, "Stored preview mute setting is invalid.")
    return {"volume": volume, "muted": muted == "true"}


def validate_preview_preferences(payload: object, current: dict[str, float | bool]) -> dict[str, float | bool]:
    if payload is None:
        return current
    if not isinstance(payload, dict):
        raise LauncherError(400, "Preview settings must be an object.")
    volume = payload.get("volume", current["volume"])
    if isinstance(volume, bool):
        raise LauncherError(400, "Preview volume must be a number from 0 to 1.")
    try:
        numeric_volume = float(volume)
    except (TypeError, ValueError) as error:
        raise LauncherError(400, "Preview volume must be a number from 0 to 1.") from error
    if not math.isfinite(numeric_volume) or not 0 <= numeric_volume <= 1:
        raise LauncherError(400, "Preview volume must be a number from 0 to 1.")
    muted = payload.get("muted", current["muted"])
    if not isinstance(muted, bool):
        raise LauncherError(400, "Preview mute setting must be true or false.")
    return {"volume": numeric_volume, "muted": muted}


def path_is_within(root: Path, candidate: Path) -> bool:
    try:
        candidate.relative_to(root)
        return True
    except ValueError:
        return False


def find_song_cover(song_dir: Path, txt_file: Path, cover_tag: str) -> Path | None:
    candidates: list[Path] = []
    if cover_tag:
        explicit = Path(os.path.expanduser(cover_tag))
        candidates.append(explicit if explicit.is_absolute() else song_dir / explicit)
    for stem in ("cover", txt_file.stem):
        candidates.extend(song_dir / f"{stem}{extension}" for extension in IMAGE_EXTENSIONS)

    for candidate in candidates:
        try:
            resolved = candidate.resolve(strict=True)
            song_root = song_dir.resolve(strict=True)
            if resolved.is_file() and path_is_within(song_root, resolved):
                return resolved
        except (OSError, RuntimeError):
            continue
    return None


def find_song_video(song_dir: Path, video_tag: str) -> Path | None:
    if not video_tag:
        return None
    requested = Path(os.path.expanduser(video_tag))
    candidate = requested if requested.is_absolute() else song_dir / requested
    try:
        resolved = candidate.resolve(strict=True)
        song_root = song_dir.resolve(strict=True)
        if (
            resolved.is_file()
            and resolved.suffix.casefold() in VIDEO_EXTENSIONS
            and path_is_within(song_root, resolved)
        ):
            return resolved
    except (OSError, RuntimeError):
        pass
    return None


def find_song_audio(song_dir: Path, audio_tag: str) -> Path | None:
    if not audio_tag:
        return None
    requested = Path(os.path.expanduser(audio_tag))
    candidate = requested if requested.is_absolute() else song_dir / requested
    try:
        resolved = candidate.resolve(strict=True)
        song_root = song_dir.resolve(strict=True)
        if (
            resolved.is_file()
            and resolved.suffix.casefold() in AUDIO_EXTENSIONS
            and path_is_within(song_root, resolved)
        ):
            return resolved
    except (OSError, RuntimeError, ValueError):
        pass
    return None


def scan_songs(directory: Path) -> tuple[list[dict[str, str | float | None]], list[str]]:
    try:
        root = directory.resolve(strict=True)
    except OSError as error:
        raise LauncherError(400, "Song directory is not available.") from error
    if not root.is_dir():
        raise LauncherError(400, "Song path is not a directory.")

    songs: list[dict[str, str | float | None]] = []
    warnings: list[str] = []
    pending = [root]
    while pending:
        current = pending.pop()
        try:
            entries = sorted(os.scandir(current), key=lambda entry: entry.name.casefold())
        except OSError as error:
            warnings.append(f"Could not read {current}: {error}")
            continue

        for entry in entries:
            try:
                if entry.is_symlink():
                    continue
                if entry.is_dir(follow_symlinks=False):
                    pending.append(Path(entry.path))
                    continue
                if not entry.is_file(follow_symlinks=False) or Path(entry.name).suffix.casefold() != ".txt":
                    continue
                txt_file = Path(entry.path)
                if txt_file.stat().st_size > MAX_SONG_TEXT_BYTES:
                    warnings.append(f"Skipped oversized song file: {txt_file.relative_to(root)}")
                    continue
                contents = txt_file.read_text(encoding="utf-8-sig", errors="replace")
            except OSError as error:
                warnings.append(f"Could not read {entry.path}: {error}")
                continue

            tags = parse_song_header(contents)
            title = tags.get("TITLE") or txt_file.stem
            artist = tags.get("ARTIST") or "Unknown artist"
            cover = find_song_cover(txt_file.parent, txt_file, tags.get("COVER", ""))
            cover_relative = cover.relative_to(root).as_posix() if cover else None
            video = find_song_video(txt_file.parent, tags.get("VIDEO", ""))
            video_relative = video.relative_to(root).as_posix() if video else None
            audio_tag = tags.get("AUDIO", tags.get("MP3", ""))
            audio = find_song_audio(txt_file.parent, audio_tag)
            audio_relative = audio.relative_to(root).as_posix() if audio else None
            relative_file = txt_file.relative_to(root).as_posix()
            songs.append({
                "file": relative_file,
                "title": title,
                "artist": artist,
                "genre": tags.get("GENRE"),
                "year": tags.get("YEAR"),
                "bpm": tags.get("BPM"),
                "previewStart": preview_start_seconds(tags, contents),
                "cover": cover_relative,
                "video": video_relative,
                "audio": audio_relative,
            })
            if len(songs) > MAX_SONGS:
                raise LauncherError(413, f"Song library exceeds the {MAX_SONGS:,} file scan limit.")

    songs.sort(key=lambda song: (str(song["title"]).casefold(), str(song["artist"]).casefold()))
    return songs, warnings[:MAX_VISIBLE_WARNINGS]


def build_launch_args(config_file: Path, song_directory: Path, song_file: Path | None = None) -> list[str]:
    arguments = ["-configfile", str(config_file.resolve()), "-songpath", str(song_directory.resolve())]
    if song_file is not None:
        arguments.extend(["-song", str(song_file.resolve())])
    return arguments


def load_saved_state() -> dict[str, str]:
    state_file = launcher_data_dir() / "settings.json"
    try:
        value = json.loads(state_file.read_text(encoding="utf-8"))
    except FileNotFoundError:
        return {}
    except (OSError, json.JSONDecodeError) as error:
        raise LauncherError(500, f"Could not read launcher settings: {error}") from error
    if not isinstance(value, dict):
        raise LauncherError(500, "Launcher settings must contain a JSON object.")
    return {key: item for key, item in value.items() if isinstance(item, str)}


def read_config(path: Path) -> tuple[str, dict[str, dict[str, str]]]:
    try:
        text = path.read_text(encoding="utf-8-sig", errors="replace") if path.is_file() else ""
    except OSError as error:
        raise LauncherError(400, f"Could not read config file: {error}") from error
    return text, parse_ini(text)


def get_state() -> dict[str, object]:
    saved = load_saved_state()
    preview = read_preview_preferences(saved)
    config_file = resolve_user_path(saved.get("configFile", str(default_config_path())), "Config file")
    _, sections = read_config(config_file)
    config_song_dir = configured_song_directory(sections)
    song_directory = saved.get("songDirectory") or config_song_dir
    if not song_directory:
        song_directory = str(Path.home() / "Music" / "UltraStar Deluxe")
    song_directory = str(resolve_user_path(song_directory, "Song directory"))
    players = ini_value(sections, "Game", "Players", "1")
    difficulty = ini_value(sections, "Game", "Difficulty", "Medium")
    fullscreen = ini_value(sections, "Graphics", "FullScreen", "Borderless")
    with PROCESS_LOCK:
        process_status = GAME_STATUS.copy() if GAME_STATUS else None
    return {
        "settings": {
            "songDirectory": song_directory,
            "songDirectoryAvailable": Path(song_directory).is_dir(),
            "songDirectories": configured_song_directories(sections),
            "configFile": str(config_file),
            "executablePath": saved.get("executablePath", str(default_executable_path())),
            "players": players if players in PLAYERS else "1",
            "difficulty": difficulty if difficulty in DIFFICULTIES else "Medium",
            "fullscreen": fullscreen if fullscreen in FULLSCREEN_MODES else "Borderless",
            "audio": read_audio_settings(sections),
            "preview": preview,
            "autoExitAfterGame": saved.get("autoExitAfterGame", "false").casefold() == "true",
        },
        "gameProcess": process_status,
    }


def atomic_write(path: Path, contents: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_name(path.name + ".tmp")
    temporary.write_text(contents, encoding="utf-8", newline="")
    os.replace(temporary, path)


def save_settings(payload: object) -> dict[str, object]:
    if not isinstance(payload, dict):
        raise LauncherError(400, "Settings payload must be a JSON object.")
    preview = validate_preview_preferences(payload.get("preview"), read_preview_preferences(load_saved_state()))
    auto_exit_after_game = payload.get("autoExitAfterGame", False)
    if not isinstance(auto_exit_after_game, bool):
        raise LauncherError(400, "Auto-exit setting must be true or false.")

    song_directory = resolve_user_path(payload.get("songDirectory"), "Song directory")
    if not song_directory.is_dir():
        raise LauncherError(400, "Song directory does not exist or is not a directory.")
    config_file = resolve_user_path(payload.get("configFile"), "Config file")
    executable_value = payload.get("executablePath", "")
    if not isinstance(executable_value, str):
        raise LauncherError(400, "Executable path must be text.")
    executable_path = str(resolve_user_path(executable_value, "Executable path")) if executable_value.strip() else ""

    players = str(payload.get("players", "1"))
    difficulty = str(payload.get("difficulty", "Medium"))
    fullscreen = str(payload.get("fullscreen", "Borderless"))
    if players not in PLAYERS or difficulty not in DIFFICULTIES or fullscreen not in FULLSCREEN_MODES:
        raise LauncherError(400, "One or more game settings are invalid.")
    if config_file.exists() and not config_file.is_file():
        raise LauncherError(400, "Config path is not a file.")

    config_text, _ = read_config(config_file)
    config_text = add_song_directory(config_text, song_directory)
    config_text = set_ini_value(config_text, "Game", "Players", players)
    config_text = set_ini_value(config_text, "Game", "Difficulty", difficulty)
    config_text = set_ini_value(config_text, "Graphics", "FullScreen", fullscreen)
    config_text = apply_audio_settings(config_text, payload.get("audio"))
    try:
        atomic_write(config_file, config_text)
        state_file = launcher_data_dir() / "settings.json"
        atomic_write(state_file, json.dumps({
            "songDirectory": str(song_directory),
            "configFile": str(config_file),
            "executablePath": executable_path,
            "previewVolume": str(preview["volume"]),
            "previewMuted": str(preview["muted"]).lower(),
            "autoExitAfterGame": str(auto_exit_after_game).lower(),
        }, ensure_ascii=False, indent=2) + "\n")
    except OSError as error:
        raise LauncherError(500, f"Could not save settings: {error}") from error
    return get_state()


def song_file_from_request(song_directory: Path, relative_file: object) -> Path:
    if not isinstance(relative_file, str) or not relative_file:
        raise LauncherError(400, "Select a song before launching.")
    requested = Path(relative_file)
    if requested.is_absolute():
        raise LauncherError(400, "Song file must be relative to the configured song directory.")
    try:
        root = song_directory.resolve(strict=True)
        song_file = (root / requested).resolve(strict=True)
        song_file.relative_to(root)
    except (OSError, ValueError) as error:
        raise LauncherError(400, "Selected song file is outside the song directory or no longer exists.") from error
    if not song_file.is_file() or song_file.suffix.casefold() != ".txt":
        raise LauncherError(400, "Selected song is not a .txt song file.")
    return song_file


def launch_game(song_file_value: object | None) -> dict[str, object]:
    global GAME_PROCESS, GAME_STATUS
    settings = get_state()["settings"]
    assert isinstance(settings, dict)
    executable = resolve_user_path(settings["executablePath"], "Executable path")
    config_file = resolve_user_path(settings["configFile"], "Config file")
    song_directory = resolve_user_path(settings["songDirectory"], "Song directory")

    if not executable.is_file():
        raise LauncherError(400, f"UltraStar Deluxe executable not found: {executable}")
    if os.name != "nt" and executable.suffix.casefold() == ".exe":
        raise LauncherError(400, "A Windows .exe cannot be started natively here; use a native build or configure Wine explicitly.")
    if os.name != "nt" and not os.access(executable, os.X_OK):
        raise LauncherError(400, f"Executable is not marked executable: {executable}")
    if not config_file.is_file():
        raise LauncherError(400, "Save settings first so the selected config file exists.")
    if not song_directory.is_dir():
        raise LauncherError(400, "Song directory does not exist or is not a directory.")

    song_file = song_file_from_request(song_directory, song_file_value) if song_file_value else None
    arguments = build_launch_args(config_file, song_directory, song_file)

    with PROCESS_LOCK:
        if GAME_PROCESS is not None and GAME_PROCESS.poll() is None:
            raise LauncherError(409, "UltraStar Deluxe is already running.")
        try:
            options: dict[str, object] = {
                "cwd": str(executable.parent),
                "stdin": subprocess.DEVNULL,
                "stdout": subprocess.DEVNULL,
                "stderr": subprocess.DEVNULL,
            }
            if os.name != "nt":
                options["start_new_session"] = True
            process = subprocess.Popen([str(executable), *arguments], **options)
        except OSError as error:
            raise LauncherError(500, f"Could not start UltraStar Deluxe: {error}") from error

        GAME_PROCESS = process
        GAME_STATUS = {
            "pid": process.pid,
            "status": "running",
            "startedAt": time.time(),
            "exitCode": None,
        }

    threading.Thread(target=wait_for_game, args=(process,), daemon=True).start()
    return {"pid": process.pid, "arguments": arguments, "status": "running"}


def wait_for_game(process: subprocess.Popen[bytes]) -> None:
    global GAME_STATUS
    exit_code = process.wait()
    with PROCESS_LOCK:
        if GAME_STATUS and GAME_STATUS.get("pid") == process.pid:
            GAME_STATUS["status"] = "exited"
            GAME_STATUS["exitCode"] = exit_code


class Handler(BaseHTTPRequestHandler):
    server_version = "USDXLauncher/0.1"
    protocol_version = "HTTP/1.1"

    def log_message(self, format_string: str, *args: object) -> None:
        sys.stderr.write(f"[launcher] {self.address_string()} {format_string % args}\n")

    def _send(self, status: int, contents: bytes, content_type: str) -> None:
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(contents)))
        self.send_header("X-Content-Type-Options", "nosniff")
        self.send_header("Cache-Control", "no-store")
        self.send_header("Content-Security-Policy", "default-src 'self'; img-src 'self' data:; style-src 'self'; script-src 'self'; connect-src 'self'; object-src 'none'; base-uri 'none'; frame-ancestors 'none'")
        self.send_header("Connection", "close")
        self.end_headers()
        self.wfile.write(contents)

    def _send_json(self, status: int, value: object) -> None:
        self._send(status, json.dumps(value, ensure_ascii=False).encode("utf-8"), "application/json; charset=utf-8")

    def _json_body(self) -> object:
        length = int(self.headers.get("Content-Length", "0"))
        if length < 0 or length > MAX_REQUEST_BYTES:
            raise LauncherError(413, "Request body is too large.")
        try:
            data = self.rfile.read(length)
            return json.loads(data.decode("utf-8"))
        except (UnicodeDecodeError, json.JSONDecodeError) as error:
            raise LauncherError(400, "Request body must be valid JSON.") from error

    def _check_origin(self) -> None:
        origin = self.headers.get("Origin")
        if origin and urlparse(origin).netloc != self.headers.get("Host"):
            raise LauncherError(403, "Cross-origin requests are not allowed.")

    def do_GET(self) -> None:
        request = urlparse(self.path)
        try:
            if request.path == "/api/state":
                self._send_json(200, get_state())
                return
            if request.path == "/api/audio-devices":
                self._send_json(200, input_device_status())
                return
            if request.path == "/api/cover":
                self._send_cover(parse_qs(request.query).get("path", [""])[0])
                return
            if request.path == "/api/video":
                self._send_video(parse_qs(request.query).get("path", [""])[0])
                return
            if request.path == "/api/audio":
                self._send_audio(parse_qs(request.query).get("path", [""])[0])
                return
            static_files = {
                "/": "index.html",
                "/index.html": "index.html",
                "/styles.css": "styles.css",
                "/overlay-client.js": "overlay-client.js",
                "/app.js": "app.js",
            }
            relative = static_files.get(request.path)
            if relative is None:
                self._send_json(404, {"error": "Not found."})
                return
            asset = PUBLIC_DIR / relative
            contents = asset.read_bytes()
            content_type = mimetypes.guess_type(str(asset))[0] or "application/octet-stream"
            if content_type.startswith("text/") or content_type == "application/javascript":
                content_type += "; charset=utf-8"
            self._send(200, contents, content_type)
        except LauncherError as error:
            self._send_json(error.status, {"error": str(error)})
        except OSError as error:
            self._send_json(500, {"error": f"Could not serve request: {error}"})

    def do_POST(self) -> None:
        global ACTIVE_SONG_DIRECTORY
        try:
            self._check_origin()
            payload = self._json_body()
            request_path = urlparse(self.path).path
            if request_path == "/api/settings":
                self._send_json(200, save_settings(payload))
            elif request_path == "/api/scan":
                if not isinstance(payload, dict):
                    raise LauncherError(400, "Scan payload must be a JSON object.")
                directory = resolve_user_path(payload.get("songDirectory"), "Song directory")
                songs, warnings = scan_songs(directory)
                with PROCESS_LOCK:
                    ACTIVE_SONG_DIRECTORY = directory.resolve(strict=True)
                self._send_json(200, {
                    "songDirectory": str(directory),
                    "songs": songs,
                    "warnings": warnings,
                })
            elif request_path == "/api/launch":
                if not isinstance(payload, dict):
                    raise LauncherError(400, "Launch payload must be a JSON object.")
                self._send_json(202, launch_game(payload.get("songFile")))
            elif request_path == "/api/microphone-test/start":
                self._send_json(200, microphone_test_status(payload))
            elif request_path == "/api/microphone-test/stop":
                self._send_json(200, microphone_test_status(payload))
            elif request_path == "/api/window/focus":
                self._send_json(200, window_focus_status())
            else:
                self._send_json(404, {"error": "Not found."})
        except LauncherError as error:
            self._send_json(error.status, {"error": str(error)})
        except OSError as error:
            self._send_json(500, {"error": f"Request failed: {error}"})

    def _send_cover(self, relative_path: str) -> None:
        if not relative_path:
            raise LauncherError(400, "Cover path is required.")
        state = get_state()
        settings = state["settings"]
        assert isinstance(settings, dict)
        root = self._media_root(settings)
        requested = Path(unquote(relative_path))
        if requested.is_absolute():
            raise LauncherError(400, "Cover path must be relative to the song directory.")
        try:
            cover = (root / requested).resolve(strict=True)
            cover.relative_to(root)
        except (OSError, ValueError) as error:
            raise LauncherError(404, "Cover file not found inside the song directory.") from error
        if not cover.is_file() or cover.suffix.casefold() not in IMAGE_EXTENSIONS:
            raise LauncherError(404, "Cover file not found.")
        if cover.stat().st_size > 20 * 1024 * 1024:
            raise LauncherError(413, "Cover image is larger than 20 MB.")
        contents = cover.read_bytes()
        content_type = mimetypes.guess_type(str(cover))[0] or "application/octet-stream"
        self._send(200, contents, content_type)

    def _send_video(self, relative_path: str) -> None:
        if not relative_path:
            raise LauncherError(400, "Video path is required.")
        state = get_state()
        settings = state["settings"]
        assert isinstance(settings, dict)
        root = self._media_root(settings)
        requested = Path(unquote(relative_path))
        if requested.is_absolute():
            raise LauncherError(400, "Video path must be relative to the song directory.")
        try:
            video = (root / requested).resolve(strict=True)
            video.relative_to(root)
        except (OSError, ValueError) as error:
            raise LauncherError(404, "Video file not found inside the song directory.") from error
        if not video.is_file() or video.suffix.casefold() not in VIDEO_EXTENSIONS:
            raise LauncherError(404, "Video file not found.")
        self._send_range_file(video)

    def _send_audio(self, relative_path: str) -> None:
        if not relative_path:
            raise LauncherError(400, "Audio path is required.")
        state = get_state()
        settings = state["settings"]
        assert isinstance(settings, dict)
        root = self._media_root(settings)
        requested = Path(unquote(relative_path))
        if requested.is_absolute():
            raise LauncherError(400, "Audio path must be relative to the song directory.")
        try:
            audio = (root / requested).resolve(strict=True)
            audio.relative_to(root)
        except (OSError, ValueError) as error:
            raise LauncherError(404, "Audio file not found inside the song directory.") from error
        if not audio.is_file() or audio.suffix.casefold() not in AUDIO_EXTENSIONS:
            raise LauncherError(404, "Audio file not found.")
        self._send_range_file(audio)

    def _send_range_file(self, media_file: Path) -> None:
        size = media_file.stat().st_size
        start = 0
        end = size - 1
        status = 200
        range_header = self.headers.get("Range")
        if range_header:
            if len(range_header) > 128:
                self._send_range_not_satisfiable(size)
                return
            match = re.fullmatch(r"bytes=(\d*)-(\d*)", range_header.strip())
            if not match or not any(match.groups()):
                self._send_range_not_satisfiable(size)
                return
            first, last = match.groups()
            try:
                if first:
                    start = int(first)
                    end = int(last) if last else end
                else:
                    suffix_length = int(last)
                    if suffix_length == 0:
                        start = size
                    else:
                        start = max(size - suffix_length, 0)
            except ValueError:
                self._send_range_not_satisfiable(size)
                return
            if start >= size or end < start:
                self._send_range_not_satisfiable(size)
                return
            end = min(end, size - 1)
            status = 206

        length = max(end - start + 1, 0)
        content_type = mimetypes.guess_type(str(media_file))[0] or "application/octet-stream"
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(length))
        self.send_header("Accept-Ranges", "bytes")
        if status == 206:
            self.send_header("Content-Range", f"bytes {start}-{end}/{size}")
        self.send_header("X-Content-Type-Options", "nosniff")
        self.send_header("Cache-Control", "no-store")
        self.send_header("Connection", "close")
        self.end_headers()
        try:
            with media_file.open("rb") as stream:
                stream.seek(start)
                remaining = length
                while remaining:
                    chunk = stream.read(min(64 * 1024, remaining))
                    if not chunk:
                        break
                    self.wfile.write(chunk)
                    remaining -= len(chunk)
        except (BrokenPipeError, ConnectionResetError):
            return

    def _send_range_not_satisfiable(self, size: int) -> None:
        self.send_response(416)
        self.send_header("Content-Range", f"bytes */{size}")
        self.send_header("Content-Length", "0")
        self.send_header("Accept-Ranges", "bytes")
        self.send_header("Connection", "close")
        self.end_headers()

    @staticmethod
    def _media_root(settings: dict[str, object]) -> Path:
        with PROCESS_LOCK:
            active_root = ACTIVE_SONG_DIRECTORY
        if active_root is not None and active_root.is_dir():
            return active_root.resolve(strict=True)
        return resolve_user_path(settings["songDirectory"], "Song directory").resolve(strict=True)


def main() -> None:
    port = int(os.environ.get("USDX_LAUNCHER_PORT", "8765"))
    server = ThreadingHTTPServer(("127.0.0.1", port), Handler)
    print(f"UltraStar Deluxe Launcher: http://127.0.0.1:{port}")
    print("Local only; press Ctrl+C to stop.")
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    finally:
        server.server_close()


if __name__ == "__main__":
    main()
