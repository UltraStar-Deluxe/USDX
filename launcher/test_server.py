from http.server import ThreadingHTTPServer
import json
import tempfile
import threading
import unittest
from pathlib import Path
from urllib.error import HTTPError
from urllib.parse import urlencode
from urllib.request import Request, urlopen
from unittest.mock import patch

import server as launcher_server
from server import (
    LauncherError,
    add_song_directory,
    apply_audio_settings,
    build_launch_args,
    configured_song_directory,
    configured_song_directories,
    parse_ini,
    read_audio_settings,
    scan_songs,
    set_ini_value,
)


class LauncherHelpersTests(unittest.TestCase):
    def test_ini_updates_preserve_other_keys_and_song_directories(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            old_song = root / "existing"
            new_song = root / "new"
            old_song.mkdir()
            new_song.mkdir()
            source = (
                "; keep this comment\r\n"
                "[Directories]\r\n"
                f"SongDir1={old_song}\r\n"
                "SongDir3=F:/another-library\r\n"
                "[Game]\r\n"
                "Players=1\r\n"
                "Difficulty=Easy\r\n"
                "[Other]\r\n"
                "Keep=untouched\r\n"
            )

            updated = add_song_directory(source, new_song.resolve())
            updated = set_ini_value(updated, "Game", "Players", "4")
            values = parse_ini(updated)

            self.assertEqual(values["directories"]["songdir1"], str(old_song))
            self.assertEqual(values["directories"]["songdir3"], "F:/another-library")
            self.assertEqual(values["directories"]["songdir2"], str(new_song.resolve()))
            self.assertEqual(values["game"]["players"], "4")
            self.assertEqual(values["game"]["difficulty"], "Easy")
            self.assertEqual(values["other"]["keep"], "untouched")
            self.assertIn("; keep this comment", updated)
            self.assertIn("\r\n", updated)

    def test_existing_song_directory_is_not_added_again(self):
        with tempfile.TemporaryDirectory() as temporary:
            song_dir = Path(temporary).resolve()
            source = f"[Directories]\nSongDir1={song_dir}\n"
            self.assertEqual(add_song_directory(source, song_dir), source)

    def test_config_exposes_every_song_directory_and_prefers_an_existing_one(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            existing = root / "library"
            existing.mkdir()
            sections = parse_ini(
                f"[Directories]\nSongDir1={root / 'missing'}\nSongDir3={existing}\n"
            )

            directories = configured_song_directories(sections)

            self.assertEqual([directory["key"] for directory in directories], ["SongDir1", "SongDir3"])
            self.assertFalse(directories[0]["exists"])
            self.assertTrue(directories[1]["exists"])
            self.assertEqual(configured_song_directory(sections), str(existing.resolve()))

    def test_audio_settings_round_trip_preserves_unknown_keys_and_song_directories(self):
        source = (
            "[Directories]\n"
            "SongDir1=/songs/existing\n"
            "[Game]\n"
            "MicDelay=140\n"
            "AVDelay=-10\n"
            "[Sound]\n"
            "AudioVolume=85\n"
            "AudioOutputBufferSize=512\n"
            "[Record]\n"
            "DeviceName[1]=USB Mic\n"
            "Latency[1]=-1\n"
            "Channel1[1]=2\n"
            "MicBoost=+6dB\n"
            "Threshold=20%\n"
            "UnknownRecordOption=keep-me\n"
            "[Other]\n"
            "UnknownOption=keep-me-too\n"
        )
        audio = read_audio_settings(parse_ini(source))

        self.assertEqual(audio["micDelay"], 140)
        self.assertEqual(audio["avDelay"], -10)
        self.assertEqual(audio["volumes"]["audioVolume"], 85)
        self.assertEqual(audio["devices"][0]["channels"], [{"index": 1, "player": 2}])

        updated = apply_audio_settings(source, {
            "micDelay": 210,
            "avDelay": -30,
            "micBoost": "+12dB",
            "threshold": "30%",
            "audioOutputBufferSize": "1024",
            "volumes": {"audioVolume": 70},
            "devices": [{
                "index": 1,
                "latency": 12,
                "channels": [{"index": 1, "player": 3}],
            }],
        })
        values = parse_ini(updated)

        self.assertEqual(values["directories"]["songdir1"], "/songs/existing")
        self.assertEqual(values["game"]["micdelay"], "210")
        self.assertEqual(values["game"]["avdelay"], "-30")
        self.assertEqual(values["sound"]["audiovolume"], "70")
        self.assertEqual(values["sound"]["audiooutputbuffersize"], "1024")
        self.assertEqual(values["record"]["latency[1]"], "12")
        self.assertEqual(values["record"]["channel1[1]"], "3")
        self.assertEqual(values["record"]["unknownrecordoption"], "keep-me")
        self.assertEqual(values["other"]["unknownoption"], "keep-me-too")

    def test_preview_preferences_persist_separately_from_game_audio_settings(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_directory = root / "songs"
            song_directory.mkdir()
            config_file = root / "config.ini"
            config_file.write_text("[Sound]\nPreviewVolume=30\n", encoding="utf-8")
            state_directory = root / "launcher-state"
            with patch.object(launcher_server, "launcher_data_dir", return_value=state_directory):
                state = launcher_server.save_settings({
                    "songDirectory": str(song_directory),
                    "configFile": str(config_file),
                    "executablePath": "",
                    "players": "1",
                    "difficulty": "Medium",
                    "fullscreen": "Borderless",
                    "preview": {"volume": 0.4, "muted": True},
                    "autoExitAfterGame": True,
                })

                self.assertEqual(state["settings"]["preview"], {"volume": 0.4, "muted": True})
                self.assertTrue(state["settings"]["autoExitAfterGame"])
                self.assertEqual(
                    parse_ini(config_file.read_text(encoding="utf-8"))["sound"]["previewvolume"],
                    "30",
                )

                reloaded = launcher_server.get_state()

        self.assertEqual(reloaded["settings"]["preview"], {"volume": 0.4, "muted": True})
        self.assertTrue(reloaded["settings"]["autoExitAfterGame"])

    def test_preview_preferences_reject_out_of_range_volume(self):
        with self.assertRaises(LauncherError):
            launcher_server.validate_preview_preferences(
                {"volume": 1.1, "muted": False},
                {"volume": 0.65, "muted": False},
            )

    def test_audio_settings_cannot_add_unconfigured_channel_keys(self):
        source = "[Record]\nDeviceName[1]=USB Mic\nChannel1[1]=1\n"

        with self.assertRaises(LauncherError):
            apply_audio_settings(source, {
                "devices": [{
                    "index": 1,
                    "channels": [{"index": 2, "player": 1}],
                }],
            })

    def test_audio_settings_reject_duplicate_player_assignments(self):
        source = (
            "[Record]\n"
            "DeviceName[1]=USB Mic A\n"
            "Channel1[1]=1\n"
            "DeviceName[2]=USB Mic B\n"
            "Channel1[2]=2\n"
        )

        with self.assertRaisesRegex(LauncherError, "Spieler 1"):
            apply_audio_settings(source, {
                "devices": [
                    {"index": 1, "channels": [{"index": 1, "player": 1}]},
                    {"index": 2, "channels": [{"index": 1, "player": 1}]},
                ],
            })

    def test_microphone_device_and_level_endpoints_expose_explicit_fallback(self):
        saved_devices = [{
            "index": 1,
            "name": "Offline USB Mic",
            "latency": -1,
            "latencyPresent": True,
            "channels": [{"index": 1, "player": 2}],
        }]
        state = {"settings": {"audio": {"devices": saved_devices}}}

        with patch.object(launcher_server, "get_state", return_value=state):
            devices = launcher_server.input_device_status()
            test_status = launcher_server.microphone_test_status(
                {"deviceIndex": 1, "channelIndex": 1},
            )

        self.assertEqual(devices["devices"], saved_devices)
        self.assertFalse(devices["levelAvailable"])
        self.assertFalse(test_status["supported"])
        self.assertIn("nicht verfügbar", test_status["message"])

    def test_scan_reads_headers_and_explicit_cover(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_dir = root / "Artist" / "Track"
            cover_dir = song_dir / "art"
            cover_dir.mkdir(parents=True)
            (cover_dir / "front.png").write_bytes(b"not decoded by scanner")
            (song_dir / "video.mp4").write_bytes(b"video preview data")
            (song_dir / "track.txt").write_text(
                "#TITLE:Example Song\n"
                "#ARTIST:Example Artist\n"
                "#GENRE:Pop\n"
                "#YEAR:2024\n"
                "#BPM:120\n"
                "#COVER:art/front.png\n"
                "#VIDEO:video.mp4\n"
                "1\n",
                encoding="utf-8",
            )

            songs, warnings = scan_songs(root)

            self.assertEqual(warnings, [])
            self.assertEqual(len(songs), 1)
            self.assertEqual(songs[0]["title"], "Example Song")
            self.assertEqual(songs[0]["artist"], "Example Artist")
            self.assertEqual(songs[0]["genre"], "Pop")
            self.assertEqual(songs[0]["year"], "2024")
            self.assertEqual(songs[0]["bpm"], "120")
            self.assertEqual(songs[0]["cover"], "Artist/Track/art/front.png")
            self.assertEqual(songs[0]["video"], "Artist/Track/video.mp4")

    def test_scan_uses_explicit_preview_start(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_dir = root / "Artist" / "Track"
            song_dir.mkdir(parents=True)
            (song_dir / "track.txt").write_text(
                "#TITLE:Example\n#PREVIEWSTART:37.5\n"
                "- 0\n: 0 4 20 lyric\n",
                encoding="utf-8",
            )

            songs, _ = scan_songs(root)

            self.assertEqual(songs[0]["previewStart"], 37.5)

    def test_scan_detects_repeated_refrain_and_uses_gap_and_bpm(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_dir = root / "Artist" / "Track"
            song_dir.mkdir(parents=True)
            (song_dir / "track.txt").write_text(
                "#TITLE:Example\n#BPM:120\n#GAP:1000\n"
                "- 0\n: 0 4 20 Intro\n"
                "- 8\n: 8 4 20 A\n"
                "- 16\n: 16 4 20 B\n"
                "- 24\n: 24 4 20 C\n"
                "- 32\n: 32 4 20 D\n"
                "- 40\n: 40 4 20 A\n"
                "- 48\n: 48 4 20 B\n"
                "- 56\n: 56 4 20 C\n"
                "- 64\n: 64 4 20 D\n",
                encoding="utf-8",
            )

            songs, _ = scan_songs(root)

            self.assertEqual(songs[0]["previewStart"], 5.0)

    def test_scan_leaves_preview_start_unset_without_refrain(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_dir = root / "Artist" / "Track"
            song_dir.mkdir(parents=True)
            (song_dir / "track.txt").write_text(
                "#TITLE:Example\n#BPM:120\n"
                "- 0\n: 0 4 20 One\n"
                "- 8\n: 8 4 20 Two\n"
                "- 16\n: 16 4 20 Three\n"
                "- 24\n: 24 4 20 Four\n",
                encoding="utf-8",
            )

            songs, _ = scan_songs(root)

            self.assertIsNone(songs[0]["previewStart"])

    def test_video_tag_cannot_reference_outside_song_directory(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_dir = root / "Artist" / "Track"
            song_dir.mkdir(parents=True)
            (root / "outside.mp4").write_bytes(b"outside")
            (song_dir / "track.txt").write_text(
                "#TITLE:Example Song\n"
                "#VIDEO:../../outside.mp4\n"
                "1\n",
                encoding="utf-8",
            )

            songs, _ = scan_songs(root)

            self.assertIsNone(songs[0]["video"])

    def test_scan_prefers_audio_tag_over_mp3_tag_and_rejects_audio_traversal(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_dir = root / "Artist" / "Track"
            song_dir.mkdir(parents=True)
            (song_dir / "audio.wav").write_bytes(b"wav-data")
            (song_dir / "legacy.mp3").write_bytes(b"mp3-data")
            (root / "outside.mp3").write_bytes(b"outside")
            (song_dir / "preferred.txt").write_text(
                "#TITLE:Preferred\n#AUDIO:audio.wav\n#MP3:legacy.mp3\n1\n",
                encoding="utf-8",
            )
            (song_dir / "escaped.txt").write_text(
                "#TITLE:Escaped\n#AUDIO:../../outside.mp3\n#MP3:legacy.mp3\n1\n",
                encoding="utf-8",
            )

            songs, _ = scan_songs(root)
            by_title = {song["title"]: song for song in songs}

            self.assertEqual(by_title["Preferred"]["audio"], "Artist/Track/audio.wav")
            self.assertIsNone(by_title["Escaped"]["audio"])

    def test_scan_exposes_video_and_audio_for_synchronized_preview(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_dir = root / "Artist" / "Track"
            song_dir.mkdir(parents=True)
            (song_dir / "video.mp4").write_bytes(b"video")
            (song_dir / "audio.mp3").write_bytes(b"audio")
            (song_dir / "track.txt").write_text(
                "#TITLE:Example\n#VIDEO:video.mp4\n#AUDIO:audio.mp3\n",
                encoding="utf-8",
            )

            songs, _ = scan_songs(root)

            self.assertEqual(songs[0]["video"], "Artist/Track/video.mp4")
            self.assertEqual(songs[0]["audio"], "Artist/Track/audio.mp3")

    def test_static_server_serves_overlay_client_script(self):
        server = ThreadingHTTPServer(("127.0.0.1", 0), launcher_server.Handler)
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        try:
            with urlopen(f"http://127.0.0.1:{server.server_port}/overlay-client.js") as response:
                body = response.read().decode("utf-8")
                self.assertEqual(response.status, 200)
                self.assertIn("startUsdxOverlay", body)
                self.assertIn("overlay:pause-state", body)
                self.assertIn("overlay:action", body)
        finally:
            server.shutdown()
            server.server_close()
            thread.join()

    def test_audio_endpoint_streams_range_and_rejects_paths_outside_song_root(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            song_root = root / "songs"
            song_root.mkdir()
            (song_root / "track.mp3").write_bytes(b"0123456789")
            (root / "outside.mp3").write_bytes(b"secret")
            previous_root = launcher_server.ACTIVE_SONG_DIRECTORY
            launcher_server.ACTIVE_SONG_DIRECTORY = song_root
            server = ThreadingHTTPServer(("127.0.0.1", 0), launcher_server.Handler)
            thread = threading.Thread(target=server.serve_forever)
            thread.start()
            try:
                with patch.object(
                    launcher_server,
                    "get_state",
                    return_value={"settings": {"songDirectory": str(song_root)}},
                ):
                    url = f"http://127.0.0.1:{server.server_port}/api/audio?"
                    request = Request(url + urlencode({"path": "track.mp3"}), headers={"Range": "bytes=2-5"})
                    with urlopen(request) as response:
                        self.assertEqual(response.status, 206)
                        self.assertEqual(response.read(), b"2345")
                        self.assertEqual(response.headers["Content-Range"], "bytes 2-5/10")
                        self.assertEqual(response.headers["Accept-Ranges"], "bytes")

                    escaped = Request(url + urlencode({"path": "../outside.mp3"}))
                    with self.assertRaises(HTTPError) as error:
                        urlopen(escaped)
                    self.assertEqual(error.exception.code, 404)
                    error.exception.close()
            finally:
                server.shutdown()
                server.server_close()
                thread.join()
                launcher_server.ACTIVE_SONG_DIRECTORY = previous_root

    def test_microphone_api_fallback_routes_return_saved_devices_and_stub_status(self):
        state = {
            "settings": {
                "audio": {
                    "devices": [{
                        "index": 1,
                        "name": "Saved mic",
                        "latency": None,
                        "latencyPresent": False,
                        "channels": [{"index": 1, "player": 1}],
                    }],
                },
            },
        }
        server = ThreadingHTTPServer(("127.0.0.1", 0), launcher_server.Handler)
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        try:
            with patch.object(launcher_server, "get_state", return_value=state):
                base_url = f"http://127.0.0.1:{server.server_port}"
                with urlopen(f"{base_url}/api/audio-devices") as response:
                    device_status = json.loads(response.read())
                request = Request(
                    f"{base_url}/api/microphone-test/start",
                    data=json.dumps({"deviceIndex": 1, "channelIndex": 1}).encode(),
                    headers={"Content-Type": "application/json"},
                    method="POST",
                )
                with urlopen(request) as response:
                    test_status = json.loads(response.read())
                focus_request = Request(
                    f"{base_url}/api/window/focus",
                    data=b"{}",
                    headers={"Content-Type": "application/json"},
                    method="POST",
                )
                with urlopen(focus_request) as response:
                    focus_status = json.loads(response.read())

            self.assertEqual(device_status["devices"][0]["name"], "Saved mic")
            self.assertFalse(device_status["levelAvailable"])
            self.assertFalse(test_status["supported"])
            self.assertFalse(focus_status["supported"])
        finally:
            server.shutdown()
            server.server_close()
            thread.join()

    def test_launch_args_use_single_dash_switches_and_absolute_song_file(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            config = root / "config.ini"
            songs = root / "songs"
            track = songs / "track.txt"
            config.touch()
            songs.mkdir()
            track.touch()

            args = build_launch_args(config, songs, track)

            self.assertEqual(args, [
                "-configfile", str(config.resolve()),
                "-songpath", str(songs.resolve()),
                "-song", str(track.resolve()),
            ])


if __name__ == "__main__":
    unittest.main()
