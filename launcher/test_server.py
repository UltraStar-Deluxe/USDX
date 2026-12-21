import tempfile
import unittest
from pathlib import Path

from server import (
    LauncherError,
    add_song_directory,
    apply_audio_settings,
    build_launch_args,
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

    def test_audio_settings_cannot_add_unconfigured_channel_keys(self):
        source = "[Record]\nDeviceName[1]=USB Mic\nChannel1[1]=1\n"

        with self.assertRaises(LauncherError):
            apply_audio_settings(source, {
                "devices": [{
                    "index": 1,
                    "channels": [{"index": 2, "player": 1}],
                }],
            })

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
