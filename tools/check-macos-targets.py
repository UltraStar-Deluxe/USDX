"""Check the architecture and minimum OS in the shipped Mach-O binaries."""

from pathlib import Path
import re
import subprocess
import sys


def output(*args):
    return subprocess.check_output(args, text=True)


def version(value):
    parts = value.split(".")
    return tuple(int(part) for part in parts + ["0"] * (3 - len(parts)))


def main():
    app, architecture, minimum = sys.argv[1:]
    contents = Path(app) / "Contents"
    executable = contents / "MacOS" / "usce"
    files = [executable, *contents.rglob("*.dylib")]
    if len(files) < 2 or not any(p.name == "libusce-phone-audio.dylib" for p in files):
        raise SystemExit("Packaged libraries or the native phone receiver are missing")
    for path in files:
        if path.is_symlink():
            continue
        if output("lipo", "-archs", path).split() != [architecture]:
            raise SystemExit(f"{path}: expected {architecture}")
        load_commands = output("otool", "-arch", architecture, "-l", path)
        targets = re.findall(r"\bminos ([0-9.]+)", load_commands)
        targets += re.findall(r"cmd LC_VERSION_MIN_MACOSX\s+cmdsize \d+\s+version ([0-9.]+)", load_commands)
        if not targets or any(version(target) > version(minimum) for target in targets):
            raise SystemExit(f"{path}: expected macOS {minimum} or older, found {targets}")


if __name__ == "__main__":
    main()
