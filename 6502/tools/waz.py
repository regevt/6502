"""Turn a program binary into input for the Wozmon monitor.

    python3 tools/waz.py [program.bin] [-a 0400] [-o waz.txt] [--no-run]

Writes one line per 16 bytes ("0400: 78 D8 ..."), then "0400 R" to run it,
to waz.txt, and copies it to the clipboard when pyperclip is installed.

Lines end with CR ($0D), the Enter key, which is the only line end the
monitor accepts: a LF would make it drop the rest of the line. Send the file
with a short delay between characters (about 2 ms), because the monitor
echoes every character and is slower than the serial line.
"""
import argparse
import os
import sys

DEFAULT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "programs", "program.bin")

parser = argparse.ArgumentParser(description="Make Wozmon input from a program binary.")
parser.add_argument("binary", nargs="?", default=DEFAULT,
                    help="program to load (default: 6502/programs/program.bin)")
parser.add_argument("-a", "--address", default="0400",
                    help="load address in hex (default: 0400)")
parser.add_argument("-o", "--output", default="waz.txt",
                    help="file to write (default: waz.txt)")
parser.add_argument("--no-run", action="store_true",
                    help="leave out the final 'R' line that starts the program")
args = parser.parse_args()

start = int(args.address.removeprefix("$").removeprefix("0x"), 16)
try:
    with open(args.binary, "rb") as f:
        data = f.read()
except OSError as e:
    sys.exit(f"{args.binary}: {e.strerror}")
if start + len(data) > 0x8000:
    sys.exit(f"{args.binary}: {len(data)} bytes at ${start:04X} would run past the end of RAM ($7FFF)")

CR = "\r"
lines = []
for offset in range(0, len(data), 16):
    chunk = data[offset:offset + 16]
    lines.append(f"{start + offset:04X}: " + " ".join(f"{b:02X}" for b in chunk))
if not args.no_run:
    lines.append(f"{start:04X} R")
code = CR.join(lines) + CR

with open(args.output, "w", newline="") as f:
    f.write(code)
print(f"{args.output}: {len(data)} bytes at ${start:04X}, {len(lines)} lines (CR line ends)")

# try:
#     import pyperclip
#     pyperclip.copy(code)
#     print("copied to the clipboard")
# except Exception:
#     pass  # pyperclip is optional
