import subprocess
import os.path
import sys


def run_process_and_print_output(command):
    res = ""
    counter = 0x000
    result = subprocess.run(command, shell=True, capture_output=True, text=True)
    lines = result.stdout.splitlines()
    res += "int size = {};\n".format(len(lines) * 16)
    res += "int rom[{}][{}] = ".format(len(lines), 16)
    res += "{"
    for line in lines:
        res += "{}\n".format(",".join(line.split(" ")))
        counter += 16
    res += "};"
    return res


if not len(sys.argv) > 1:
    print("Usage: python3 tools/rom.py <filename>")
    exit()

bin = sys.argv[1]

file = "rom.h"

exist = os.path.isfile(file)
binExist = os.path.isfile(bin)

if not binExist:
    print("File not found")
    exit()

print(bin)

cmd = 'hexdump -v -e \'"{"16/1 "0x%02X " "},\n"\' <file> | awk \'{print toupper($0)}\''.replace(
    "<file>", bin
)
print(cmd)
code = run_process_and_print_output(cmd)
if exist:
    os.remove(file)

with open(file, "w") as f:
    # code += "0400 R\n"
    f.write(code)
