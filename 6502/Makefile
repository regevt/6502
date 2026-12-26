MINIPRO=minipro

# Quiet: no command echo or directory lines. Tool errors and warnings still show.
MAKEFLAGS += --silent --no-print-directory

all: rom.bin

# build: rom.bin clean.build
build: rom.bin programs run.python
	echo "Build OK"

# basic and boot are always run; their own Makefiles rebuild only what changed.
# (No "clean" here: it used to wipe programs/*.bin and the ROM's symbol table.)
# rom.bin is replaced only when its bytes change: the emulator reloads the ROM
# (and resets the machine) whenever the file is written.
rom.bin: basic boot
	cat basic/basic.bin boot/boot.bin > rom.bin.new
	if cmp -s rom.bin.new rom.bin; then rm rom.bin.new; else mv rom.bin.new rom.bin; fi

basic:
	$(MAKE) -C basic

boot:
	$(MAKE) -C boot

# The programs link against the ROM's symbols (boot/generated/rom_defs.o).
programs: rom.bin
	$(MAKE) -C programs

clean:
	rm -f rom.bin
	$(MAKE) -C basic clean
	$(MAKE) -C boot clean
	$(MAKE) -C programs clean

clean.build:
	$(MAKE) -C basic clean.build
	$(MAKE) -C boot clean.build
	$(MAKE) -C programs clean.build

# The Python tools (tools/) run in a venv there. A venv only works on the
# machine that made it, so the Mac uses tools/.venv and other systems
# tools/.venv-linux; make creates it on first use (Ubuntu needs the
# python3-venv package for that).
ifeq ($(shell uname -s),Darwin)
VENV = tools/.venv
else
VENV = tools/.venv-linux
endif
PYTHON = $(VENV)/bin/python3

venv: $(VENV)/.installed

$(VENV)/.installed: tools/requirements.txt
	python3 -m venv $(VENV)
	$(PYTHON) -m pip install -r tools/requirements.txt
	touch $@

run.python: venv
	$(PYTHON) tools/waz.py

flashrom: rom.bin
	$(MINIPRO) -p AT28C256 -u -w rom.bin

.PHONY: all build basic boot programs clean clean.build flashrom run.python venv
