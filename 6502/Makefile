MINIPRO=minipro

all: rom.bin

# build: rom.bin clean.build
build: rom.bin programs run.python

# basic and boot are always run; their own Makefiles rebuild only what changed.
# (No "clean" here: it used to wipe programs/*.bin and the ROM's symbol table.)
rom.bin: basic boot
	cat basic/basic.bin boot/boot.bin > rom.bin

basic:
	$(MAKE) -C basic

boot:
	$(MAKE) -C boot

programs:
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

# Python for waz.py. A venv only works on the machine that made it: the Mac
# keeps its .venv; elsewhere make creates .venv-linux on first use (Ubuntu
# needs the python3-venv package for that).
ifeq ($(shell uname -s),Darwin)
run.python:
	./.venv/bin/python3 ./waz.py
else
run.python: .venv-linux/.installed
	.venv-linux/bin/python3 ./waz.py

.venv-linux/.installed: requirements.txt
	python3 -m venv .venv-linux
	.venv-linux/bin/pip install -r requirements.txt
	touch $@
endif

flashrom: rom.bin
	$(MINIPRO) -p AT28C256 -u -w rom.bin

.PHONY: all build basic boot programs clean clean.build flashrom run.python
