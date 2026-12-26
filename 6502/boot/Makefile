# Quiet: no command echo or directory lines. Tool errors and warnings still show.
MAKEFLAGS += --silent --no-print-directory

CA65=/opt/homebrew/bin/ca65
LD65=/opt/homebrew/bin/ld65

# Sources are passed with full paths so errors name files by full path
# (VS Code's problem matcher in .vscode/tasks.json relies on it).
all: boot.bin generated/rom_defs.o

boot.bin boot.dbg: boot.o
	ld65 \
		--dbgfile boot.dbg \
		-o boot.bin \
		-C $(CURDIR)/boot.cfg \
		boot.o

boot.o: boot.s hardware/acia.s hardware/via.s hardware/speaker.s hardware/keyboard.s
	ca65 \
		--cpu 65C02 \
		--debug-info \
		-o boot.o \
		$(CURDIR)/boot.s

generated/rom_defs.o: generated/rom_defs.s
	ca65 \
		--cpu 65C02 \
		--debug-info \
		-o generated/rom_defs.o \
		$(CURDIR)/generated/rom_defs.s

generated/rom_defs.s: boot.dbg
	python3 ../tools/generate_rom_defs.py

clean:
	rm -f boot.o boot.bin boot.dbg generated/rom_defs.s generated/rom_defs.o

clean.build:
	rm -f boot.o boot.dbg generated/rom_defs.s generated/rom_defs.o

.PHONY: all

