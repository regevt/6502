# Quiet: no command echo or directory lines. Tool errors and warnings still show.
MAKEFLAGS += --silent --no-print-directory

CA65=/opt/homebrew/bin/ca65
LD65=/opt/homebrew/bin/ld65

# Sources are passed with full paths so errors name files by full path
# (VS Code's problem matcher in .vscode/tasks.json relies on it).
all: boot.bin generated/rom_defs.o

# The shell uses the same SD card and printing routines as the programs.
# boot.o comes first: it starts at $C000.
OBJECTS = boot.o shell.o SD.o console.o

boot.bin boot.dbg: $(OBJECTS) boot.cfg
	ld65 \
		--dbgfile boot.dbg \
		-o boot.bin \
		-C $(CURDIR)/boot.cfg \
		$(OBJECTS)

boot.o: boot.s hardware/acia.s hardware/via.s hardware/speaker.s hardware/keyboard.s hardware/ps2.s
	ca65 \
		--cpu 65C02 \
		--debug-info \
		-o boot.o \
		$(CURDIR)/boot.s

shell.o: shell.s
	ca65 --cpu 65C02 --debug-info -o $@ $(CURDIR)/shell.s

SD.o: hardware/SD.s
	ca65 --cpu 65C02 --debug-info -o $@ $(CURDIR)/hardware/SD.s

console.o: utils/console.s
	ca65 --cpu 65C02 --debug-info -o $@ $(CURDIR)/utils/console.s

generated/rom_defs.o: generated/rom_defs.s
	ca65 \
		--cpu 65C02 \
		--debug-info \
		-o generated/rom_defs.o \
		$(CURDIR)/generated/rom_defs.s

generated/rom_defs.s: boot.dbg
	python3 ../tools/generate_rom_defs.py

clean:
	rm -f $(OBJECTS) boot.bin boot.dbg generated/rom_defs.s generated/rom_defs.o

clean.build:
	rm -f $(OBJECTS) boot.dbg generated/rom_defs.s generated/rom_defs.o

.PHONY: all

