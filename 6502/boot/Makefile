CA65=/opt/homebrew/bin/ca65
LD65=/opt/homebrew/bin/ld65

all: boot.bin generated/rom_defs.o

boot.bin boot.dbg: boot.o
	ld65 \
		--dbgfile boot.dbg \
		-o boot.bin \
		-C boot.cfg \
		boot.o

boot.o: boot.s hardware/acia.s hardware/via.s hardware/speaker.s hardware/keyboard.s
	ca65 \
		--cpu 65C02 \
		--debug-info \
		boot.s

generated/rom_defs.o: generated/rom_defs.s
	ca65 \
		--cpu 65C02 \
		--debug-info \
		-o generated/rom_defs.o \
		generated/rom_defs.s

generated/rom_defs.s: boot.dbg
	python3 generated/generate_rom_defs.py

clean:
	rm -f boot.o boot.bin boot.dbg generated/rom_defs.s generated/rom_defs.o

clean.build:
	rm -f boot.o boot.dbg generated/rom_defs.s generated/rom_defs.o

.PHONY: all

