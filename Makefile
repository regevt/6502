# The 6502 computer, its graphics card, the emulator and the book.
#
#   6502/           the computer: ROMs (basic, boot), programs, tools (make -C 6502)
#   graphics-card/  the Pico 2 graphics card firmware              (CMake, see its README)
#   emulator/       the desktop emulator                           (npm, see its README)
#   docs/           the book, its datasheets and tools             (make docs)
#
# These targets pass the work on to the right folder.

all: rom.bin

rom.bin programs build clean clean.build flashrom run.python venv:
	$(MAKE) -C 6502 $@

# Run the emulator (emulator/machine.json). It reloads 6502/rom.bin whenever it is rebuilt.
emu: rom.bin
	cd emulator && ([ -d node_modules ] || npm install) && npm start

# Build the installable package: emulator/release/6502-emulator_<version>_amd64.deb
emu.deb:
	cd emulator && ([ -d node_modules ] || npm install) && npm run dist

# Build the book (docs/*.md) into a static site: docs/site/index.html
docs:
	node docs/tools/build-site.mjs

.PHONY: all rom.bin programs build clean clean.build flashrom run.python venv emu emu.deb docs
