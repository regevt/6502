# The 6502 computer, its graphics card, the emulator and the book.
#
#   6502/           the computer: ROMs (basic, boot), programs, tools (make -C 6502)
#   graphics-card/  the Pico 2 graphics card firmware              (CMake, see its README)
#   emulator/       the desktop emulator                           (npm, see its README)
#   docs/           the book, its datasheets and tools             (make docs)
#
# These targets pass the work on to the right folder.

# Quiet: no command echo or directory lines. Tool errors and warnings still show.
MAKEFLAGS += --silent --no-print-directory

all: rom.bin

rom.bin programs build clean clean.build flashrom run.python venv:
	$(MAKE) -C 6502 $@

# Run the emulator (emulator/machine.json). It reloads 6502/rom.bin whenever it is rebuilt.
emu: rom.bin
	cd emulator && ([ -d node_modules ] || npm install) && npm start

# Build the installable package: emulator/release/6502-emulator_<version>_amd64.deb
emu.deb:
	cd emulator && ([ -d node_modules ] || npm install) && npm run dist

# Install the VS Code debugger extension (emulator/vscode-extension) by linking it
# into ~/.vscode/extensions; then run "Developer: Reload Window" in VS Code.
VSCODE_EXT = $(HOME)/.vscode/extensions/local.mike42-6502-debug-0.1.0
vscode-debug:
	mkdir -p $(HOME)/.vscode/extensions
	ln -sfn $(CURDIR)/emulator/vscode-extension $(VSCODE_EXT)
	echo "Linked $(VSCODE_EXT). Reload VS Code's window to load it."

# Build the book (docs/*.md) into a static site: docs/site/index.html
docs:
	node docs/tools/build-site.mjs

.PHONY: all rom.bin programs build clean clean.build flashrom run.python venv emu emu.deb vscode-debug docs
