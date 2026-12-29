#!/bin/sh
# What the applications-menu shortcut runs (npm run desktop): the same as `make emu`,
# but the menu has no npm on its PATH, so Electron itself runs the build script.
# If a build fails, the emulator still starts with what was built last.
cd "$(dirname "$0")" || exit 1
electron=node_modules/electron/dist/electron
make -C .. rom.bin
ELECTRON_RUN_AS_NODE=1 "$electron" build.mjs
exec "$electron" . --no-sandbox "$@"
