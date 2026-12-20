// Installs ~/.local/share/applications/6502-emulator.desktop for the dev copy
// (npm start). GNOME on Wayland ignores the window's own icon and takes the
// dock icon from the .desktop file named after the app id (package.json
// "desktopName"), so without this the dock shows a generic icon.
// Run: npm run desktop. The installed .deb brings its own .desktop file.
const { mkdirSync, writeFileSync } = require('node:fs');
const { join, resolve } = require('node:path');
const { homedir } = require('node:os');

const root = resolve(__dirname, '..');
const electron = join(root, 'node_modules', 'electron', 'dist', 'electron');
const dir = join(process.env.XDG_DATA_HOME || join(homedir(), '.local', 'share'), 'applications');
const file = join(dir, '6502-emulator.desktop');

mkdirSync(dir, { recursive: true });
writeFileSync(file, `[Desktop Entry]
Type=Application
Name=6502 Emulator (dev)
Comment=Emulate the 6502 PCB computer (runs the copy in ${root})
Exec="${electron}" "${root}" --no-sandbox
Path=${root}
Icon=${join(root, 'build', 'icon.png')}
Terminal=false
Categories=Development;
StartupWMClass=6502-emulator
`);
console.log('wrote ' + file);
