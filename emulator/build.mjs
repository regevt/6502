// Bundles the Electron main process, preload, renderer and tests with esbuild.
import { build } from 'esbuild';
import { cpSync, mkdirSync } from 'node:fs';

const common = { bundle: true, sourcemap: true, logLevel: 'warning' };

mkdirSync('dist', { recursive: true });
await Promise.all([
  build({ ...common, entryPoints: ['src/main/main.ts'], outfile: 'dist/main.js', platform: 'node', format: 'cjs', external: ['electron'] }),
  build({ ...common, entryPoints: ['src/main/preload.ts'], outfile: 'dist/preload.js', platform: 'node', format: 'cjs', external: ['electron'] }),
  build({ ...common, entryPoints: ['src/renderer/renderer.ts'], outfile: 'dist/renderer.js', platform: 'browser', format: 'iife' }),
  build({ ...common, entryPoints: ['src/test/boot-test.ts'], outfile: 'dist/test/boot-test.js', platform: 'node', format: 'cjs' }),
  build({ ...common, entryPoints: ['src/test/pico-test.ts'], outfile: 'dist/test/pico-test.js', platform: 'node', format: 'cjs' }),
  build({ ...common, entryPoints: ['src/test/sd-test.ts'], outfile: 'dist/test/sd-test.js', platform: 'node', format: 'cjs' }),
  build({ ...common, entryPoints: ['src/test/video-test.ts'], outfile: 'dist/test/video-test.js', platform: 'node', format: 'cjs' }),
  build({ ...common, entryPoints: ['src/test/video-shot.ts'], outfile: 'dist/test/video-shot.js', platform: 'node', format: 'cjs' }),
  build({ ...common, entryPoints: ['src/test/video-trace.ts'], outfile: 'dist/test/video-trace.js', platform: 'node', format: 'cjs' }),
]);
cpSync('src/renderer/index.html', 'dist/index.html');
cpSync('src/renderer/style.css', 'dist/style.css');
cpSync('build/icon.png', 'dist/icon.png'); // window icon (npm start and the .deb)
