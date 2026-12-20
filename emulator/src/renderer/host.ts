/** API the preload script exposes to the renderer as `window.host`. */
export interface HostApi {
  /** null when no config has been chosen yet (first run of the installed app). */
  loadConfig(): Promise<{ path: string; text: string } | null>;
  saveConfig(text: string): Promise<string>;
  chooseConfig(): Promise<{ path: string; text: string } | null>;
  /** Path relative to the config file, or absolute. */
  readFile(path: string): Promise<Uint8Array>;
  chooseFile(title: string, extensions: string[]): Promise<{ path: string; data: Uint8Array } | null>;
  /** Read a file, or null when it doesn't exist. */
  readFileOptional(path: string): Promise<Uint8Array | null>;
  /** Overwrite bytes of an existing file in place (SD image writes). */
  writeFileAt(path: string, offset: number, data: Uint8Array): Promise<void>;
  watchFiles(paths: string[]): Promise<void>;
  onFileChanged(cb: (path: string) => void): void;
  onMenu(cb: (action: string) => void): void;
}

declare global {
  interface Window { host: HostApi }
}
