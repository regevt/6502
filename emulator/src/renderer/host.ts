/** API the preload script exposes to the renderer as `window.host`. */
export interface HostApi {
  /** null when no config has been chosen yet (first run of the installed app). */
  loadConfig(): Promise<{ path: string; text: string } | null>;
  saveConfig(text: string): Promise<string>;
  chooseConfig(): Promise<{ path: string; text: string } | null>;
  /** Path relative to the config file, or absolute. */
  readFile(path: string): Promise<Uint8Array>;
  /** folderKind ("binary", "serial"): open in, and remember, the last folder used for that kind of file. */
  chooseFile(title: string, extensions: string[], folderKind?: string): Promise<{ path: string; data: Uint8Array } | null>;
  /** Pick several files (any type); remembers the folder under folderKind. */
  chooseFiles(title: string, folderKind: string): Promise<{ path: string; data: Uint8Array }[]>;
  /** Save data through a Save dialog; returns the path, or null when cancelled. */
  saveFileAs(title: string, name: string, data: Uint8Array, folderKind: string): Promise<string | null>;
  /** The ROM bank switches as last set, by region name. */
  romBanks(): Promise<Record<string, string>>;
  setRomBank(region: string, bank: string): Promise<void>;
  /** Window layout choices kept in settings.json. */
  uiSettings(): Promise<Record<string, unknown>>;
  setUiSetting(key: string, value: unknown): Promise<void>;
  /** Read a file, or null when it doesn't exist. */
  readFileOptional(path: string): Promise<Uint8Array | null>;
  /** Overwrite bytes of an existing file in place (SD image writes). */
  writeFileAt(path: string, offset: number, data: Uint8Array): Promise<void>;
  watchFiles(paths: string[]): Promise<void>;
  onFileChanged(cb: (path: string) => void): void;
  onMenu(cb: (action: string) => void): void;
  /** VS Code debugging (see dap.ts): messages from the debugger, its going away, and replies. */
  onDapMessage(cb: (json: string) => void): void;
  onDapClosed(cb: () => void): void;
  dapSend(json: string): void;
}

declare global {
  interface Window { host: HostApi }
}
