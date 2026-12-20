import { contextBridge, ipcRenderer } from 'electron';
import type { HostApi } from '../renderer/host';

const api: HostApi = {
  loadConfig: () => ipcRenderer.invoke('config:load'),
  saveConfig: text => ipcRenderer.invoke('config:save', text),
  chooseConfig: () => ipcRenderer.invoke('config:choose'),
  readFile: path => ipcRenderer.invoke('file:read', path),
  chooseFile: (title, extensions) => ipcRenderer.invoke('file:choose', title, extensions),
  readFileOptional: path => ipcRenderer.invoke('file:readOptional', path),
  writeFileAt: (path, offset, data) => ipcRenderer.invoke('file:writeAt', path, offset, data),
  watchFiles: paths => ipcRenderer.invoke('file:watch', paths),
  onFileChanged: cb => { ipcRenderer.on('file:changed', (_e, p: string) => cb(p)); },
  onMenu: cb => { ipcRenderer.on('menu', (_e, action: string) => cb(action)); },
};

contextBridge.exposeInMainWorld('host', api);
