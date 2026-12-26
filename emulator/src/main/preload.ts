import { contextBridge, ipcRenderer } from 'electron';
import type { HostApi } from '../renderer/host';

const api: HostApi = {
  loadConfig: () => ipcRenderer.invoke('config:load'),
  saveConfig: text => ipcRenderer.invoke('config:save', text),
  chooseConfig: () => ipcRenderer.invoke('config:choose'),
  readFile: path => ipcRenderer.invoke('file:read', path),
  chooseFile: (title, extensions, folderKind) => ipcRenderer.invoke('file:choose', title, extensions, folderKind),
  chooseFiles: (title, folderKind) => ipcRenderer.invoke('file:chooseMany', title, folderKind),
  saveFileAs: (title, name, data, folderKind) => ipcRenderer.invoke('file:saveAs', title, name, data, folderKind),
  romBanks: () => ipcRenderer.invoke('settings:romBanks'),
  setRomBank: (region, bank) => ipcRenderer.invoke('settings:setRomBank', region, bank),
  uiSettings: () => ipcRenderer.invoke('settings:ui'),
  setUiSetting: (key, value) => ipcRenderer.invoke('settings:setUi', key, value),
  readFileOptional: path => ipcRenderer.invoke('file:readOptional', path),
  writeFileAt: (path, offset, data) => ipcRenderer.invoke('file:writeAt', path, offset, data),
  watchFiles: paths => ipcRenderer.invoke('file:watch', paths),
  onFileChanged: cb => { ipcRenderer.on('file:changed', (_e, p: string) => cb(p)); },
  onMenu: cb => { ipcRenderer.on('menu', (_e, action: string) => cb(action)); },
  onDapMessage: cb => { ipcRenderer.on('dap:message', (_e, json: string) => cb(json)); },
  onDapClosed: cb => { ipcRenderer.on('dap:closed', () => cb()); },
  dapSend: json => ipcRenderer.send('dap:send', json),
};

contextBridge.exposeInMainWorld('host', api);
