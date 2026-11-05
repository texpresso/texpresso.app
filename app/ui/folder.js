// The folder on disk a project is synced with, both ways (the File System
// Access API: Chrome, Edge and Opera on desktop): a remote of ui/sync.js.
//
//   if (folderSupported()) ...
//   new Sync(project, link, new FolderRemote(link.handle), hooks)
//
// A file's stamp is its modification time and size: there is no reliable
// way yet to be told of changes on disk, the folder is read every POLL_MS.

import { ignoredDir, syncedPaths } from './sync.js';

export const folderSupported = () => typeof globalThis.showDirectoryPicker === 'function';

const POLL_MS = 2000;

// path → FileSystemFileHandle of the files under dir
async function walk(dir, prefix = '', out = new Map()) {
    for await (const [name, handle] of dir.entries()) {
        if (ignoredDir(name)) continue;
        if (handle.kind === 'directory') await walk(handle, prefix + name + '/', out);
        else out.set(prefix + name, handle);
    }
    return out;
}

// The paths of a folder that are synced (for the first link)
export async function folderPaths(handle) {
    return syncedPaths([...(await walk(handle)).keys()]);
}

async function parentOf(root, path, create) {
    let dir = root;
    const parts = path.split('/');
    for (const part of parts.slice(0, -1)) dir = await dir.getDirectoryHandle(part, { create });
    return [dir, parts.at(-1)];
}

const stampOf = file => `${file.lastModified}:${file.size}`;

// Links made before stamps: { hash, mtime, size } entries
export function upgradeFolderLink(link) {
    for (const entry of Object.values(link.base))
        if (entry.stamp === undefined && entry.mtime !== undefined) {
            entry.stamp = `${entry.mtime}:${entry.size}`;
            delete entry.mtime;
            delete entry.size;
        }
    return link;
}

export class FolderRemote {
    constructor(handle) {
        this.handle = handle;
        this.pollMs = POLL_MS;
    }

    get name() { return this.handle.name; }
    get where() { return `the folder ${this.handle.name}`; }

    // Permission to read and write, asked if needed (prompt: only from a
    // click). Granted for the session, or for good in an installed app.
    async permitted(prompt = false) {
        const mode = { mode: 'readwrite' };
        if (await this.handle.queryPermission(mode) === 'granted') return true;
        return prompt && await this.handle.requestPermission(mode) === 'granted';
    }

    async list() {
        const out = new Map();
        for (const [path, handle] of await walk(this.handle)) {
            const file = await handle.getFile();
            out.set(path, { stamp: stampOf(file), size: file.size, read: async () => new Uint8Array(await file.arrayBuffer()) });
        }
        return out;
    }

    async write(path, data) {
        const [dir, name] = await parentOf(this.handle, path, true);
        const handle = await dir.getFileHandle(name, { create: true });
        const writable = await handle.createWritable();
        await writable.write(data);
        await writable.close();
        return stampOf(await handle.getFile());
    }

    async remove(path) {
        try {
            const [dir, name] = await parentOf(this.handle, path, false);
            await dir.removeEntry(name);
        } catch (err) {
            if (err?.name !== 'NotFoundError') throw err;
        }
    }

    failure(err) {
        return err?.name === 'NotAllowedError' ? 'permission' : err?.name === 'NotFoundError' ? 'gone' : null;
    }
}
