// Zip archives, compressed with the browser's deflate.
//
//   const blob = await makeZip([[path, bytes], ...]);
//   const entries = await readZip(bytes);   // [[path, bytes], ...] of the files

const encoder = new TextEncoder(), decoder = new TextDecoder();

const CRC_TABLE = (() => {
    const table = new Uint32Array(256);
    for (let n = 0; n < 256; n++) {
        let c = n;
        for (let k = 0; k < 8; k++) c = c & 1 ? 0xedb88320 ^ (c >>> 1) : c >>> 1;
        table[n] = c;
    }
    return table;
})();

function crc32(bytes) {
    let c = 0xffffffff;
    for (let i = 0; i < bytes.length; i++) c = CRC_TABLE[(c ^ bytes[i]) & 0xff] ^ (c >>> 8);
    return (c ^ 0xffffffff) >>> 0;
}

async function deflate(bytes) {
    if (typeof CompressionStream === 'undefined') return null;
    const stream = new Blob([bytes]).stream().pipeThrough(new CompressionStream('deflate-raw'));
    return new Uint8Array(await new Response(stream).arrayBuffer());
}

// MS-DOS date and time
function dosTime(date) {
    return {
        time: date.getHours() << 11 | date.getMinutes() << 5 | date.getSeconds() >> 1,
        date: (date.getFullYear() - 1980) << 9 | (date.getMonth() + 1) << 5 | date.getDate(),
    };
}

export async function makeZip(entries, date = new Date()) {
    const { time, date: day } = dosTime(date);
    const parts = [], central = [];
    let offset = 0;
    for (const [path, data] of entries) {
        const name = encoder.encode(path);
        const crc = crc32(data);
        const deflated = await deflate(data);
        const compress = deflated && deflated.length < data.length;
        const body = compress ? deflated : data;
        // Fields shared by the local and the central headers, from "version
        // needed": UTF-8 names (flag 11), method, time, crc, sizes, name length
        const common = new DataView(new ArrayBuffer(26));
        common.setUint16(0, 20, true);
        common.setUint16(2, 1 << 11, true);
        common.setUint16(4, compress ? 8 : 0, true);
        common.setUint16(6, time, true);
        common.setUint16(8, day, true);
        common.setUint32(10, crc, true);
        common.setUint32(14, body.length, true);
        common.setUint32(18, data.length, true);
        common.setUint16(22, name.length, true);

        const local = new Uint8Array(30);
        new DataView(local.buffer).setUint32(0, 0x04034b50, true);
        local.set(new Uint8Array(common.buffer), 4);
        parts.push(local, name, body);

        const header = new Uint8Array(46);
        const view = new DataView(header.buffer);
        view.setUint32(0, 0x02014b50, true);
        view.setUint16(4, 20, true); // version made by
        header.set(new Uint8Array(common.buffer), 6);
        view.setUint32(42, offset, true);
        central.push(header, name);
        offset += local.length + name.length + body.length;
    }
    const size = central.reduce((n, part) => n + part.length, 0);
    const end = new Uint8Array(22);
    const view = new DataView(end.buffer);
    view.setUint32(0, 0x06054b50, true);
    view.setUint16(8, entries.length, true);
    view.setUint16(10, entries.length, true);
    view.setUint32(12, size, true);
    view.setUint32(16, offset, true);
    return new Blob([...parts, ...central, end], { type: 'application/zip' });
}

async function decompress(format, bytes) {
    const stream = new Blob([bytes]).stream().pipeThrough(new DecompressionStream(format));
    return new Uint8Array(await new Response(stream).arrayBuffer());
}
const inflate = bytes => decompress('deflate-raw', bytes);

// Zstandard (method 93, as written by recent 7-Zip forks, Python 3.14...):
// the browser's when it has it, or fzstd (vendor/, loaded when first needed)
let fzstd = null;
async function unzstd(bytes) {
    try {
        new DecompressionStream('zstd');
    } catch {
        fzstd ??= import('../vendor/fzstd.mjs').catch(err => { fzstd = null; throw err; });
        return (await fzstd).decompress(bytes);
    }
    return decompress('zstd', bytes);
}

export const isZip = bytes => bytes.length >= 4 && bytes[0] === 0x50 && bytes[1] === 0x4b &&
    (bytes[2] === 3 || bytes[2] === 5);

// The files of an archive (stored, deflated or Zstandard; not encrypted, not
// zip64)
export async function readZip(bytes) {
    const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    // End of central directory: 22 bytes, then a comment of up to 64 KiB
    let end = -1;
    for (let i = bytes.length - 22; i >= Math.max(0, bytes.length - 22 - 0xffff); i--)
        if (view.getUint32(i, true) === 0x06054b50) { end = i; break; }
    if (end < 0) throw new Error('not a zip archive');
    const count = view.getUint16(end + 10, true);
    let at = view.getUint32(end + 16, true);
    const entries = [];
    for (let n = 0; n < count; n++) {
        if (view.getUint32(at, true) !== 0x02014b50) throw new Error('invalid zip archive');
        const flags = view.getUint16(at + 8, true), method = view.getUint16(at + 10, true);
        const size = view.getUint32(at + 20, true);
        const nameLength = view.getUint16(at + 28, true);
        const skip = nameLength + view.getUint16(at + 30, true) + view.getUint16(at + 32, true);
        const offset = view.getUint32(at + 42, true);
        const name = decoder.decode(bytes.subarray(at + 46, at + 46 + nameLength));
        at += 46 + skip;
        if (name.endsWith('/')) continue; // a directory
        if (flags & 1) throw new Error(`${name}: encrypted`);
        if (size === 0xffffffff || offset === 0xffffffff) throw new Error(`${name}: zip64 is not supported`);
        const start = offset + 30 + view.getUint16(offset + 26, true) + view.getUint16(offset + 28, true);
        const data = bytes.subarray(start, start + size);
        if (method === 0) entries.push([name, data.slice()]);
        else if (method === 8) entries.push([name, await inflate(data)]);
        else if (method === 93) entries.push([name, await unzstd(data)]);
        else throw new Error(`${name}: unsupported compression method ${method}`);
    }
    return entries;
}
