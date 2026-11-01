// A zip archive of files, compressed with the browser's deflate.
//
//   const blob = await makeZip([[path, bytes], ...]);

const encoder = new TextEncoder();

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
