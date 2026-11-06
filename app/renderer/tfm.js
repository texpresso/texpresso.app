// TeX font metrics: only what positioning needs, the character widths.
// Reference: tftopl.web.

export function parseTfm(bytes) {
    const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    const half = i => view.getUint16(2 * i);
    const [lf, lh, bc, ec, nw, nh, nd, ni, nl, nk, ne, np] = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11].map(half);
    if (lf * 4 > bytes.byteLength || bc > ec + 1 || ec > 255)
        throw new Error('invalid TFM file');

    const word = i => view.getUint32(4 * i);
    const header = 6;
    const charInfo = header + lh;
    const widths = charInfo + (ec - bc + 1);

    // Widths are fix_words (12.20 fixed point) relative to the design size.
    const widthTable = [];
    for (let i = 0; i < nw; i++)
        widthTable.push(view.getInt32(4 * (widths + i)) / 2 ** 20);

    const charWidth = new Float64Array(256);
    for (let c = bc; c <= ec; c++)
        charWidth[c] = widthTable[word(charInfo + c - bc) >>> 24] ?? 0;

    // The interword space (parameter 2), relative to the design size
    const params = widths + nw + nh + nd + ni + nl + nk + ne;
    const space = np >= 2 && 4 * (params + 2) <= bytes.byteLength ? view.getInt32(4 * (params + 1)) / 2 ** 20 : 0;

    return {
        checksum: word(header),
        designSize: view.getInt32(4 * (header + 1)) / 2 ** 20, // in points
        // Width of code at the given scale (both in DVI units).
        width: (code, scale) => code < 256 ? charWidth[code] * scale : 0,
        // The interword space at the given scale (DVI units)
        space: scale => space * scale,
    };
}
