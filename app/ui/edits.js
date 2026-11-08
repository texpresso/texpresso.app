// Edits: the edits of the texts sent to the engine, to move the places of
// the clock (ui/tags.js) read in a text before them to the text now.
//
// The texts are numbered as they are sent (textVersion, index.html), and the
// engine has the version of those it has (worker.js, tex_set_version in
// engine/src/rmain.c): each entry of its clock is posted with the version
// its text was read in. The engine reads again what an edit changes, but not
// all of it: the titles of a table of contents read back from the .toc
// before the sections are edited are not read again. A place read in
// version v moves with the edits of its file sent after v; the bytes an
// edit replaced have no place now.
//
// The edits since a version are composed once, into the pieces of the text
// kept (cached), and an offset is moved with one search.
//
//   const edits = new Edits();
//   edits.patch(path, version, ranges)  // [from, to, bytes]: bytes from..to of
//                                       // the text sent before replaced, in order
//   edits.whole(path, version, bytes)   // the whole text sent (the edit: what
//                                       // changed between the bytes kept at both ends)
//   edits.forward(path, version, offset, target)   // → the offset in version
//                                       // target (the last by default), or -1
//   edits.backward(path, version, offset, target)  // → the offset in version of
//                                       // one of target: that of the first byte
//                                       // kept from it on
//   edits.prune(version)                // nothing of version or before is asked
//
// Offsets are in bytes; those of the clock are only near them on a line with
// characters of several bytes (columns are code points), and move as well
// unless the line is edited between the start of the line and the place.

const CACHED = 256; // composed edits kept

// The pieces of the text kept by the ranges of an edit, [from, to, at]: the
// bytes from..to of the text before are at at in the text after
function kept(ranges) {
    const out = [];
    let prev = 0, shift = 0;
    for (const [from, to, length] of ranges) {
        if (from > prev) out.push([prev, from, prev + shift]);
        shift += length - (to - from);
        prev = to;
    }
    out.push([prev, Infinity, prev + shift]);
    return out;
}

// The pieces of map (from a version to a text) then of step (from that text
// to the next): from the version to the next text
function compose(map, step) {
    const out = [];
    let j = 0;
    for (const [a, b, c] of map) {
        const end = c + (b - a);
        while (j < step.length && step[j][1] <= c) j++;
        for (let k = j; k < step.length && step[k][0] < end; k++) {
            const [p, q, r] = step[k];
            const x0 = Math.max(c, p), x1 = Math.min(end, q);
            if (x0 < x1) out.push([a + (x0 - c), a + (x1 - c), r + (x0 - p)]);
        }
    }
    return out;
}

// The index of the first of items (in order) with end(item) > x
function search(items, x, end) {
    let lo = 0, hi = items.length;
    while (lo < hi) {
        const mid = (lo + hi) >> 1;
        if (end(items[mid]) <= x) lo = mid + 1;
        else hi = mid;
    }
    return lo;
}

export class Edits {
    constructor() {
        // path → { steps: [{ version, kept }], text: bytes, pending: [ranges] }:
        // the edits, and the text last sent (the patches since not applied)
        this.files = new Map();
        this.cache = new Map(); // `path v0 v1` → the pieces kept from the step v0 to v1
    }

    file(path) {
        let f = this.files.get(path);
        if (!f) this.files.set(path, f = { steps: [], text: null, pending: [] });
        return f;
    }

    step(f, version, ranges) {
        if (ranges.length) f.steps.push({ version, kept: kept(ranges) });
    }

    patch(path, version, ranges) {
        const f = this.file(path);
        this.step(f, version, ranges.map(([from, to, bytes]) => [from, to, bytes.length]));
        if (f.text) f.pending.push(ranges);
    }

    whole(path, version, bytes) {
        const f = this.file(path), old = this.text(f);
        f.text = bytes;
        f.pending = [];
        if (old === bytes) return;
        if (!old) {
            // (the text before is not known: none of it is kept)
            f.steps.push({ version, kept: [] });
            return;
        }
        let p = 0, s = 0;
        while (p < old.length && p < bytes.length && old[p] === bytes[p]) p++;
        while (s < old.length - p && s < bytes.length - p && old[old.length - 1 - s] === bytes[bytes.length - 1 - s]) s++;
        if (p < old.length || p < bytes.length)
            this.step(f, version, [[p, old.length - s, bytes.length - p - s]]);
    }

    // The text last sent of f: with its patches
    text(f) {
        for (const ranges of f.pending) {
            const old = f.text;
            let len = old.length;
            for (const [from, to, bytes] of ranges) len += bytes.length - (to - from);
            const data = new Uint8Array(len);
            let src = 0, dst = 0;
            for (const [from, to, bytes] of ranges) {
                data.set(old.subarray(src, from), dst);
                dst += from - src;
                data.set(bytes, dst);
                dst += bytes.length;
                src = to;
            }
            data.set(old.subarray(src), dst);
            f.text = data;
        }
        f.pending = [];
        return f.text;
    }

    // The pieces kept from version to target, or null if nothing changed
    pieces(path, version, target) {
        const steps = this.files.get(path)?.steps;
        if (!steps?.length || steps.at(-1).version <= version) return null;
        const i = search(steps, version, s => s.version);
        const j = target === Infinity ? steps.length : search(steps, target, s => s.version);
        if (i >= j) return null;
        const key = v => `${path} ${steps[i].version} ${v}`;
        // (the longest composition cached, then the steps after it)
        let k = j, map = null;
        while (k > i && !(map = this.cache.get(key(steps[k - 1].version)))) k--;
        if (!map) { map = steps[i].kept; k = i + 1; }
        if (this.cache.size > CACHED) this.cache.clear();
        for (; k < j; k++) {
            map = compose(map, steps[k].kept);
            this.cache.set(key(steps[k].version), map);
        }
        return map;
    }

    forward(path, version, offset, target = Infinity) {
        const map = this.pieces(path, version, target);
        if (!map) return offset;
        const k = search(map, offset, m => m[1]);
        return k < map.length && map[k][0] <= offset ? map[k][2] + (offset - map[k][0]) : -1;
    }

    backward(path, version, offset, target = Infinity) {
        const map = this.pieces(path, version, target);
        if (!map) return offset;
        const k = search(map, offset, m => m[2] + (m[1] - m[0]));
        if (k === map.length) return map.length ? map.at(-1)[1] : offset;
        const [a, , c] = map[k];
        return offset >= c ? a + (offset - c) : a;
    }

    prune(version) {
        for (const f of this.files.values()) {
            const k = search(f.steps, version, s => s.version);
            if (k) f.steps.splice(0, k);
        }
        this.cache.clear();
    }
}
