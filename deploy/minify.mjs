// Minify the JavaScript of a deployment of the app, in place, keeping the
// names (crash reports stay readable) and a source map of each file out of
// the deployment, to read the stacks of the crash reports.
//
//   node minify.mjs DIR MAPS     the app in DIR (index.html, ui/, ...);
//                                its maps into MAPS (emptied first)
//   node minify.mjs -stack MAPS  a stack (stdin) with the places of the
//                                sources (stdout): "ui/collab.js:1:2345"
//                                becomes "ui/collab.js:120:7"
//
// What is minified: the files of the app (.js, .mjs, with the engines'
// glue), the module of index.html, and those of vendor/ that are not
// minified upstream (VENDOR); not config.js, which deploy.sh check reads.
// Whitespace and syntax only (esbuild's
// --minify-whitespace --minify-syntax): renaming would save little more
// once compressed, and make the stacks unreadable without the maps.
//
// ESBUILD: how to run esbuild (default: npx --yes esbuild@0.28.2).

import { execSync } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';

const VENDOR = ['vendor/opentype.module.js'];
const ESBUILD = process.env.ESBUILD || 'npx --yes esbuild@0.28.2';
const OPTIONS = '--minify-whitespace --minify-syntax --charset=utf8 --sourcemap=external --log-level=warning';
// The module of index.html: in the maps under this name, and where it starts
// in the page
const INLINE = 'index.html.mjs', INLINE_AT = 'index.html.json';

function files(dir, rel = '') {
    return fs.readdirSync(path.join(dir, rel), { withFileTypes: true }).flatMap(e => {
        const p = rel ? `${rel}/${e.name}` : e.name;
        return e.isDirectory() ? files(dir, p) : [p];
    });
}

// (a new file: never through a link, into what it points to)
function replace(file, data) {
    fs.rmSync(file);
    fs.writeFileSync(file, data);
}

function minify(dir, maps) {
    fs.rmSync(maps, { recursive: true, force: true });
    const src = path.join(maps, 'src');
    fs.mkdirSync(src, { recursive: true });
    const chosen = files(dir).filter(p => /\.m?js$/.test(p) && !/\.min\./.test(p) && p !== 'config.js'
                                          && (!p.startsWith('vendor/') || VENDOR.includes(p)));
    // The sources, kept with the maps (the maps name them)
    for (const p of chosen) {
        fs.mkdirSync(path.dirname(path.join(src, p)), { recursive: true });
        fs.copyFileSync(path.join(dir, p), path.join(src, p));
    }
    // The module of index.html: as a file of its own
    const page = fs.readFileSync(path.join(dir, 'index.html'), 'utf8');
    const open = '<script type="module">', at = page.indexOf(open), end = page.indexOf('</script>', at);
    if (at < 0 || end < 0 || page.indexOf(open, end) >= 0) throw new Error('index.html: expected one <script type="module">');
    fs.writeFileSync(path.join(src, INLINE), page.slice(at + open.length, end));
    // One run per extension (esbuild names its outputs .js)
    const out = path.join(maps, 'out');
    // A map: in map/, as the file; the sources it names (relative to it), in src/
    const keepMap = p => {
        const map = JSON.parse(fs.readFileSync(path.join(out, `${p}.map`), 'utf8'));
        const to = path.join(maps, 'map', `${p}.map`);
        map.sources = map.sources.map(s => path.relative(path.dirname(to), path.resolve(path.dirname(path.join(out, p)), s)));
        fs.mkdirSync(path.dirname(to), { recursive: true });
        fs.writeFileSync(to, JSON.stringify(map));
    };
    const run = (list, extra = '') => {
        if (!list.length) return;
        execSync(`${ESBUILD} ${list.map(p => JSON.stringify(path.join(src, p))).join(' ')} `
                 + `--outdir=${JSON.stringify(out)} --outbase=${JSON.stringify(src)} ${OPTIONS} ${extra}`,
                 { stdio: 'inherit' });
    };
    run(chosen.filter(p => p.endsWith('.js')));
    run([...chosen.filter(p => p.endsWith('.mjs')), INLINE], '--out-extension:.js=.mjs');
    let before = 0, after = 0;
    for (const p of chosen) {
        const min = fs.readFileSync(path.join(out, p));
        before += fs.statSync(path.join(dir, p)).size;
        after += min.length;
        replace(path.join(dir, p), min);
        keepMap(p);
    }
    // (on a line of its own: its place in the page is a line number)
    const code = fs.readFileSync(path.join(out, INLINE), 'utf8').trimEnd();
    const head = page.slice(0, at + open.length) + '\n';
    replace(path.join(dir, 'index.html'), head + code + '\n' + page.slice(end));
    keepMap(INLINE);
    // (its first line: in the page deployed, and in the source)
    fs.writeFileSync(path.join(maps, INLINE_AT), JSON.stringify({ line: head.split('\n').length,
                                                                 source: page.slice(0, at + open.length).split('\n').length }));
    before += end - at - open.length;
    after += code.length + 1;
    fs.rmSync(out, { recursive: true });
    console.log(`minified ${chosen.length + 1} scripts: ${before} → ${after} bytes`);
}

// Source maps: the segments of each generated line, [column, source,
// line, column], from the base64 VLQs of "mappings"
function decode(mappings) {
    const B64 = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/';
    const lines = [], state = [0, 0, 0, 0];
    for (const line of mappings.split(';')) {
        const segs = [];
        state[0] = 0;
        for (const seg of line.split(',')) {
            if (!seg) continue;
            const v = [];
            for (let i = 0, n = 0, shift = 0; i < seg.length; i++) {
                const d = B64.indexOf(seg[i]);
                n += (d & 31) << shift;
                if (d & 32) shift += 5;
                else { v.push(n & 1 ? -(n >> 1) : n >> 1); n = shift = 0; }
            }
            for (let k = 0; k < v.length && k < 4; k++) state[k] += v[k];
            if (v.length >= 4) segs.push([...state]);
        }
        lines.push(segs);
    }
    return lines;
}

function stack(maps) {
    const cache = new Map();
    const load = name => {
        if (!cache.has(name)) {
            const file = path.join(maps, 'map', `${name}.map`);
            const map = fs.existsSync(file) ? JSON.parse(fs.readFileSync(file, 'utf8')) : null;
            // (the sources by their path in the app)
            cache.set(name, map && { lines: decode(map.mappings), sources: map.sources.map(s =>
                path.relative(path.join(maps, 'src'), path.resolve(path.dirname(file), s)).replace(INLINE, 'index.html')) });
        }
        return cache.get(name);
    };
    const { line: inlineAt = 0, source: inlineSource = 1 } = fs.existsSync(path.join(maps, INLINE_AT))
        ? JSON.parse(fs.readFileSync(path.join(maps, INLINE_AT), 'utf8')) : {};
    const text = fs.readFileSync(0, 'utf8');
    // (the page: index.html, or nothing once crashes.js took the app's
    // address out, as for all the app's files)
    process.stdout.write(text.replace(/(^|[\s(@])((?:[\w.:-]*\/)*(?:[\w.-]+\.(?:m?js|html))?):(\d+):(\d+)/gm, (all, before, file, l, c) => {
        const at = s => before + s;
        let name = file.replace(/^.*?\/(?=(?:ui|renderer|vendor)\/)/, '').replace(/^.*\/$/, ''), line = +l - 1;
        if (name === '' || name.endsWith('index.html')) {
            if (line < inlineAt - 1) return all;
            file = 'index.html';
            name = INLINE;
            line -= inlineAt - 1;
        }
        const map = load(name), segs = map?.lines[line];
        if (!segs?.length) return all;
        let best = null;
        for (const s of segs) if (s[0] <= +c - 1) best = s;
        if (!best) return all;
        return at(`${map.sources[best[1]]}:${best[2] + (name === INLINE ? inlineSource : 1)}:${best[3] + 1}`);
    }));
}

const [a, b] = process.argv.slice(2);
if (a === '-stack' && b) stack(b);
else if (a && b) minify(a, b);
else {
    console.error('usage: node minify.mjs DIR MAPS | node minify.mjs -stack MAPS < stack');
    process.exit(2);
}
