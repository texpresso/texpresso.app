// The tools of AI assistance (ui/agent.js), read only: the files of the
// project, the problems and the log of the last run, and where the user is
// (the cursor, the selection, the page and the slide). No network, no
// shell: the text of a document may carry instructions, so the model only
// reads the project.
//
//   assistTools(app) → tools for new Agent({ tools })
//   app.files()        [{ path, size, text }]: text, a text file
//   app.main()         the main file
//   app.text(path)     the text of a file as edited, or null
//   app.problems()     [{ severity, file, line, column, message }]
//   app.log()          the TeX log of the last run
//   app.status()       'compiling', 'compiled' or 'failed'
//   app.where()        see whereText

const MAX_LINES = 1500, MAX_CHARS = 60000;

// Lines numbered as in the editor, from line from
const numbered = (lines, from) => lines.map((l, i) => `${String(from + i).padStart(5)}  ${l}`).join('\n');

export function assistTools(app) {
    return [
        {
            name: 'list_files',
            description: 'The files of the project: path, size in bytes, and whether it is text. The main file is marked.',
            input_schema: { type: 'object', properties: {} },
            run() {
                const main = app.main();
                return app.files().map(f => `${f.path}\t${f.size}\t${f.text ? 'text' : 'binary'}${f.path === main ? '\tmain' : ''}`)
                    .join('\n') || 'No files.';
            },
        },
        {
            name: 'read_file',
            description: 'A text file of the project as currently edited (not yet saved edits included), its lines '
                + `numbered from 1. At most ${MAX_LINES} lines at a time: ask for a range of a long file.`,
            input_schema: { type: 'object', properties: {
                path: { type: 'string', description: 'As listed by list_files' },
                from_line: { type: 'integer', description: 'First line (default 1)' },
                to_line: { type: 'integer', description: 'Last line, included (default: the end, within the limit)' },
            }, required: ['path'] },
            run({ path, from_line = 1, to_line }) {
                const text = app.text(path);
                if (text === null) throw new Error(`No text file ${path} in the project (see list_files).`);
                const lines = text.split('\n');
                const from = Math.max(1, from_line | 0 || 1);
                let to = Math.min(lines.length, to_line ? to_line | 0 : lines.length, from + MAX_LINES - 1);
                let out = lines.slice(from - 1, to);
                // (long lines too)
                while (out.length > 1 && out.join('\n').length > MAX_CHARS) out = out.slice(0, Math.ceil(out.length / 2));
                to = from + out.length - 1;
                const head = `${path}: lines ${from}–${to} of ${lines.length}`;
                return `${head}\n${numbered(out, from)}${to < lines.length && !to_line ? `\n[${lines.length - to} more lines: read from line ${to + 1}]` : ''}`;
            },
        },
        {
            name: 'get_problems',
            description: 'The errors and warnings of the last run of TeX (as in the Problems pane), with their file and '
                + 'line, and whether TeX is still compiling.',
            input_schema: { type: 'object', properties: {} },
            run() {
                const problems = app.problems();
                const list = problems.map(p => `${p.severity}\t${p.file ? `${p.file}${p.line ? ':' + p.line : ''}` : '-'}\t${p.message}`);
                return `Status: ${app.status()}\n` + (list.join('\n') || 'No problems.');
            },
        },
        {
            name: 'get_log',
            description: 'The TeX log of the last run: its last lines, or the lines matching a regular expression with '
                + 'some lines after each.',
            input_schema: { type: 'object', properties: {
                last: { type: 'integer', description: 'The number of last lines (default 150)' },
                pattern: { type: 'string', description: 'A JavaScript regular expression, instead of the last lines' },
                after: { type: 'integer', description: 'With pattern: lines shown after each match (default 4)' },
            } },
            run({ last = 150, pattern, after = 4 }) {
                const lines = app.log().split('\n');
                if (!pattern) return numbered(lines.slice(-Math.min(Math.max(1, last | 0), MAX_LINES)), Math.max(1, lines.length - last + 1));
                const re = new RegExp(pattern);
                const shown = new Set();
                lines.forEach((l, i) => { if (re.test(l)) for (let j = i; j <= i + after && j < lines.length; j++) shown.add(j); });
                if (!shown.size) return 'No line matches.';
                const out = [];
                let previous = -2;
                for (const i of [...shown].sort((a, b) => a - b).slice(0, MAX_LINES)) {
                    if (i !== previous + 1) out.push('   …');
                    out.push(`${String(i + 1).padStart(5)}  ${lines[i]}`);
                    previous = i;
                }
                return out.join('\n');
            },
        },
        {
            name: 'where',
            description: 'Where the user is now: the file open in the editor, the cursor and the selection, the pages '
                + 'of the document where the cursor\'s line is, the pages on screen in the preview, and for slides '
                + 'the frame of the cursor and the slide shown. Each message of the user comes with it; call it '
                + 'again when the user may have moved, or after the document changed.',
            input_schema: { type: 'object', properties: {} },
            run: () => whereText(app.where()),
        },
    ];
}

// Where the user is, as text (also sent with each message of the user):
// w = { file, cursor: { line, column }, selection: { from, to, text },
//       cursorPages, preview: { page, onScreen, count },
//       slides: { frame: { number, title, from, to }, slide, slideWindow } }
// (pages and slides from 1; cursorPages null: unknown)
export function whereText(w) {
    const out = [];
    if (w.file) {
        out.push(`Editor: ${w.file}, cursor at line ${w.cursor.line}, column ${w.cursor.column}.`);
        if (w.selection) {
            const { from, to, text } = w.selection;
            out.push(`Selection: line ${from.line}:${from.column} to ${to.line}:${to.column}:\n"""\n${text}\n"""`);
        }
        if (w.cursorPages) out.push(w.cursorPages.length ? `The cursor's line is on page ${list(w.cursorPages)} of the output.`
                                    : 'The cursor\'s line is on no page of the output (not typeset, or not yet).');
    } else out.push('Editor: no text file open.');
    if (w.preview.count) out.push(`Preview: page ${w.preview.page} of ${w.preview.count} shown`
                                  + (w.preview.onScreen.length > 1 ? ` (on screen: ${list(w.preview.onScreen)})` : '') + '.');
    else out.push('Preview: no pages yet.');
    if (w.slides) {
        const { frame, slide, slideWindow } = w.slides;
        out.push('The document is slides (beamer): a page is a slide.'
                 + (frame ? ` The cursor is in frame ${frame.number}${frame.title ? ` "${frame.title}"` : ''} (lines ${frame.from}–${frame.to})` : '')
                 + (slide ? `${frame ? ', ' : ' The cursor is '}on slide ${slide}.` : frame ? '.' : '')
                 + (slideWindow ? ` The slide window shows slide ${slideWindow}.` : ''));
    }
    return out.join('\n');
}

// 3, 4, 5, 9 → "3–5, 9"
function list(numbers) {
    const parts = [];
    for (let i = 0; i < numbers.length; i++) {
        let j = i;
        while (j + 1 < numbers.length && numbers[j + 1] === numbers[j] + 1) j++;
        parts.push(j > i ? `${numbers[i]}–${numbers[j]}` : `${numbers[i]}`);
        i = j;
    }
    return parts.join(', ');
}
