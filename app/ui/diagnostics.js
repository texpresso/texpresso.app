// Problems of a compilation: { severity: 'error' | 'warning' | 'info', file,
// line, column, message, error }, file, line and column being null when
// unknown (column: in bytes from 1, where the engine places an error), error
// the index of an error in the clock of the engine (its trace: QUERY.trace),
// or null.
//
// - errors and some warnings come from the diagnostics channel of the engine
//   (CHAN_DIAG in rmain.c): records 'E' or 'W', "#N#" (an error the clock
//   recorded), "file:line:column: message", '\0';
// - LaTeX, package and class warnings, and bad boxes, are found in the log.
//   Their file is the innermost one open at that point: TeX prints "(name"
//   when it opens a file and ")" when it closes it.

const decoder = new TextDecoder();

// "./name" → "name"
const cleanFile = name => name.replace(/^(?:\.\/+)+/, '');

export function parseDiagnostics(bytes) {
    const problems = [];
    for (const record of decoder.decode(bytes).split('\0')) {
        if (!record) continue;
        const severity = record[0] === 'E' ? 'error' : 'warning';
        let text = record.slice(1);
        let file = null, line = null, column = null, error = null;
        const n = /^#(\d+)#/.exec(text);
        if (n) {
            error = +n[1];
            text = text.slice(n[0].length);
        }
        const m = /^(.*?):(\d+)(?::(\d+))?: /s.exec(text);
        if (m) {
            file = cleanFile(m[1]);
            line = +m[2];
            column = m[3] ? +m[3] : null;
            text = text.slice(m[0].length);
        }
        // The "! " of the terminal, should a message start with it
        text = text.trim().replace(/^(?:!\s*)+/, '').trim();
        // Explanations of a warning come as more warnings, without location
        const last = problems.at(-1);
        if (!m && severity === 'warning' && last?.severity === 'warning' && /^[a-z]/.test(text)) {
            last.message += ' ' + text;
            continue;
        }
        if (text) problems.push({ severity, file, line, column, message: text, error });
    }
    return problems;
}

const WARNING_START = /^(?:(LaTeX|Package|Class|Module)\s*(\S*)\s+Warning:|LaTeX Font Warning:|(Overfull|Underfull) \\[hv]box)/;

// Warnings of the log text
export function parseLog(log) {
    const problems = [];
    const lines = log.split('\n');
    const stack = []; // files open at the current position
    // Update the file stack with the parentheses of a line (outside warnings)
    const scanFiles = text => {
        const re = /\((?:"([^"]+)"|([^\s()"]+))|\)/g;
        let m;
        while ((m = re.exec(text))) {
            if (m[0] === ')') { stack.pop(); continue; }
            const name = m[1] ?? m[2];
            // Something that looks like a file name; otherwise a parenthesis
            // of the text, which is closed by its ")"
            stack.push(/[./]/.test(name) && !/^\d/.test(name) ? cleanFile(name) : null);
        }
    };
    const currentFile = () => {
        for (let i = stack.length - 1; i >= 0; i--) if (stack[i]) return stack[i];
        return null;
    };

    for (let i = 0; i < lines.length; i++) {
        const text = lines[i];
        const m = WARNING_START.exec(text);
        if (!m) { scanFiles(text); continue; }
        // A warning continues on the following lines up to a blank line
        // (package warnings indent them with "(name)")
        let message = text, j = i + 1;
        if (!m[3]) {
            while (j < lines.length && lines[j].trim() && !WARNING_START.test(lines[j])) {
                message += ' ' + lines[j].replace(/^\([^)]*\)\s*/, '').trim();
                j++;
            }
        }
        i = j - 1;
        let line = null, severity = 'warning';
        let lm = /on input line (\d+)\.?/.exec(message);
        if (lm) line = +lm[1];
        if (m[3]) {
            severity = 'info';
            lm = /at lines? (\d+)/.exec(message);
            if (lm) line = +lm[1];
            message = message.replace(/\s+in (paragraph|alignment) at lines?.*$/, '').replace(/\s+detected at line.*$/, '');
        }
        message = message.replace(/^LaTeX(?: Font)? Warning:\s*/, '')
            .replace(/^(?:Package|Class|Module)\s+(\S+)\s+Warning:\s*/, '$1: ');
        message = message.replace(/\s*on input line \d+\.?/, '').replace(/\s+/g, ' ').trim();
        problems.push({ severity, file: currentFile(), line, message });
    }
    return problems;
}

// Errors first, then warnings and bad boxes, in order of position
export function collectProblems(diag, log, fatal = null) {
    const problems = [...parseDiagnostics(diag), ...parseLog(log)];
    if (fatal && !problems.some(p => p.severity === 'error'))
        problems.push({ severity: 'error', file: null, line: null, message: fatal });
    const rank = { error: 0, warning: 1, info: 2 };
    const seen = new Set();
    return problems
        .filter(p => {
            const key = `${p.severity}\n${p.file}\n${p.line}\n${p.column}\n${p.message}`;
            if (seen.has(key)) return false;
            seen.add(key);
            return true;
        })
        .map((p, i) => ({ ...p, i }))
        .sort((a, b) => rank[a.severity] - rank[b.severity] || a.i - b.i);
}
