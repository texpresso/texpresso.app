// The VS Code extension of TeXpresso (an experiment): a web extension (no
// Node), whose webview runs the app's engine (JSPI) and draws the pages
// (ocaml/src/vscode_view.ml, media/view.js). The extension sends it the
// files of the workspace folder, and the texts as they are edited.
//
// The engine and the TeX Live files come from an app server
// (texpresso.server: locally, app/server.py), cached by the browser: a
// webview's own resources are not available to its workers.
const vscode = require('vscode');

let panel = null;
let log = '';

function setStatus(text, folder) {
    log += text + '\n';
    // (the tests read it: a web extension writes in the workspace only)
    if (folder && vscode.workspace.getConfiguration('texpresso').get('openOnStart'))
        vscode.workspace.fs.writeFile(vscode.Uri.joinPath(folder.uri, '.texpresso-status'), new TextEncoder().encode(log));
}

// Columns: VS Code counts UTF-16 units, the tags code points, the engine
// bytes (from 1)
const codePoints = (text, units) => [...text.slice(0, units)].length;
const units = (text, points) => [...text].slice(0, points).join('').length;
const utf8 = text => new TextEncoder().encode(text).length;
const unitsOfBytes = (text, bytes) => {
    let n = 0, i = 0;
    for (const c of text) { if (n >= bytes) break; n += utf8(c); i += c.length; }
    return i;
};

// The problems of the engine, as VS Code's
let diagnostics = null;
// What the view says last (in the status bar)
let status = null;

// The outline of the last run (the sections as TeX ran them); while an
// edit is compiled, the symbols wait for the next one (3 s at most)
let outline = { folder: null, entries: [] };
let outlineNext = null;
function outlineSent() {
    if (!outlineNext) { let resolve; outlineNext = new Promise(r => resolve = r); outlineNext.resolve = resolve; }
}
function outlineReceived(folder, entries) {
    outline = { folder, entries };
    outlineNext?.resolve();
    outlineNext = null;
}
const symbols = {
    async provideDocumentSymbols(doc) {
        if (outlineNext) await Promise.race([outlineNext, new Promise(r => setTimeout(r, 3000))]);
        if (vscode.workspace.getWorkspaceFolder(doc.uri) !== outline.folder) return [];
        const path = vscode.workspace.asRelativePath(doc.uri, false);
        const entries = outline.entries.filter(e => e.path === path && e.line <= doc.lineCount);
        const start = e => new vscode.Position(e.line - 1, units(doc.lineAt(e.line - 1).text, e.column));
        // Each entry up to the next one of its level or above; nested in
        // the one above it
        const roots = [], stack = [];
        entries.forEach((e, i) => {
            const next = entries.slice(i + 1).find(f => f.level <= e.level);
            const end = next ? start(next) : doc.lineAt(doc.lineCount - 1).range.end;
            const at = start(e);
            const head = new vscode.Range(at, doc.lineAt(at.line).range.end);
            const symbol = new vscode.DocumentSymbol(e.title || e.kind, e.kind, e.kind === 'frame' ? vscode.SymbolKind.Object : vscode.SymbolKind.Module,
                                                     new vscode.Range(at, end.isBefore(head.end) ? head.end : end), head);
            while (stack.length && stack[stack.length - 1].level >= e.level) stack.pop();
            (stack.length ? stack[stack.length - 1].symbol.children : roots).push(symbol);
            stack.push({ level: e.level, symbol });
        });
        return roots;
    }
};
function showProblems(folder, problems) {
    const byFile = new Map();
    for (const p of problems) {
        if (!p.path || !p.line) continue;
        const uri = vscode.Uri.joinPath(folder.uri, p.path);
        const doc = vscode.workspace.textDocuments.find(d => d.uri.toString() === uri.toString());
        const line = p.line - 1;
        const text = doc && line < doc.lineCount ? doc.lineAt(line).text : '';
        const start = p.column ? unitsOfBytes(text, p.column - 1) : 0;
        const range = new vscode.Range(line, start, line, p.column ? Math.max(start + 1, start) : text.length);
        const severity = p.severity === 'error' ? vscode.DiagnosticSeverity.Error
            : p.severity === 'warning' ? vscode.DiagnosticSeverity.Warning : vscode.DiagnosticSeverity.Information;
        const d = new vscode.Diagnostic(range, p.message, severity);
        d.source = 'TeXpresso';
        if (!byFile.has(uri.toString())) byFile.set(uri.toString(), [uri, []]);
        byFile.get(uri.toString())[1].push(d);
    }
    diagnostics.clear();
    for (const [uri, list] of byFile.values()) diagnostics.set(uri, list);
}

// A place of the pages clicked: in the editor
async function reveal(folder, column, place) {
    const doc = await vscode.workspace.openTextDocument(vscode.Uri.joinPath(folder.uri, place.path));
    const line = Math.min(place.line - 1, doc.lineCount - 1);
    const pos = new vscode.Position(line, units(doc.lineAt(line).text, place.column));
    const editor = await vscode.window.showTextDocument(doc, { viewColumn: column, preserveFocus: false });
    editor.selection = new vscode.Selection(pos, pos);
    editor.revealRange(new vscode.Range(pos, pos), vscode.TextEditorRevealType.InCenterIfOutsideViewport);
    setStatus(`revealed ${place.path}:${pos.line + 1}:${pos.character}`, folder);
}

async function readFiles(folder) {
    const put = {};
    const uris = await vscode.workspace.findFiles(new vscode.RelativePattern(folder, '**/*'), '**/{.git,node_modules,.texpresso-status}/**');
    for (const uri of uris) {
        const path = vscode.workspace.asRelativePath(uri, false);
        const open = vscode.workspace.textDocuments.find(d => d.uri.toString() === uri.toString());
        put[path] = open ? open.getText() : await vscode.workspace.fs.readFile(uri);
    }
    return put;
}

async function showPages(context) {
    const editor = vscode.window.activeTextEditor;
    const doc = editor?.document;
    const folder = doc && vscode.workspace.getWorkspaceFolder(doc.uri);
    if (!folder) { vscode.window.showErrorMessage('TeXpresso: open a .tex file of a workspace folder'); return; }
    const main = vscode.workspace.asRelativePath(doc.uri, false);
    const server = vscode.workspace.getConfiguration('texpresso').get('server').replace(/\/*$/, '/');
    if (server === '/') { vscode.window.showErrorMessage('TeXpresso: set texpresso.server, the address of the app'); return; }
    const origin = new URL(server).origin;
    if (panel) { panel.reveal(vscode.ViewColumn.Beside); return; }
    panel = vscode.window.createWebviewPanel('texpresso.pages', 'TeXpresso: ' + main, vscode.ViewColumn.Beside, {
        enableScripts: true, retainContextWhenHidden: true,
        localResourceRoots: [vscode.Uri.joinPath(context.extensionUri, 'media')],
    });
    const web = path => panel.webview.asWebviewUri(vscode.Uri.joinPath(context.extensionUri, path)).toString();
    const src = panel.webview.cspSource + ' ' + origin;
    panel.webview.html = `<!doctype html><html><head><meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; img-src ${src} blob: data:; style-src ${src} 'unsafe-inline'; font-src ${src} blob: data:; script-src ${src} 'wasm-unsafe-eval' blob:; worker-src blob: ${src}; connect-src ${src} blob: data:;">
<style>
  html, body { height: 100%; margin: 0; }
  body { display: flex; flex-direction: column; background: #8a8a8a; }
  #pages { position: relative; flex: 1; overflow: auto; padding: 16px; display: flex; flex-direction: column; align-items: safe center; gap: 16px; }
  #pages .page { flex: none; position: relative; background: white; box-shadow: 0 1px 4px rgba(0,0,0,.3); user-select: none; }
  #pages .page canvas { display: block; width: 100% !important; height: 100% !important; }
</style></head><body><div id="pages" tabindex="-1"></div>
<script type="module" src="${web('media/view.js')}"></script></body></html>`;
    panel.onDidDispose(() => { panel = null; status.hide(); diagnostics.clear(); });
    panel.webview.onDidReceiveMessage(async m => {
        if (m.type === 'loaded') {
            setStatus('loaded', folder);
            panel.webview.postMessage({ type: 'init', main, server, files: await readFiles(folder) });
            sendCursor(vscode.window.activeTextEditor);
        } else if (m.type === 'reveal') {
            reveal(folder, column, m);
        } else if (m.type === 'outline') {
            outlineReceived(folder, m.entries);
        } else if (m.type === 'problems') {
            showProblems(folder, m.problems);
            setStatus('problems: ' + m.problems.map(p => `${p.severity} ${p.path}:${p.line} ${p.message}`).join(' | '), folder);
        } else if (m.type === 'status') {
            setStatus(m.text, folder);
            // (tests, once the pages are there: the cursor on line 3, then
            // texpresso.testEdit inserted)
            const test = vscode.workspace.getConfiguration('texpresso').get('testEdit');
            if (test && /page\(s\)/.test(m.text) && !panel.tested) {
                panel.tested = 'cursor';
                const pos = new vscode.Position(2, 12);
                editor.selection = new vscode.Selection(pos, pos);
            } else if (test && /page\(s\)/.test(m.text) && panel.tested === 'edit') {
                panel.tested = 'outline';
                const list = await vscode.commands.executeCommand('vscode.executeDocumentSymbolProvider', doc.uri);
                const names = s => s.name + (s.children.length ? ' (' + s.children.map(names).join(', ') + ')' : '');
                setStatus('outline: ' + (list || []).map(names).join(', '), folder);
                panel.webview.postMessage({ type: 'cache' });
            } else if (test && /^caret/.test(m.text) && panel.tested === 'cursor') {
                panel.tested = 'edit';
                const end = doc.getText().indexOf('\\end{document}');
                const we = new vscode.WorkspaceEdit();
                we.insert(doc.uri, doc.positionAt(end), test + '\n');
                setStatus('edit: ' + (await vscode.workspace.applyEdit(we)), folder);
            }
            // (what the view says, in the status bar: the pages, an error)
            status.text = '$(file-pdf) ' + m.text;
            status.show();
        }
    });
    // The cursor of the editor, marked on the pages
    const column = editor.viewColumn;
    let cursorTimer = null;
    function sendCursor(ed) {
        if (!panel || !ed || vscode.workspace.getWorkspaceFolder(ed.document.uri) !== folder) return;
        const d = ed.document, pos = ed.selection.active, text = d.lineAt(pos.line).text;
        panel.webview.postMessage({ type: 'cursor', path: vscode.workspace.asRelativePath(d.uri, false),
                                    line: pos.line + 1, column: codePoints(text, pos.character),
                                    offset: utf8(d.getText(new vscode.Range(0, 0, pos.line, pos.character))) });
    }
    context.subscriptions.push(vscode.window.onDidChangeTextEditorSelection(e => {
        clearTimeout(cursorTimer);
        cursorTimer = setTimeout(() => sendCursor(e.textEditor), 50);
    }));
    // The texts as they are edited
    let timer = null;
    const changed = new Map();
    context.subscriptions.push(vscode.workspace.onDidChangeTextDocument(e => {
        if (!panel || vscode.workspace.getWorkspaceFolder(e.document.uri) !== folder) return;
        changed.set(vscode.workspace.asRelativePath(e.document.uri, false), e.document);
        clearTimeout(timer);
        timer = setTimeout(() => {
            const put = {};
            for (const [path, d] of changed) put[path] = d.getText();
            changed.clear();
            outlineSent();
            panel?.webview.postMessage({ type: 'files', put });
        }, 50);
    }));
}

exports.activate = context => {
    diagnostics = vscode.languages.createDiagnosticCollection('texpresso');
    status = vscode.window.createStatusBarItem(vscode.StatusBarAlignment.Left);
    status.command = 'texpresso.preview';
    context.subscriptions.push(diagnostics, status);
    context.subscriptions.push(vscode.languages.registerDocumentSymbolProvider({ language: 'latex' }, symbols));
    context.subscriptions.push(vscode.commands.registerCommand('texpresso.preview', () => showPages(context)));
    if (vscode.workspace.getConfiguration('texpresso').get('openOnStart')) {
        const go = () => { if (vscode.window.activeTextEditor) showPages(context); else setTimeout(go, 200); };
        go();
    }
};
