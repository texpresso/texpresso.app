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
    panel = vscode.window.createWebviewPanel('texpresso.pages', 'TeXpresso', vscode.ViewColumn.Beside, {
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
    panel.onDidDispose(() => { panel = null; });
    panel.webview.onDidReceiveMessage(async m => {
        if (m.type === 'loaded') {
            setStatus('loaded', folder);
            panel.webview.postMessage({ type: 'init', main, server, files: await readFiles(folder) });
        } else if (m.type === 'status') {
            setStatus(m.text, folder);
            // (tests: an edit once the pages are there, texpresso.testEdit)
            const test = vscode.workspace.getConfiguration('texpresso').get('testEdit');
            if (test && /page\(s\)/.test(m.text) && !panel.tested) {
                panel.tested = true;
                const end = doc.getText().indexOf('\\end{document}');
                const we = new vscode.WorkspaceEdit();
                we.insert(doc.uri, doc.positionAt(end), test + '\n');
                setStatus('edit: ' + (await vscode.workspace.applyEdit(we)), folder);
            }
            panel.title = 'TeXpresso: ' + m.text;
        }
    });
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
            panel?.webview.postMessage({ type: 'files', put });
        }, 50);
    }));
}

exports.activate = context => {
    context.subscriptions.push(vscode.commands.registerCommand('texpresso.preview', () => showPages(context)));
    if (vscode.workspace.getConfiguration('texpresso').get('openOnStart')) {
        const go = () => { if (vscode.window.activeTextEditor) showPages(context); else setTimeout(go, 200); };
        go();
    }
};
