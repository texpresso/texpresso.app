// Who wrote what, in a shared file: the text inserted by the other peers is
// underlined with their color. Yjs keeps the client that inserted each
// character, and the awareness of the peers tells whose client it is
// (Shared.authors). A client lasts as long as the page: only what the peers
// wrote since they opened the project is marked, and nothing is stored.
//
//   authorship(ytext, shared, enabled)   // an editor extension
//   refreshAuthors(view)                  // after enabled() changed

import { Decoration, ViewPlugin, StateEffect } from '../vendor/codemirror/codemirror.js';

const refresh = StateEffect.define();
const DELAY = 150; // ms after an edit: the marks are computed again

export const refreshAuthors = view => view.dispatch({ effects: refresh.of(null) });

// The text as runs of [from, to, client]
function runs(ytext) {
    const result = [];
    let pos = 0;
    for (let item = ytext._start; item; item = item.right) {
        if (item.deleted || !item.countable) continue;
        const client = item.id.client, last = result.at(-1);
        if (last?.[2] === client) last[1] += item.length;
        else result.push([pos, pos + item.length, client]);
        pos += item.length;
    }
    return result;
}

const marks = new Map(); // name and color → Decoration
function mark({ name, color }) {
    const key = `${color} ${name}`;
    let m = marks.get(key);
    if (!m) marks.set(key, m = Decoration.mark({ class: 'cm-author', attributes: { style: `--author: ${color}`, title: name } }));
    return m;
}

export function authorship(ytext, shared, enabled) {
    return ViewPlugin.fromClass(class {
        constructor(view) {
            this.view = view;
            this.timer = null;
            this.decorations = this.build(view);
            // A new author: their text gets marked
            this.onAwareness = () => shared.authors.size !== this.known && this.schedule();
            shared.awareness.on('change', this.onAwareness);
        }

        build(view) {
            this.known = shared.authors.size;
            // Local edits reach the Y.Text after the editor: wait until both agree
            if (!enabled() || ytext.length !== view.state.doc.length) return Decoration.none;
            const ranges = [];
            for (const [from, to, client] of runs(ytext)) {
                const user = client !== ytext.doc.clientID && shared.authors.get(client);
                if (user && to > from) ranges.push(mark(user).range(from, to));
            }
            return Decoration.set(ranges);
        }

        schedule() {
            clearTimeout(this.timer);
            this.timer = setTimeout(() => refreshAuthors(this.view), DELAY);
        }

        update(update) {
            if (update.transactions.some(tr => tr.effects.some(e => e.is(refresh))))
                this.decorations = this.build(update.view);
            else if (update.docChanged) {
                this.decorations = this.decorations.map(update.changes);
                this.schedule();
            }
        }

        destroy() {
            clearTimeout(this.timer);
            shared.awareness.off('change', this.onAwareness);
        }
    }, { decorations: plugin => plugin.decorations });
}
