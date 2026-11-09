// The changes of AI assistance under review in the editor. A change is
// made at once (the document compiles with it), and stays marked until the
// user accepts it (✓: the marks go) or rejects it (✕: the text before it
// comes back): the text inserted is green, the text removed shown struck
// out where it was.
//
//   const review = new Review({ Decoration, ViewPlugin, path, restore, remove, changed })
//     path() → the path of the file in the editor
//     restore(path, from, to, text): put text back in place of from–to
//     remove(path): delete a file created (its change undone)
//     changed(): the changes under review changed (to show their count)
//   review.extension                  for the editor's states
//   review.add(path, hunks)           [{ from, to, deleted, created }] in the text
//                                     now (created: the file, all of it)
//   review.accept(path, id) / review.reject(path, id) / acceptAll() / rejectAll()
//   review.pending()                  [{ path, id, from }] in the order of the files
//   review.takeRejected()             [{ path, line, deleted, inserted, created }]
//                                     rejected since last asked, for the model
//
// A change undone in the editor (undo) leaves the review.

let nextId = 1;

// A widget of the editor (CodeMirror's WidgetType, which the bundle does
// not export: the same methods)
class Widget {
    constructor(kind, hunk, review, path) {
        this.kind = kind;
        this.hunk = hunk;
        this.review = review;
        this.path = path;
        this.text = kind === 'deleted' ? hunk.deleted : '';
    }
    eq(other) { return other.kind === this.kind && other.hunk === this.hunk && other.text === this.text; }
    compare(other) { return this === other || (other.constructor === this.constructor && this.eq(other)); }
    updateDOM() { return false; }
    get estimatedHeight() { return -1; }
    get lineBreaks() { return 0; }
    ignoreEvent() { return true; }
    coordsAt() { return null; }
    get isHidden() { return false; }
    get editable() { return false; }
    destroy() {}
    toDOM() {
        const span = document.createElement('span');
        if (this.kind === 'deleted') {
            span.className = 'cm-ai-deleted';
            span.textContent = this.text;
            span.title = 'Removed by AI assistance';
            return span;
        }
        span.className = 'cm-ai-review';
        const button = (text, title, action) => {
            const b = document.createElement('button');
            b.type = 'button';
            b.textContent = text;
            b.title = title;
            b.addEventListener('mousedown', e => e.preventDefault());
            b.addEventListener('click', e => {
                e.preventDefault();
                action(this.path, this.hunk.id);
            });
            span.append(b);
        };
        button('✓', 'Keep this change', (p, id) => this.review.accept(p, id));
        button('✕', this.hunk.created ? 'Delete this file' : 'Undo this change', (p, id) => this.review.reject(p, id));
        return span;
    }
}

export class Review {
    constructor({ Decoration, ViewPlugin, path, restore, remove, changed }) {
        this.hunks = new Map(); // path → [{ id, from, to, deleted }]
        this.rejected = [];
        this.path = path;
        this.restore = restore;
        this.remove = remove;
        this.changed = changed;
        const review = this;
        const build = view => {
            const path = review.path(), length = view.state.doc.length;
            const ranges = [];
            for (const h of review.hunks.get(path) ?? []) {
                const from = Math.min(h.from, length), to = Math.min(Math.max(h.to, from), length);
                if (to > from) ranges.push(Decoration.mark({ class: 'cm-ai-inserted' }).range(from, to));
                if (h.deleted) ranges.push(Decoration.widget({ widget: new Widget('deleted', h, review, path), side: -1 }).range(from));
                ranges.push(Decoration.widget({ widget: new Widget('buttons', h, review, path), side: 1 }).range(to));
            }
            return Decoration.set(ranges, true);
        };
        this.extension = ViewPlugin.fromClass(class {
            constructor(view) { this.decorations = build(view); }
            update(u) {
                const hunks = review.hunks.get(review.path());
                if (u.docChanged && hunks?.length) {
                    const undone = u.transactions.some(t => t.isUserEvent('undo') || t.isUserEvent('redo'));
                    const kept = hunks.filter(h => {
                        // (undone: the change touched by an undo leaves)
                        let touched = false;
                        if (undone) u.changes.iterChangedRanges((fromA, toA) => {
                            if (fromA <= h.to && toA >= h.from) touched = true;
                        });
                        if (touched) return false;
                        const from = u.changes.mapPos(h.from, h.to > h.from ? 1 : -1);
                        h.to = Math.max(from, u.changes.mapPos(h.to, -1));
                        h.from = from;
                        return true;
                    });
                    if (kept.length !== hunks.length) review.set(review.path(), kept);
                }
                this.decorations = build(u.view);
            }
        }, { decorations: v => v.decorations });
    }

    // (changed after the update of the editor in progress, if any)
    set(path, hunks) {
        if (hunks.length) this.hunks.set(path, hunks);
        else this.hunks.delete(path);
        queueMicrotask(() => this.changed());
    }

    add(path, hunks) {
        this.set(path, [...this.hunks.get(path) ?? [], ...hunks.map(h => ({ ...h, id: nextId++ }))]
            .sort((a, b) => a.from - b.from));
    }

    accept(path, id) {
        this.set(path, (this.hunks.get(path) ?? []).filter(h => h.id !== id));
    }

    reject(path, id) {
        const h = this.hunks.get(path)?.find(h => h.id === id);
        if (!h) return;
        if (h.created) {
            // (with the changes made in it since)
            this.set(path, []);
            this.rejected.push({ path, line: 1, deleted: '', inserted: '', created: true });
            return this.remove(path);
        }
        this.set(path, this.hunks.get(path).filter(x => x !== h));
        const inserted = this.restore(path, h.from, h.to, h.deleted);
        this.rejected.push({ path, line: inserted.line, deleted: h.deleted, inserted: inserted.text });
    }

    acceptAll() {
        this.hunks.clear();
        queueMicrotask(() => this.changed());
    }

    rejectAll() {
        // (from the end of each file: the places before stay)
        for (const [path, hunks] of [...this.hunks])
            for (const h of [...hunks].sort((a, b) => b.from - a.from)) this.reject(path, h.id);
    }

    pending() {
        return [...this.hunks].flatMap(([path, hunks]) => hunks.map(h => ({ path, id: h.id, from: h.from })));
    }

    takeRejected() {
        const rejected = this.rejected;
        this.rejected = [];
        return rejected;
    }
}
