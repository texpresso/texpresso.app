// The panel in a corner (index.html, #feedback-dialog), its tabs the
// feedback chat and AI assistance (ui/assist.js), each a .pane[data-tab]:
//
//   setupPanel(dialog, { closed }) → panel
//     closed() when people close the panel
//   panel.enable(tab, on)   a tab shown or not (the tab bar: with two)
//   panel.open(tab?)        shows the panel, expanded, at that tab (a click
//                           on its header collapses it to the header, or
//                           expands it)
//   panel.restore({ open }) shows the panel as it was left in this browser
//                           (open, collapsed, closed), or open if never
//   panel.refresh()         the header again: the title and the subtitle
//                           of the tab's pane (data-title, data-subtitle)
//
// The panel moves by its header, and is resized by the grips at its
// corners; it keeps to the corner of the window nearest to where it was
// left. A double-click on the header puts it back. Kept in this browser: the
// corner and the distances to it, a size per tab; always on screen. Not on
// small screens, where it lies along the bottom.
//
// The feedback chat: people write as in a messenger, a few words at a
// time. Each message
// goes to FEEDBACK_URL (config.js; saved by cloudflare/feedback.js) with
// the version of the app, the bundle of the project and a random id of this
// browser (uid), never the document. A name and an e-mail are asked after
// the first message, optional: sent alone, they belong to the messages of
// the same uid.
//
//   setupFeedback(pane, { url, version, bundle, crashes, settings })
//     bundle() → its name; crashes: crash reports are on (said below the
//     greeting, with settings() opening the settings to turn them off)

const UID_KEY = 'texpresso.feedback.uid';
const FROM_KEY = 'texpresso.feedback.from';  // { name, email } given
const LOG_KEY = 'texpresso.feedback.log';    // [{ text, at }] sent from this browser
const LOG_MAX = 50;
const PANEL_KEY = 'texpresso.feedback.panel'; // 'open', 'collapsed', 'closed'
const TAB_KEY = 'texpresso.panel.tab';
// { corner: { x: 'left' | 'right', y: 'top' | 'bottom', dx, dy }, sizes: { [tab]: { w, h } } } (px)
const GEOMETRY_KEY = 'texpresso.panel.geometry';
const MARGIN = 8, MIN_WIDTH = 256, MIN_HEIGHT = 200, DRAG_START = 4;


const GREETING = 'Hi! TeXpresso is in beta. What works, what doesn’t, what do you miss? A few words are enough.';
const ASK_CONTACT = 'Thanks, we read everything! If you would like an answer, leave an e-mail (optional).';

let sessionUid = null;
export function browserUid() {
    try {
        let uid = localStorage.getItem(UID_KEY);
        if (!uid) localStorage.setItem(UID_KEY, uid = crypto.randomUUID());
        return uid;
    } catch {
        return sessionUid ??= crypto.randomUUID();
    }
}

function load(key, fallback) {
    try { return JSON.parse(localStorage.getItem(key)) ?? fallback; } catch { return fallback; }
}
function save(key, value) {
    try { localStorage.setItem(key, JSON.stringify(value)); } catch {}
}

const el = (tag, cls, text) => {
    const e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text != null) e.textContent = text;
    return e;
};
const time = at => new Date(at).toLocaleTimeString([], { hour: '2-digit', minute: '2-digit' });
const day = at => new Date(at).toLocaleDateString([], { weekday: 'short', day: 'numeric', month: 'short' });

export function setupFeedback(pane, { url, version, bundle, crashes = false, settings = null }) {
    const log = pane.querySelector('.log');
    const form = pane.querySelector('.compose');
    const input = form.elements.message;
    const send = form.querySelector('.send');
    let from = load(FROM_KEY, {});
    let asked = false;   // the contact question, once per page
    let lastDay = null;

    // Below the messages: what is sent, and where answers go (kept in this
    // browser, sent with each message: typed once)
    const foot = pane.querySelector('.foot');
    function showFrom() {
        foot.textContent = `Sent with the app’s version (${version}) and this project’s TeX Live, never your documents.`;
        if (!from.email) return;
        const change = el('a', null, 'change');
        change.href = '#';
        change.addEventListener('click', e => { e.preventDefault(); askContact(true); });
        foot.append(el('br'), `We answer at ${from.email} · `, change);
    }
    showFrom();

    async function post(fields) {
        try {
            const resp = await fetch(url, {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({ message: '', ...fields, uid: browserUid(), version, bundle: bundle(),
                                       website: form.elements.website.value }),
            });
            return await resp.json().catch(() => ({ ok: false, error: `HTTP ${resp.status}` }));
        } catch {
            return { ok: false, error: 'Not sent: check the connection.' };
        }
    }

    function scroll() {
        log.scrollTop = log.scrollHeight;
    }
    function dayMark(at) {
        const d = day(at);
        if (d !== lastDay) log.append(el('div', 'day', d === day(Date.now()) ? 'Today' : d));
        lastDay = d;
    }
    function them(text) {
        const m = el('div', 'msg them', text);
        log.append(m);
        scroll();
        return m;
    }
    function me(text, at) {
        dayMark(at);
        const m = el('div', 'msg me', text);
        const meta = el('span', 'meta', time(at));
        m.append(meta);
        log.append(m);
        scroll();
        return { m, meta };
    }

    // A message: shown at once, then sent; a failed one can be sent again
    async function deliver(text, bubble) {
        const at = Date.now();
        const { m, meta } = bubble ?? me(text, at);
        m.classList.remove('failed');
        meta.textContent = 'sending…';
        const reply = await post({ message: text, name: from.name, email: from.email });
        if (!reply.ok) {
            m.classList.add('failed');
            meta.textContent = reply.error ?? 'Not sent.';
            const retry = el('button', null, 'Retry');
            retry.type = 'button';
            retry.addEventListener('click', () => deliver(text, { m, meta }));
            meta.append(retry);
            return;
        }
        meta.textContent = `${time(at)} ✓`;
        const sent = load(LOG_KEY, []);
        sent.push({ text, at });
        save(LOG_KEY, sent.slice(-LOG_MAX));
        if (!from.email && !asked) {
            asked = true;
            askContact();
        }
    }

    function askContact(changing = false) {
        pane.querySelector('form.contact')?.closest('.msg').remove();
        const m = them(changing ? 'Where should we answer?' : ASK_CONTACT);
        const f = el('form', 'contact');
        const name = el('input'); name.name = 'name'; name.placeholder = 'Name'; name.maxLength = 200;
        name.autocomplete = 'name'; name.value = from.name ?? '';
        const email = el('input'); email.name = 'email'; email.type = 'email'; email.placeholder = 'E-mail';
        email.maxLength = 254; email.autocomplete = 'email'; email.value = from.email ?? '';
        const buttons = el('div');
        const ok = el('button', null, 'Save');
        buttons.append(ok);
        f.append(name, email, buttons);
        m.append(f);
        scroll();
        f.addEventListener('submit', async e => {
            e.preventDefault();
            const given = { name: name.value.trim(), email: email.value.trim() };
            if (!given.email && !given.name && !from.email) return email.focus();
            ok.disabled = true;
            const reply = await post(given);
            ok.disabled = false;
            if (!reply.ok) {
                ok.textContent = 'Save again';
                return them(reply.error ?? 'Not saved.');
            }
            from = given;
            save(FROM_KEY, from);
            showFrom();
            f.remove();
            them(from.email ? `Got it, we will answer at ${from.email}.` : from.name ? `Thanks, ${from.name}!` : 'Got it, no e-mail.');
            input.focus();
        });
    }

    // The greeting, then what this browser sent before
    them(GREETING);
    if (crashes) {
        const note = el('div', 'note', 'Crashes are reported automatically: the error, never your documents. ');
        const link = el('a', null, 'Turn off in Settings');
        link.href = '#';
        link.addEventListener('click', e => { e.preventDefault(); settings?.(); });
        note.append(link, '.');
        log.append(note);
    }
    for (const { text, at } of load(LOG_KEY, [])) me(text, at).meta.textContent = `${time(at)} ✓`;

    function fit() {
        input.style.height = 'auto';
        input.style.height = `${input.scrollHeight + 2}px`;
        send.disabled = !input.value.trim();
    }
    input.addEventListener('input', fit);
    input.addEventListener('keydown', e => {
        if (e.key === 'Enter' && !e.shiftKey && !e.isComposing) {
            e.preventDefault();
            form.requestSubmit();
        }
    });
    form.addEventListener('submit', e => {
        e.preventDefault();
        const text = input.value.trim();
        if (!text) return;
        input.value = '';
        fit();
        deliver(text);
    });
}

export function setupPanel(dialog, { closed = null } = {}) {
    const header = dialog.querySelector('header');
    const nav = header.querySelector('.tabs');
    const panes = new Map([...dialog.querySelectorAll('.pane')].map(p => [p.dataset.tab, p]));
    const enabled = new Set();
    // (wanted: the tab chosen last, shown once enabled)
    let tab = null, wanted = null;
    try { wanted = localStorage.getItem(TAB_KEY); } catch {}

    let geometry = load(GEOMETRY_KEY, {});
    const small = matchMedia('(max-width: 600px)');
    const grips = ['top-left', 'top-right', 'bottom-left', 'bottom-right'].map(corner => {
        const grip = el('div', 'grip');
        grip.dataset.corner = corner;
        grip.title = 'Drag to resize';
        dialog.append(grip);
        return grip;
    });

    const pane = () => panes.get(tab);
    const focusInput = () => pane()?.querySelector('textarea')?.focus();
    const scroll = () => {
        const log = pane()?.querySelector('.log');
        if (log) log.scrollTop = log.scrollHeight;
    };
    function refresh() {
        header.querySelector('strong').textContent = pane()?.dataset.title ?? '';
        header.querySelector('small').textContent = pane()?.dataset.subtitle ?? '';
    }
    function select(name, chosen = false) {
        if (chosen && enabled.has(name)) {
            wanted = name;
            try { localStorage.setItem(TAB_KEY, name); } catch {}
        }
        if (!enabled.has(name)) name = [...panes.keys()].find(n => enabled.has(n)) ?? null;
        tab = name;
        for (const [n, p] of panes) p.hidden = n !== name;
        for (const b of nav.querySelectorAll('[data-tab]')) b.setAttribute('aria-selected', String(b.dataset.tab === name));
        dialog.dataset.tab = name ?? '';
        refresh();
        place();
    }

    // Its place and size, as kept, within the window
    const clamp = (v, lo, hi) => Math.max(lo, Math.min(v, hi));
    function place() {
        const style = dialog.style;
        for (const p of ['left', 'right', 'top', 'bottom', 'width', 'height']) style[p] = '';
        const corner = geometry.corner ?? { x: 'right', y: 'bottom' };
        if (small.matches) return;
        const size = geometry.sizes?.[tab];
        if (size) {
            style.width = `${clamp(size.w, MIN_WIDTH, innerWidth - 2 * MARGIN)}px`;
            style.height = `${clamp(size.h, MIN_HEIGHT, innerHeight - 2 * MARGIN)}px`;
        }
        if (!geometry.corner || !dialog.open) return;
        const { width, height } = dialog.getBoundingClientRect();
        style.left = style.right = style.top = style.bottom = 'auto';
        style[corner.x] = `${clamp(corner.dx, MARGIN, innerWidth - width - MARGIN)}px`;
        style[corner.y] = `${clamp(corner.dy, MARGIN, innerHeight - height - MARGIN)}px`;
    }
    addEventListener('resize', place);
    small.addEventListener('change', place);
    const keep = () => save(GEOMETRY_KEY, geometry);

    // Dragged by the header: a click without moving still folds it
    let dragged = false;
    header.addEventListener('pointerdown', e => {
        if (e.button !== 0 || small.matches || e.target.closest('button')) return;
        const start = { x: e.clientX, y: e.clientY, rect: dialog.getBoundingClientRect() };
        let moved = false;
        header.setPointerCapture(e.pointerId);
        const move = e => {
            const dx = e.clientX - start.x, dy = e.clientY - start.y;
            if (!moved && Math.hypot(dx, dy) < DRAG_START) return;
            moved = true;
            dialog.classList.add('moving');
            const { rect } = start, style = dialog.style;
            style.right = style.bottom = 'auto';
            style.left = `${clamp(rect.left + dx, MARGIN, innerWidth - rect.width - MARGIN)}px`;
            style.top = `${clamp(rect.top + dy, MARGIN, innerHeight - rect.height - MARGIN)}px`;
        };
        const up = () => {
            header.removeEventListener('pointermove', move);
            header.removeEventListener('pointerup', up);
            header.removeEventListener('pointercancel', up);
            dialog.classList.remove('moving');
            if (!moved) return;
            dragged = true;
            keepPlace();
        };
        header.addEventListener('pointermove', move);
        header.addEventListener('pointerup', up);
        header.addEventListener('pointercancel', up);
    });
    // Where it was left: kept to the nearest corner
    function keepPlace() {
        const r = dialog.getBoundingClientRect();
        const x = r.left + r.width / 2 < innerWidth / 2 ? 'left' : 'right';
        const y = r.top + r.height / 2 < innerHeight / 2 ? 'top' : 'bottom';
        geometry.corner = { x, y, dx: x === 'left' ? r.left : innerWidth - r.right,
                            dy: y === 'top' ? r.top : innerHeight - r.bottom };
        keep();
        place();
    }
    header.addEventListener('dblclick', e => {
        if (e.target.closest('button')) return;
        geometry = {};
        keep();
        place();
    });

    // Resized by a grip, the opposite corner staying in place
    for (const grip of grips) grip.addEventListener('pointerdown', e => {
        if (e.button !== 0) return;
        e.preventDefault();
        e.stopPropagation();
        const start = { x: e.clientX, y: e.clientY, rect: dialog.getBoundingClientRect() };
        const [y, x] = grip.dataset.corner.split('-');
        grip.setPointerCapture(e.pointerId);
        dialog.classList.add('moving');
        const move = e => {
            const { rect } = start, style = dialog.style;
            const dx = e.clientX - start.x, dy = e.clientY - start.y;
            let { left, top, right, bottom } = rect;
            if (x === 'left') left = clamp(left + dx, MARGIN, right - MIN_WIDTH);
            else right = clamp(right + dx, left + MIN_WIDTH, innerWidth - MARGIN);
            if (y === 'top') top = clamp(top + dy, MARGIN, bottom - MIN_HEIGHT);
            else bottom = clamp(bottom + dy, top + MIN_HEIGHT, innerHeight - MARGIN);
            style.right = style.bottom = 'auto';
            style.left = `${left}px`;
            style.top = `${top}px`;
            style.width = `${right - left}px`;
            style.height = `${bottom - top}px`;
        };
        const up = () => {
            grip.removeEventListener('pointermove', move);
            grip.removeEventListener('pointerup', up);
            grip.removeEventListener('pointercancel', up);
            dialog.classList.remove('moving');
            const r = dialog.getBoundingClientRect();
            geometry.sizes = { ...geometry.sizes, [tab]: { w: Math.round(r.width), h: Math.round(r.height) } };
            keepPlace();
        };
        grip.addEventListener('pointermove', move);
        grip.addEventListener('pointerup', up);
        grip.addEventListener('pointercancel', up);
    });
    function enable(name, on) {
        if (on) enabled.add(name);
        else enabled.delete(name);
        for (const b of nav.querySelectorAll('[data-tab]')) b.hidden = !enabled.has(b.dataset.tab);
        nav.hidden = enabled.size < 2;
        select(enabled.has(wanted) ? wanted : enabled.has(tab) ? tab : name);
        if (!enabled.size && dialog.open) dialog.close();
    }
    for (const b of nav.querySelectorAll('[data-tab]')) b.addEventListener('click', e => {
        e.stopPropagation();
        open(b.dataset.tab);
    });

    // A panel, not a modal dialog: Esc and × close it, the header
    // collapses and expands it; kept for the next visits
    const remember = state => { try { localStorage.setItem(PANEL_KEY, state); } catch {} };
    const close = () => {
        dialog.close();
        remember('closed');
        closed?.();
    };
    header.querySelector('.close').addEventListener('click', e => { e.stopPropagation(); close(); });
    header.addEventListener('click', () => {
        if (dragged) return void (dragged = false);
        const collapsed = dialog.classList.toggle('collapsed');
        remember(collapsed ? 'collapsed' : 'open');
        if (collapsed) return;
        scroll();
        focusInput();
    });
    dialog.addEventListener('keydown', e => {
        if (e.key === 'Escape') { e.preventDefault(); close(); }
    });

    function open(name = tab) {
        select(name, true);
        if (!tab) return;
        dialog.classList.remove('collapsed');
        remember('open');
        if (!dialog.open) dialog.show();
        place();
        scroll();
        focusInput();
    }

    // At start, without taking the focus from the editor
    function restore({ open = true } = {}) {
        let state = null;
        try { state = localStorage.getItem(PANEL_KEY); } catch {}
        if (!tab || state === 'closed' || (!state && !open)) return;
        dialog.classList.toggle('collapsed', state === 'collapsed');
        const focused = document.activeElement;
        dialog.show();
        place();
        scroll();
        focused?.focus?.();
    }
    return { enable, open, restore, refresh };
}
