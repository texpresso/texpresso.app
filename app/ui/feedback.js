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
    let tab = null;
    try { tab = localStorage.getItem(TAB_KEY); } catch {}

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
    function select(name) {
        if (!enabled.has(name)) name = [...panes.keys()].find(n => enabled.has(n)) ?? null;
        tab = name;
        if (name) try { localStorage.setItem(TAB_KEY, name); } catch {}
        for (const [n, p] of panes) p.hidden = n !== name;
        for (const b of nav.querySelectorAll('[data-tab]')) b.setAttribute('aria-selected', String(b.dataset.tab === name));
        dialog.dataset.tab = name ?? '';
        refresh();
    }
    function enable(name, on) {
        if (on) enabled.add(name);
        else enabled.delete(name);
        for (const b of nav.querySelectorAll('[data-tab]')) b.hidden = !enabled.has(b.dataset.tab);
        nav.hidden = enabled.size < 2;
        select(enabled.has(tab) ? tab : name && on ? name : tab);
        if (!enabled.size && dialog.open) dialog.close();
    }
    for (const b of nav.querySelectorAll('[data-tab]')) b.addEventListener('click', e => {
        e.stopPropagation();
        select(b.dataset.tab);
        open();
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
        select(name);
        if (!tab) return;
        dialog.classList.remove('collapsed');
        remember('open');
        if (!dialog.open) dialog.show();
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
        scroll();
        focused?.focus?.();
    }
    return { enable, open, restore, refresh };
}
