// The feedback form (index.html, #feedback-dialog): a message, and
// optionally a name and an e-mail, sent to FEEDBACK_URL (config.js; saved
// by cloudflare/feedback.js) with the version of the app, the bundle of the
// project and a random id of this browser (uid), never the document.
//
//   setupFeedback(dialog, { url, version, bundle })  bundle() → its name
//   → open(): shows the form

const UID_KEY = 'texpresso.feedback.uid';
const FROM_KEY = 'texpresso.feedback.from'; // { name, email } last sent

let sessionUid = null;
function browserUid() {
    try {
        let uid = localStorage.getItem(UID_KEY);
        if (!uid) localStorage.setItem(UID_KEY, uid = crypto.randomUUID());
        return uid;
    } catch {
        return sessionUid ??= crypto.randomUUID();
    }
}

export function setupFeedback(dialog, { url, version, bundle }) {
    const form = dialog.querySelector('form');
    const fields = form.elements; // form.name would be the form's
    const status = dialog.querySelector('.status');
    const send = dialog.querySelector('button[value=send]');
    dialog.querySelector('.sent-with').textContent =
        `Sent with it: the version of the app (${version}) and the TeX Live of this project.`;

    function open() {
        try {
            const from = JSON.parse(localStorage.getItem(FROM_KEY)) ?? {};
            fields.name.value ||= from.name ?? '';
            fields.email.value ||= from.email ?? '';
        } catch {}
        status.textContent = '';
        dialog.showModal();
        fields.message.focus();
    }

    form.addEventListener('submit', async e => {
        if (e.submitter?.value !== 'send') return;
        e.preventDefault();
        const message = fields.message.value.trim();
        if (!message) {
            status.textContent = 'Write a message first.';
            return fields.message.focus();
        }
        const name = fields.name.value.trim(), email = fields.email.value.trim();
        send.disabled = true;
        status.textContent = 'Sending…';
        let reply;
        try {
            const resp = await fetch(url, {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({ message, name, email, uid: browserUid(), version, bundle: bundle(),
                                       website: fields.website.value }),
            });
            reply = await resp.json().catch(() => ({ ok: false, error: `HTTP ${resp.status}` }));
        } catch (err) {
            reply = { ok: false, error: 'The message could not be sent: check the connection, and try again.' };
        }
        send.disabled = false;
        if (!reply.ok) {
            status.textContent = reply.error ?? 'The message could not be sent.';
            return;
        }
        try { localStorage.setItem(FROM_KEY, JSON.stringify({ name, email })); } catch {}
        fields.message.value = '';
        status.textContent = '';
        dialog.close();
        dialog.dispatchEvent(new Event('sent'));
    });

    return { open };
}
