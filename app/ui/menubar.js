// The main menu: a bar of menus (Project, Edit, View...), as in desktop
// apps, so that the actions can be read rather than guessed from icons.
//
//   const bar = new MenuBar(nav, menus, { compact: () => bool });
//   menus: [{ label, items: () => [item | null (a separator)] }]
//   item: { label, action, shortcut, checked, disabled, hidden, submenu: [item] }
//   bar.render()   // after compact() changed (one ☰ menu of all the menus)
//   (f10: false, a menu that is not the main one)
//
// The items are made when a menu opens (their state is that of the moment).
// A menu opens on a click, then the others on hover; the arrow keys move in
// and between the menus, Enter runs an item, Esc closes. F10 goes to the bar.

export class MenuBar {
    constructor(nav, menus, { compact = () => false, f10 = true } = {}) {
        Object.assign(this, { nav, menus, compact });
        this.open = null; // { index, panel, trigger }
        nav.setAttribute('role', 'menubar');
        document.addEventListener('pointerdown', e => {
            if (this.open && !this.nav.contains(e.target) && !e.target.closest?.('.menu-panel')) this.close();
        }, true);
        document.addEventListener('keydown', e => {
            if (f10 && e.key === 'F10' && !e.shiftKey && !e.ctrlKey && !e.metaKey && !e.altKey) {
                e.preventDefault();
                this.triggers[0]?.focus();
            }
        });
        window.addEventListener('resize', () => this.close());
        window.addEventListener('blur', () => this.close());
        this.render();
    }

    // The menus shown: all of them, or one ☰ with them all (compact)
    get shown() {
        return this.compact()
            ? [{ label: '☰', title: 'Menu', items: () => this.menus.flatMap((m, i) =>
                [...(i ? [null] : []), { heading: m.label }, ...m.items()]) }]
            : this.menus;
    }

    render() {
        this.close();
        this.triggers = this.shown.map((m, i) => {
            const b = document.createElement('button');
            b.className = 'menu-trigger';
            b.textContent = m.label;
            if (m.title) b.title = b.ariaLabel = m.title;
            b.setAttribute('role', 'menuitem');
            b.setAttribute('aria-haspopup', 'menu');
            b.setAttribute('aria-expanded', 'false');
            b.tabIndex = i ? -1 : 0;
            b.addEventListener('click', () => this.open?.index === i ? this.close() : this.show(i));
            b.addEventListener('pointerenter', () => { if (this.open && this.open.index !== i) this.show(i); });
            b.addEventListener('keydown', e => this.triggerKey(e, i));
            return b;
        });
        this.nav.replaceChildren(...this.triggers);
    }

    triggerKey(e, i) {
        const n = this.triggers.length;
        const go = j => { this.triggers[(j + n) % n].focus(); if (this.open) this.show((j + n) % n); };
        if (e.key === 'ArrowRight') go(i + 1);
        else if (e.key === 'ArrowLeft') go(i - 1);
        else if (e.key === 'ArrowDown' || e.key === 'Enter' || e.key === ' ') this.show(i, true);
        else if (e.key === 'Escape') this.close();
        else return;
        e.preventDefault();
    }

    // Open menu i, below its trigger (focus: its first item)
    show(i, focus = false) {
        this.close(false);
        const trigger = this.triggers[i], panel = this.panel(this.shown[i].items(), 0);
        trigger.setAttribute('aria-expanded', 'true');
        trigger.classList.add('open');
        const r = trigger.getBoundingClientRect();
        // (below it, scrolling when the window is too short)
        panel.style.maxHeight = `${innerHeight - r.bottom - 4}px`;
        this.place(panel, r.left, r.bottom, null);
        this.open = { index: i, panel, trigger, sub: null };
        if (focus) panel.querySelector('[role^=menuitem]:not(:disabled)')?.focus();
    }

    close(refocus = false) {
        const o = this.open;
        if (!o) return;
        o.sub?.remove();
        o.panel.remove();
        o.trigger.setAttribute('aria-expanded', 'false');
        o.trigger.classList.remove('open');
        this.open = null;
        if (refocus) o.trigger.focus();
    }

    // A panel of items; level 1: a submenu
    panel(items, level) {
        const panel = document.createElement('div');
        panel.className = 'menu-panel';
        panel.setAttribute('role', 'menu');
        for (const item of items) {
            if (item === null) {
                if (panel.lastChild && panel.lastChild.tagName !== 'HR') panel.append(document.createElement('hr'));
                continue;
            }
            if (item.hidden) continue;
            if (item.heading) {
                const h = document.createElement('div');
                h.className = 'menu-heading';
                h.textContent = item.heading;
                panel.append(h);
                continue;
            }
            const b = document.createElement('button');
            const checkable = item.checked !== undefined;
            b.setAttribute('role', checkable ? 'menuitemcheckbox' : 'menuitem');
            if (checkable) b.setAttribute('aria-checked', String(!!item.checked));
            b.disabled = !!item.disabled;
            const mark = document.createElement('span');
            mark.className = 'menu-check';
            mark.textContent = item.checked ? '✓' : '';
            const label = document.createElement('span');
            label.className = 'menu-label';
            label.textContent = item.label;
            const right = document.createElement('kbd');
            right.textContent = item.submenu ? '▸' : item.shortcut ?? '';
            b.append(mark, label, right);
            if (item.submenu) {
                b.setAttribute('aria-haspopup', 'menu');
                const open = (focus = false) => this.showSub(b, item.submenu, level, focus);
                b.addEventListener('click', () => open(true));
                b.addEventListener('pointerenter', () => open());
                b.addEventListener('keydown', e => {
                    if (e.key === 'ArrowRight') { e.preventDefault(); e.stopPropagation(); open(true); }
                });
            } else {
                b.addEventListener('pointerenter', () => { if (level === 0) this.closeSub(); });
                b.addEventListener('click', () => {
                    this.close();
                    item.action?.();
                });
            }
            panel.append(b);
        }
        if (panel.lastChild?.tagName === 'HR') panel.lastChild.remove();
        panel.addEventListener('keydown', e => this.panelKey(e, panel, level));
        document.body.append(panel);
        return panel;
    }

    showSub(button, items, level, focus) {
        const o = this.open;
        if (!o || level > 0) return;
        if (o.sub?.owner !== button) {
            this.closeSub();
            const sub = this.panel(items, 1);
            sub.owner = button;
            const r = button.getBoundingClientRect();
            this.place(sub, r.right - 2, r.top - 4, r.left + 2);
            o.sub = sub;
            for (const b of o.panel.querySelectorAll('button')) b.classList.toggle('open', b === button);
            button.setAttribute('aria-expanded', 'true');
        }
        if (focus) o.sub.querySelector('[role^=menuitem]:not(:disabled)')?.focus();
    }

    closeSub(refocus = false) {
        const sub = this.open?.sub;
        if (!sub) return;
        sub.remove();
        sub.owner.setAttribute('aria-expanded', 'false');
        sub.owner.classList.remove('open');
        if (refocus) sub.owner.focus();
        this.open.sub = null;
    }

    panelKey(e, panel, level) {
        const items = [...panel.querySelectorAll('[role^=menuitem]:not(:disabled)')];
        const i = items.indexOf(document.activeElement);
        if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
            const n = items.length, d = e.key === 'ArrowDown' ? 1 : -1;
            items[i < 0 ? (d > 0 ? 0 : n - 1) : (i + d + n) % n]?.focus();
        } else if (e.key === 'Escape') {
            if (level) this.closeSub(true);
            else this.close(true);
        } else if (e.key === 'ArrowLeft') {
            if (level) this.closeSub(true);
            else this.move(-1);
        } else if (e.key === 'ArrowRight') {
            this.move(1);
        } else if (e.key === 'Enter' || e.key === ' ') {
            document.activeElement?.click();
        } else if (e.key === 'Tab') {
            this.close(true);
            return;
        } else return;
        e.preventDefault();
    }

    // The menu before or after the one open
    move(d) {
        const n = this.triggers.length, j = (this.open.index + d + n) % n;
        this.show(j, true);
        this.triggers[j].tabIndex = 0;
    }

    // A panel at (x, y), kept in the window (or left of alt when it would
    // go out on the right)
    place(panel, x, y, alt) {
        panel.style.left = '0px';
        panel.style.top = '0px';
        const { offsetWidth: w, offsetHeight: h } = panel;
        if (x + w > innerWidth - 4) x = alt !== null ? alt - w : innerWidth - 4 - w;
        panel.style.left = `${Math.max(4, x)}px`;
        panel.style.top = `${Math.max(4, Math.min(y, innerHeight - h - 4))}px`;
    }
}
