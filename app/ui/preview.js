// The pages of the document, in a scrolling container.
//
// Every page has a placeholder of its size, so the layout (and the scroll
// position) is stable across compilations. Only the pages near the viewport
// have a canvas: they are drawn when they become visible, or when their
// content changes, and dropped when they are far away.
//
//   const preview = new Preview(container, viewer, { onPage });
//   preview.update(bytes, changedFrom);   // after the XDV changed, resolves once drawn
//   preview.setZoom('fit-width' | 'fit-page' | number)   // also by pinch and Ctrl + wheel
//   preview.goto(index)
//   preview.setSingle(true)               // one page at a time (slides)
//   preview.highlight(index, rects)       // a moment, scrolled to
//   preview.mark(index, rects, { scroll, kind }) // lasting (index null: none);
//                                         kind 'caret' or 'selection': exact
//   preview.pointAt(clientX, clientY) / preview.highlight(index, rects)
//   preview.gotoPoint(index, y)           // y in bp from the top of the page
//   preview.setOverride({ index, bytes, doc, pageBytes, base, onDrawn, rebase } | null)
//                                         a page drawn from other bytes (ui/overlay.js)
//
// Links of the drawn pages are followed on click with onLink(action).

const CSS_PX_PER_BP = 96 / 72;
const GAP = 16; // px between pages, and around them
export const ZOOM_STEPS = [0.25, 0.33, 0.5, 0.67, 0.75, 0.9, 1, 1.1, 1.25, 1.5, 1.75, 2, 2.5, 3, 4];

const samePixels = (a, b) => a?.width === b.width && a?.height === b.height;

function sameBytes(a, b) {
    if (!a || a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) if (a[i] !== b[i]) return false;
    return true;
}

export class Preview {
    constructor(container, viewer, { onPage = () => {}, onZoom = () => {}, onLink = () => {}, onDraw = () => {} } = {}) {
        this.container = container;
        this.viewer = viewer;
        this.onPage = onPage;
        this.onZoom = onZoom;
        this.onLink = onLink;
        // after a page is drawn: onDraw(index, page), page the layout drawn
        // (renderer/render.js) if it is still that of the output, in
        // the task that drew it: what onDraw shows comes with it, on the
        // same frame
        this.onDraw = onDraw;
        this.mode = 'fit-width';
        this.scale = 1;          // resolved zoom
        this.pages = [];         // { el, canvas, size, pixels, drawn: { bytes, pixels } }
        this.bytes = new Uint8Array(0);
        this.visible = new Set();
        this.current = -1;
        this.last = -1;          // the last page in the viewport (Infinity: the space after the pages too)
        this.rendering = null;
        this.again = false;
        this.single = false;     // only the current page is shown
        this.pending = null;     // (single) the page shown once drawn
        this.recolor = null;     // the colors of dark pages (darkPalette), null: as printed
        this.wheelTime = 0;
        // A page drawn from other bytes than the output's (the overlay of
        // the edits): { index, bytes, doc, pageBytes, onDrawn(layout) },
        // made on the bytes base of the page in the output. When the output
        // has another version of the page, rebase(index, layout, source)
        // gives the override on it, or null: the page of the output is shown.
        this.override = null;
        this.markIndex = null;   // the page of the mark

        // Pages within a screen of the viewport are drawn
        this.observer = new IntersectionObserver(entries => {
            for (const e of entries) {
                const i = +e.target.dataset.index;
                if (e.isIntersecting) this.visible.add(i);
                else this.visible.delete(i);
            }
            this.schedule();
        }, { root: container, rootMargin: '100% 0px' });

        // The size of the pages in device pixels, as they are displayed: their
        // canvas has this size, so that it is not resampled (which blurs it
        // when devicePixelRatio is not an integer). Changes with the zoom of
        // the browser or the scale of the screen too.
        this.pixelObserver = new ResizeObserver(entries => {
            let changed = false;
            for (const e of entries) {
                const page = this.pages[+e.target.dataset.index];
                const box = e.devicePixelContentBoxSize?.[0];
                if (!page || !box) continue;
                page.pixels = { width: box.inlineSize, height: box.blockSize };
                if (page.drawn && !samePixels(page.drawn.pixels, this.pixelsOf(page))) changed = true;
            }
            if (changed) this.schedule();
        });

        // Without that observer (Safari), a new devicePixelRatio
        const watchRatio = () => matchMedia(`(resolution: ${globalThis.devicePixelRatio ?? 1}dppx)`)
            .addEventListener('change', () => {
                watchRatio();
                this.schedule();
            }, { once: true });
        watchRatio();

        // The layout follows at the next frame: in the observer, pages made
        // taller by fit-width bring a scrollbar, which narrows the container
        // again in the same frame (a loop the browser complains about)
        // Hidden (the editor only), the container loses its scroll position:
        // shown again, the place kept by trackPage is restored, once laid
        // out (until then, pages have their former sizes: not tracked)
        let width = container.clientWidth, height = container.clientHeight, frame = 0;
        new ResizeObserver(() => {
            if (!container.clientHeight) this.hidden = true;
            cancelAnimationFrame(frame);
            frame = requestAnimationFrame(() => {
                if (container.clientWidth === width && container.clientHeight === height) return;
                width = container.clientWidth;
                height = container.clientHeight;
                if (!height) return;
                if (this.mode === 'fit-width' || this.mode === 'fit-page') this.relayout();
                if (this.hidden) {
                    this.hidden = false;
                    const page = this.pages[this.scrollPlace?.index];
                    if (page) container.scrollTop = page.el.offsetTop + this.scrollPlace.fraction * page.el.offsetHeight;
                    this.trackPage();
                }
            });
        }).observe(container);

        container.addEventListener('scroll', () => this.trackPage(), { passive: true });

        // Links: a pointer over them, followed on a double-click (a click
        // puts the caret there, as in the text around), or on a tap (touch
        // screens: taps do not move the caret)
        container.addEventListener('mousemove', e => {
            const link = this.linkAt(e.clientX, e.clientY);
            container.style.cursor = link ? 'pointer' : '';
            container.title = !link ? '' : link.action.uri ? `${link.action.uri} (double-click to open)` : 'Double-click to follow';
        });
        container.addEventListener('click', e => {
            const link = e.pointerType === 'touch' && e.detail === 1 && this.linkAt(e.clientX, e.clientY);
            if (link) this.onLink(link.action);
        });
        container.addEventListener('dblclick', e => {
            const link = this.linkAt(e.clientX, e.clientY);
            if (link) this.onLink(link.action);
        });
        // Ctrl + wheel (and pinch on touchpads) zooms. With a single page that
        // fits, the wheel moves between pages.
        container.addEventListener('wheel', e => {
            if (e.ctrlKey) {
                e.preventDefault();
                this.setZoom(this.scale * Math.exp(-e.deltaY / 300), e);
                return;
            }
            if (!this.single || container.scrollHeight > container.clientHeight + 1 || !e.deltaY) return;
            e.preventDefault();
            if (e.timeStamp - this.wheelTime < 300) return;
            this.wheelTime = e.timeStamp;
            this.goto(this.current + Math.sign(e.deltaY));
        }, { passive: false });
        // Pinch zooms (the page itself does not, see touch-action). With one
        // page at a time, a swipe moves between pages.
        let pinch = null, swipe = null;
        const spread = ([a, b]) => Math.hypot(a.clientX - b.clientX, a.clientY - b.clientY);
        container.addEventListener('touchstart', e => {
            if (e.touches.length === 2) pinch = { spread: spread(e.touches), scale: this.scale, frame: null };
            const t = e.touches[0];
            swipe = e.touches.length === 1 && this.single ? { x: t.clientX, y: t.clientY, scroll: container.scrollLeft } : null;
        }, { passive: true });
        container.addEventListener('touchmove', e => {
            if (!pinch || e.touches.length !== 2) return;
            e.preventDefault();
            const [a, b] = e.touches;
            pinch.zoom = pinch.scale * spread(e.touches) / pinch.spread;
            pinch.center = { clientX: (a.clientX + b.clientX) / 2, clientY: (a.clientY + b.clientY) / 2 };
            pinch.frame ??= requestAnimationFrame(() => {
                if (!pinch) return;
                pinch.frame = null;
                this.setZoom(pinch.zoom, pinch.center);
            });
        }, { passive: false });
        const endPinch = e => {
            if (e.touches.length < 2) pinch = null;
            const t = e.changedTouches[0];
            if (swipe && e.type === 'touchend' && t && container.scrollLeft === swipe.scroll) {
                const dx = t.clientX - swipe.x, dy = t.clientY - swipe.y;
                if (Math.abs(dx) > 60 && Math.abs(dx) > 2 * Math.abs(dy)) this.goto(this.current - Math.sign(dx));
            }
            swipe = null;
        };
        container.addEventListener('touchend', endPinch);
        container.addEventListener('touchcancel', endPinch);
    }

    get count() { return this.pages.length; }

    // The XDV changed: lay out the pages, then draw the visible ones.
    // changedFrom (optional) is the first offset that changed since the last
    // update.
    update(bytes, changedFrom) {
        this.bytes = bytes;
        try {
            this.viewer.update(bytes, changedFrom);
        } catch (err) {
            console.error('renderer: invalid output:', err);
            return this.schedule();
        }
        const docPages = this.viewer.doc.pages;
        let resized = false;
        for (let i = 0; i < docPages.length; i++) {
            let page = this.pages[i];
            if (!page) {
                const el = document.createElement('div');
                el.className = 'page';
                el.dataset.index = i;
                el.hidden = this.single && i !== this.current;
                this.container.append(el);
                this.observer.observe(el);
                try {
                    this.pixelObserver.observe(el, { box: 'device-pixel-content-box' });
                } catch {} // Safari: estimated (see pixelsOf)
                page = this.pages[i] = { el, canvas: null, size: null, pixels: null, drawn: null };
            }
            const { width, height } = docPages[i].size;
            if (!page.size || page.size.width !== width || page.size.height !== height) {
                page.size = { width, height };
                resized = true;
            }
        }
        return this.schedule(resized);
    }

    // Pages the output no longer has (the document is complete)
    trim() {
        const count = this.viewer.doc.pages.length;
        while (this.pages.length > count) {
            const page = this.pages.pop();
            this.observer.unobserve(page.el);
            this.pixelObserver.unobserve(page.el);
            page.el.remove();
            this.visible.delete(this.pages.length);
        }
        if (this.single && this.current >= this.pages.length) this.goto(this.pages.length - 1);
        this.trackPage();
    }

    resolveScale() {
        const sizes = this.pages.map(p => p.size).filter(Boolean);
        if (!sizes.length) return this.scale;
        const width = Math.max(...sizes.map(s => s.width)) * CSS_PX_PER_BP;
        const availW = this.container.clientWidth - 2 * GAP;
        if (this.mode === 'fit-width') return Math.max(0.1, availW / width);
        if (this.mode === 'fit-page') {
            const height = Math.max(...sizes.map(s => s.height)) * CSS_PX_PER_BP;
            const availH = this.container.clientHeight - 2 * GAP;
            return Math.max(0.1, Math.min(availW / width, availH / height));
        }
        return this.mode;
    }

    // Set the sizes of the placeholders, keeping the point at the top of the
    // viewport (or under the pointer) in place.
    relayout(anchorEvent = null) {
        const c = this.container;
        const y = anchorEvent ? anchorEvent.clientY - c.getBoundingClientRect().top : 0;
        let anchor = null;
        for (const page of this.pages) {
            const top = page.el.offsetTop - c.scrollTop, h = page.el.offsetHeight;
            if (top + h > y) {
                anchor = { page, fraction: h ? (y - top) / h : 0 };
                break;
            }
        }
        const x = anchorEvent ? (c.scrollLeft + anchorEvent.clientX - c.getBoundingClientRect().left) / (c.scrollWidth || 1) : null;

        this.scale = this.resolveScale();
        for (const page of this.pages) {
            if (!page.size) continue;
            page.el.style.width = `${page.size.width * CSS_PX_PER_BP * this.scale}px`;
            page.el.style.height = `${page.size.height * CSS_PX_PER_BP * this.scale}px`;
        }
        if (anchor)
            c.scrollTop = anchor.page.el.offsetTop + anchor.fraction * anchor.page.el.offsetHeight - y;
        if (x !== null)
            c.scrollLeft = x * c.scrollWidth - (anchorEvent.clientX - c.getBoundingClientRect().left);
        this.onZoom(this.mode, this.scale);
        this.schedule();
    }

    setZoom(mode, anchorEvent = null) {
        if (typeof mode === 'number') mode = Math.min(8, Math.max(0.1, mode));
        this.mode = mode;
        this.relayout(anchorEvent);
    }

    zoomStep(direction) {
        const s = this.scale;
        const next = direction > 0
            ? ZOOM_STEPS.find(z => z > s * 1.01) ?? ZOOM_STEPS.at(-1)
            : ZOOM_STEPS.findLast(z => z < s / 1.01) ?? ZOOM_STEPS[0];
        this.setZoom(next);
    }

    goto(index) {
        index = Math.max(0, Math.min(index, this.pages.length - 1));
        const page = this.pages[index];
        if (!page) return;
        if (this.single) {
            this.showOnly(index);
            this.container.scrollTop = 0;
            return;
        }
        this.container.scrollTop = page.el.offsetTop - GAP;
    }

    // One page at a time, or all of them
    setSingle(single) {
        if (single === this.single) return;
        this.single = single;
        this.container.classList.toggle('single', single);
        if (single) this.showOnly(Math.max(0, this.current));
        else {
            for (const page of this.pages) page.el.hidden = false;
            this.goto(this.current);
        }
    }

    showOnly(index) {
        const shown = this.pages.filter(p => !p.el.hidden), page = this.pages[index];
        if (this.pending != null && this.pending !== index) this.visible.delete(this.pending);
        this.pending = null;
        this.current = this.last = index;
        // From one slide to another: the one shown stays until the next one
        // is drawn (hidden, its canvas was released), not a blank page
        if (shown.length === 1 && shown[0] !== page && page && !page.drawn) {
            this.pending = index;
            this.visible.add(index);
        } else this.showPage(index);
        this.onPage(index, this.pages.length);
        this.schedule();
    }

    showPage(index) {
        this.pending = null;
        this.pages.forEach((page, i) => { page.el.hidden = i !== index; });
    }

    // The page at the middle of the viewport
    trackPage() {
        if (this.single) {
            this.current = this.last = Math.min(Math.max(0, this.current), this.pages.length - 1);
            this.onPage(this.current, this.pages.length);
            return;
        }
        const c = this.container, middle = c.scrollTop + c.clientHeight / 2;
        // Hidden, or just shown (see the constructor): the place stays
        if (!c.clientHeight || this.hidden) return;
        let current = this.pages.length ? 0 : -1;
        for (let i = 0; i < this.pages.length; i++)
            if (this.pages[i].el.offsetTop <= middle) current = i;
        this.current = current;
        const bottom = c.scrollTop + c.clientHeight, end = this.pages.at(-1)?.el;
        let last = current;
        while (last + 1 < this.pages.length && this.pages[last + 1].el.offsetTop < bottom) last++;
        this.last = !end || end.offsetTop + end.offsetHeight < bottom ? Infinity : last;
        // The page at the top, and how far down it: where to come back
        const top = this.pages.findIndex(p => p.el.offsetTop + p.el.offsetHeight > c.scrollTop);
        if (top >= 0) {
            const el = this.pages[top].el;
            this.scrollPlace = { index: top, fraction: el.offsetHeight ? (c.scrollTop - el.offsetTop) / el.offsetHeight : 0 };
        }
        this.onPage(current, this.pages.length);
    }

    // Draws are serialized; requests made during a draw are coalesced.
    schedule(resized = false) {
        if (resized) {
            this.relayout();
            return this.rendering ?? Promise.resolve();
        }
        if (this.rendering) {
            this.again = true;
            return this.rendering;
        }
        this.rendering = (async () => {
            try {
                do {
                    this.again = false;
                    await this.drawVisible();
                } while (this.again);
            } finally {
                this.rendering = null;
            }
        })();
        return this.rendering;
    }

    async drawVisible() {
        const bytes = this.bytes;
        const docPages = this.viewer.doc.pages;
        // Nearest pages first
        const over = this.override;
        const order = [...this.visible].filter(i => i < docPages.length || i === over?.index)
            .sort((a, b) => Math.abs(a - this.current) - Math.abs(b - this.current));
        for (const i of order) {
            const page = this.pages[i];
            if (!page) continue;
            let o = this.override?.index === i ? this.override : null;
            if (o && i < docPages.length && !sameBytes(o.base, bytes.subarray(docPages[i].start, docPages[i].end))) {
                // laid out without drawing: the overlay is made again on it
                const source = { bytes: this.viewer.bytes, doc: this.viewer.doc };
                let layout = null;
                try {
                    layout = source.bytes === bytes ? await this.viewer.layout(i) : null;
                } catch {}
                const next = layout && this.viewer.bytes === source.bytes ? o.rebase?.(i, layout, source) ?? null : null;
                if (this.override === o) this.override = next;
                o = next;
            }
            const pageBytes = o ? o.pageBytes : bytes.subarray(docPages[i].start, docPages[i].end);
            const pixels = this.pixelsOf(page);
            // (drawn again when objects it referred to are defined since:
            // pgf's resources, at the end of a LuaTeX document)
            if (page.drawn && samePixels(page.drawn.pixels, pixels) && sameBytes(page.drawn.bytes, pageBytes)
                && page.drawn.colors === (this.recolor?.key ?? null)
                && !page.drawn.missing.some(num => this.viewer.doc.store.objects.has(num)))
                continue;
            if (!page.canvas) {
                page.canvas = document.createElement('canvas');
                page.el.append(page.canvas);
            }
            let layout = null;
            try {
                layout = await this.viewer.renderPage(i, page.canvas, this.scale, pixels, o, this.recolor);
                page.links = layout.links ?? [];
            } catch (err) {
                page.links = [];
                console.error(`renderer: page ${i + 1}:`, err);
            }
            page.drawn = { bytes: pageBytes.slice(), pixels, missing: layout?.missing ?? [],
                           colors: this.recolor?.key ?? null };
            if (this.pending === i) this.showPage(i);
            if (o) {
                if (layout) o.onDrawn?.(layout);
                if (this.again && this.override !== o) return;
                continue;
            }
            // the layout is that of the output now if the page did not change
            const now = this.viewer.doc.pages[i];
            const current = now && sameBytes(pageBytes, this.viewer.bytes.subarray(now.start, now.end));
            this.onDraw(i, current ? layout : null);
            if (this.again && this.bytes !== bytes) return; // newer output
        }
        // (a slide that could not be drawn: shown all the same)
        if (this.pending != null) this.showPage(this.pending);
        // Release the canvases of pages far from the viewport
        for (let i = 0; i < this.pages.length; i++) {
            const page = this.pages[i];
            if (page.canvas && !this.visible.has(i)) {
                page.canvas.remove();
                page.canvas = null;
                page.drawn = null;
            }
        }
    }

    // The size of a page in device pixels: as observed, unless it changed
    // since (the observer comes after a new zoom), else estimated
    pixelsOf(page) {
        const dpr = globalThis.devicePixelRatio ?? 1, r = page.el.getBoundingClientRect();
        // (hidden, a slide drawn before it is shown: its size as laid out)
        const width = r.width || parseFloat(page.el.style.width) || 0, height = r.height || parseFloat(page.el.style.height) || 0;
        const estimate = { width: Math.max(1, Math.round(width * dpr)), height: Math.max(1, Math.round(height * dpr)) };
        const p = page.pixels;
        return p && Math.abs(p.width - estimate.width) <= 1 && Math.abs(p.height - estimate.height) <= 1 ? p : estimate;
    }

    // The page under a client position, and the point there in bp:
    // { index, x, y } or null
    pointAt(clientX, clientY) {
        for (let index = 0; index < this.pages.length; index++) {
            const { el, size } = this.pages[index];
            const r = el.getBoundingClientRect();
            if (!size || clientY < r.top || clientY > r.bottom || clientX < r.left || clientX > r.right) continue;
            return { index, x: (clientX - r.left) / r.width * size.width,
                     y: (clientY - r.top) / r.height * size.height };
        }
        return null;
    }

    // The link under a client position, among those of drawn pages
    linkAt(clientX, clientY) {
        const point = this.pointAt(clientX, clientY);
        if (!point) return null;
        const links = this.pages[point.index].drawn && this.pages[point.index].links;
        return links?.find(link => link.rects.some(r =>
            point.x >= r.x0 - 1 && point.x <= r.x1 + 1 && point.y >= r.y0 - 1 && point.y <= r.y1 + 1)) ?? null;
    }

    // Scroll to a point of a page (a destination), near the top
    gotoPoint(index, y) {
        index = Math.max(0, Math.min(index, this.pages.length - 1));
        const page = this.pages[index];
        if (!page) return;
        if (this.single) return this.goto(index);
        const k = page.size ? page.el.offsetHeight / page.size.height : 0;
        this.container.scrollTop = Math.max(0, page.el.offsetTop + y * k - GAP);
    }

    // Show rectangles of a page (in bp), scrolling them into view if needed.
    // They fade out after a moment.
    highlight(index, rects) {
        const page = this.pages[index];
        if (!page?.size) return;
        if (this.single && index !== this.current) this.showOnly(index);
        for (const div of this.place(page, rects, 'highlight'))
            div.addEventListener('animationend', () => div.remove());
        // Scroll when the rectangles are not well inside the viewport
        this.reveal(page, rects, this.container.clientHeight / 6);
    }

    // A lasting mark on rectangles of a page (the place of the cursor), or
    // none (index null). With scroll, the preview scrolls if it is not on
    // screen: focus, the rectangles to show (the caret of a selection), or
    // rects. A caret is a rectangle of no width.
    mark(index, rects, { scroll = false, kind = null, focus = rects } = {}) {
        const page = index === null ? null : this.pages[index];
        this.markIndex = page?.size ? index : null;
        if (!page?.size) {
            this.place(null, [], 'cursor-mark');
            return;
        }
        for (const div of this.place(page, rects, 'cursor-mark', kind === 'caret' ? 0 : 1.5))
            if (kind) div.classList.add(kind);
        if (scroll && !this.single) this.reveal(page, focus, 0);
    }

    // Boxes over rectangles of a page (in bp), replacing those of this class
    place(page, rects, className, padX = 1.5) {
        for (const old of this.container.querySelectorAll(`.${className}`)) old.remove();
        if (!page) return [];
        const { width, height } = page.size;
        return rects.map(r => {
            const div = document.createElement('div');
            div.className = className;
            const pad = 1.5; // bp
            div.style.left = `${(r.x0 - padX) / width * 100}%`;
            div.style.top = `${(r.y0 - pad) / height * 100}%`;
            div.style.width = `${(r.x1 - r.x0 + 2 * padX) / width * 100}%`;
            div.style.height = `${(Math.max(r.y1 - r.y0, 6) + 2 * pad) / height * 100}%`;
            page.el.append(div);
            return div;
        });
    }

    // Scroll when rectangles of a page are less than margin inside the
    // viewport: they come at a third of its height
    reveal(page, rects, margin) {
        if (!rects.length) return;
        const c = this.container, k = page.el.offsetHeight / page.size.height;
        const top = page.el.offsetTop + Math.min(...rects.map(r => r.y0)) * k;
        const bottom = page.el.offsetTop + Math.max(...rects.map(r => r.y1)) * k;
        if (top < c.scrollTop + margin || bottom > c.scrollTop + c.clientHeight - margin)
            c.scrollTop = Math.max(0, (top + bottom) / 2 - c.clientHeight / 3);
    }

    setOverride(override) {
        if (!override && !this.override) return;
        this.override = override;
        return this.schedule();
    }

    // The colors of the pages (see renderer/color.js darkPalette), drawn
    // again with them
    setColors(recolor) {
        if ((recolor?.key ?? null) === (this.recolor?.key ?? null)) return;
        this.recolor = recolor;
        this.container.classList.toggle('dark-pages', !!recolor);
        return this.schedule();
    }

    // Redraw everything (e.g. a user file used by the document changed)
    invalidate() {
        for (const page of this.pages) page.drawn = null;
        return this.schedule();
    }
}
