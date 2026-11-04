// The Cloudflare Worker of the app (see deploy.sh). Static files are served
// as assets, without running this script; it handles the rest:
//
//   <app path>/signal/<room>   WebSocket: the peers of a shared project find
//                              each other (see ui/collab.js)
//   <app path>/feedback        POST: a message of the feedback form, saved in
//                              the D1 database DB (see feedback.js)
//   <app path>/crash           POST: a crash report, saved there too (see
//                              crashes.js)
//   <app path>/mailbox/...     the changes of shared projects kept for those
//                              who come back, a Durable Object per room
//                              (see mailbox.js)
//   the site's functions       Pages Functions of site/ (see site.js)
//
// The site's redirects (site/public/_redirects) are answered before it.
//
// Signalling relays the messages of a peer to the other peers of its room,
// without reading them: they are encrypted with a key that only the peers
// have. A Durable Object per room holds its WebSockets, hibernating while
// they are idle.

import { DurableObject } from 'cloudflare:workers';
import { feedback } from './feedback.js';
import { crashes } from './crashes.js';
import { mailbox, MailboxRoom } from './mailbox.js';
import { SITE_ROUTES } from './site.js';

export { MailboxRoom };

const ROOM = /\/signal\/([A-Za-z0-9_-]{8,64})$/;
const MAX_PEERS = 32;          // per room
const MAX_MESSAGE = 64 * 1024; // bytes

export default {
    async fetch(request, env, ctx) {
        const url = new URL(request.url);
        const app = env.APP_PATH ? `/${env.APP_PATH}/` : '/';
        if (url.pathname === app + 'feedback') return feedback(request, env);
        if (url.pathname === app + 'crash') return crashes(request, env);
        if (url.pathname.startsWith(app + 'mailbox/'))
            return mailbox(request, env, url.pathname.slice(app.length + 'mailbox/'.length));
        const room = ROOM.exec(url.pathname)?.[1];
        if (room) {
            if (request.headers.get('Upgrade') !== 'websocket')
                return new Response('Expected a WebSocket', { status: 426 });
            return env.ROOMS.get(env.ROOMS.idFromName(room)).fetch(request);
        }
        const site = SITE_ROUTES[url.pathname.replace(/\/$/, '')];
        if (site) return pagesFunction(site, request, env, ctx);
        return new Response('Not found', { status: 404 });
    },
};

// A Pages Function (functions/PATH.js): onRequestMethod, or onRequest
function pagesFunction(module, request, env, ctx) {
    const method = request.method[0] + request.method.slice(1).toLowerCase();
    const handler = module[`onRequest${method}`] ?? module.onRequest;
    if (!handler) return new Response('Method not allowed', { status: 405 });
    return handler({
        request, env, params: {}, data: {},
        waitUntil: ctx.waitUntil.bind(ctx),
        next: () => env.ASSETS.fetch(request),
    });
}

export class Room extends DurableObject {
    constructor(ctx, env) {
        super(ctx, env);
        // Keep-alive pings are answered without waking the object
        ctx.setWebSocketAutoResponse(new WebSocketRequestResponsePair('ping', 'pong'));
    }

    async fetch() {
        if (this.ctx.getWebSockets().length >= MAX_PEERS)
            return new Response('Too many peers in this room', { status: 429 });
        const [client, server] = Object.values(new WebSocketPair());
        this.ctx.acceptWebSocket(server);
        return new Response(null, { status: 101, webSocket: client });
    }

    webSocketMessage(ws, message) {
        const size = typeof message === 'string' ? message.length : message.byteLength;
        if (size > MAX_MESSAGE) return ws.close(1009, 'Message too big');
        for (const other of this.ctx.getWebSockets())
            if (other !== ws) {
                try { other.send(message); } catch {}
            }
    }

    webSocketClose(ws) {
        try { ws.close(1000, 'Closing'); } catch {}
    }

    webSocketError(ws) {
        try { ws.close(1011, 'Error'); } catch {}
    }
}
