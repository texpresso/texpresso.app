// The Cloudflare Worker of the app (see deploy.sh). Static files are served
// as assets, without running this script; it handles the rest:
//
//   <app path>/signal/<room>   WebSocket: the peers of a shared project find
//                              each other (see ui/collab.js)
//
// Signalling relays the messages of a peer to the other peers of its room,
// without reading them: they are encrypted with a key that only the peers
// have. A Durable Object per room holds its WebSockets, hibernating while
// they are idle.

import { DurableObject } from 'cloudflare:workers';

const ROOM = /\/signal\/([A-Za-z0-9_-]{8,64})$/;
const MAX_PEERS = 32;          // per room
const MAX_MESSAGE = 64 * 1024; // bytes

export default {
    async fetch(request, env) {
        const room = ROOM.exec(new URL(request.url).pathname)?.[1];
        if (!room) return new Response('Not found', { status: 404 });
        if (request.headers.get('Upgrade') !== 'websocket')
            return new Response('Expected a WebSocket', { status: 426 });
        return env.ROOMS.get(env.ROOMS.idFromName(room)).fetch(request);
    },
};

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
