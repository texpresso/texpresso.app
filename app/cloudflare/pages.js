// The Pages Functions of site/ (site.js), run by worker.js or site-worker.js

// A Pages Function (functions/PATH.js): onRequestMethod, or onRequest
export function pagesFunction(module, request, env, ctx) {
    const method = request.method[0] + request.method.slice(1).toLowerCase();
    const handler = module[`onRequest${method}`] ?? module.onRequest;
    if (!handler) return new Response('Method not allowed', { status: 405 });
    return handler({
        request, env, params: {}, data: {},
        waitUntil: ctx.waitUntil.bind(ctx),
        next: () => env.ASSETS.fetch(request),
    });
}
