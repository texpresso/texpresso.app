// The loop of AI assistance: the conversation with a model, which answers
// or calls tools (ui/assist-tools.js), their results sent back until it
// answers. Streams from the endpoint of the user's choice (ui/ai.js), in
// its format: Anthropic Messages or OpenAI chat completions.
//
//   const agent = new Agent({ system, tools })
//     tools: [{ name, description, input_schema, run(input) → text or
//              { text, images: [{ media_type, data (base64) }] } }]
//   await agent.send(content, { config, key, model, signal, on })
//     content: [{ type: 'text', text }]; config: providerConfig (ui/ai.js)
//     on.text(delta)          the answer, as it comes
//     on.tool(call)           a tool called: call.input, then call.done(result, error)
//     on.usage({ input, output, cached })  the tokens of a request
//   → when the model answered; throws on errors (Error.message says), or
//     an AbortError when signal aborted: the conversation stays valid
//   agent.history             the conversation, in the Anthropic format
//
// No tool is called beyond MAX_STEPS rounds in a turn; the images of the
// tools are sent again with the requests after, the last MAX_IMAGES only.
// A model that takes no images (the endpoint refuses them): the request
// again without, and agent.noImages from then on (reset it for another
// model).

import { authHeaders } from './ai.js';

const MAX_STEPS = 30;
const MAX_TOKENS = 8192;
const MAX_IMAGES = 3;

export class Agent {
    constructor({ system, tools }) {
        this.system = system;
        this.tools = tools;
        this.history = [];
        this.noImages = false;
    }

    reset() { this.history = []; }

    // A message of the user: after another one (a turn stopped), in it
    addUser(content) {
        const last = this.history.at(-1);
        if (last?.role === 'user') last.content.push(...content);
        else this.history.push({ role: 'user', content: [...content] });
    }

    async send(content, { config, key, model, signal, on = {} }) {
        this.addUser(content);
        for (let step = 0; ; step++) {
            const blocks = [];
            let whole = false;
            try {
                try {
                    await stream(config, key, this.request(config, model, step >= MAX_STEPS), signal, blocks, on);
                } catch (e) {
                    if (this.noImages || signal?.aborted || blocks.length || !/image|vision|multimodal|mmproj/i.test(e.message)
                        || !JSON.stringify(this.history).includes('"type":"image"')) throw e;
                    this.noImages = true;
                    await stream(config, key, this.request(config, model, step >= MAX_STEPS), signal, blocks, on);
                }
                whole = true;
            } finally {
                // What came, even stopped: the text (the calls of an answer
                // cut short are left out, they have no results)
                const kept = blocks.filter(b => b.type === 'text' ? b.text : whole && b.done);
                if (kept.length) this.history.push({ role: 'assistant', content: kept.map(b => {
                    const { done, json, ...block } = b;
                    // (a stopped answer may end with a space, which the
                    // Messages API refuses)
                    return b.type === 'text' ? { ...block, text: b.text.trimEnd() } : block;
                }) });
            }
            const calls = blocks.filter(b => b.type === 'tool_use' && b.done);
            if (!calls.length) return;
            const results = [];
            for (const call of calls) {
                const shown = on.tool?.({ name: call.name, input: call.input });
                let result, error = false, images = [];
                if (signal?.aborted) [result, error] = ['Stopped by the user.', true];
                else try {
                    const tool = this.tools.find(t => t.name === call.name);
                    if (!tool) throw new Error(`No tool ${call.name}.`);
                    const out = await tool.run(call.input ?? {});
                    result = typeof out === 'object' ? out.text : String(out);
                    images = out?.images ?? [];
                } catch (e) {
                    [result, error] = [e.message || String(e), true];
                }
                shown?.done?.(result, error);
                const content = images.length ? [{ type: 'text', text: result }, ...images.map(({ media_type, data }) =>
                    ({ type: 'image', source: { type: 'base64', media_type, data } }))] : result;
                results.push({ type: 'tool_result', tool_use_id: call.id, content, ...error && { is_error: true } });
            }
            this.history.push({ role: 'user', content: results });
            signal?.throwIfAborted();
        }
    }

    // The body of a request; noTools: the last round, an answer is due
    request(config, model, noTools) {
        const tools = this.tools;
        const history = recentImages(this.history, this.noImages ? 0 : MAX_IMAGES);
        if (config.format === 'anthropic') {
            // (cached: the system prompt and the tools, and the
            // conversation up to its last message)
            const messages = history.map((m, i) => i < history.length - 1 ? m
                : { ...m, content: m.content.map((b, j) => j < m.content.length - 1 ? b
                    : { ...b, cache_control: { type: 'ephemeral' } }) });
            return {
                model, max_tokens: MAX_TOKENS, stream: true, messages,
                system: [{ type: 'text', text: this.system, cache_control: { type: 'ephemeral' } }],
                ...tools.length && { tools: tools.map(({ name, description, input_schema }) =>
                    ({ name, description, input_schema })), ...noTools && { tool_choice: { type: 'none' } } },
            };
        }
        return {
            model, stream: true, messages: [{ role: 'system', content: this.system }, ...toOpenAI(history)],
            ...tools.length && { tools: tools.map(({ name, description, input_schema }) =>
                ({ type: 'function', function: { name, description, parameters: input_schema } })),
                ...noTools && { tool_choice: 'none' } },
        };
    }
}

// The conversation with the images of the tools but the last MAX_IMAGES
// replaced by a word
function recentImages(history, max) {
    let kept = 0;
    return history.toReversed().map(m => m.role !== 'user' ? m : { ...m, content: m.content.map(b => {
        if (b.type !== 'tool_result' || !Array.isArray(b.content)) return b;
        return { ...b, content: b.content.toReversed().map(c => c.type !== 'image' || ++kept <= max ? c
            : { type: 'text', text: max ? '[an image, no longer sent]'
                : '[an image, which this model cannot see: use source_at, place_of and read_file instead]' }).toReversed() };
    }) }).toReversed();
}

const textOf = content => typeof content === 'string' ? content
    : content.filter(c => c.type === 'text').map(c => c.text).join('\n');

// The conversation in the OpenAI format: tool calls in the assistant's
// message, their results each a message of role tool (text only: their
// images follow, in a message of the user)
function toOpenAI(history) {
    const messages = [];
    const text = blocks => blocks.filter(b => b.type === 'text').map(b => b.text).join('\n\n');
    for (const m of history) {
        if (m.role === 'assistant') {
            const calls = m.content.filter(b => b.type === 'tool_use');
            messages.push({ role: 'assistant', content: text(m.content) || null,
                ...calls.length && { tool_calls: calls.map(c => ({ id: c.id, type: 'function',
                    function: { name: c.name, arguments: JSON.stringify(c.input ?? {}) } })) } });
            continue;
        }
        const images = [];
        for (const b of m.content.filter(b => b.type === 'tool_result')) {
            messages.push({ role: 'tool', tool_call_id: b.tool_use_id, content: textOf(b.content) });
            if (Array.isArray(b.content)) for (const c of b.content.filter(c => c.type === 'image'))
                images.push({ type: 'image_url', image_url: { url: `data:${c.source.media_type};base64,${c.source.data}` } });
        }
        if (images.length) messages.push({ role: 'user', content: [{ type: 'text', text: 'The images of the tool results above:' }, ...images] });
        const said = text(m.content);
        if (said) messages.push({ role: 'user', content: said });
    }
    return messages;
}

// A request, its answer streamed into blocks ({ type: 'text', text } and
// { type: 'tool_use', id, name, input, done })
async function stream(config, key, body, signal, blocks, on) {
    const path = config.format === 'anthropic' ? '/messages' : '/chat/completions';
    let response;
    try {
        response = await fetch(config.url + path, {
            method: 'POST', signal, body: JSON.stringify(body),
            headers: { 'Content-Type': 'application/json', ...authHeaders(config, key) },
        });
    } catch (e) {
        if (signal?.aborted) throw e;
        throw new Error(`No answer from ${hostOf(config.url)}: offline, or a wrong URL.`);
    }
    if (!response.ok) {
        const text = await response.text().catch(() => '');
        let message = null;
        try { const j = JSON.parse(text); message = j.error?.message ?? j.message ?? j.error; } catch {}
        throw new Error(`${hostOf(config.url)} answered HTTP ${response.status}`
                        + (message ? `: ${typeof message === 'string' ? message : JSON.stringify(message)}` : '.'));
    }
    const handle = config.format === 'anthropic' ? anthropicEvents(blocks, on) : openaiEvents(blocks, on);
    for await (const data of events(response.body, signal)) handle(data);
    // (OpenAI: the arguments of the calls are whole at the end)
    for (const b of blocks) if (b.type === 'tool_use' && !b.done) finishCall(b);
}

const hostOf = url => { try { return new URL(url).host; } catch { return url; } };

function finishCall(b) {
    try { b.input = b.json ? JSON.parse(b.json) : {}; } catch { b.input = {}; }
    b.done = true;
}

// The data of server-sent events, parsed
async function* events(body, signal) {
    const reader = body.pipeThrough(new TextDecoderStream()).getReader();
    let buffer = '';
    try {
        for (;;) {
            const { value, done } = await reader.read();
            if (done) break;
            buffer += value;
            let end;
            while ((end = buffer.search(/\r?\n\r?\n/)) >= 0) {
                const event = buffer.slice(0, end);
                buffer = buffer.slice(end).replace(/^\r?\n\r?\n/, '');
                const data = event.split(/\r?\n/).filter(l => l.startsWith('data:')).map(l => l.slice(5).trimStart()).join('\n');
                if (!data || data === '[DONE]') continue;
                let parsed;
                try { parsed = JSON.parse(data); } catch { continue; }
                yield parsed;
            }
        }
    } finally {
        if (signal?.aborted) reader.cancel().catch(() => {});
        reader.releaseLock();
    }
    signal?.throwIfAborted();
}

function anthropicEvents(blocks, on) {
    const usage = { input: 0, output: 0, cached: 0 };
    return data => {
        switch (data.type) {
        case 'message_start': {
            const u = data.message?.usage ?? {};
            usage.input = (u.input_tokens ?? 0) + (u.cache_read_input_tokens ?? 0) + (u.cache_creation_input_tokens ?? 0);
            usage.cached = u.cache_read_input_tokens ?? 0;
            break;
        }
        case 'content_block_start': {
            const b = data.content_block;
            // (thinking and other blocks are left out: an empty text)
            blocks[data.index] = b.type === 'tool_use' ? { type: 'tool_use', id: b.id, name: b.name, input: {}, json: '' }
                : { type: 'text', text: '' };
            break;
        }
        case 'content_block_delta': {
            const b = blocks[data.index], d = data.delta;
            if (d.type === 'text_delta' && b.type === 'text') { b.text += d.text; on.text?.(d.text); }
            else if (d.type === 'input_json_delta') b.json += d.partial_json;
            break;
        }
        case 'content_block_stop': {
            const b = blocks[data.index];
            if (b?.type === 'tool_use') finishCall(b);
            break;
        }
        case 'message_delta':
            usage.output = data.usage?.output_tokens ?? usage.output;
            on.usage?.({ ...usage });
            if (data.delta?.stop_reason === 'max_tokens') on.text?.('\n\n[The answer reached the length limit.]');
            break;
        case 'error':
            throw new Error(data.error?.message ?? 'The endpoint failed.');
        }
    };
}

function openaiEvents(blocks, on) {
    let text = null;
    const calls = new Map(); // index → block
    return data => {
        if (data.error) throw new Error(data.error.message ?? JSON.stringify(data.error));
        if (data.usage) on.usage?.({ input: data.usage.prompt_tokens ?? 0, output: data.usage.completion_tokens ?? 0,
                                     cached: data.usage.prompt_tokens_details?.cached_tokens ?? 0 });
        const delta = data.choices?.[0]?.delta;
        if (!delta) return;
        if (delta.content) {
            if (!text) blocks.push(text = { type: 'text', text: '' });
            text.text += delta.content;
            on.text?.(delta.content);
        }
        for (const c of delta.tool_calls ?? []) {
            let b = calls.get(c.index ?? 0);
            if (!b) {
                calls.set(c.index ?? 0, b = { type: 'tool_use', id: c.id ?? `call_${calls.size}`, name: '', input: {}, json: '' });
                blocks.push(b);
            }
            if (c.function?.name) b.name += c.function.name;
            if (c.function?.arguments) b.json += c.function.arguments;
        }
    };
}
