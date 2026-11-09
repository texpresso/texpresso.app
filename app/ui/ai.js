// The provider of AI assistance (Settings, AI assistance): where requests go,
// in which format, with which model and key, all chosen by the user. The
// presets only fill the endpoint and the format: any endpoint speaking one
// of the formats works (Custom). Requests go from this browser to the
// endpoint, never through TeXpresso's servers.
//
//   PROVIDERS, FORMATS            the presets and the formats
//   providerConfig(ai)            { url, format, needsKey } of settings.ai
//   listModels(config, key)       → [model ids] of the endpoint, or throws
//                                   an Error whose message says what failed
//   loadKey(provider), keyRemembered(provider), saveKey(provider, key, remember)
//                                 the key of a provider (CUSTOM for the custom
//                                 endpoint): in localStorage if remembered on
//                                 this device, else for this tab only
//                                 (sessionStorage); never in the settings

export const FORMATS = [
    { id: 'anthropic', name: 'Anthropic Messages' },
    { id: 'openai', name: 'OpenAI-compatible (chat completions)' },
];

// (keyUrl: where to get a key; local: on this computer, no key needed;
// note: what it takes, shown under the key)
export const PROVIDERS = [
    { id: 'anthropic', name: 'Anthropic', format: 'anthropic', url: 'https://api.anthropic.com/v1',
      keyUrl: 'https://console.anthropic.com/settings/keys' },
    { id: 'openai', name: 'OpenAI', format: 'openai', url: 'https://api.openai.com/v1',
      keyUrl: 'https://platform.openai.com/api-keys' },
    { id: 'google', name: 'Google Gemini', format: 'openai',
      url: 'https://generativelanguage.googleapis.com/v1beta/openai', keyUrl: 'https://aistudio.google.com/apikey' },
    { id: 'mistral', name: 'Mistral', format: 'openai', url: 'https://api.mistral.ai/v1',
      keyUrl: 'https://console.mistral.ai/api-keys' },
    { id: 'openrouter', name: 'OpenRouter', format: 'openai', url: 'https://openrouter.ai/api/v1',
      keyUrl: 'https://openrouter.ai/keys' },
    { id: 'groq', name: 'Groq', format: 'openai', url: 'https://api.groq.com/openai/v1',
      keyUrl: 'https://console.groq.com/keys' },
    { id: 'deepseek', name: 'DeepSeek', format: 'openai', url: 'https://api.deepseek.com/v1',
      keyUrl: 'https://platform.deepseek.com/api_keys' },
    { id: 'xai', name: 'xAI', format: 'openai', url: 'https://api.x.ai/v1', keyUrl: 'https://console.x.ai' },
    { id: 'ollama', name: 'Ollama (this computer)', format: 'openai', url: 'http://localhost:11434/v1', local: true,
      note: 'Start Ollama with OLLAMA_ORIGINS set to the address of this site.' },
    { id: 'llamacpp', name: 'llama.cpp (this computer)', format: 'openai', url: 'http://localhost:8080/v1', local: true,
      note: 'Start llama-server with a model (it listens on port 8080).' },
    { id: 'lmstudio', name: 'LM Studio (this computer)', format: 'openai', url: 'http://localhost:1234/v1', local: true,
      note: 'Enable CORS in the settings of the LM Studio server, then start the server.' },
];

export const CUSTOM = 'custom';

// Why an endpoint did not answer (the browser does not say: no answer, or
// one it may not read)
export function noAnswer(url) {
    let host = url;
    try { host = new URL(url).host; } catch {}
    if (/^(localhost|127\.\d+\.\d+\.\d+|\[::1\])(:|$)/.test(host))
        return `No answer from ${host}, which is the computer of this browser: is the server running here (not on `
            + 'another machine)? From a website, the browser may also ask to allow it to reach local devices.';
    return `No answer from ${host}: offline, a wrong URL, or an endpoint that does not accept requests from a `
        + 'browser (CORS).';
}

export function providerConfig(ai = {}) {
    const preset = PROVIDERS.find(p => p.id === ai.provider);
    if (preset) return { url: preset.url, format: preset.format, needsKey: !preset.local, preset };
    // (a custom endpoint may need no key: a server of one's own)
    return { url: (ai.url ?? '').trim().replace(/\/+$/, ''), format: ai.format ?? 'openai', needsKey: false, preset: null };
}

// The headers of a request to the endpoint
export function authHeaders(config, key) {
    if (config.format === 'anthropic')
        return { ...key && { 'x-api-key': key }, 'anthropic-version': '2023-06-01',
                 // (the API accepts calls from a browser only with this)
                 'anthropic-dangerous-direct-browser-access': 'true' };
    return key ? { Authorization: `Bearer ${key}` } : {};
}

export async function listModels(config, key) {
    if (!/^https?:\/\//.test(config.url)) throw new Error('The URL of the endpoint is missing.');
    if (config.needsKey && !key) throw new Error('The API key is missing.');
    let response;
    try {
        response = await fetch(`${config.url}/models`, { headers: authHeaders(config, key) });
    } catch {
        throw new Error(noAnswer(config.url));
    }
    if (response.status === 401 || response.status === 403)
        throw new Error(key ? `The endpoint refused the key (HTTP ${response.status}).`
                        : `The endpoint asks for a key (HTTP ${response.status}).`);
    if (!response.ok) throw new Error(`The endpoint answered HTTP ${response.status}.`);
    const body = await response.json().catch(() => null);
    // (both formats list { data: [{ id }] })
    const ids = (body?.data ?? []).map(m => m.id).filter(id => typeof id === 'string');
    return ids.sort();
}

const KEY = provider => `texpresso.ai.key.${provider}`;

export function loadKey(provider) {
    try { return localStorage.getItem(KEY(provider)) ?? sessionStorage.getItem(KEY(provider)) ?? ''; }
    catch { return ''; }
}

export function keyRemembered(provider) {
    try { return localStorage.getItem(KEY(provider)) !== null; } catch { return false; }
}

export function saveKey(provider, key, remember) {
    try {
        localStorage.removeItem(KEY(provider));
        sessionStorage.removeItem(KEY(provider));
        if (key) (remember ? localStorage : sessionStorage).setItem(KEY(provider), key);
    } catch {}
}
