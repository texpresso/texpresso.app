// ---------------------------------------------------------------
// worker.js – **module worker** (loaded with `type: "module"`)
// ---------------------------------------------------------------

// Import the factory that Emscripten generated.
// Note the relative path – adjust if your files live elsewhere.
import Module from './dxetex-bin.js';

let format = fetch("txetex.fmt").then(response =>
    response.arrayBuffer().then(buffer =>
        new Uint8Array(buffer)
    ));

// -----------------------------------------------------------------
// Initialise the WASM module (factory returns a Promise)
let wasm = Module().then(Module => {
    console.log('🟢 Worker: WASM runtime ready');

    // Tell the main thread we are ready
    postMessage({ cmd: 'ready' });
    return Module;
}).catch(err => {
    console.error('❌ Worker: WASM init failed', err);
    postMessage({ cmd: 'error', message: err.message });
});

// -----------------------------------------------------------------
// Message handling from the UI thread
self.onmessage = e => {
    const data = e.data;
    if (!data) return;

    if (data.cmd === 'start') {
        wasm.then(Module => format.then(fmt => {
            Module.ctrlSAB = new Int32Array(data.ctrl);
            const fmt_ptr = Module._alloc_buffer(fmt.length);
            if (fmt_ptr === 0) {
                throw new Error("Failed to allocate buffer for format.");
            }

            Module.HEAPU8.set(fmt, fmt_ptr);

            const name_string = data.name;
            const name_bytes = new TextEncoder().encode(name_string);
            const name_len = name_bytes.length;
            const name_ptr = Module._alloc_buffer(name_len + 1);

            if (name_ptr === 0) {
                throw new Error("Failed to allocate buffer for job name.");
            }

            Module.HEAPU8.set(name_bytes, name_ptr);
            Module.HEAPU8[name_ptr + name_len] = 0; // Null terminator

            const time = Math.floor(Date.now() / 1000);
            console.log(`Current Unix Timestamp (time_t): ${time}`);

            const success = Module._tex_start(fmt_ptr, fmt.length, name_ptr, time);
            console.log(`Start function returned: ${success}`);
        }))
    } else {
        console.warn('Worker: unknown command', data);
    }
};
