const { readFileSync } = require("fs");
const { WASI } = require("wasi");

const [file, ...exportNames] = process.argv.slice(2);

const wasi = new WASI({ version: "preview1", returnOnExit: false });
const wasmModule = new WebAssembly.Module(readFileSync(file));
const instance = new WebAssembly.Instance(wasmModule, {
  wasi_snapshot_preview1: wasi.wasiImport,
});

wasi.start(instance);
for (const name of exportNames) {
  instance.exports[name]();
}
