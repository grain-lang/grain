const { readFileSync } = require("fs");
const { WASI } = require("wasi");
const v8 = require("v8");

if (parseInt(process.versions.node) < 25) {
  v8.setFlagsFromString("--experimental-wasm-exnref");
}

const wasi = new WASI({ version: "preview1" });

function callBoom() {
  try {
    instance.exports.boom();
  } catch (err) {
    console.log(
      err instanceof WebAssembly.RuntimeError ? "boom trapped" : err
    );
  }
}

const wasm = new WebAssembly.Module(readFileSync(process.argv[2]));
const instance = new WebAssembly.Instance(wasm, {
  wasi_snapshot_preview1: wasi.wasiImport,
  env: {
    callBoom,
    hostThrow() {
      throw new Error("from host");
    },
  },
});

try {
  wasi.start(instance);
} catch (err) {
  console.log(`start threw ${err.message}`);
}
callBoom();
