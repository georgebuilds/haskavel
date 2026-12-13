import { ConsoleStdout, File, OpenFile, WASI } from "@bjorn3/browser_wasi_shim";
import makeHaskellImports from "./ghc_wasm_jsffi.js";

globalThis.setImmediate ??= (callback, ...args) => setTimeout(callback, 0, ...args);

const wasi = new WASI([], [], [
  new OpenFile(new File([])),
  ConsoleStdout.lineBuffered((line) => console.log(line)),
  ConsoleStdout.lineBuffered((line) => console.error(line)),
]);
const haskellExports = {};
const { instance } = await WebAssembly.instantiateStreaming(fetch("/static/miso-notes-client.wasm"), {
  ghc_wasm_jsffi: makeHaskellImports(haskellExports),
  wasi_snapshot_preview1: wasi.wasiImport,
});
Object.assign(haskellExports, instance.exports);
wasi.initialize(instance);
await haskellExports.hs_start();
