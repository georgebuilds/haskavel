import { defineConfig } from "vite";
import vue from "@vitejs/plugin-vue";

const appOrigin = process.env.APP_BASE_URL ?? "http://127.0.0.1:3000";
const devUrl = new URL(process.env.VITE_DEV_SERVER_URL ?? "http://127.0.0.1:5173");

export default defineConfig(({ command }) => ({
  base: command === "build" ? "/build/" : "/",
  plugins: [vue()],
  publicDir: false,
  build: {
    outDir: "public/build",
    manifest: "manifest.json",
    emptyOutDir: true,
    rolldownOptions: {
      input: "resources/js/app.ts",
    },
  },
  server: {
    host: devUrl.hostname,
    port: Number(devUrl.port || 5173),
    strictPort: true,
    origin: devUrl.origin,
    cors: {
      origin: appOrigin,
    },
  },
}));
