import { defineConfig } from "vite";
import react from "@vitejs/plugin-react";
import path from "path";

export default defineConfig({
  base: "/editor/",
  plugins: [react()],
  build: {
    outDir: path.resolve(__dirname, "../web/public/editor"),
    emptyOutDir: true,
    sourcemap: false
  },
  server: {
    port: 5173,
    proxy: {
      "/api": "http://127.0.0.1:8780",
      "/ws": {
        target: "ws://127.0.0.1:8780",
        ws: true
      },
      "/res": "http://127.0.0.1:8780",
      "/scenarios": "http://127.0.0.1:8780",
      "/maze2d.js": "http://127.0.0.1:8780",
      "/maze3d.js": "http://127.0.0.1:8780"
    }
  }
});
