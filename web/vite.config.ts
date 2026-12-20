import { defineConfig } from 'vite';

// `npm run dev` serves the UI with hot reload and forwards the API and
// media to the server running inside Emacs (M-x org-prezi-mode).
const emacs = 'http://127.0.0.1:8090';
export default defineConfig({
  server: { proxy: { '/api': emacs, '/file': emacs, '/img': emacs } },
  build: { outDir: 'dist', emptyOutDir: true },
});
