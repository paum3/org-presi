import { defineConfig } from 'vite';
import { viteSingleFile } from 'vite-plugin-singlefile';

// `npm run dev` serves the UI with hot reload and forwards the API and
// media to the server running inside Emacs (M-x org-prezi-mode).
//
// `vite build` -> dist/: the app served by Emacs.
// `vite build --mode static` -> dist-static/index.html: everything (JS, CSS,
// fonts, pdf.js) in one file, the template of M-x org-prezi-export. It has
// to work when opened from disk (file://), so nothing may be loaded by URL.
const emacs = 'http://127.0.0.1:8090';
export default defineConfig(({ mode }) =>
  mode === 'static'
    ? {
        plugins: [viteSingleFile()],
        build: { outDir: 'dist-static', emptyOutDir: true, assetsInlineLimit: 100_000_000 },
      }
    : {
        server: { proxy: { '/api': emacs, '/file': emacs, '/img': emacs } },
        build: { outDir: 'dist', emptyOutDir: true },
      },
);
