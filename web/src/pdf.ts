// PDF nodes: a page rendered with pdf.js plus page controls. pdf.js is
// loaded only when the presentation contains a PDF.
import type { PDFDocumentProxy, RenderTask } from 'pdfjs-dist';

type PdfJs = typeof import('pdfjs-dist');
let lib: Promise<PdfJs> | null = null;
function pdfjs(): Promise<PdfJs> {
  // The worker is bundled as text and started from a blob: URL, so it also
  // works in the single-file static export opened from disk.
  lib ??= Promise.all([import('pdfjs-dist'), import('pdfjs-dist/build/pdf.worker.min.mjs?raw')]).then(
    ([m, worker]) => {
      const url = URL.createObjectURL(new Blob([worker.default], { type: 'text/javascript' }));
      m.GlobalWorkerOptions.workerPort = new Worker(url, { type: 'module' });
      return m;
    },
  );
  return lib;
}

/**
 * In the static export a PDF comes as a script (media/x.pdf.js) that stores
 * its bytes in base64: unlike fetch(), a <script> may load from file://.
 */
function loadPdfScript(path: string): Promise<Uint8Array> {
  const store = ((window as unknown as { __presiPdf?: Record<string, string> }).__presiPdf ??= {});
  const decode = () => {
    const bin = atob(store[path]);
    delete store[path];
    const bytes = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
    return bytes;
  };
  return new Promise((resolve, reject) => {
    const s = document.createElement('script');
    s.src = path;
    s.onload = () => (store[path] ? resolve(decode()) : reject(new Error(`Empty PDF: ${path}`)));
    s.onerror = () => reject(new Error(`PDF not found: ${path}`));
    document.head.append(s);
  });
}

/** Open documents, shared by all nodes showing the same file. */
const docs = new Map<string, Promise<PDFDocumentProxy>>();
function getDoc(url: string, dataScript?: string) {
  const key = dataScript ?? url;
  let d = docs.get(key);
  if (!d) {
    d = pdfjs().then(async (m) =>
      m.getDocument(dataScript ? { data: await loadPdfScript(dataScript) } : { url }).promise,
    );
    d.catch(() => docs.delete(key));
    docs.set(key, d);
  }
  return d;
}

interface View {
  /** Script holding the PDF bytes (static export only). */
  data?: string;
  url: string;
  page: number;
  pages: number;
  task: RenderTask | null;
}
const views = new WeakMap<HTMLElement, View>();
/** Page each node was left on, so a re-render of the node keeps it. */
const lastPage = new Map<string, number>();

/** Start showing the PDF of a `.pdf` box created by mediaHtml(). */
export function mountPdf(box: HTMLElement, nodeId: string) {
  const [url, frag = ''] = box.dataset.src!.split('#');
  const start = Number(/page=(\d+)/.exec(frag)?.[1] ?? 1);
  box.dataset.node = nodeId;
  const v: View = { url, data: box.dataset.data || undefined, page: lastPage.get(nodeId) ?? start, pages: 0, task: null };
  views.set(box, v);
  void show(box, v);
}

export function flipPdf(box: HTMLElement, delta: number) {
  const v = views.get(box);
  if (!v || !v.pages) return;
  const page = Math.min(v.pages, Math.max(1, v.page + delta));
  if (page === v.page) return;
  v.page = page;
  lastPage.set(box.dataset.node!, page);
  void show(box, v);
}

/** URL of the PDF at the page currently shown (for the browser's own viewer). */
export function pdfUrl(box: HTMLElement) {
  const v = views.get(box);
  return v ? `${v.url}#page=${v.page}` : box.dataset.src!;
}

async function show(box: HTMLElement, v: View) {
  const label = box.querySelector('.pdf-page')!;
  const canvas = box.querySelector('canvas')!;
  try {
    const doc = await getDoc(v.url, v.data);
    v.pages = doc.numPages;
    v.page = Math.min(v.pages, Math.max(1, v.page));
    label.textContent = `${v.page} / ${v.pages}`;
    const page = await doc.getPage(v.page);
    v.task?.cancel();
    // Render sharper than the node's CSS size so zooming in stays crisp.
    const cssW = box.clientWidth || 456;
    const base = page.getViewport({ scale: 1 });
    const viewport = page.getViewport({ scale: Math.min(2400, cssW * 3) / base.width });
    // Draw off-screen first, so the old page stays visible while rendering.
    const off = document.createElement('canvas');
    off.width = Math.floor(viewport.width);
    off.height = Math.floor(viewport.height);
    const task = page.render({ canvasContext: off.getContext('2d')!, viewport });
    v.task = task;
    await task.promise;
    if (v.task !== task) return;
    v.task = null;
    canvas.width = off.width;
    canvas.height = off.height;
    canvas.getContext('2d')!.drawImage(off, 0, 0);
  } catch (e) {
    if ((e as Error)?.name === 'RenderingCancelledException') return;
    label.textContent = 'Could not load the PDF';
    console.error(e);
  }
}
