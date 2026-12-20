import { Editor, Extension, Node, mergeAttributes } from '@tiptap/core';
import StarterKit from '@tiptap/starter-kit';
import Code from '@tiptap/extension-code';
import { TaskItem, TaskList } from '@tiptap/extension-list';
import katex from 'katex';
import { parseOrg, serializeOrg } from './org';

// ---------------------------------------------------------------- schema additions

/** Round-trip bookkeeping kept on blocks (see org.ts). Never rendered. */
const OrgBookkeeping = Extension.create({
  name: 'orgBookkeeping',
  addGlobalAttributes() {
    const attr = { default: null, rendered: false, keepOnSplit: false };
    return [
      {
        types: ['paragraph', 'bulletList', 'orderedList', 'taskList', 'blockquote', 'horizontalRule', 'orgRaw'],
        attributes: { gap: attr, orig: attr, canon: attr },
      },
    ];
  },
});

/** ~code~ and =verbatim= share one mark; remember which delimiter it was. */
const OrgCode = Code.extend({
  addAttributes() {
    return { delim: { default: '~', rendered: false } };
  },
});

function renderMath(el: HTMLElement, latex: string, display: boolean) {
  try {
    katex.render(latex || '\\square', el, { displayMode: display, throwOnError: false });
  } catch {
    el.textContent = latex;
  }
}

const MathInline = Node.create({
  name: 'mathInline',
  group: 'inline',
  inline: true,
  atom: true,
  selectable: true,
  addAttributes() {
    return { latex: { default: '' }, display: { default: false } };
  },
  parseHTML() {
    return [{ tag: 'span[data-math]' }];
  },
  renderHTML({ HTMLAttributes }) {
    return ['span', mergeAttributes(HTMLAttributes, { 'data-math': '' })];
  },
  addNodeView() {
    return ({ node, getPos, editor }) => {
      let current = node;
      const dom = document.createElement('span');
      dom.className = 'pz-math' + (node.attrs.display ? ' display' : '');
      dom.title = 'Kliknutím upravíte LaTeX';
      renderMath(dom, node.attrs.latex, node.attrs.display);
      dom.addEventListener('click', () => {
        const latex = prompt('LaTeX', current.attrs.latex);
        const pos = typeof getPos === 'function' ? getPos() : undefined;
        if (latex == null || pos == null) return;
        editor.view.dispatch(editor.state.tr.setNodeMarkup(pos, undefined, { ...current.attrs, latex }));
      });
      return {
        dom,
        update(n) {
          if (n.type !== current.type) return false;
          current = n;
          dom.className = 'pz-math' + (n.attrs.display ? ' display' : '');
          renderMath(dom, n.attrs.latex, n.attrs.display);
          return true;
        },
      };
    };
  },
});

/** Org constructs without WYSIWYG support, edited as source in place. */
const OrgRaw = Node.create({
  name: 'orgRaw',
  group: 'block',
  atom: true,
  selectable: true,
  addAttributes() {
    return { text: { default: '' } };
  },
  parseHTML() {
    return [{ tag: 'div[data-org-raw]' }];
  },
  renderHTML({ HTMLAttributes }) {
    return ['div', mergeAttributes(HTMLAttributes, { 'data-org-raw': '' })];
  },
  addNodeView() {
    return ({ node, getPos, editor }) => {
      const dom = document.createElement('div');
      dom.className = 'pz-raw';
      const ta = document.createElement('textarea');
      ta.spellcheck = false;
      ta.value = node.attrs.text;
      const fit = () => {
        ta.style.height = 'auto';
        ta.style.height = `${ta.scrollHeight}px`;
      };
      ta.addEventListener('input', () => {
        fit();
        const pos = typeof getPos === 'function' ? getPos() : undefined;
        if (pos == null) return;
        editor.view.dispatch(editor.state.tr.setNodeMarkup(pos, undefined, { ...node.attrs, text: ta.value }));
      });
      ta.addEventListener('keydown', (e) => {
        if (e.key === 'Tab') {
          e.preventDefault();
          ta.setRangeText('  ', ta.selectionStart, ta.selectionEnd, 'end');
          ta.dispatchEvent(new Event('input'));
        }
      });
      dom.appendChild(ta);
      requestAnimationFrame(fit);
      return {
        dom,
        update(n) {
          if (n.type !== node.type) return false;
          node = n;
          if (ta.value !== n.attrs.text) {
            ta.value = n.attrs.text;
            fit();
          }
          return true;
        },
        stopEvent: () => true,
        ignoreMutation: () => true,
      };
    };
  },
});

// ---------------------------------------------------------------- editor

export interface OrgEditor {
  editor: Editor;
  /** Current content as Org text. */
  value(): string;
  /** True when the content differs from what was loaded. */
  dirty(): boolean;
  destroy(): void;
}

const norm = (s: string) => s.replace(/^(\s*\n)+/, '').replace(/\s+$/, '');

export function createOrgEditor(el: HTMLElement, body: string, onChange: () => void): OrgEditor {
  const { doc, indent } = parseOrg(body);
  const editor = new Editor({
    element: el,
    extensions: [
      StarterKit.configure({
        heading: false,
        codeBlock: false,
        code: false,
        trailingNode: false,
        link: {
          openOnClick: false,
          autolink: true,
          isAllowedUri: (url: string) => !/^\s*(javascript|data|vbscript):/i.test(url),
        },
      }),
      OrgCode,
      TaskList,
      TaskItem.configure({ nested: true }),
      MathInline,
      OrgRaw,
      OrgBookkeeping,
    ],
    content: doc,
    onTransaction: onChange,
  });
  const original = norm(body);
  const value = () => serializeOrg(editor.getJSON(), indent);
  return {
    editor,
    value,
    dirty: () => value() !== original,
    destroy: () => editor.destroy(),
  };
}
