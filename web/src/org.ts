/**
 * Org text  <->  TipTap/ProseMirror JSON, for the body of one heading.
 *
 * Only a subset of Org is turned into editable WYSIWYG structure:
 * paragraphs, emphasis, links, inline/display LaTeX, plain/ordered/checkbox
 * lists, quote blocks and horizontal rules.  Everything else (source and
 * other #+begin blocks, tables, drawers, keywords, fixed-width lines,
 * comments) becomes an "orgRaw" island that keeps its exact text.
 *
 * Round-trip safety: every top-level and nested block remembers the exact
 * source it came from ("orig") and how it serialises right after parsing
 * ("canon").  When saving, a block whose serialisation still equals
 * "canon" was not edited, so its original text is written back verbatim.
 * Only blocks you actually changed are re-generated.
 */
import type { JSONContent } from '@tiptap/core';

type Mark = { type: string; attrs?: Record<string, any> };

const BULLET = /^(\s*)([-+]|\d+[.)])(?:[ \t]+|$)(.*)$/;
const HR = /^\s*-{5,}\s*$/;
const BEGIN = /^\s*#\+begin_(\S+)/i;
const DRAWER = /^\s*:[\w-]+:\s*$/;
const DRAWER_END = /^\s*:end:\s*$/i;
const RAWLINE = /^\s*(\||#\+|#(\s|$)|:(\s|$))/;

const indentOf = (l: string) => l.match(/^\s*/)![0].length;
const escapeRe = (s: string) => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
const isList = (b: JSONContent) => /^(bulletList|orderedList|taskList)$/.test(b.type ?? '');

function dedent(lines: string[]) {
  const ind = Math.min(...lines.filter((l) => l.trim()).map(indentOf));
  return isFinite(ind) ? lines.map((l) => (l.trim() ? l.slice(ind) : '')) : lines.map(() => '');
}

// ------------------------------------------------------------------ parse

export interface ParsedBody {
  doc: JSONContent;
  /** Common indentation of the body (org-adapt-indentation), re-applied on save. */
  indent: string;
}

export function parseOrg(src: string): ParsedBody {
  let lines = src.replace(/\r/g, '').split('\n');
  while (lines.length && !lines[0].trim()) lines.shift();
  while (lines.length && !lines[lines.length - 1].trim()) lines.pop();
  const first = lines.find((l) => l.trim());
  const n = Math.min(...lines.filter((l) => l.trim()).map(indentOf));
  const indent = first && isFinite(n) ? first.slice(0, n) : '';
  lines = lines.map((l) => (l.trim() ? l.slice(indent.length) : ''));
  const content = parseBlocks(lines);
  return { doc: { type: 'doc', content: content.length ? content : [{ type: 'paragraph' }] }, indent };
}

function startsBlock(l: string) {
  return BEGIN.test(l) || HR.test(l) || BULLET.test(l) || RAWLINE.test(l);
}

function parseBlocks(lines: string[]): JSONContent[] {
  const out: JSONContent[] = [];
  let i = 0;
  let gap = 0;
  const push = (node: JSONContent, raw: string[]) => {
    node.attrs = { ...(node.attrs ?? {}), gap: out.length ? gap : 0 };
    node.attrs.canon = serializeBlock(node);
    node.attrs.orig = raw.join('\n');
    out.push(node);
    gap = 0;
  };

  while (i < lines.length) {
    const line = lines[i];
    if (!line.trim()) {
      gap++;
      i++;
      continue;
    }
    let m: RegExpMatchArray | null;

    if ((m = line.match(BEGIN))) {
      const name = m[1].toLowerCase();
      const endRe = new RegExp(`^\\s*#\\+end_${escapeRe(name)}\\b`, 'i');
      let j = i + 1;
      while (j < lines.length && !endRe.test(lines[j])) j++;
      const closed = j < lines.length;
      const raw = lines.slice(i, closed ? j + 1 : j);
      i = closed ? j + 1 : j;
      if (name === 'quote' && closed) {
        const inner = parseBlocks(dedent(raw.slice(1, -1)));
        push({ type: 'blockquote', content: inner.length ? inner : [{ type: 'paragraph' }] }, raw);
      } else {
        push({ type: 'orgRaw', attrs: { text: raw.join('\n') } }, raw);
      }
      continue;
    }

    if (HR.test(line)) {
      push({ type: 'horizontalRule' }, [line]);
      i++;
      continue;
    }

    if (DRAWER.test(line) && !DRAWER_END.test(line)) {
      let j = i + 1;
      while (j < lines.length && !DRAWER_END.test(lines[j])) j++;
      if (j < lines.length) {
        const raw = lines.slice(i, j + 1);
        i = j + 1;
        push({ type: 'orgRaw', attrs: { text: raw.join('\n') } }, raw);
        continue;
      }
    }

    if (RAWLINE.test(line)) {
      let j = i;
      while (j < lines.length && lines[j].trim() && RAWLINE.test(lines[j]) && (j === i || !BEGIN.test(lines[j]))) j++;
      const raw = lines.slice(i, j);
      i = j;
      push({ type: 'orgRaw', attrs: { text: raw.join('\n') } }, raw);
      continue;
    }

    if (BULLET.test(line)) {
      const [node, end] = parseList(lines, i);
      push(node, lines.slice(i, end));
      i = end;
      continue;
    }

    let j = i + 1;
    while (j < lines.length && lines[j].trim() && !startsBlock(lines[j])) j++;
    const raw = lines.slice(i, j);
    i = j;
    const content = parseInline(raw.join('\n'));
    push(content.length ? { type: 'paragraph', content } : { type: 'paragraph' }, raw);
  }
  return out;
}

function parseList(lines: string[], start: number): [JSONContent, number] {
  const first = lines[start].match(BULLET)!;
  const ind = first[1].length;
  const ordered = /\d/.test(first[2]);
  const items: { check: string | null; lines: string[] }[] = [];
  let i = start;
  let end = start;

  const sibling = (l: string | undefined) => {
    const m = l?.match(BULLET);
    return !!m && m[1].length === ind && /\d/.test(m[2]) === ordered && !HR.test(l!);
  };

  while (i < lines.length) {
    const l = lines[i];
    if (sibling(l)) {
      const m = l.match(BULLET)!;
      let rest = m[3];
      let check: string | null = null;
      const c = !ordered && rest.match(/^\[([ xX-])\](?:[ \t]+|$)(.*)$/);
      if (c) {
        check = c[1];
        rest = c[2];
      }
      const body = [rest];
      i++;
      while (i < lines.length) {
        const nl = lines[i];
        if (!nl.trim()) {
          // A single blank line continues the item if more indented text follows.
          let k = i;
          while (k < lines.length && !lines[k].trim()) k++;
          if (k < lines.length && k - i < 2 && indentOf(lines[k]) > ind) {
            for (; i < k; i++) body.push('');
            continue;
          }
          break;
        }
        if (indentOf(nl) <= ind) break;
        body.push(nl);
        i++;
      }
      items.push({ check, lines: [body[0], ...dedent(body.slice(1))] });
      end = i;
    } else if (!l.trim()) {
      let k = i;
      while (k < lines.length && !lines[k].trim()) k++;
      if (k - i < 2 && sibling(lines[k])) i = k;
      else break;
    } else break;
  }

  const task = !ordered && items.some((it) => it.check !== null);
  const content = items.map((it) => {
    const blocks = parseBlocks(it.lines);
    if (!blocks.length || blocks[0].type !== 'paragraph') blocks.unshift({ type: 'paragraph', attrs: { gap: 0 } });
    return task
      ? { type: 'taskItem', attrs: { checked: it.check !== null && it.check !== ' ' }, content: blocks }
      : { type: 'listItem', content: blocks };
  });
  const node: JSONContent = ordered
    ? { type: 'orderedList', attrs: { start: parseInt(first[2], 10) || 1 }, content }
    : { type: task ? 'taskList' : 'bulletList', content };
  return [node, end];
}

const EMPHASIS: Record<string, Mark> = {
  '*': { type: 'bold' },
  '/': { type: 'italic' },
  _: { type: 'underline' },
  '+': { type: 'strike' },
  '~': { type: 'code', attrs: { delim: '~' } },
  '=': { type: 'code', attrs: { delim: '=' } },
};
const PRE = /[\s\-({'"\u200B]/;
const POST = /[\s\-.,:!?;'")}[\\\u200B]/;

function textNode(text: string, marks: Mark[]): JSONContent {
  return marks.length ? { type: 'text', text, marks: marks.map((m) => ({ ...m })) } : { type: 'text', text };
}

export function parseInline(text: string, marks: Mark[] = []): JSONContent[] {
  const out: JSONContent[] = [];
  let buf = '';
  const flush = () => {
    if (buf) out.push(textNode(buf, marks));
    buf = '';
  };
  let i = 0;
  while (i < text.length) {
    const rest = text.slice(i);
    let m: RegExpMatchArray | null;

    if (rest.startsWith('[[') && (m = rest.match(/^\[\[((?:[^\]\\]|\\.)+)\](?:\[([\s\S]*?)\])?\]/))) {
      flush();
      const lm = [...marks.filter((x) => x.type !== 'link'), { type: 'link', attrs: { href: m[1] } }];
      out.push(...(m[2] != null && m[2] !== '' ? parseInline(m[2], lm) : [textNode(m[1], lm)]));
      i += m[0].length;
      continue;
    }
    if ((m = rest.match(/^\\\(([\s\S]+?)\\\)/)) || (m = rest.match(/^\\\[([\s\S]+?)\\\]/))) {
      flush();
      out.push({ type: 'mathInline', attrs: { latex: m[1].trim(), display: m[0][1] === '[' } });
      i += m[0].length;
      continue;
    }
    if ((m = rest.match(/^\\\\[ \t]*\n/))) {
      flush();
      out.push({ type: 'hardBreak' });
      i += m[0].length;
      continue;
    }

    const c = text[i];
    const mark = EMPHASIS[c];
    if (mark && (i === 0 || PRE.test(text[i - 1])) && text[i + 1] && !/\s/.test(text[i + 1])) {
      let close = -1;
      for (let j = i + 2; j < text.length; j++) {
        if (text[j] === c && !/\s/.test(text[j - 1]) && (j + 1 === text.length || POST.test(text[j + 1]))) {
          close = j;
          break;
        }
        if (text[j] === '\n' && text[j + 1] === '\n') break;
      }
      // a single character between markers, e.g. *a*
      if (close < 0 && text[i + 2] === c && (i + 3 === text.length || POST.test(text[i + 3]))) close = i + 2;
      if (close > i + 1 && !marks.some((x) => x.type === mark.type)) {
        flush();
        const inner = text.slice(i + 1, close);
        if (mark.type === 'code') out.push(textNode(inner.replace(/\n/g, ' '), [mark]));
        else out.push(...parseInline(inner, [...marks, mark]));
        i = close + 1;
        continue;
      }
    }
    buf += c === '\n' ? ' ' : c;
    i++;
  }
  flush();
  return out;
}

// ------------------------------------------------------------------ serialise

export function serializeOrg(doc: JSONContent, indent = ''): string {
  const s = serializeBlocks(doc.content ?? [], false).replace(/\s+$/, '');
  return indent ? s.split('\n').map((l) => (l ? indent + l : l)).join('\n') : s;
}

function serializeBlocks(blocks: JSONContent[], inItem: boolean): string {
  let out = '';
  let first = true;
  for (const b of blocks) {
    const text = serializeBlock(b);
    if (!text && b.type === 'paragraph' && !first) continue; // drop empty paragraphs
    if (!first) {
      const gap = (b.attrs?.gap as number | null | undefined) ?? (inItem && isList(b) ? 0 : 1);
      out += '\n'.repeat(gap + 1);
    }
    out += text;
    first = false;
  }
  return out;
}

export function serializeBlock(b: JSONContent): string {
  const fresh = freshBlock(b);
  const a = b.attrs;
  if (a && typeof a.orig === 'string' && typeof a.canon === 'string' && fresh === a.canon) return a.orig;
  return fresh;
}

function freshBlock(b: JSONContent): string {
  switch (b.type) {
    case 'paragraph':
      return serializeInline(b.content ?? []);
    case 'blockquote':
      return `#+begin_quote\n${serializeBlocks(b.content ?? [], false)}\n#+end_quote`;
    case 'horizontalRule':
      return '-----';
    case 'orgRaw':
      return String(b.attrs?.text ?? '');
    case 'bulletList':
    case 'taskList':
    case 'orderedList': {
      const start = Number(b.attrs?.start ?? 1);
      return (b.content ?? [])
        .map((it, k) => {
          const bullet = b.type === 'orderedList' ? `${start + k}.` : '-';
          const box = it.type === 'taskItem' ? (it.attrs?.checked ? '[X] ' : '[ ] ') : '';
          const pad = ' '.repeat(bullet.length + 1);
          const lines = serializeBlocks(it.content ?? [], true).split('\n');
          return (
            `${bullet} ${box}${lines[0]}`.trimEnd() +
            lines.slice(1).map((l) => '\n' + (l ? pad + l : '')).join('')
          );
        })
        .join('\n');
    }
    default:
      return '';
  }
}

const ORDER = ['link', 'bold', 'italic', 'underline', 'strike'];
const MARKER: Record<string, string> = { bold: '*', italic: '/', underline: '_', strike: '+' };
const markKey = (m: Mark) => (m.type === 'link' ? `link:${m.attrs?.href}` : m.type);

function serializeInline(nodes: JSONContent[]): string {
  let out = '';
  // Emphasis is opened lazily at the first non-space character and closed
  // before trailing spaces, because Org markers must hug their text.
  const stack: { mark: Mark; start: number; opened: boolean }[] = [];
  let afterClose = false;

  const sep = (next: string) => {
    if (afterClose && next && !POST.test(next[0])) out += '\u200B';
    afterClose = false;
  };
  const flushPending = () => {
    for (const e of stack) {
      if (e.opened) continue;
      if (out && !PRE.test(out[out.length - 1])) out += '\u200B';
      out += MARKER[e.mark.type];
      e.start = out.length;
      e.opened = true;
    }
  };
  const write = (s: string) => {
    if (!s) return;
    if (stack.some((e) => !e.opened)) {
      const lead = s.match(/^\s*/)![0];
      if (lead) {
        sep(lead);
        out += lead;
      }
      if (lead === s) return;
      s = s.slice(lead.length);
      sep(s);
      flushPending();
    } else sep(s);
    out += s;
  };
  const closeTo = (depth: number) => {
    while (stack.length > depth) {
      const { mark, start, opened } = stack.pop()!;
      if (mark.type === 'link') {
        const href = String(mark.attrs?.href ?? '');
        const inner = out.slice(start);
        out = out.slice(0, start) + (inner === href ? `[[${href}]]` : `[[${href}][${inner}]]`);
        afterClose = false;
      } else if (opened) {
        const ws = out.slice(start).match(/\s*$/)![0];
        out = out.slice(0, out.length - ws.length) + MARKER[mark.type] + ws;
        afterClose = !ws;
      }
    }
  };

  for (const n of nodes) {
    if (n.type === 'text') {
      const marks = ((n.marks ?? []) as Mark[])
        .filter((m) => ORDER.includes(m.type))
        .sort((a, b) => ORDER.indexOf(a.type) - ORDER.indexOf(b.type));
      let p = 0;
      while (p < stack.length && p < marks.length && markKey(stack[p].mark) === markKey(marks[p])) p++;
      closeTo(p);
      for (const m of marks.slice(p)) {
        if (m.type === 'link') {
          flushPending();
          sep('[');
          stack.push({ mark: m, start: out.length, opened: true });
        } else stack.push({ mark: m, start: -1, opened: false });
      }
      const code = (n.marks ?? []).find((m) => m.type === 'code');
      if (code) {
        const d = (code.attrs?.delim as string) || '~';
        flushPending();
        sep(d);
        if (out && !PRE.test(out[out.length - 1])) out += '\u200B';
        out += d + n.text + d;
        afterClose = true;
      } else write(n.text ?? '');
    } else if (n.type === 'hardBreak') {
      closeTo(0);
      out += '\\\\\n';
      afterClose = false;
    } else if (n.type === 'mathInline') {
      closeTo(0);
      const l = String(n.attrs?.latex ?? '');
      write(n.attrs?.display ? `\\[ ${l} \\]` : `\\(${l}\\)`);
    }
  }
  closeTo(0);
  return out;
}
