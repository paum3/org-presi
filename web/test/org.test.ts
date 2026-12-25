// Round-trip tests for the Org <-> editor conversion.  Run: npm test
import { parseOrg, serializeOrg, parseInline } from '../src/org';
import type { JSONContent } from '@tiptap/core';

let fails = 0;
const eq = (name: string, got: unknown, want: unknown) => {
  const g = JSON.stringify(got), w = JSON.stringify(want);
  if (g !== w) { fails++; console.log(`FAIL ${name}\n  got:  ${g}\n  want: ${w}`); }
  else console.log(`ok   ${name}`);
};
const norm = (s: string) => s.replace(/^(\s*\n)+/, '').replace(/\s+$/, '');
const roundTrip = (name: string, src: string) => {
  const { doc, indent } = parseOrg(src);
  eq(`round-trip: ${name}`, serializeOrg(doc, indent), norm(src));
  // also through a JSON copy (what the editor hands back)
  eq(`round-trip json: ${name}`, serializeOrg(JSON.parse(JSON.stringify(doc)), indent), norm(src));
};
/** Re-serialise with all memory of the source dropped = what an edit produces. */
const fresh = (src: string) => {
  const strip = (n: JSONContent): JSONContent => ({ ...n, attrs: n.attrs && Object.fromEntries(Object.entries(n.attrs).filter(([k]) => !['orig', 'canon', 'gap'].includes(k))), content: n.content?.map(strip) });
  const { doc, indent } = parseOrg(src);
  return serializeOrg(strip(doc), indent);
};

roundTrip('paragraphs', 'First paragraph\ncontinues here.\n\nSecond *bold* and /italic/ café.');
roundTrip('indented body', '  Indented text\n  second line\n\n  - item\n    continuation');
roundTrip('lists', '- a\n- b\n  - nested\n  - [X] done\n- c\n\n1. one\n2. two\n\n+ plus\n+ list');
roundTrip('checkbox list', '- [ ] task\n- [X] done\n- [-] in progress');
roundTrip('item with paragraphs', '- first\n\n  second paragraph in the item\n- next');
roundTrip('src block', 'Code:\n#+begin_src python\nprint("*not bold*")\n\n#+end_src\nAfter the code.');
roundTrip('table', '| a | b |\n|---+---|\n| 1 | 2 |\n#+TBLFM: $2=$1*2');
roundTrip('quote', '#+begin_quote\nA quote with /emphasis/.\n#+end_quote');
roundTrip('drawer + keyword', ':LOGBOOK:\n- note\n:END:\n#+CAPTION: x\n[[file:img/a.png]]');
roundTrip('math', 'Inline \\(e^{i\\pi}+1=0\\) and\n\n\\[ \\int_0^1 x\\,dx \\]');
roundTrip('links', 'See [[id:abc][the intro]], [[https://orgmode.org]] and [[file:x.org::*H][a file]].');
roundTrip('hard break + hr', 'line\\\\\nnext\n\n-----\n\nend');
roundTrip('weird emphasis', 'a*b*c, 2*3*4, *bold with /italic/ inside*, =verb *x*= and ~code~.');
roundTrip('unterminated block', '#+begin_src\nnever ends');
roundTrip('empty', '');
roundTrip('youtube only', '[[https://www.youtube.com/watch?v=aqz-KE-bpKQ]]');
roundTrip('fixed width + comment', ': fixed\n# comment\ntext');

// structure
const p = parseInline('A *bold [[id:x][link]]* =v= \\(x^2\\)');
eq('inline structure', p.map((n) => [n.type, n.text ?? n.attrs?.latex, (n.marks ?? []).map((m: any) => m.type).join('+')]), [
  ['text', 'A ', ''], ['text', 'bold ', 'bold'], ['text', 'link', 'bold+link'], ['text', ' ', ''], ['text', 'v', 'code'], ['text', ' ', ''], ['mathInline', 'x^2', ''],
]);
eq('list types', parseOrg('- [ ] a\n- [X] b').doc.content![0].type, 'taskList');

// fresh serialisation (edited blocks)
eq('fresh paragraph reflows', fresh('one\ntwo'), 'one two');
eq('fresh emphasis', fresh('A *b* /c/ _d_ +e+ ~f~ =g='), 'A *b* /c/ _d_ +e+ ~f~ =g=');
eq('fresh nested emphasis order', fresh('*bold /and italic/*'), '*bold /and italic/*');
eq('fresh link', fresh('[[id:x][label]] and [[https://a.b]]'), '[[id:x][label]] and [[https://a.b]]');
eq('fresh lists', fresh('- a\n  - b\n- [X] c'), '- [ ] a\n  - b\n- [X] c');
eq('fresh ordered', fresh('3. a\n4. b'), '3. a\n4. b');
eq('fresh quote', fresh('#+begin_quote\nq\n#+end_quote'), '#+begin_quote\nq\n#+end_quote');
eq('fresh math', fresh('x \\(a\\) y'), 'x \\(a\\) y');
eq('fresh item paragraph', fresh('- a\n\n  b'), '- a\n\n  b');

// edits a WYSIWYG editor can produce
const ser = (content: JSONContent[]) => serializeOrg({ type: 'doc', content });
eq('bold with spaces', ser([{ type: 'paragraph', content: [{ type: 'text', text: 'a' }, { type: 'text', text: ' bold ', marks: [{ type: 'bold' }] }, { type: 'text', text: 'b' }] }]), 'a *bold* b');
eq('bold inside word', ser([{ type: 'paragraph', content: [{ type: 'text', text: 'un' }, { type: 'text', text: 'believ', marks: [{ type: 'bold' }] }, { type: 'text', text: 'able' }] }]), 'un\u200B*believ*\u200Bable');
eq('round-trip zwsp', serializeOrg(parseOrg('un\u200B*believ*\u200Bable').doc), 'un\u200B*believ*\u200Bable');
eq('zwsp parses bold', parseInline('un\u200B*believ*\u200Bable')[1].marks?.[0].type, 'bold');
eq('new paragraph after existing', ser([...parseOrg('a\nb').doc.content!, { type: 'paragraph', content: [{ type: 'text', text: 'new' }] }]), 'a\nb\n\nnew');

if (fails) { console.log(`\n${fails} FAILED`); process.exit(1); } else console.log('\nall passed');
