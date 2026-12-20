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

roundTrip('paragraphs', 'Prvý odstavec\npokračuje tu.\n\nDruhý *tučný* a /kurzíva/.');
roundTrip('indented body', '  Text s odsadením\n  druhý riadok\n\n  - položka\n    pokračovanie');
roundTrip('lists', '- a\n- b\n  - vnorená\n  - [X] hotovo\n- c\n\n1. jeden\n2. dva\n\n+ plus\n+ zoznam');
roundTrip('checkbox list', '- [ ] úloha\n- [X] hotová\n- [-] rozrobená');
roundTrip('item with paragraphs', '- prvý\n\n  druhý odstavec v položke\n- ďalšia');
roundTrip('src block', 'Kód:\n#+begin_src python\nprint("*nie tučné*")\n\n#+end_src\nPo kóde.');
roundTrip('table', '| a | b |\n|---+---|\n| 1 | 2 |\n#+TBLFM: $2=$1*2');
roundTrip('quote', '#+begin_quote\nCitát s /dôrazom/.\n#+end_quote');
roundTrip('drawer + keyword', ':LOGBOOK:\n- note\n:END:\n#+CAPTION: x\n[[file:img/a.png]]');
roundTrip('math', 'Inline \\(e^{i\\pi}+1=0\\) a\n\n\\[ \\int_0^1 x\\,dx \\]');
roundTrip('links', 'Pozri [[id:abc][úvod]], [[https://orgmode.org]] a [[file:x.org::*H][súbor]].');
roundTrip('hard break + hr', 'riadok\\\\\nďalší\n\n-----\n\nkoniec');
roundTrip('weird emphasis', 'a*b*c, 2*3*4, *tučné so /kurzívou/ vnútri*, =verb *x*= a ~code~.');
roundTrip('unterminated block', '#+begin_src\nnekončí');
roundTrip('empty', '');
roundTrip('youtube only', '[[https://www.youtube.com/watch?v=aqz-KE-bpKQ]]');
roundTrip('fixed width + comment', ': fixed\n# komentár\ntext');

// structure
const p = parseInline('A *tučné [[id:x][link]]* =v= \\(x^2\\)');
eq('inline structure', p.map((n) => [n.type, n.text ?? n.attrs?.latex, (n.marks ?? []).map((m: any) => m.type).join('+')]), [
  ['text', 'A ', ''], ['text', 'tučné ', 'bold'], ['text', 'link', 'bold+link'], ['text', ' ', ''], ['text', 'v', 'code'], ['text', ' ', ''], ['mathInline', 'x^2', ''],
]);
eq('list types', parseOrg('- [ ] a\n- [X] b').doc.content![0].type, 'taskList');

// fresh serialisation (edited blocks)
eq('fresh paragraph reflows', fresh('jeden\ndva'), 'jeden dva');
eq('fresh emphasis', fresh('A *b* /c/ _d_ +e+ ~f~ =g='), 'A *b* /c/ _d_ +e+ ~f~ =g=');
eq('fresh nested emphasis order', fresh('*tučné /a kurzíva/*'), '*tučné /a kurzíva/*');
eq('fresh link', fresh('[[id:x][popis]] a [[https://a.b]]'), '[[id:x][popis]] a [[https://a.b]]');
eq('fresh lists', fresh('- a\n  - b\n- [X] c'), '- [ ] a\n  - b\n- [X] c');
eq('fresh ordered', fresh('3. a\n4. b'), '3. a\n4. b');
eq('fresh quote', fresh('#+begin_quote\nq\n#+end_quote'), '#+begin_quote\nq\n#+end_quote');
eq('fresh math', fresh('x \\(a\\) y'), 'x \\(a\\) y');
eq('fresh item paragraph', fresh('- a\n\n  b'), '- a\n\n  b');

// edits a WYSIWYG editor can produce
const ser = (content: JSONContent[]) => serializeOrg({ type: 'doc', content });
eq('bold with spaces', ser([{ type: 'paragraph', content: [{ type: 'text', text: 'a' }, { type: 'text', text: ' tučné ', marks: [{ type: 'bold' }] }, { type: 'text', text: 'b' }] }]), 'a *tučné* b');
eq('bold inside word', ser([{ type: 'paragraph', content: [{ type: 'text', text: 'slovo' }, { type: 'text', text: 'čast', marks: [{ type: 'bold' }] }, { type: 'text', text: 'ka' }] }]), 'slovo\u200B*čast*\u200Bka');
eq('round-trip zwsp', serializeOrg(parseOrg('slovo\u200B*čast*\u200Bka').doc), 'slovo\u200B*čast*\u200Bka');
eq('zwsp parses bold', parseInline('slovo\u200B*čast*\u200Bka')[1].marks?.[0].type, 'bold');
eq('new paragraph after existing', ser([...parseOrg('a\nb').doc.content!, { type: 'paragraph', content: [{ type: 'text', text: 'nový' }] }]), 'a\nb\n\nnový');

if (fails) { console.log(`\n${fails} FAILED`); process.exit(1); } else console.log('\nall passed');
