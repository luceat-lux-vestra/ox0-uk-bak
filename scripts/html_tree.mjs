// Build-time HTML5 tree adapter. No network, DOM mutation or code execution.
import { readFileSync } from 'node:fs';
import { parse } from 'parse5';

const MAX_INPUT = 4 * 1024 * 1024;
const MAX_NODES = 200_000;
const MAX_OUTPUT = 64 * 1024 * 1024;
const input = readFileSync(0);
if (input.length > MAX_INPUT) throw new Error('HTML input limit');
const source = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true }).decode(input);
const errors = [];
const tree = parse(source, {
  scriptingEnabled: process.argv[2] !== 'no-script',
  sourceCodeLocationInfo: true,
  onParseError(error) {
    if (errors.length >= 256) throw new Error('HTML error limit');
    errors.push(error.code);
  },
});
// parse5 offsets are UTF-16 code units. Python slices use Unicode code points.
const offsets = new Uint32Array(source.length + 1);
let point = 0;
for (let i = 0; i < source.length;) {
  const width = source.codePointAt(i) > 0xffff ? 2 : 1;
  for (let j = 0; j < width; j++) offsets[i + j] = point;
  i += width;
  point++;
}
offsets[source.length] = point;
function span(location) {
  return location ? [offsets[location.startOffset], offsets[location.endOffset]] : null;
}
const nodes = [];
const pending = [[tree, -1, false]];
while (pending.length) {
  if (nodes.length >= MAX_NODES) throw new Error('HTML node limit');
  const [node, parent, inert] = pending.pop();
  const index = nodes.length;
  const loc = node.sourceCodeLocation;
  const attrs = (node.attrs ?? []).map(a => [a.prefix ? a.prefix + ':' + a.name : a.name, a.value]);
  nodes.push({
    name: node.tagName ?? node.nodeName,
    ns: node.namespaceURI ?? null,
    attrs,
    parent,
    inert,
    text: node.value ?? node.data ?? null,
    span: span(loc),
    start: span(loc?.startTag),
    end: span(loc?.endTag),
  });
  const children = node.childNodes ?? [];
  for (let i = children.length - 1; i >= 0; i--) pending.push([children[i], index, inert]);
  if (node.content) pending.push([node.content, index, true]);
}
const output = JSON.stringify({ mode: tree.mode, errors, nodes });
if (Buffer.byteLength(output) > MAX_OUTPUT) throw new Error('HTML result limit');
process.stdout.write(output);
