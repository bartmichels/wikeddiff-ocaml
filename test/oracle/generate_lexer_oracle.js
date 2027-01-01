const fs = require('fs');
const path = require('path');
const vm = require('vm');

const engineSource = fs.readFileSync(path.join(__dirname, 'wikeddiff.js'), 'utf8');
const styleElementStub = { id: '', appendChild() {}, setAttribute() {} };
const documentStub = {
  getElementById() {
    return styleElementStub;
  },
  createElement() {
    return styleElementStub;
  },
  createTextNode() {
    return styleElementStub;
  },
  head: styleElementStub,
  getElementsByTagName() {
    return [styleElementStub];
  },
};
const sandbox = { window: {}, document: documentStub, console };
vm.createContext(sandbox);
vm.runInContext(engineSource, sandbox);
const engineConfiguration = new sandbox.WikEdDiff().config;

const patterns = {
  paragraph: engineConfiguration.regExp.split.paragraph,
  line: engineConfiguration.regExp.split.line,
  sentence: engineConfiguration.regExp.split.sentence,
  chunk: engineConfiguration.regExp.split.chunk,
  word: engineConfiguration.regExp.split.word,
  character: engineConfiguration.regExp.split.character,
  word_run: engineConfiguration.regExp.countWords,
};

function utf8OffsetTable(text) {
  const offsets = new Array(text.length + 1);
  let byteOffset = 0;
  for (let index = 0; index < text.length; index += 1) {
    offsets[index] = byteOffset;
    byteOffset += Buffer.byteLength(text[index], 'utf8');
  }
  offsets[text.length] = byteOffset;
  return offsets;
}

function spansOf(pattern, text) {
  const offsets = utf8OffsetTable(text);
  const spans = [];
  const scanner = new RegExp(pattern.source, pattern.flags);
  let match = scanner.exec(text);
  while (match !== null) {
    if (match[0].length === 0) {
      scanner.lastIndex += 1;
    } else {
      const startByte = offsets[match.index];
      const endByte = offsets[match.index + match[0].length];
      spans.push(startByte + ':' + (endByte - startByte));
    }
    match = scanner.exec(text);
  }
  return spans;
}

let randomState = 0x2f6e2b1;

function nextRandom(limit) {
  randomState = (randomState * 1103515245 + 12345) & 0x7fffffff;
  return randomState % limit;
}

const fragments = [
  'the', 'quick', 'brown', 'fox', 'jumps', 'over', 'lazy', 'dogs',
  ' ', '  ', '\t', '\n', '\n\n', '\r\n', '\r\n\r\n', '\f', ' ', '', ' ',
  '.', '!', '?', ':', ';', ',', '-', "'", '’', '"', '(', ')',
  '[[wiki link]]', '{{template}}', '[ext link]', '<html>', '</div>', '[[page|', '{{tpl|',
  'https://example.org/path', '//host/resource', 'http://a.b/c?d=e',
  "don't", "dogs'", 'café', 'naïve', '一二三', ' ', '　',
  '===', '==', "'''", "''", '{|', '|}', '|-', '&amp;', '_underscore_', 'word123',
  '։', '؟', '‼', '。',
];

function randomDocument() {
  const pieceCount = 1 + nextRandom(24);
  let document = '';
  for (let piece = 0; piece < pieceCount; piece += 1) {
    document += fragments[nextRandom(fragments.length)];
  }
  return document;
}

const handwrittenCases = [
  '',
  'hello',
  'hello world',
  'one.\ntwo.\n',
  'First sentence. Second sentence! Third?',
  'A sentence ending at the very end.',
  'no terminator here',
  'ellipsis... then more. ',
  'paragraph one\n\nparagraph two\n\n\nparagraph three',
  'windows\r\nlines\r\n\r\nand paragraphs',
  'mixed\r\rbreaks\n\rhere',
  'a bc',
  'form\ffeed paragraph',
  '[[link]] and [[other|label]] and {{tpl}} and {{tpl|arg}}',
  'see https://example.org/a_b-c?d=e&f=g for details',
  'bare //host/path works after a word',
  'tags <b>bold</b> and <br/> here',
  "it's a dog's life, isn't it?",
  'café naïve 一二三 straße',
  'spaced  out　text',
  'CJK sentence。Another！Third？',
  'heading == title == more',
  "bold '''text''' and italic ''text''",
  'table {| row |- cell |} end',
  'entity &amp; and &nbsp; here',
  'trailing blanks   ',
  '   leading blanks',
  '\n\n\n',
  '.',
  '...',
  ':;',
  'a.b.c',
  'U.S.A. is an abbreviation.',
  'dot at end.',
  'dot then space. ',
  'question?! exclamation!? mixed',
];

const allCases = handwrittenCases.slice();
for (let index = 0; index < 400; index += 1) {
  allCases.push(randomDocument());
}

const lines = [];
for (const testCase of allCases) {
  lines.push('case ' + Buffer.from(testCase, 'utf8').toString('hex'));
  for (const patternName of Object.keys(patterns)) {
    lines.push(patternName + ' ' + spansOf(patterns[patternName], testCase).join(' '));
  }
}

const outputPath = path.join(__dirname, '..', 'fixtures', 'lexer_oracle.txt');
fs.writeFileSync(outputPath, lines.join('\n') + '\n');
console.log('wrote', outputPath, allCases.length, 'cases');
