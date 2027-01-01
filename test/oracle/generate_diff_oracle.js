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

function diffHtml(settings, oldText, newText) {
  sandbox.wikEdDiffConfig = {
    stylesheet: '',
    showBlockMoves: true,
    coloredBlocks: true,
    recursiveDiff: true,
    repeatedDiff: true,
    unlinkBlocks: true,
    timer: false,
    debug: false,
    unitTesting: false,
    fullDiff: settings.fullDiff,
    charDiff: settings.charDiff,
    blockMinLength: settings.blockMinLength,
  };
  const markup = new sandbox.WikEdDiff().diff(oldText, newText);
  return markup.replace(/onmouseover="[^"]*"/g, '');
}

let randomState = 0x51f3a7d;

function nextRandom(limit) {
  randomState = (randomState * 1103515245 + 12345) & 0x7fffffff;
  return randomState % limit;
}

const fragments = [
  'the', 'quick', 'brown', 'fox', 'jumps', 'over', 'lazy', 'dogs', 'alpha', 'beta', 'gamma',
  ' ', ' ', ' ', '  ', '\t', '\n', '\n\n', ' ', '',
  '.', '!', '?', ':', ';', ',', '-', "'", '"', '(', ')',
  '[[wiki link]]', '{{template}}', '<b>', '</b>', '&amp;',
  'https://example.org/path', 'café', '一二三', '　',
  'sentence one. ', 'sentence two! ', 'word123', 'a', 'b', 'c',
];

function randomDocument(pieceLimit) {
  const pieceCount = 1 + nextRandom(pieceLimit);
  let document = '';
  for (let piece = 0; piece < pieceCount; piece += 1) {
    document += fragments[nextRandom(fragments.length)];
  }
  return document;
}

function mutate(text) {
  const editCount = 1 + nextRandom(4);
  let edited = text;
  for (let edit = 0; edit < editCount; edit += 1) {
    const kind = nextRandom(5);
    const cut = edited.length === 0 ? 0 : nextRandom(edited.length);
    if (kind === 0) {
      edited = edited.slice(0, cut) + fragments[nextRandom(fragments.length)] + edited.slice(cut);
    } else if (kind === 1) {
      const removed = 1 + nextRandom(8);
      edited = edited.slice(0, cut) + edited.slice(cut + removed);
    } else if (kind === 2) {
      const moved = 1 + nextRandom(12);
      const block = edited.slice(cut, cut + moved);
      const remainder = edited.slice(0, cut) + edited.slice(cut + moved);
      const insertAt = remainder.length === 0 ? 0 : nextRandom(remainder.length);
      edited = remainder.slice(0, insertAt) + block + remainder.slice(insertAt);
    } else if (kind === 3) {
      const replaced = 1 + nextRandom(6);
      edited =
        edited.slice(0, cut) + fragments[nextRandom(fragments.length)] + edited.slice(cut + replaced);
    } else {
      edited = edited + fragments[nextRandom(fragments.length)];
    }
  }
  return edited;
}

const handwrittenPairs = [
  ['', ''],
  ['hello', 'hello'],
  ['hello', ''],
  ['', 'hello'],
  ['hello\n', 'hello world\n'],
  ['one two three', 'one three'],
  ['one three', 'one two three'],
  ['alpha beta gamma', 'gamma beta alpha'],
  ['first paragraph\n\nsecond paragraph', 'second paragraph\n\nfirst paragraph'],
  ['the quick brown fox', 'the quick red fox'],
  ['colour', 'color'],
  ['a sentence here. another one there.', 'another one there. a sentence here.'],
  ['line one\nline two\nline three', 'line one\nline three\nline two'],
  ['unchanged text stays put', 'unchanged text stays put'],
  ['[[link]] and {{template}}', '{{template}} and [[link]]'],
  ['café naïve', 'cafe naive'],
  ['one\n\ntwo\n\nthree\n\nfour', 'one\n\nthree\n\ntwo\n\nfour'],
  ['aaa bbb ccc ddd eee', 'aaa ccc bbb eee ddd'],
  ['the same start but a different ending', 'the same start but another conclusion'],
  ['deleted entirely', 'completely fresh content'],
  ['short', 'a much longer replacement string entirely'],
  ['word ', 'word'],
  ['\n', 'text\n'],
  ['text\n', '\n'],
  ['tabs\tand\tspaces', 'tabs and spaces'],
  ['a b c d e f g h i j', 'j i h g f e d c b a'],
];

const fillerLine =
  'the quick brown fox jumps over the lazy dog and keeps running along the river bank ';

function filler(lineCount) {
  let text = '';
  for (let line = 0; line < lineCount; line += 1) {
    text += fillerLine + 'line ' + line + '\n';
  }
  return text;
}

const longPairs = [
  ['start\n' + filler(30) + 'end\n', 'START\n' + filler(30) + 'end\n'],
  ['start\n' + filler(30) + 'end\n', 'start\n' + filler(30) + 'END\n'],
  [
    'start\n' + filler(20) + 'middle\n' + filler(20) + 'end\n',
    'start\n' + filler(20) + 'MIDDLE\n' + filler(20) + 'end\n',
  ],
  [
    '== first heading ==\n' + filler(15) + '== second heading ==\n' + filler(15),
    'tail\n== first heading ==\n' + filler(15) + '== second heading ==\n' + filler(15),
  ],
  [
    'opening \n\n' + filler(15) + ' \n\nclosing\n',
    'OPENING \n\n' + filler(15) + ' \n\nCLOSING\n',
  ],
  [fillerLine.repeat(30), 'x ' + fillerLine.repeat(30)],
  [fillerLine.repeat(30), fillerLine.repeat(30) + ' x'],
  [
    'a' + ' '.repeat(700) + 'b' + ' '.repeat(700) + 'c',
    'A' + ' '.repeat(700) + 'b' + ' '.repeat(700) + 'c',
  ],
  ['{|\n' + filler(15) + '|}\n' + filler(15), 'tail\n{|\n' + filler(15) + '|}\n' + filler(15)],
  ['caf\u00e9 ' + filler(20) + 'na\u00efve\n', 'cafe ' + filler(20) + 'naive\n'],
];

const settingsVariants = [
  { charDiff: true, fullDiff: true, blockMinLength: 3 },
  { charDiff: false, fullDiff: true, blockMinLength: 3 },
  { charDiff: true, fullDiff: false, blockMinLength: 3 },
  { charDiff: false, fullDiff: false, blockMinLength: 3 },
  { charDiff: true, fullDiff: true, blockMinLength: 1 },
  { charDiff: true, fullDiff: false, blockMinLength: 1 },
];

const cases = [];
for (const [oldText, newText] of handwrittenPairs) {
  for (const settings of settingsVariants) {
    cases.push({ settings, oldText, newText });
  }
}
for (const [oldText, newText] of longPairs) {
  for (const settings of settingsVariants) {
    cases.push({ settings, oldText, newText });
  }
}
for (let index = 0; index < 240; index += 1) {
  const oldText = randomDocument(20);
  const newText = mutate(oldText);
  const settings = settingsVariants[index % settingsVariants.length];
  cases.push({ settings, oldText, newText });
}

const hex = (text) => Buffer.from(text, 'utf8').toString('hex');

const lines = [];
for (const testCase of cases) {
  const { settings, oldText, newText } = testCase;
  lines.push(
    'case ' +
      (settings.charDiff ? 'character' : 'word') +
      ' ' +
      (settings.fullDiff ? 'whole_document' : 'changed_sections') +
      ' ' +
      settings.blockMinLength
  );
  lines.push('old ' + hex(oldText));
  lines.push('new ' + hex(newText));
  lines.push('html ' + hex(diffHtml(settings, oldText, newText)));
}

const outputPath = path.join(__dirname, '..', 'fixtures', 'diff_oracle.txt');
fs.writeFileSync(outputPath, lines.join('\n') + '\n');
console.log('wrote', outputPath, cases.length, 'cases');
