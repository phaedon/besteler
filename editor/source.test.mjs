// node --test editor/
import assert from 'node:assert/strict'
import { test } from 'node:test'
import {
  ACCIDENTALS,
  changedLines,
  describeChanges,
  hasLyrics,
  moveNote,
  onlyNotesDiffer,
  readNotes,
  readPassage,
  replacePassage,
  setAccidental,
} from './source.mjs'

const offsets = (text) => {
  const start = text.indexOf('{')
  return [...text.matchAll(/(?<![\\a-z])[a-g][a-z]*[',]*(?=[\d\s}])/g)]
    .map((m) => m.index)
    .filter((i) => i > start)
}
const steps = (text) => readNotes(text, offsets(text)).map((n) => n.step)

test('reads octaves as \\relative does', () => {
  assert.deepEqual(steps("\\relative c' { g'8 a bfc c, c'' }"), [11, 12, 13, 7, 21])
})

test('every move changes one pitch only', () => {
  const text = "\\relative c' {\n  g'8 a a16 bfc c4 % g a\n  f'8. e,16 d fb'2\n}\n"
  const places = offsets(text).filter((i) => i < text.indexOf('%') || i > text.indexOf("f'8."))
  const before = readNotes(text, places)
  for (const [i, note] of before.entries())
    for (const by of [-9, -7, -4, -1, 1, 3, 4, 7, 12]) {
      const { text: after, moved } = moveNote(text, places, note.offset, by, ['bfc'])
      const expected = before.map((n, j) => n.step + (i === j ? by : 0))
      assert.deepEqual(readNotes(after, places.map(moved)).map((n) => n.step), expected)
      assert.equal(after.includes('% g a'), true)
    }
})

test('uses the key signature, and moving back restores the marks', () => {
  const text = "\\relative c' { a'4 c d }"
  const places = offsets(text)
  const up = moveNote(text, places, places[0], 1, ['bfc'])
  assert.equal(up.text, "\\relative c' { bfc'4 c d }")
  const back = moveNote(up.text, places.map(up.moved), places[0], -1, ['bfc'])
  assert.equal(back.text, text)
  assert.equal(changedLines(text, up.text).length, 1)
})

test('an accidental changes the name only', () => {
  const text = "\\relative c' { bfc''8. a, }"
  const places = offsets(text)
  for (const { suffix } of ACCIDENTALS.filter((a) => a.suffix !== 'fc')) {
    const { text: after, moved } = setAccidental(text, places[0], suffix)
    assert.equal(after, `\\relative c' { b${suffix}''8. a, }`)
    assert.equal(after[moved(places[1])], 'a')
  }
  assert.equal(setAccidental(text, places[0], 'fc'), undefined)
})

const replace = (text, first, last, typed) => {
  const places = offsets(text)
  const passage = readPassage(text, places, places[first], places[last])
  return passage.problem ? passage : { shown: passage.typed, ...replacePassage(text, passage, typed) }
}

test('replacing notes leaves the others alone', () => {
  const text = "\\relative c' { g'8 a a a16 bfc }"
  const result = replace(text, 0, 1, 'g16 a g fb')
  assert.equal(result.shown, 'g8 a')
  assert.equal(result.text, "\\relative c' { g'16 a g fb a8 a16 bfc }")
  assert.deepEqual(result.difference, [0, 1])
  assert.equal(result.countChange, 2)
  assert.deepEqual(result.added.map((o) => result.text[o]), ['g', 'a', 'g', 'f'])
  assert.equal(result.text.slice(result.moved(text.indexOf('a16'))).startsWith('a16'), true)
})

test('lengths and octaves carry over', () => {
  const text = "\\relative c' { g'8 a r c,4 d }"
  assert.equal(replace(text, 1, 1, 'a16 g').text, "\\relative c' { g'8 a16 g r8 c,4 d }")
  assert.equal(replace(text, 1, 1, "d'").text, "\\relative c' { g'8 d'' r c,,4 d }")
  assert.equal(replace(text, 0, 0, 'g').text, text)
  assert.equal(replace(text, 0, 0, 'r').text, "\\relative c' { r8 a' r c,4 d }")
  assert.equal(replace(text, 2, 3, 'c2').text, "\\relative c' { g'8 a r c,2 }")
})

test('measures the difference', () => {
  const text = "\\relative c' { g'8. a16 b4 }"
  assert.deepEqual(replace(text, 0, 1, 'g8 a16').difference, [-1, 16])
  assert.deepEqual(replace(text, 0, 1, 'g8 a16 b c').difference, [1, 16])
})

test('explains what it can’t read or replace', () => {
  const text = "\\relative c' { g'8 \\tuplet 3/2 { a8 b c } \\grace d16 e4 }"
  assert.match(replace(text, 0, 1, 'g').problem, /tuplet/)
  assert.match(replace(text, 4, 5, 'g').problem, /grace/)
  assert.equal(replace(text, 1, 3, 'a4 b8').problem, undefined)
  for (const [typed, problem] of [['f#16', /fb/], ['h8', /isn’t a note/], ['g3', /length/], ['gz', /no note/], ['', /at least/]])
    assert.match(replace(text, 0, 0, typed).problem, problem)
})

test('lists added and removed lines', () => {
  assert.deepEqual(changedLines('a\nb\nc', 'a\nx\ny\nc'), [
    { number: 2, before: 'b', after: 'x' },
    { number: 3, before: undefined, after: 'y' },
  ])
  assert.deepEqual(changedLines('a\nb\nc', 'a\nc'), [{ number: 2, before: 'b', after: undefined }])
})

test('describes the changes for a pull request', () => {
  const changes = 'Changed in the score editor:\n\n```diff\n@@ line 2 @@\n-b\n+c\n```\n'
  assert.equal(describeChanges(' ', 'a\nb', 'a\nc'), changes)
  assert.equal(describeChanges('B is flat.\n', 'a\nb', 'a\nc'), `B is flat.\n\n${changes}`)
})

test('tells changes to notes from others', () => {
  const text =
    '% a note\nx = \\relative c\' { \\key a \\ussak g\'8 a-. #(f "c") \\tuplet 3/2 { b c d } }\n\\header { title = "a b" }'
  const change = ([from, to]) => {
    assert.ok(text.includes(from), from)
    return onlyNotesDiffer(text, text.replace(from, () => to))
  }
  assert.equal(onlyNotesDiffer(text, text), true)
  for (const pair of [
    ["g'8 a", "g'16 a( g~ fb) r8 a"],
    ['b c d', 'bfc4 [c8]'],
    [' }\n', '\n}\n'],
  ])
    assert.equal(change(pair), true, pair[1])
  for (const pair of [
    ['b c d', 'b #(system "x") d'],
    ['b c d', 'b $(system "x") d'],
    ['b c d', 'b \\evil d'],
    ['b c d', 'b "x" d'],
    ['b c d', 'b evil d'],
    ['b c d', 'b % d'],
    ['b c d', 'b <c e> d'],
    ['% a note\n', '% a \nnote '],
    ['% a note\n', '% a note '],
    ['(f "c")', '(a "c")'],
    ['(f "c")', '(f "d")'],
    ['"a b"', '"a c"'],
    ['3/2', '3/4'],
    ['a-.', 'a.'],
  ])
    assert.equal(change(pair), false, pair[1])
})

test('knows whether there are lyrics', () => {
  assert.equal(hasLyrics('\\new Lyrics \\lyricsto "Melody" { _ }'), false)
  assert.equal(hasLyrics('\\new Lyrics \\lyricsto "Melody" { Bin ce -- fâ }'), true)
})

test('leaves chords alone', () => {
  const text = "\\relative c' { <c e>4 d }"
  assert.equal(moveNote(text, [text.indexOf('d }')], text.indexOf('d }'), 1), undefined)
})
