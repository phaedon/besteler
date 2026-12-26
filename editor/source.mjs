// Changes notes in LilyPond source as text, so that everything else in the file stays the same.

const LETTERS = 'cdefgab'
const NOTE = /([a-g][a-z]*)([',]*)/y

/** The accidentals to choose from, lowest first: the end of the note's name, and its size. */
export const ACCIDENTALS = [
  { suffix: 'fbm', commas: -8, label: 'Büyük mücenneb flat' },
  { suffix: 'fk', commas: -5, label: 'Küçük mücenneb flat' },
  { suffix: 'fb', commas: -4, label: 'Bakiye flat' },
  { suffix: 'fc', commas: -1, label: 'Koma flat' },
  { suffix: '', commas: 0, label: 'Natural' },
  { suffix: 'c', commas: 1, label: 'Koma sharp' },
  { suffix: 'b', commas: 4, label: 'Bakiye sharp' },
  { suffix: 'k', commas: 5, label: 'Küçük mücenneb sharp' },
  { suffix: 'bm', commas: 8, label: 'Büyük mücenneb sharp' },
]

const nearest = (from, letter) => {
  // The octave of `letter` that is at most three steps from `from`, as \relative counts.
  const up = (((letter - from) % 7) + 7) % 7
  return from + (up > 3 ? up - 7 : up)
}

const octaveMarks = (octaves) => (octaves < 0 ? ',' : "'").repeat(Math.abs(octaves))

/** The text without comments and strings, at the same offsets. */
function blank(text) {
  return text.replace(/%\{[\s\S]*?%\}|%[^\n]*|"(?:\\.|[^"\\])*"/g, (match) =>
    match.replace(/[^\n]/g, ' '),
  )
}

/** Every \relative block that starts on a given pitch: where it is, and that pitch in steps. */
function relativeBlocks(code) {
  const blocks = []
  for (const match of code.matchAll(/\\relative\s+([a-g])[a-z]*([',]*)\s*\{/g)) {
    const start = match.index + match[0].length
    let end = start
    for (let depth = 1; end < code.length && depth; end++) {
      if (code[end] === '{') depth++
      if (code[end] === '}') depth--
    }
    blocks.push({ start, end, from: LETTERS.indexOf(match[1]) + 7 * countMarks(match[2]) })
  }
  return blocks
}

const countMarks = (marks) => (marks[0] === ',' ? -marks.length : marks.length)

/**
 * The notes at the given offsets, which LilyPond reports, in source order. `step` is the note's
 * height in staff steps, and `before` is the one that its octave is relative to. Notes that
 * this prototype can't change, such as those in chords, have no `step`.
 */
export function readNotes(text, offsets) {
  const code = blank(text)
  const blocks = relativeBlocks(code)
  const notes = []
  for (const offset of [...new Set(offsets)].sort((a, b) => a - b)) {
    NOTE.lastIndex = offset
    const match = NOTE.exec(code)
    if (!match) continue
    const note = { offset, name: match[1], marks: match[2], length: match[0].length }
    const block = blocks.findLast((b) => b.start <= offset && offset < b.end)
    if (block && !/<(?!<)[^<>]*[a-g][^<>]*>(?!>)/.test(code.slice(block.start, block.end))) {
      const previous = notes.findLast((n) => n.block === block)
      note.block = block
      note.before = previous ? previous.step : block.from
      note.step = nearest(note.before, LETTERS.indexOf(note.name[0])) + 7 * countMarks(note.marks)
    }
    notes.push(note)
  }
  return notes
}

/**
 * Move the note at `offset` by `steps` staff steps. It takes the accidental of the key
 * signature, whose altered notes are `key`. The next note keeps its pitch, so its octave marks
 * can change. Returns the new text and the new offsets of `offsets`, or nothing if it can't.
 */
export function moveNote(text, offsets, offset, steps, key = []) {
  const notes = readNotes(text, offsets)
  const index = notes.findIndex((note) => note.offset === offset)
  const note = notes[index]
  if (note?.step === undefined) return undefined

  const step = note.step + steps
  const letter = ((step % 7) + 7) % 7
  const name = key.find((n) => n[0] === LETTERS[letter]) ?? LETTERS[letter]
  const edits = [
    { ...note, text: name + octaveMarks((step - nearest(note.before, letter)) / 7) },
  ]
  const next = notes[index + 1]
  if (next && next.block === note.block) {
    const nextLetter = LETTERS.indexOf(next.name[0])
    edits.push({
      ...next,
      text: next.name + octaveMarks((next.step - nearest(step, nextLetter)) / 7),
    })
  }

  let result = text
  for (const edit of [...edits].reverse())
    result = result.slice(0, edit.offset) + edit.text + result.slice(edit.offset + edit.length)
  const moved = (place) =>
    edits.reduce((sum, e) => sum + (e.offset < place ? e.text.length - e.length : 0), place)
  return { text: result, moved }
}

/** Give the note at `offset` another accidental. Octaves don't depend on it. */
export function setAccidental(text, offset, suffix) {
  NOTE.lastIndex = offset
  const match = NOTE.exec(text)
  if (!match || match[1].slice(1) === suffix) return undefined
  const change = suffix.length + 1 - match[1].length
  return {
    text: text.slice(0, offset + 1) + suffix + text.slice(offset + match[1].length),
    moved: (place) => (place > offset ? place + change : place),
  }
}

const DURATION = String.raw`(?:\d+|\\breve|\\longa)\.*(?:\*\d+(?:/\d+)?)*`
const ITEM = new RegExp(String.raw`([a-g][a-z]*|[rsR](?![a-zA-Z]))([',]*)([!?]*)(${DURATION})?`, 'y')
const ATTACHED = /[~()[\]]*/y
const SUFFIXES = [...ACCIDENTALS.map((a) => a.suffix), 'eb', 't', 'fi', 'fu', 'ft'] // all that LilyPond has

const readAt = (pattern, text, offset) => {
  pattern.lastIndex = offset
  return pattern.exec(text)
}

const gcd = (a, b) => (b ? gcd(b, a % b) : Math.abs(a))
const fraction = (top, bottom) => {
  const by = gcd(top, bottom) || 1
  return [top / by, bottom / by]
}
const add = ([a, b], [c, d]) => fraction(a * d + c * b, b * d)

/** A duration such as 8. or 1*3/4 as a fraction of a whole note. */
function lengthOf(duration) {
  const [, base, dots, factors] = duration.match(/^(\d+|\\breve|\\longa)(\.*)(.*)$/)
  const whole = { '\\breve': [2, 1], '\\longa': [4, 1] }[base] ?? [1, Number(base)]
  const dotted = 2 ** dots.length
  let length = fraction(whole[0] * (2 * dotted - 1), whole[1] * dotted)
  for (const [, top, bottom = 1] of factors.matchAll(/\*(\d+)(?:\/(\d+))?/g))
    length = fraction(length[0] * top, length[1] * bottom)
  return length
}

/** The notes and rests of a \relative block, each with the duration that it has or takes over. */
function blockItems(code, block, notes) {
  const items = notes.filter((note) => note.block === block).map((note) => note.offset)
  for (const rest of code.slice(block.start, block.end).matchAll(/(?<![\\a-zA-Z#'-])[rsR](?![a-zA-Z])/g))
    items.push(block.start + rest.index)
  let current
  return items
    .sort((a, b) => a - b)
    .map((offset) => {
      const match = readAt(ITEM, code, offset)
      const inherited = current
      current = match[4] ?? current
      const end = offset + match[0].length
      return { offset, end, own: match[4], inherited, duration: current }
    })
}

/** Notes and rests as typed, or a problem to show. */
function readTyped(typed) {
  const items = []
  for (let at = 0; at < typed.length; ) {
    const space = /[\s|~()[\]]+/y
    const skipped = readAt(space, typed, at)
    if (skipped) {
      at += skipped[0].length
      continue
    }
    const word = typed.slice(at).match(/^\S+/)[0]
    const match = readAt(ITEM, typed, at)
    const after = match && typed[at + match[0].length]
    if (!match || (after && !/[\s|~()[\]]/.test(after))) {
      const sharp = word.match(/^([a-g])(#|is)/i)
      if (sharp) {
        const letter = sharp[1].toLowerCase()
        return { problem: `Write ${letter} sharp as ${letter}b (bakiye), or another size such as ${letter}c (koma).` }
      }
      return { problem: `“${word}” isn’t a note or rest that this box can read.` }
    }
    const [, name, marks, , own] = match
    const rest = 'rsR'.includes(name)
    if (!rest && !SUFFIXES.includes(name.slice(1))) return { problem: `There is no note “${name}”.` }
    if (rest && marks) return { problem: `“${word}” isn’t a rest.` }
    if (own && /^\d/.test(own) && !/^(1|2|4|8|16|32|64|128)(?!\d)/.test(own))
      return { problem: `“${word}”: a length is 1, 2, 4, 8, 16, 32 or 64.` }
    items.push({ at, name, marks, own, rest, length: match[0].length })
    at += match[0].length
  }
  return items.length ? { items } : { problem: 'Type at least one note or rest.' }
}

/**
 * The part of the source from the note at `first` to the one at `last`, ready to be replaced.
 * `typed` is how to show it: the first note is as close as possible to the pitch it has now, so
 * it needs no octave marks, and always has its length. Returns a `problem` if it can't be done.
 */
export function readPassage(text, offsets, first, last) {
  const code = blank(text)
  const notes = readNotes(text, offsets)
  const from = notes.find((note) => note.offset === first)
  const to = notes.find((note) => note.offset === last)
  if (from?.step === undefined || to?.step === undefined)
    return { problem: 'This prototype can’t replace notes in a passage with chords.' }
  if (from.block !== to.block) return { problem: 'Select notes from one section only.' }
  const { block } = from
  if (offsets.some((o) => o >= block.start && o < block.end && !/[a-g]/.test(code[o])))
    return { problem: 'This prototype can’t replace notes in a passage with lengths on their own.' }

  const items = blockItems(code, block, notes)
  const start = items.find((item) => item.offset === first)
  const { end: noteEnd } = items.find((item) => item.offset === last)
  const end = noteEnd + readAt(ATTACHED, code, noteEnd)[0].length
  const source = text.slice(first, end)
  if (/[\\{}<>#%"^_]|-/.test(source))
    return { problem: 'There is more than notes in this selection, such as a tuplet or text. Select fewer notes.' }
  if (/\\(grace|slashedGrace|acciaccatura|appoggiatura)\s*$/.test(code.slice(0, first)))
    return { problem: 'This prototype can’t replace a grace note.' }
  if (!start.duration) return { problem: 'The first note takes its length from another section.' }

  const inside = items.filter((item) => item.offset >= first && item.offset < end)
  const name = from.name + code.slice(first + from.length, start.end - (start.own?.length ?? 0))
  return {
    first,
    end,
    from,
    inherited: start.inherited,
    duration: start.duration,
    length: inside.map((item) => lengthOf(item.duration)).reduce(add),
    count: inside.filter((item) => notes.some((n) => n.offset === item.offset)).length,
    lastDuration: inside.at(-1).duration,
    nextNote: notes.find((note) => note.offset >= end && note.block === block),
    nextItem: items.find((item) => item.offset >= end),
    typed: name + start.duration + text.slice(start.end, end),
  }
}

/**
 * Replace a passage. Every other note keeps its pitch and length, so the first one after it can
 * get new octave marks or a length of its own. `difference` is how much longer the new notes
 * are, as a fraction of a whole note. `moved` has no answer for the notes that are gone.
 */
export function replacePassage(text, passage, typed) {
  typed = typed.trim()
  const { items, problem } = readTyped(typed)
  if (problem) return { problem }

  const edits = [] // in `typed`
  let step = passage.from.before
  let duration = passage.duration
  let length = [0, 1]
  let firstNote = true
  for (const [i, item] of items.entries()) {
    duration = item.own ?? duration
    length = add(length, lengthOf(duration))
    let { marks } = item
    if (!item.rest) {
      const letter = LETTERS.indexOf(item.name[0])
      const pitch = nearest(firstNote ? passage.from.step : step, letter) + 7 * countMarks(marks)
      if (firstNote) marks = octaveMarks((pitch - nearest(step, letter)) / 7)
      firstNote = false
      step = pitch
    }
    const own = i === 0 && !item.own && passage.inherited !== duration ? duration : ''
    const word = typed.slice(item.at, item.at + item.length)
    const tail = word.slice(item.name.length + item.marks.length)
    edits.push({ ...item, text: item.name + marks + tail + own })
  }
  let inserted = ''
  let at = 0
  const added = []
  for (const edit of edits) {
    inserted += typed.slice(at, edit.at)
    if (!edit.rest) added.push(passage.first + inserted.length)
    inserted += edit.text
    at = edit.at + edit.length
  }
  inserted += typed.slice(at)

  // The next note or rest, and the next note, which are often the same.
  const after = []
  const { nextNote, nextItem } = passage
  if (nextNote) {
    const letter = LETTERS.indexOf(nextNote.name[0])
    after.push({
      offset: nextNote.offset + nextNote.name.length,
      length: nextNote.marks.length,
      text: octaveMarks((nextNote.step - nearest(step, letter)) / 7),
    })
  }
  if (nextItem && !nextItem.own && duration !== passage.lastDuration)
    after.push({ offset: nextItem.end, length: 0, text: passage.lastDuration })
  const all = [
    { offset: passage.first, length: passage.end - passage.first, text: inserted },
    ...after.sort((a, b) => a.offset - b.offset),
  ]
  let result = ''
  let place = 0
  for (const edit of all) {
    result += text.slice(place, edit.offset) + edit.text
    place = edit.offset + edit.length
  }
  result += text.slice(place)
  return {
    text: result,
    added,
    difference: add(length, [-passage.length[0], passage.length[1]]),
    countChange: added.length - passage.count,
    moved: (o) =>
      o >= passage.first && o < passage.end
        ? undefined
        : all.reduce((sum, e) => sum + (e.offset < o || (e === all[0] && e.offset <= o) ? e.text.length - e.length : 0), o),
  }
}

/** Whether the score has words under its notes. */
export const hasLyrics = (text) =>
  [...blank(text).matchAll(/\\(?:lyricmode|addlyrics|lyricsto)\b[^{]*\{([^{}]*)/g)].some((m) =>
    /\p{L}/u.test(m[1].replace(/\\\w+/g, '')),
  )

const VERBATIM = new RegExp(
  [
    String.raw`%\{[\s\S]*?(?:%\}|$)|%[^\n]*`, // comments
    String.raw`"(?:\\[\s\S]|[^"\\])*(?:"|$)`,
    String.raw`\\(?:[a-zA-Z]+|[\s\S]|$)`, // commands
    String.raw`[#$]`, // Scheme, which readScheme reads to its end
    String.raw`[\p{L}\p{M}\p{N}]+|[\s\S]`,
  ].join('|'),
  'uy',
)
const FREE = new RegExp(
  String.raw`[\s|~()[\]]+|(?:[a-g](?:${SUFFIXES.filter(Boolean).join('|')})?[',]*[!?]*|[rs])(?:${DURATION})?(?![\p{L}\p{M}\p{N}])`,
  'uy',
)

/** The end of the Scheme expression that starts at `at`, after its # or $. */
function schemeEnd(text, at) {
  let depth = 0
  for (const token = /"(?:\\[\s\S]|[^"\\])*(?:"|$)|;[^\n]*|#\\[\s\S]|[()]|\s+|[^\s()";]+/y; ; ) {
    token.lastIndex = at
    const match = token.exec(text)
    if (!match) return text.length
    if (depth === 0 && /^\s/.test(match[0])) return at
    at = token.lastIndex
    if (match[0] === '(') depth++
    if (match[0] === ')' && --depth <= 0) return at
  }
}

/** Everything in the source but notes, rests, their lengths, ties, slurs, beams and spaces. */
function skeleton(text) {
  const parts = []
  for (let at = 0; at < text.length; ) {
    const free = readAt(FREE, text, at)
    if (free) {
      at += free[0].length
      continue
    }
    const [part] = readAt(VERBATIM, text, at)
    const end = part === '#' || part === '$' ? schemeEnd(text, at + 1) : at + part.length
    parts.push(text.slice(at, end))
    at = end
  }
  return parts
}

/**
 * Whether two versions of a score differ in their notes only. LilyPond files can hold programs,
 * so this keeps people from adding one, or anything else that the editor can't change.
 */
export function onlyNotesDiffer(before, after) {
  const old = skeleton(before)
  const now = skeleton(after)
  return old.length === now.length && old.every((part, i) => part === now[i])
}

/** The description of the pull request: a note, then the changed lines. */
export function describeChanges(note, before, after) {
  const lines = changedLines(before, after).flatMap((change) => [
    `@@ line ${change.number} @@`,
    ...(change.before === undefined ? [] : [`-${change.before}`]),
    ...(change.after === undefined ? [] : [`+${change.after}`]),
  ])
  const intro = note.trim() ? [note.trim(), ''] : []
  return [...intro, 'Changed in the score editor:', '', '```diff', ...lines, '```', ''].join('\n')
}

/** Lines that differ: `before` is missing for a new line, and `after` for one that is gone. */
export function changedLines(before, after) {
  const old = before.split('\n')
  const now = after.split('\n')
  let start = 0
  while (start < old.length && start < now.length && old[start] === now[start]) start++
  let end = 0
  while (end < Math.min(old.length, now.length) - start && old.at(-1 - end) === now.at(-1 - end)) end++
  const a = old.slice(start, old.length - end)
  const b = now.slice(start, now.length - end)
  // The longest common subsequence of the lines in between.
  const common = Array.from({ length: a.length + 1 }, () => new Uint16Array(b.length + 1))
  for (let i = a.length - 1; i >= 0; i--)
    for (let j = b.length - 1; j >= 0; j--)
      common[i][j] =
        a[i] === b[j] ? common[i + 1][j + 1] + 1 : Math.max(common[i + 1][j], common[i][j + 1])
  const changes = []
  for (let i = 0, j = 0; i < a.length || j < b.length; ) {
    if (i < a.length && j < b.length && a[i] === b[j]) {
      i++
      j++
      continue
    }
    const gone = []
    const fresh = []
    const number = start + i + 1
    while ((i < a.length || j < b.length) && !(i < a.length && j < b.length && a[i] === b[j]))
      if (j >= b.length || (i < a.length && common[i + 1][j] >= common[i][j + 1])) gone.push(a[i++])
      else fresh.push(b[j++])
    for (let k = 0; k < Math.max(gone.length, fresh.length); k++)
      changes.push({ number: number + Math.min(k, gone.length), before: gone[k], after: fresh[k] })
  }
  return changes
}
