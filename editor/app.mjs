import {
  ACCIDENTALS,
  changedLines,
  describeChanges,
  hasLyrics,
  moveNote,
  readNotes,
  readPassage,
  replacePassage,
  setAccidental,
} from './source.mjs'
import { createReusableCompiler } from './vendor/src/index.mjs'

const FIRST_SCORE = 'instrumental/ussak_saz-semai_neyzen-aziz-dede.ly'
const POINTS_PER_MM = 72 / 25.4

const $ = (id) => document.getElementById(id)
const compiler = createReusableCompiler()

const drafts = new Map() // the scores opened earlier, with their changes
let version // { branch, commit, changed }, and for a pull request { number, title, url }
let current // the path of the score on the page
let openings = 0 // how many times a score has been opened
let original
let files
// `places` are the offsets of the notes on the page. The selection goes from `anchor` to
// `selected`, in either direction.
let state
let undos = []
let heads = [] // the note heads on the page: { place, elements, accidentals, space, when }
let keys = [] // key signatures, in order: { when, names }
let engraving = false
let engraved // the text of the page that LilyPond drew last
let running // stops LilyPond

const get = async (path) => {
  const response = await fetch(path)
  if (!response.ok) {
    const { problem } = await response.json().catch(() => ({}))
    throw new Error(problem ?? `${path}: ${response.status}`)
  }
  return response.text()
}

/** The library files that scores include, from the same commit as the scores. */
async function loadLibrary(commit) {
  const main = 'lib/makam-includes.ily'
  const source = await get(`at/${commit}/${main}`)
  const names = [...source.matchAll(/^\\include "([^"]+)"/gm)]
    .map((m) => m[1])
    .filter((name) => name !== 'turkish-makam.ly') // ships with LilyPond
  const parts = await Promise.all(names.map(async (n) => [`lib/${n}`, await get(`at/${commit}/lib/${n}`)]))
  return Object.fromEntries([
    [main, source],
    ...parts,
    ['editor-settings.ily', await get('settings.ily')],
  ])
}

/** What settings.ily wrote to the log. */
function readLog(logs, text) {
  const lines = [0]
  for (let i = text.indexOf('\n'); i >= 0; i = text.indexOf('\n', i + 1)) lines.push(i + 1)
  const notes = new Map()
  const signatures = []
  for (const log of logs) {
    const [tag, kind, ...rest] = log.trim().split(' ')
    if (tag !== '@editor') continue
    if (kind === 'key') signatures.push({ when: Number(rest[0]), names: rest.slice(1) })
    if (kind === 'note' && rest[5].endsWith('/score.ly')) {
      const [index, line, column, when, space] = rest.map(Number)
      const place = lines[line - 1] + column
      notes.set(index, { place, when, space: space * POINTS_PER_MM, elements: [], accidentals: [] })
    }
  }
  return { notes, signatures: signatures.sort((a, b) => a.when - b.when) }
}

/** Put the pages on screen, and find the note heads by their colors. See settings.ily. */
function showPages(output, notes) {
  const names = Object.keys(output)
    .filter((name) => name.endsWith('.svg'))
    .sort((a, b) => a.localeCompare(b, 'en', { numeric: true }))
  const pages = names.map((name, page) => {
    // Glyphs have the same ids on every page, but all pages are in one document.
    const svg = new TextDecoder()
      .decode(output[name])
      .replace(/(id="|href="#|url\(#)/g, `$1p${page}-`)
    const root = new DOMParser().parseFromString(svg, 'image/svg+xml').documentElement
    for (const group of root.querySelectorAll('g[fill], path[fill]')) {
      const color = group.getAttribute('fill').match(/^rgb\(([\d.]+)%, ([\d.]+)%, ([\d.]+)%\)$/)
      if (!color) continue
      const [red, green, blue] = color.slice(1).map((c) => Math.round(c * 2.55))
      if (blue < 16 || blue > 31 || red > 31 || green > 31) continue
      const note = notes.get(red + (green << 5) + (((blue - 16) >> 1) << 10))
      if (!note) continue
      group.setAttribute('fill', '#000')
      note[blue & 1 ? 'accidentals' : 'elements'].push(group)
    }
    return root
  })
  $('pages').replaceChildren(...pages)
  return [...notes.values()].filter((note) => note.elements.length)
}

/** Engrave the latest text. Edits made in the meantime start it again. */
async function engrave() {
  if (engraving) return
  engraving = true
  try {
    for (let done = false; !done; ) {
      const { text } = state
      const opening = openings
      const stale = () => text !== state.text || opening !== openings
      const start = performance.now()
      $('status').textContent = 'Engraving…'
      try {
        const { files: output, logs } = await compiler.compile(text, {
          signal: (running = new AbortController()).signal,
          files,
          includeSettings: 'editor-settings.ily',
          backend: 'cairo',
        })
        if (stale()) continue
        const { notes, signatures } = readLog(logs, text)
        heads = showPages(output, notes)
        keys = signatures
        engraved = text
        state.places = [...new Set(heads.map((head) => head.place))]
        $('problem').hidden = true
        $('status').textContent = `Engraved in ${((performance.now() - start) / 1000).toFixed(1)} s`
        showSelection()
      } catch (error) {
        if (stale()) continue
        $('problem').hidden = false
        $('problem').querySelector('pre').textContent = String(error.message ?? error)
        $('status').textContent = 'Couldn’t engrave this version'
      }
      done = true
    }
  } finally {
    engraving = false
  }
}

const range = () => [
  Math.min(state.anchor, state.selected),
  Math.max(state.anchor, state.selected),
]

/** The selected note, if there is only one. */
const selectedNote = () =>
  state.anchor === state.selected
    ? readNotes(state.text, state.places).find((note) => note.offset === state.selected)
    : undefined

function showSelection() {
  const [first, last] = range()
  for (const head of heads)
    for (const element of head.elements)
      element.classList.toggle('selected', head.place >= first && head.place <= last)
  const note = state.selected === undefined ? undefined : selectedNote()
  showAccidentals(note)
  for (const button of document.querySelectorAll('[data-key]'))
    button.disabled = state.selected === undefined || (/Up|Down/.test(button.dataset.key) && !note)
  const count = state.places.filter((place) => place >= first && place <= last).length
  $('selected').textContent = !note
    ? count > 1
      ? `Selected: ${count} notes`
      : ''
    : note.step === undefined
      ? `Selected: ${note.name}. This prototype can’t move it.`
      : `Selected: ${note.name}, line ${state.text.slice(0, note.offset).split('\n').length}`
}

/** The buttons show the selected note's accidental. The highest is at the top, as on a staff. */
function showAccidentals(note) {
  $('accidentals').disabled = !note
  for (const button of $('accidentals').querySelectorAll('button')) {
    button.setAttribute('aria-pressed', String(note?.name.slice(1) === button.dataset.suffix))
    button.querySelector('code').textContent = note ? note.name[0] + button.dataset.suffix : ''
  }
}

function showChanges() {
  const changes = changedLines(original, state.text)
  $('unchanged').hidden = changes.length > 0
  $('propose').hidden = changes.length === 0
  $('propose').textContent = version.number
    ? `Add to pull request #${version.number}…`
    : 'Create pull request…'
  $('undo').disabled = undos.length === 0
  $('diff').replaceChildren(
    ...changes.map(({ number, before, after }) => {
      const block = document.createElement('div')
      const title = document.createElement('small')
      title.textContent = `Line ${number}`
      const lines = [
        ['before', '-', before],
        ['after', '+', after],
      ].filter(([, , content]) => content !== undefined).map(([name, sign, content]) => {
        const line = document.createElement('pre')
        line.className = name
        line.textContent = `${sign} ${content}`
        return line
      })
      block.append(title, ...lines)
      return block
    }),
  )
}

function select(place, extend = false) {
  closeReplace()
  const anchor = extend && place !== undefined ? (state.anchor ?? place) : place
  state = { ...state, anchor, selected: place }
  showSelection()
}

function move(steps) {
  if (!selectedNote()) return
  const chosen = heads.filter((head) => head.place === state.selected)
  if (!chosen.length) return
  const key = keys.findLast((k) => k.when <= chosen[0].when)?.names ?? []
  const change = moveNote(state.text, state.places, state.selected, steps, key)
  if (!change) return
  for (const head of heads) {
    if (chosen.includes(head)) {
      // Move it now. LilyPond then redraws the stem, accidental and everything around it.
      head.shift = (head.shift ?? 0) - (steps * head.space) / 2
      for (const element of head.elements)
        element.setAttribute('transform', `translate(0 ${head.shift})`)
      for (const element of head.accidentals) element.setAttribute('visibility', 'hidden')
    }
  }
  apply(change)
}

function alter(suffix) {
  if (!selectedNote()) return
  const change = setAccidental(state.text, state.selected, suffix)
  if (change) apply(change)
}

function apply(change) {
  // Notes that the change removes have no new place, and it can add others.
  const kept = state.places.filter((place) => change.moved(place) !== undefined)
  undos.push({ state, back: new Map(kept.map((place) => [change.moved(place), place])) })
  const added = change.added ?? []
  state = {
    text: change.text,
    places: [...kept.map(change.moved), ...added],
    anchor: change.added ? added[0] : change.moved(state.anchor),
    selected: change.added ? added.at(-1) : change.moved(state.selected),
  }
  for (const head of heads) {
    if (head.place === undefined) continue
    head.place = change.moved(head.place)
    if (head.place === undefined)
      for (const element of [...head.elements, ...head.accidentals])
        element.setAttribute('opacity', '0.25')
  }
  showSelection()
  showChanges()
  engrave()
}

function undo() {
  if (!undos.length) return
  closeReplace()
  const previous = undos.pop()
  // The heads move back when LilyPond has redrawn the page.
  for (const head of heads) head.place = previous.back.get(head.place)
  state = previous.state
  showSelection()
  showChanges()
  engrave()
}

let passage // what the box replaces

function openReplace() {
  if (state?.selected === undefined) return
  const [first, last] = range()
  passage = readPassage(state.text, state.places, first, last)
  $('replace').hidden = false
  $('typed').value = passage.typed ?? ''
  $('typed').disabled = passage.problem !== undefined
  placeReplace()
  check()
  if (passage.problem) $('cancel').focus()
  else {
    $('typed').focus()
    $('typed').select()
  }
}

function closeReplace() {
  if ($('replace').hidden) return
  $('replace').hidden = true
  passage = undefined
  $('pages').focus({ preventScroll: true })
}

/** Below the selected note, or above it if there is no room. */
function placeReplace() {
  const head = heads.find((h) => h.place === state.selected)
  if (!head) return
  const note = head.elements[0].getBoundingClientRect()
  const box = $('replace').getBoundingClientRect()
  const top = note.bottom + 40 + box.height < innerHeight ? note.bottom + 40 : note.top - 40 - box.height
  $('replace').style.top = `${Math.max(8, Math.min(top, innerHeight - box.height - 8))}px`
  $('replace').style.left = `${Math.max(8, Math.min(note.left - 60, innerWidth - box.width - 8))}px`
}

const LENGTHS = { 1: 'whole note', 2: 'half', 4: 'quarter', 8: 'eighth', 16: 'sixteenth', 32: 'thirty-second' }

function describe([top, bottom]) {
  const count = Math.abs(top)
  const name = LENGTHS[bottom] ? LENGTHS[bottom] + (count === 1 ? '' : 's') : `/${bottom}`
  return `${count}${LENGTHS[bottom] ? ' ' : ''}${name} too ${top > 0 ? 'long' : 'short'}`
}

/** Say what is wrong with what has been typed so far, and return the change. */
function check() {
  const change = passage.problem ? passage : replacePassage(state.text, passage, $('typed').value)
  const uneven = !change.problem && change.difference[0] !== 0
  const lyrics = !change.problem && change.countChange !== 0 && hasLyrics(state.text)
  $('check').textContent =
    change.problem ??
    [
      uneven ? `${describe(change.difference)}.` : 'Same length as before.',
      lyrics ? 'The words after this may move to other notes.' : '',
    ].join(' ')
  $('check').className = change.problem || uneven || lyrics ? 'wrong' : ''
  $('apply').disabled = change.problem !== undefined
  $('apply').textContent = uneven ? 'Replace anyway' : 'Replace'
  return { ...change, uneven }
}

function replace() {
  const change = check()
  if (change.problem) return
  closeReplace()
  if (change.text !== state.text) apply(change)
}

$('typed').addEventListener('input', check)
$('typed').addEventListener('keydown', (event) => {
  if (event.key !== 'Enter' || event.shiftKey || event.isComposing) return
  event.preventDefault()
  // A different length is usually a slip, so it takes the button.
  if (!check().uneven) replace()
})
$('replace').addEventListener('submit', (event) => {
  event.preventDefault()
  replace()
})
$('replace').addEventListener('keydown', (event) => {
  if (event.key === 'Escape') closeReplace()
  event.stopPropagation()
})
$('cancel').addEventListener('click', closeReplace)
$('pages').addEventListener('scroll', () => passage && placeReplace())

$('pages').addEventListener('click', (event) => {
  let best
  for (const head of heads) {
    if (head.place === undefined) continue
    const box = head.elements[0].getBoundingClientRect()
    const distance = Math.hypot(
      event.clientX - (box.left + box.right) / 2,
      event.clientY - (box.top + box.bottom) / 2,
    )
    if (distance < 24 && !(best?.distance <= distance)) best = { distance, place: head.place }
  }
  select(best?.place, event.shiftKey)
})

document.addEventListener('keydown', (event) => {
  if ($('proposal').open) return
  if ((event.metaKey || event.ctrlKey) && event.key === 'z' && !event.shiftKey) {
    event.preventDefault()
    undo()
    return
  }
  if (event.target.matches?.('select')) return
  if (event.metaKey || event.ctrlKey || event.altKey || state?.selected === undefined) return
  if (event.key === 'Enter' && !event.target.closest?.('button, summary')) {
    event.preventDefault()
    openReplace()
    return
  }
  const higher = { '+': 1, '=': 1, '-': -1, '−': -1 }[event.key]
  if (higher) {
    event.preventDefault()
    const now = ACCIDENTALS.findIndex((a) => a.suffix === selectedNote()?.name.slice(1))
    const next = now < 0 ? undefined : ACCIDENTALS[now + higher]
    if (next) alter(next.suffix)
    return
  }
  const by = { ArrowUp: 1, ArrowDown: -1 }[event.key]
  const along = { ArrowRight: 1, ArrowLeft: -1 }[event.key]
  if (!by && !along) return
  event.preventDefault()
  if (by) move(by * (event.shiftKey ? 7 : 1))
  else {
    const places = [...state.places].sort((a, b) => a - b)
    const next = places[places.indexOf(state.selected) + along]
    if (next !== undefined) select(next, event.shiftKey)
  }
})
$('undo').addEventListener('click', undo)
// The same as the keys, for screens without a keyboard.
for (const button of document.querySelectorAll('[data-key]'))
  button.addEventListener('click', () => {
    const { key, shift } = button.dataset
    $('pages').dispatchEvent(
      new KeyboardEvent('keydown', { key, shiftKey: shift !== undefined, bubbles: true, cancelable: true }),
    )
  })
for (const { suffix, commas, label } of [...ACCIDENTALS].reverse()) {
  const button = document.createElement('button')
  button.dataset.suffix = suffix
  const size = document.createElement('b')
  size.textContent = commas > 0 ? `+${commas}` : String(commas).replace('-', '−')
  button.append(size, label, document.createElement('code'))
  button.addEventListener('click', () => alter(suffix))
  $('accidentals').append(button)
}

const proposals = new Map() // by score: the { text, url } of its last new pull request
const scoreKey = () => `${version.branch}:${current}`

function showProposal(message, wrong = false, url = undefined) {
  $('proposal-status').className = wrong ? 'wrong' : ''
  $('proposal-status').textContent = message
  if (!url) return
  const link = document.createElement('a')
  Object.assign(link, { href: url, target: '_blank', rel: 'noopener', textContent: url })
  $('proposal-status').append(' ', link)
}

function openProposal() {
  const sent = proposals.get(scoreKey())
  const done = sent?.text === state.text
  const waiting = engraved !== state.text
  const target = version.number ? `Add to pull request #${version.number}` : 'Create a pull request'
  $('proposal-heading').textContent = target
  $('send').textContent = version.number ? target : 'Create pull request'
  $('proposal-form').hidden = done || waiting
  $('send').hidden = done || waiting
  showReader()
  if (done) showProposal('These changes already have a pull request:', false, sent.url)
  else if (waiting)
    showProposal('Wait until LilyPond has engraved this version. If it reports a problem, correct that first.', true)
  else {
    showProposal('')
    $('pr-title').value = `Correct ${$('score').selectedOptions[0].text}`
  }
  $('proposal').showModal()
}

// On the website, readers sign in with GitHub, which takes them to other pages and back. What
// they were doing waits in this browser tab. So does the session, a signed note of who they are.
const stored = (name) => JSON.parse(sessionStorage.getItem(name) ?? 'null')
const store = (name, value) =>
  value ? sessionStorage.setItem(name, JSON.stringify(value)) : sessionStorage.removeItem(name)

/** In the dialog, either who is signed in or the button to do so. */
function showReader() {
  const sending = !$('proposal-form').hidden
  const reader = version.service && stored('reader')
  $('signed-in').hidden = !reader
  $('reader').textContent = reader?.login ?? ''
  const needed = sending && Boolean(version.service) && !reader
  $('sign-in').hidden = $('sign-in-note').hidden = !needed
  $('send').hidden = !sending || needed
}

function signIn() {
  keepDraft()
  const nonce = Array.from(crypto.getRandomValues(new Uint8Array(24)), (byte) =>
    byte.toString(16).padStart(2, '0'),
  ).join('')
  const changed = [...drafts].filter(([, draft]) => draft.original !== draft.state.text)
  store('waiting', {
    nonce,
    score: $('score').value,
    title: $('pr-title').value,
    note: $('pr-note').value,
    drafts: changed.map(([key, { original, state }]) => [key, original, state.text]),
  })
  location.assign(`${version.service}/sign-in?${new URLSearchParams({ nonce })}`)
}

/** After signing in: take the session from the address, and put back what was there before. */
function returnFromSignIn() {
  const answer = new URLSearchParams(location.hash.slice(1))
  const waiting = stored('waiting')
  store('waiting', undefined)
  if (location.hash) window.history.replaceState(null, '', location.pathname + location.search)
  if (!waiting) return undefined
  // Someone else's link could hold a session too, but not this number.
  if (answer.get('session') && answer.get('nonce') === waiting.nonce)
    store('reader', { session: answer.get('session'), login: answer.get('login') })
  for (const [key, original, text] of waiting.drafts)
    drafts.set(key, {
      original,
      state: { text, places: [], anchor: undefined, selected: undefined },
      undos: [],
    })
  return { ...waiting, problem: answer.get('problem') }
}

$('sign-in').addEventListener('click', signIn)
$('sign-out').addEventListener('click', () => {
  store('reader', undefined)
  showReader()
})

/** The server checks the score against the one on GitHub, then makes the pull request or commit. */
async function sendProposal() {
  const key = scoreKey()
  const { branch, number } = version
  const { text } = state
  $('send').disabled = $('proposal-close').disabled = true
  showProposal('Sending the correction to GitHub…')
  try {
    const { service } = version
    const headers = { 'Content-Type': 'application/json' }
    if (service) headers.Authorization = `Bearer ${stored('reader')?.session}`
    const response = await fetch(service ? `${service}/correction` : 'correction', {
      method: 'POST',
      headers,
      body: JSON.stringify({
        branch,
        path: current,
        before: original,
        after: text,
        title: $('pr-title').value.trim(),
        note: $('pr-note').value,
        description: describeChanges($('pr-note').value, original, text),
      }),
    })
    const { url, problem } = await response.json()
    if (service && response.status === 401) {
      store('reader', undefined)
      showReader()
    }
    if (!url) throw new Error(problem)
    if (!number) proposals.set(key, { text, url })
    else if (key === scoreKey()) {
      // The pull request has this version now, so later changes are compared with it.
      original = text
      showChanges()
    }
    $('pr-note').value = ''
    $('proposal-form').hidden = true
    $('send').hidden = true
    showProposal(number ? 'Added:' : 'Created:', false, url)
  } catch (error) {
    showProposal(error.message, true)
  } finally {
    $('send').disabled = $('proposal-close').disabled = false
  }
}

$('propose').addEventListener('click', openProposal)
$('proposal-close').addEventListener('click', () => $('proposal').close())
// A correction goes to the score that is open, so that can't change while it is sent.
$('proposal').addEventListener('cancel', (event) => $('send').disabled && event.preventDefault())
$('proposal-form').addEventListener('submit', (event) => {
  event.preventDefault()
  if (!$('send').disabled) sendProposal()
})

/** Keep the changes to the score on the page, for when it is opened again. */
function keepDraft() {
  if (current) drafts.set(scoreKey(), { original, state, undos })
  current = undefined
}

/** Show a score, with any changes made to it since the page was opened. */
async function openScore(path) {
  closeReplace()
  keepDraft()
  current = path
  const opening = ++openings
  $('score').value = path
  const address = new URL(location.href)
  address.searchParams.set('branch', version.branch)
  address.searchParams.set('score', path)
  window.history.replaceState(null, '', address)

  let draft = drafts.get(scoreKey())
  if (!draft) {
    current = undefined // there is nothing to keep until it has loaded
    const text = await get(`at/${version.commit}/scores/${path}`)
    if (opening !== openings) return // another score was chosen in the meantime
    current = path
    draft = {
      original: text,
      state: { text, places: [], anchor: undefined, selected: undefined },
      undos: [],
    }
  }
  ;({ original, state, undos } = draft)
  engraved = undefined
  heads = []
  keys = []
  $('pages').replaceChildren()
  $('pages').scrollTop = 0
  $('problem').hidden = true
  showSelection()
  showChanges()
  running?.abort() // the last score can take seconds
  await engrave()
}

/** Fill the menu of scores. Those that the pull request changes come first. */
function showScores(scores, changed) {
  const group = ({ path }) => {
    if (changed.includes(path)) return 'In this pull request'
    const folder = path.split('/')[0]
    return folder[0].toUpperCase() + folder.slice(1)
  }
  // Not Map.groupBy, which iPhones have only since iOS 17.4.
  const byLabel = new Map()
  for (const score of scores) {
    const label = group(score)
    byLabel.set(label, [...(byLabel.get(label) ?? []), score])
  }
  const groups = [...byLabel].map(([label, members]) => {
    const element = document.createElement('optgroup')
    element.label = label
    const options = members.map(({ path, title, subtitle, composer }) => {
      const name = [title, subtitle && `(${subtitle})`].filter(Boolean).join(' ')
      return new Option([name, composer].filter(Boolean).join(' – '), path)
    })
    element.append(...options.sort((a, b) => a.text.localeCompare(b.text, 'tr')))
    return element
  })
  const first = groups.filter((element) => element.label === 'In this pull request')
  $('score').replaceChildren(...new Set([...first, ...groups]))
}

let versions
let choices = 0 // how many times a version has been chosen

/** Show the scores of main or a pull request, as they are on GitHub now. */
async function openVersion(branch, path) {
  const choice = ++choices
  const chosen = versions.find((v) => v.branch === branch)
  if (!chosen) throw new Error(`There is no open pull request with scores from the branch ${branch}.`)
  $('version').value = branch
  $('status').textContent = 'Getting the scores from GitHub…'
  let { commit } = chosen
  if (!commit) {
    const latest = JSON.parse(await get(`scores.json?${new URLSearchParams({ branch })}`))
    Object.assign(chosen, latest)
    commit = latest.commit
  }
  const library = await loadLibrary(commit)
  if (choice !== choices) return
  closeReplace()
  if (version) keepDraft()
  version = chosen
  files = library
  showScores(chosen.scores, chosen.changed)
  const paths = chosen.scores.map((score) => score.path)
  const wanted = [path, ...chosen.changed, FIRST_SCORE, ...paths]
  await openScore(wanted.find((candidate) => paths.includes(candidate)))
}

const report = (error) => {
  $('status').textContent = String(error)
}

$('score').addEventListener('change', () => {
  $('pages').focus({ preventScroll: true })
  openScore($('score').value).catch(report)
})
$('version').addEventListener('change', () => {
  $('pages').focus({ preventScroll: true })
  openVersion($('version').value).catch((error) => {
    if (version) $('version').value = version.branch
    report(error)
  })
})

try {
  const preloaded = compiler.preload({
    onProgress: ({ loadedBytes, totalBytes }) => {
      $('status').textContent = `Loading LilyPond… ${Math.round((100 * loadedBytes) / totalBytes)}%`
    },
  })
  versions = JSON.parse(await get('versions.json'))
  $('version').append(
    ...versions.map(({ branch, number, title }) => new Option(number ? `#${number} ${title}` : branch, branch)),
  )
  for (const element of document.querySelectorAll('.versions')) element.hidden = versions.length < 2
  await preloaded
  const asked = new URLSearchParams(location.search)
  const waiting = returnFromSignIn()
  await openVersion(asked.get('branch') ?? 'main', waiting?.score ?? asked.get('score'))
  if (waiting) {
    openProposal()
    if (!$('proposal-form').hidden) {
      $('pr-title').value = waiting.title
      $('pr-note').value = waiting.note
      if (waiting.problem) showProposal(waiting.problem, true)
    }
  }
} catch (error) {
  report(error)
}
