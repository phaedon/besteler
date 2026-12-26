// node --test editor/worker/worker.test.mjs
import assert from 'node:assert/strict'
import { generateKeyPairSync, verify } from 'node:crypto'
import { beforeEach, test } from 'node:test'
import worker, { readPrivateKey } from './worker.mjs'

const { privateKey, publicKey } = generateKeyPairSync('rsa', { modulusLength: 2048 })
const EDITOR = 'https://reader.example/editor/'
const env = {
  EDITOR_URL: EDITOR,
  REPOSITORY: 'owner/scores',
  BRANCH: 'main',
  GITHUB_CLIENT_ID: 'client',
  GITHUB_INSTALLATION_ID: '7',
  GITHUB_CLIENT_SECRET: 'secret',
  GITHUB_PRIVATE_KEY: privateKey.export({ type: 'pkcs1', format: 'pem' }), // as GitHub gives it
}
const HERE = 'https://worker.example'
const NONCE = 'n'.repeat(24)
const PATH = 'vocal/a_b_c.ly'
const BEFORE = "% ş\nx = \\relative c' { a'4 b }\n"
const AFTER = "% ş\nx = \\relative c' { a'4 c }\n"

let calls
let github // what the pretend GitHub has
beforeEach(() => {
  calls = []
  github = { file: BEFORE, refs: [], user: { id: 12, login: 'reader' }, fail: undefined }
})

globalThis.fetch = async (url, { method = 'GET', headers, body } = {}) => {
  const { pathname } = new URL(url)
  const data = body && JSON.parse(body)
  calls.push({ method, pathname, headers, data })
  const ok = (value) => Response.json(value)
  if (github.fail === `${method} ${pathname}`) return Response.json({ message: 'no' }, { status: 422 })
  if (pathname === '/login/oauth/access_token')
    return ok(data.code === 'good' ? { access_token: 'user-token' } : { error: 'bad' })
  if (pathname === '/user') return ok(github.user)
  if (pathname === '/app/installations/7/access_tokens') return ok({ token: 'app-token' })
  if (method === 'DELETE') return new Response(null, { status: 204 })
  if (pathname.endsWith('/pulls') && method === 'GET')
    return ok(github.refs.map((ref) => ({ head: { ref } })))
  if (pathname.endsWith('/pulls')) return ok({ html_url: 'https://github.com/owner/scores/pull/1' })
  if (pathname.includes('/contents/') && method === 'GET')
    return github.file === undefined
      ? Response.json({ message: 'Not Found' }, { status: 404 })
      : ok({ sha: 'file-sha', content: Buffer.from(github.file).toString('base64').replace(/(.{20})/g, '$1\n') })
  if (pathname.endsWith('/git/ref/heads/main')) return ok({ object: { sha: 'main-sha' } })
  return ok({})
}

const visit = (path, headers = {}) => worker.fetch(new Request(HERE + path, { headers }), env)

async function start() {
  const response = await visit(`/sign-in?nonce=${NONCE}`)
  const cookie = response.headers.get('Set-Cookie').split(';')[0]
  return { cookie, address: new URL(response.headers.get('Location')) }
}
async function finish(query, cookie) {
  const response = await visit(`/callback?${query}`, { Cookie: cookie })
  const address = response.headers.get('Location')
  assert.ok(address.startsWith(`${EDITOR}#`))
  return Object.fromEntries(new URLSearchParams(address.split('#')[1]))
}
async function session() {
  const { cookie, address } = await start()
  return (await finish(`code=good&state=${address.searchParams.get('state')}`, cookie)).session
}
async function send(change = {}, { token, origin = 'https://reader.example' } = {}) {
  const bearer = token ?? (await session())
  calls = []
  const response = await worker.fetch(
    new Request(`${HERE}/correction`, {
      method: 'POST',
      headers: { Authorization: `Bearer ${bearer}`, Origin: origin },
      body: JSON.stringify({ path: PATH, before: BEFORE, after: AFTER, title: 'Correct A', note: '', ...change }),
    }),
    env,
  )
  return { status: response.status, ...(await response.json()) }
}
const writes = () => calls.filter((c) => c.method !== 'GET' && !c.pathname.startsWith('/app/'))

test('signs a reader in', async () => {
  const { cookie, address } = await start()
  assert.equal(address.origin + address.pathname, 'https://github.com/login/oauth/authorize')
  assert.equal(address.searchParams.get('redirect_uri'), `${HERE}/callback`)
  assert.equal(address.searchParams.get('scope'), null)
  const answer = await finish(`code=good&state=${address.searchParams.get('state')}`, cookie)
  assert.equal(answer.nonce, NONCE)
  assert.equal(answer.login, 'reader')
  assert.ok(!JSON.stringify(answer).includes('user-token'))
})

test('refuses to finish a sign-in that it didn’t start', async () => {
  const { cookie, address } = await start()
  const state = address.searchParams.get('state')
  assert.equal((await finish(`code=good&state=${state}`, '')).session, undefined)
  assert.equal((await finish('code=good&state=other', cookie)).session, undefined)
  assert.equal((await finish(`code=good&state=${state}`, `${cookie}x`)).session, undefined)
  assert.equal((await finish(`code=bad&state=${state}`, cookie)).session, undefined)
  assert.match((await finish(`error=access_denied&state=${state}`, cookie)).problem, /nothing was sent/)
  assert.equal((await visit('/sign-in?nonce=x')).status, 400)
})

test('opens a pull request in the reader’s name', async () => {
  const note = 'See @someone, fixes #3 ```'
  const result = await send({ note, title: 'Correct Şarkı – A (b) @x #1 https://y/z' })
  assert.deepEqual(result, { status: 200, url: 'https://github.com/owner/scores/pull/1' })
  const [branch, commit, pull] = writes()
  assert.match(branch.data.ref, /^refs\/heads\/correct-u12-a_b_c-\d{14}$/)
  assert.equal(branch.data.sha, 'main-sha')
  assert.equal(Buffer.from(commit.data.content, 'base64').toString(), AFTER)
  assert.equal(commit.data.sha, 'file-sha')
  assert.equal(`refs/heads/${commit.data.branch}`, branch.data.ref)
  assert.deepEqual(commit.data.author, { name: 'reader', email: '12+reader@users.noreply.github.com' })
  assert.equal(pull.data.base, 'main')
  assert.equal(pull.data.title, 'Correct Şarkı – A (b) x 1 httpsyz')
  assert.ok(pull.data.body.includes(`\`\`\`\`text\n${note}\n\`\`\`\``))
  assert.ok(pull.data.body.includes("-x = \\relative c' { a'4 b }"))
  assert.ok(writes().every((c) => c.headers.Authorization === 'Bearer app-token'))
})

test('proves to GitHub that it is the app, and asks for this repository only', async () => {
  await send()
  const request = calls.find((c) => c.pathname.startsWith('/app/'))
  const [head, body, signature] = request.headers.Authorization.slice(7).split('.')
  assert.ok(verify('sha256', `${head}.${body}`, publicKey, Buffer.from(signature, 'base64url')))
  assert.equal(JSON.parse(Buffer.from(body, 'base64url')).iss, 'client')
  assert.deepEqual(request.data.repositories, ['scores'])
})

test('converts the private key exactly as OpenSSL does', () => {
  // Cloudflare is stricter than Node about this, so using the key here proves too little.
  const expected = privateKey.export({ type: 'pkcs8', format: 'der' })
  assert.deepEqual(Buffer.from(readPrivateKey(env.GITHUB_PRIVATE_KEY)), expected)
  const pkcs8 = privateKey.export({ type: 'pkcs8', format: 'pem' })
  assert.deepEqual(Buffer.from(readPrivateKey(pkcs8)), expected)
})

test('refuses what the editor can’t do', async () => {
  for (const [change, status] of [
    [{ after: AFTER.replace('c }', 'c #(system "x") }') }, 400],
    [{ after: AFTER.replace('% ş', '% s') }, 400],
    [{ after: BEFORE }, 400],
    [{ path: '../lib/x.ly' }, 400],
    [{ path: 'vocal/../../x.ly' }, 400],
    [{ note: 'x'.repeat(3000) }, 400],
    [{ title: '@#' }, 400],
    [{ note: 3 }, 400],
    [{ after: 'x'.repeat(1_000_001) }, 413],
  ]) {
    const result = await send(change)
    assert.equal(result.status, status, JSON.stringify(change).slice(0, 80))
    assert.ok(result.problem)
    assert.deepEqual(calls, [])
  }
})

test('refuses people who aren’t signed in, and other websites', async () => {
  const good = await session()
  const { cookie } = await start()
  for (const token of ['', 'x', 'x.y', `${good}x`, `x${good}`, cookie.split('=')[1]])
    assert.equal((await send({}, { token })).status, 401)
  assert.equal((await send({}, { origin: 'https://evil.example' })).status, 403)
  const later = Date.now() + 9 * 60 * 60 * 1000
  const { now } = Date
  Date.now = () => later
  try {
    assert.equal((await send({}, { token: good })).status, 401)
  } finally {
    Date.now = now
  }
  assert.deepEqual(writes(), [])
})

test('refuses old versions, and too many corrections', async () => {
  github.file = `${BEFORE}% newer`
  assert.equal((await send()).status, 409)
  github.file = AFTER
  assert.equal((await send()).status, 409)
  github.file = undefined
  assert.equal((await send()).status, 404)
  github.file = BEFORE
  github.refs = Array.from({ length: 5 }, (_, i) => `correct-u12-a-${i}`)
  assert.equal((await send()).status, 429)
  github.refs = Array.from({ length: 40 }, (_, i) => `correct-u9${i}-a`)
  assert.equal((await send()).status, 429)
  assert.deepEqual(writes(), [])
  github.refs = ['correct-u123-a', 'other']
  assert.equal((await send()).status, 200)
})

test('removes the branch if GitHub refuses the rest', async () => {
  github.fail = 'POST /repos/owner/scores/pulls'
  const result = await send()
  assert.equal(result.status, 502)
  assert.equal(writes().at(-1).method, 'DELETE')
  assert.match(writes().at(-1).pathname, /heads\/correct-u12-a_b_c-\d{14}$/)
})

test('answers the browser’s question before a request', async () => {
  const ask = (Origin) =>
    worker.fetch(new Request(`${HERE}/correction`, { method: 'OPTIONS', headers: { Origin } }), env)
  const response = await ask('https://reader.example')
  assert.equal(response.status, 204)
  assert.equal(response.headers.get('Access-Control-Allow-Origin'), 'https://reader.example')
  assert.equal((await ask('https://evil.example')).status, 403)
})
