// Lets readers send corrections from the website. It runs on Cloudflare Workers.
//
// A reader signs in with GitHub, only to show who they are. Then our GitHub App puts the
// corrected score on a new branch and opens a pull request, with the reader as the author of the
// commit. Nothing is stored here: the reader's browser keeps a signed note of who they are.

import { describeChanges, onlyNotesDiffer } from '../source.mjs'

const API = 'https://api.github.com'
const SIGN_IN_SECONDS = 10 * 60
const SESSION_SECONDS = 8 * 60 * 60
const LARGEST_REQUEST = 1_000_000
const LONGEST_NOTE = 2000
const OPEN_PER_READER = 5
const OPEN_IN_ALL = 40
const COOKIE = '__Host-sign-in'

/** Why something can't be done, for the reader. */
class Problem extends Error {
  constructor(status, message) {
    super(message)
    this.status = status
  }
}

const utf8 = new TextEncoder()
const toBase64 = (bytes) => btoa(Array.from(bytes, (byte) => String.fromCharCode(byte)).join(''))
const fromBase64 = (text) => Uint8Array.from(atob(text), (c) => c.charCodeAt(0))
const toUrl = (bytes) =>
  toBase64(bytes).replaceAll('+', '-').replaceAll('/', '_').replaceAll('=', '')
const fromUrl = (text) => fromBase64(text.replaceAll('-', '+').replaceAll('_', '/'))
const random = () => toUrl(crypto.getRandomValues(new Uint8Array(32)))
const now = () => Math.floor(Date.now() / 1000)

/** A key for one purpose, made from the app's client secret, so that there is no third secret. */
async function signingKey(env, purpose) {
  const secret = utf8.encode(env.GITHUB_CLIENT_SECRET)
  const algorithm = { name: 'HMAC', hash: 'SHA-256' }
  const base = await crypto.subtle.importKey('raw', secret, algorithm, false, ['sign'])
  const key = await crypto.subtle.sign('HMAC', base, utf8.encode(`treasury-editor ${purpose}`))
  return crypto.subtle.importKey('raw', key, algorithm, false, ['sign', 'verify'])
}

async function seal(env, purpose, value, seconds) {
  const body = toUrl(utf8.encode(JSON.stringify({ ...value, expires: now() + seconds })))
  const signature = await crypto.subtle.sign('HMAC', await signingKey(env, purpose), utf8.encode(body))
  return `${body}.${toUrl(new Uint8Array(signature))}`
}

/** What `seal` was given, or undefined if someone else made it or it is too old. */
async function unseal(env, purpose, sealed) {
  try {
    const [body, signature] = sealed.split('.')
    const key = await signingKey(env, purpose)
    if (!(await crypto.subtle.verify('HMAC', key, fromUrl(signature), utf8.encode(body)))) return
    const value = JSON.parse(new TextDecoder().decode(fromUrl(body)))
    return value.expires > now() ? value : undefined
  } catch {
    return undefined
  }
}

// Signing in ---------------------------------------------------------------------------------

const redirect = (location, cookie) =>
  new Response(null, {
    status: 302,
    headers: { Location: String(location), 'Set-Cookie': cookie, 'Cache-Control': 'no-store' },
  })
const cookie = (value, seconds) =>
  `${COOKIE}=${value}; Path=/; Max-Age=${seconds}; Secure; HttpOnly; SameSite=Lax`
const callback = (url) => new URL('/callback', url).href

/** Send the reader to GitHub. `nonce` is from the editor, which gets it back afterwards. */
async function signIn(url, env) {
  const nonce = url.searchParams.get('nonce') ?? ''
  if (!/^[\w-]{20,100}$/.test(nonce)) throw new Problem(400, 'Start from the editor.')
  const state = random()
  const verifier = random()
  const challenge = await crypto.subtle.digest('SHA-256', utf8.encode(verifier))
  const github = new URL('https://github.com/login/oauth/authorize')
  github.search = new URLSearchParams({
    client_id: env.GITHUB_CLIENT_ID,
    redirect_uri: callback(url),
    state,
    code_challenge: toUrl(new Uint8Array(challenge)),
    code_challenge_method: 'S256',
  })
  const pending = await seal(env, 'sign-in', { nonce, state, verifier }, SIGN_IN_SECONDS)
  return redirect(github, cookie(pending, SIGN_IN_SECONDS))
}

/** GitHub sends the reader back here. Send them on to the editor with a session. */
async function finishSignIn(request, url, env) {
  const cookies = (request.headers.get('Cookie') ?? '').split(/;\s*/)
  const sealed = cookies.find((c) => c.startsWith(`${COOKIE}=`))?.slice(COOKIE.length + 1)
  const pending = await unseal(env, 'sign-in', sealed ?? '')
  // The answer is after the #, which browsers don't send to servers.
  const answer = (values) =>
    redirect(`${env.EDITOR_URL}#${new URLSearchParams(values)}`, cookie('', 0))
  if (!pending || url.searchParams.get('state') !== pending.state)
    return answer({ problem: 'Signing in took too long, or started in another window. Try again.' })
  const { nonce, verifier } = pending
  const code = url.searchParams.get('code')
  if (!code) return answer({ nonce, problem: 'You didn’t sign in, so nothing was sent.' })
  try {
    const response = await fetch('https://github.com/login/oauth/access_token', {
      method: 'POST',
      headers: { Accept: 'application/json', 'Content-Type': 'application/json' },
      body: JSON.stringify({
        client_id: env.GITHUB_CLIENT_ID,
        client_secret: env.GITHUB_CLIENT_SECRET,
        code,
        redirect_uri: callback(url),
        code_verifier: verifier,
      }),
    })
    const { access_token: token } = await response.json()
    if (!token) throw new Error('no token')
    // Only to ask who this is. The token isn't kept.
    const { id, login } = await github(token, 'GET', '/user')
    if (!Number.isSafeInteger(id) || typeof login !== 'string') throw new Error('no user')
    const session = await seal(env, 'session', { id, login }, SESSION_SECONDS)
    return answer({ nonce, session, login })
  } catch (error) {
    console.error('sign-in', error.message)
    return answer({ nonce, problem: 'GitHub couldn’t sign you in. Try again.' })
  }
}

// GitHub -------------------------------------------------------------------------------------

async function github(token, method, path, body) {
  const response = await fetch(API + path, {
    method,
    headers: {
      Accept: 'application/vnd.github+json',
      Authorization: `Bearer ${token}`,
      'User-Agent': 'treasury-editor',
      'X-GitHub-Api-Version': '2022-11-28',
    },
    body: body && JSON.stringify(body),
  })
  if (response.ok) return response.status === 204 ? undefined : response.json()
  const { message } = await response.json().catch(() => ({}))
  console.error('github', method, path, response.status, message)
  const error = new Problem(502, 'GitHub couldn’t do this. Try again later.')
  error.github = response.status
  throw error
}

/** The app's private key. GitHub's file is in PKCS #1, and browsers' code wants PKCS #8. */
export function readPrivateKey(pem) {
  const der = fromBase64(pem.replace(/-----[^-]+-----|\s|\\n/g, ''))
  if (!pem.includes('BEGIN RSA PRIVATE KEY')) return der
  const wrap = (tag, content) => {
    // The length has to be as short as possible: Cloudflare refuses the key otherwise.
    const size = []
    for (let rest = content.length; rest; rest >>= 8) size.unshift(rest & 255)
    const length = content.length < 128 ? size : [0x80 | size.length, ...size]
    return Uint8Array.from([tag, ...length, ...content])
  }
  const version = [2, 1, 0]
  const rsa = [0x30, 13, 6, 9, 0x2a, 0x86, 0x48, 0x86, 0xf7, 13, 1, 1, 1, 5, 0]
  return wrap(0x30, [...version, ...rsa, ...wrap(4, der)])
}

/** A token for our app, for this repository only. It lasts an hour. */
async function appToken(env) {
  const algorithm = { name: 'RSASSA-PKCS1-v1_5', hash: 'SHA-256' }
  const pem = readPrivateKey(env.GITHUB_PRIVATE_KEY)
  const key = await crypto.subtle.importKey('pkcs8', pem, algorithm, false, ['sign'])
  const part = (value) => toUrl(utf8.encode(JSON.stringify(value)))
  const claims = { iat: now() - 60, exp: now() + 300, iss: env.GITHUB_CLIENT_ID }
  const unsigned = `${part({ alg: 'RS256', typ: 'JWT' })}.${part(claims)}`
  const signature = await crypto.subtle.sign(algorithm.name, key, utf8.encode(unsigned))
  const { token } = await github(
    `${unsigned}.${toUrl(new Uint8Array(signature))}`,
    'POST',
    `/app/installations/${env.GITHUB_INSTALLATION_ID}/access_tokens`,
    {
      repositories: [env.REPOSITORY.split('/')[1]],
      permissions: { contents: 'write', pull_requests: 'write' },
    },
  )
  return token
}

// Corrections --------------------------------------------------------------------------------

/** The reader's note, as plain text: GitHub would act on mentions and on "fixes #1". */
function quote(note) {
  if (!note) return ''
  const longest = Math.max(2, ...[...note.matchAll(/`+/g)].map((ticks) => ticks[0].length))
  const fence = '`'.repeat(longest + 1)
  return `${fence}text\n${note}\n${fence}`
}

async function readCorrection(request) {
  const text = await request.text()
  if (text.length > LARGEST_REQUEST) throw new Problem(413, 'That score is too long to send.')
  let correction
  try {
    correction = JSON.parse(text)
  } catch {
    correction = undefined
  }
  const fields = ['path', 'before', 'after', 'title', 'note']
  if (!correction || fields.some((name) => typeof correction[name] !== 'string'))
    throw new Problem(400, 'The correction can’t be read.')
  if (!/^[a-z0-9-]+\/[a-z0-9_-]+\.ly$/.test(correction.path))
    throw new Problem(400, 'That isn’t the path of a score.')
  if (correction.note.length > LONGEST_NOTE) throw new Problem(400, 'The note is too long.')
  // GitHub would act on some of the other characters.
  const title = correction.title.replace(/[^\p{L}\p{M}\p{N} .,’'“”"()–-]/gu, '').trim().slice(0, 200)
  if (!title) throw new Problem(400, 'The correction needs a title.')
  return { ...correction, title, note: correction.note.trim() }
}

async function correct(request, env) {
  const [, sealed] = (request.headers.get('Authorization') ?? '').match(/^Bearer (\S+)$/) ?? []
  const reader = await unseal(env, 'session', sealed ?? '')
  if (!reader) throw new Problem(401, 'Sign in again to send this.')
  const { path, before, after, title, note } = await readCorrection(request)
  if (before === after) throw new Problem(400, 'There are no changes to send.')
  if (!onlyNotesDiffer(before, after))
    throw new Problem(400, 'Only notes, rests, ties, slurs and beams can be corrected here.')

  const token = await appToken(env)
  const repository = `/repos/${env.REPOSITORY}`
  const file = `${repository}/contents/scores/${path}`
  const [published, pulls] = await Promise.all([
    github(token, 'GET', `${file}?ref=${env.BRANCH}`).catch((error) => {
      throw error.github === 404 ? new Problem(404, 'That score isn’t published.') : error
    }),
    github(token, 'GET', `${repository}/pulls?state=open&per_page=100`),
  ])
  const current = new TextDecoder().decode(fromBase64(published.content.replace(/\s/g, '')))
  if (current === after) throw new Problem(409, 'This correction has been made already.')
  if (current !== before)
    throw new Problem(
      409,
      'This score has changed since you opened it. Reload the page in a few minutes to get the latest version, so that your correction doesn’t undo someone else’s.',
    )
  const ours = pulls.map((pull) => pull.head.ref).filter((ref) => /^correct-u\d+-/.test(ref))
  if (ours.filter((ref) => ref.startsWith(`correct-u${reader.id}-`)).length >= OPEN_PER_READER)
    throw new Problem(429, 'You have several corrections waiting. Send more when they’ve been looked at.')
  if (ours.length >= OPEN_IN_ALL)
    throw new Problem(429, 'Many corrections are waiting to be looked at. Try again another day.')

  const { object } = await github(token, 'GET', `${repository}/git/ref/heads/${env.BRANCH}`)
  const stem = path.split('/')[1].replace(/\.ly$/, '')
  const time = new Date().toISOString().replace(/\D/g, '').slice(0, 14)
  const branch = `correct-u${reader.id}-${stem}-${time}`
  await github(token, 'POST', `${repository}/git/refs`, {
    ref: `refs/heads/${branch}`,
    sha: object.sha,
  })
  try {
    // GitHub refuses this if the file isn't the version that was compared.
    await github(token, 'PUT', file, {
      message: title,
      content: toBase64(utf8.encode(after)),
      sha: published.sha,
      branch,
      author: {
        name: reader.login,
        email: `${reader.id}+${reader.login}@users.noreply.github.com`,
      },
    })
    const sender = `Sent from the website by [${reader.login}](https://github.com/${reader.login}).`
    const pull = await github(token, 'POST', `${repository}/pulls`, {
      title,
      body: `${sender}\n\n${describeChanges(quote(note), before, after)}`,
      head: branch,
      base: env.BRANCH,
    })
    return { url: pull.html_url }
  } catch (error) {
    await github(token, 'DELETE', `${repository}/git/refs/heads/${branch}`).catch(() => {})
    throw error
  }
}

export default {
  async fetch(request, env) {
    const url = new URL(request.url)
    const editor = new URL(env.EDITOR_URL).origin
    const headers = {
      'Access-Control-Allow-Origin': editor,
      'Cache-Control': 'no-store',
      Vary: 'Origin',
    }
    try {
      if (request.method === 'GET' && url.pathname === '/sign-in') return await signIn(url, env)
      if (request.method === 'GET' && url.pathname === '/callback')
        return await finishSignIn(request, url, env)
      if (url.pathname !== '/correction') throw new Problem(404, 'There is nothing here.')
      if (request.headers.get('Origin') !== editor)
        throw new Problem(403, 'Only the editor can do this.')
      if (request.method === 'OPTIONS')
        return new Response(null, {
          status: 204,
          headers: {
            ...headers,
            'Access-Control-Allow-Headers': 'Authorization, Content-Type',
            'Access-Control-Allow-Methods': 'POST',
            'Access-Control-Max-Age': '86400',
          },
        })
      if (request.method !== 'POST') throw new Problem(405, 'There is nothing here.')
      return Response.json(await correct(request, env), { headers })
    } catch (error) {
      if (!(error instanceof Problem)) console.error(error.stack)
      const problem = error instanceof Problem ? error.message : 'Something went wrong. Try again later.'
      return Response.json({ problem }, { status: error.status ?? 500, headers })
    }
  },
}
