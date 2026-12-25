// Screenshots of the pages of eselsohr-v2 with invented articles, for pull requests.
// Usage: node scripts/screenshots.js DIRECTORY
// Needs Playwright with Chromium, which the cloud environment provides, and a build of the executable.
const { execFileSync, spawn } = require('node:child_process')
const fs = require('node:fs')
const net = require('node:net')
const os = require('node:os')
const path = require('node:path')
const { chromium } = require('playwright')

const articles = [
  ['https://example.org/bells', 'An interview with a bell founder'],
  ['https://maps.example.net/reading', 'Learning to read old maps'],
  ['https://words.example.org/long', 'Donaudampfschifffahrtsgesellschaftskapitänsmützenabzeichenverordnung'],
  ['https://birds.example.com/lighthouse', 'The lighthouse keepers who counted birds'],
  ['https://example.org/bread', 'Baking bread at high altitude'],
  ['https://trains.example.net/essays/night-train', 'Why the night train is slower than it was in 1970, and what it would take to change that'],
  ['https://example.com/history/paper-clip', 'A short history of the paper clip'],
  ['https://magazine.example.org/2026/rooftop-gardens', 'How rooftop gardens cool a city'],
]

const phone = { viewport: { width: 390, height: 844 }, deviceScaleFactor: 2, isMobile: true, hasTouch: true }
const desktop = { viewport: { width: 1000, height: 720 }, deviceScaleFactor: 2 }
const views = {
  'phone-light': phone,
  'phone-dark': { ...phone, colorScheme: 'dark' },
  'desktop-light': desktop,
}

// What the owner does on the page before a screenshot, by the prefix of its name.
const states = {
  '': async () => {},
  'edit-': async (page) => {
    await article(page, 5).getByText('Edit').click()
  },
  'stored-url-': async (page) => {
    await page.getByText('Add an article').click()
    await page.getByLabel('URL').fill(articles[3][0])
    await page.getByLabel('Title').first().fill('Lighthouse keepers and their bird diaries')
    await page.getByRole('button', { name: 'Add', exact: true }).click()
    await page.getByText('already contains').waitFor()
  },
  'stale-title-': async (page, owner) => {
    await article(page, 5).getByText('Edit').click()
    await article(page, 5).getByLabel('Title').fill('The night train, and why it is so slow')
    const other = await page.context().browser().newPage({ javaScriptEnabled: false })
    await other.goto(owner)
    for (const state of ['read', 'unread']) await article(other, 5).getByRole('button', { name: `Mark as ${state}`, exact: true }).click()
    await other.close()
    await article(page, 5).getByRole('button', { name: 'Change title' }).click()
    await page.getByText('This article changed').waitFor()
  },
}

function article(page, index) {
  return page.getByRole('listitem').filter({ has: page.getByRole('link', { name: articles[index][1], exact: true }) })
}

async function main(target) {
  const data = fs.mkdtempSync(path.join(os.tmpdir(), 'eselsohr-screenshots-'))
  const port = await freePort()
  const env = {
    ...process.env,
    ESELSOHR_DATA_DIR: data,
    ESELSOHR_LISTEN: `127.0.0.1:${port}`,
    ESELSOHR_PUBLIC_ORIGIN: `http://127.0.0.1:${port}`,
  }
  const project = path.join(__dirname, '..', 'cabal-v2.project')
  const executable = execFileSync('cabal', ['list-bin', '-v0', `--project-file=${project}`, 'exe:eselsohr-v2'], { encoding: 'utf8' }).trim()
  let server
  let browser
  try {
    fs.mkdirSync(path.join(data, 'collections'))
    const [owner] = execFileSync(executable, ['create-collection'], { env, encoding: 'utf8' }).match(/http:\S+/)
    server = spawn(executable, ['serve'], { env, stdio: ['ignore', 'ignore', 'pipe'] })
    await new Promise((resolve, reject) => {
      server.stderr.once('data', resolve)
      server.once('exit', () => reject(new Error('The server did not start.')))
    })
    for (const [url, title] of articles) {
      const response = await fetch(`${owner}/add`, { method: 'POST', body: new URLSearchParams({ url, title }), redirect: 'manual' })
      if (response.status !== 303) throw new Error(`Adding an article gave ${response.status}.`)
    }

    fs.mkdirSync(target, { recursive: true })
    browser = await chromium.launch()
    const reader = await browser.newPage({ javaScriptEnabled: false })
    await reader.goto(owner)
    await reader.getByRole('button', { name: 'Mark as read', exact: true }).nth(1).click()
    await reader.getByRole('button', { name: 'Mark as unread', exact: true }).waitFor()
    await reader.close()
    for (const [prefix, prepare] of Object.entries(states)) {
      for (const [name, options] of Object.entries(views)) {
        const page = await browser.newPage({ ...options, javaScriptEnabled: false })
        await page.goto(owner)
        await prepare(page, owner)
        await page.screenshot({ path: path.join(target, `${prefix}${name}.png`) })
        await page.close()
      }
    }
  } finally {
    await browser?.close()
    server?.kill()
    fs.rmSync(data, { recursive: true, force: true })
  }
}

function freePort() {
  return new Promise((resolve, reject) => {
    const probe = net.createServer().once('error', reject)
    probe.listen(0, '127.0.0.1', () => {
      const { port } = probe.address()
      probe.close(() => resolve(port))
    })
  })
}

if (process.argv.length !== 3) {
  console.error('usage: node scripts/screenshots.js DIRECTORY')
  process.exit(2)
}
main(process.argv[2]).catch((error) => {
  console.error(error)
  process.exitCode = 1
})
