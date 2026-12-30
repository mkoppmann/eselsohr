// Screenshots of the pages of Eselsohr with invented articles, for pull requests and the README.
// It also tests the pages in the browser, such as their layout on a narrow phone, double clicks, and going back, and fails if one of its checks does or if Chromium reports a problem, such as a style that the policy forbids.
// Usage: node scripts/screenshots.js DIRECTORY
// Needs Playwright with Chromium, which the cloud environment provides, and a build of the executable.
const assert = require('node:assert/strict')
const { execFileSync, spawn } = require('node:child_process')
const fs = require('node:fs')
const http = require('node:http')
const net = require('node:net')
const os = require('node:os')
const path = require('node:path')
const { DatabaseSync } = require('node:sqlite')
const { chromium } = require('playwright')

// Enough articles for three pages, older than the others.
const letters = Array.from({ length: 104 }, (_, index) => [`https://letters.example.net/${index + 1}`, `Letters from a mountain hut, part ${index + 1}`])

// The page of the soup had no title.
const articles = [
  ['https://example.org/bells', 'An interview with a bell founder', ['craft', 'music']],
  ['https://maps.example.net/reading', 'Learning to read old maps'],
  ['https://words.example.org/long', 'Donaudampfschifffahrtsgesellschaftskapitänsmützenabzeichenverordnung'],
  ['https://recipes.example.net/winter/pumpkin-soup?print=1', 'https://recipes.example.net/winter/pumpkin-soup?print=1'],
  ['https://birds.example.com/lighthouse', 'The lighthouse keepers who counted birds', ['birds', 'history', 'the sea']],
  ['https://trains.example.net/essays/night-train', 'Why the night train is slower than it was in 1970, and what it would take to change that', ['public transport', 'railways']],
  ['https://example.org/bread', 'Baking bread at high altitude'],
  ['https://example.com/history/paper-clip', 'A short history of the paper clip', ['history']],
  ['https://magazine.example.org/2026/rooftop-gardens', 'How rooftop gardens cool a city', ['cities', 'climate', 'gardens']],
]

// One place more than the owner needs, because a full collection doesn’t report a stored URL. The last article fills this place in a collection of its own.
const common = [...letters, ...articles]
const quota = common.length + 1
const last = ['https://example.com/clocks', 'The town that set its clocks by a cannon']

// The longest title and URL, whose host is as long as a name can be, the shortest title, a title with accents above and Thai vowels stacked below its letters, and one that a browser can’t break into lines.
// The longest tags stand beside such ones, and one ends the isolation of its direction and then reverses it.
const isolated = 'one \u2069\u202e reversed'
const longHost = `https://${[63, 63, 63, 61].map((length) => 'w'.repeat(length)).join('.')}/`
const extremes = [
  [longHost.padEnd(8192, 'w'), 'W'.repeat(500), Array.from({ length: 10 }, (_, index) => `${index}`.repeat(50))],
  ['https://example.org/', 'i', [isolated, 'zebras']],
  ['https://example.org/accents', `m${'\u0300'.repeat(24)}`.repeat(10) + `m${'\u0e39'.repeat(24)}`.repeat(10), [`m${'\u0300'.repeat(24)}`.repeat(2)]],
  ['https://example.org/joined', '\u{1f468}\u200d'.repeat(250), ['\u{1f468}\u200d'.repeat(25)]],
]

// What a browser exports, with a page of its own, a bookmarklet without a name, a website at a port, a title that is too long, and more tags than an article can have.
const bookmark = (url, title, attributes = '') => `<DT><A HREF="${url}" ADD_DATE="1766600000"${attributes}>${title}</A>`
const bookmarks = [
  '<!DOCTYPE NETSCAPE-Bookmark-file-1>',
  '<META HTTP-EQUIV="Content-Type" CONTENT="text/html; charset=UTF-8">',
  '<TITLE>Bookmarks</TITLE>',
  '<H1>Bookmarks</H1>',
  '<DL><p>',
  bookmark('https://parks.example.org/benches', 'Who decides where a park bench goes'),
  bookmark('about:config', 'Advanced preferences'),
  bookmark('javascript:void(document.title)', ''),
  bookmark('http://photos.example.org:5000/', 'Holiday photos'),
  bookmark('https://shop.example.com/kettles?sort=price', 'Kettles '.repeat(80)),
  bookmark('https://example.org/lost-umbrellas', 'What happens to lost umbrellas', ` TAGS="${Array.from({ length: 12 }, (_, index) => `umbrella ${index + 1}`)}"`),
  bookmark('https://parks.example.org/benches', 'Park benches'),
  '</DL><p>',
].join('\n')

const phone = { viewport: { width: 390, height: 844 }, deviceScaleFactor: 2, isMobile: true, hasTouch: true }
const desktop = { viewport: { width: 1000, height: 720 }, deviceScaleFactor: 2 }
const views = {
  'phone-light': phone,
  'phone-dark': { ...phone, colorScheme: 'dark' },
  'desktop-light': desktop,
}

// The README also shows these screenshots, which WebP stores without loss in fewer bytes.
const readme = ['phone-light', 'share-phone-light', 'shared-phone-dark']

// What the owner does on the page before a screenshot, by the prefix of its name. Some of them show a full or a new collection instead.
const states = {
  '': async () => {},
  'all-': async (page) => {
    await page.getByRole('link', { name: `All (${common.length})` }).click()
  },
  'pages-': async (page) => {
    await page.getByRole('link', { name: `All (${common.length})` }).click()
    await page.getByRole('link', { name: 'Older' }).click()
    await page.getByRole('link', { name: 'Delete this collection' }).scrollIntoViewIfNeeded()
  },
  'tag-': async (page) => {
    await chooseTag(page, 'history')
  },
  'search-': async (page) => {
    await searchFor(page, 'BIRDS')
  },
  // The server fetches titles because the system has certificates, so this one is optional.
  // The share menu of a phone opens such an address.
  'add-': async (page, { owner }) => {
    await page.goto(`${owner}?url=${encodeURIComponent('https://parks.example.org/benches')}`)
    assert.equal(await page.getByLabel('URL', { exact: true }).inputValue(), 'https://parks.example.org/benches')
    assert.equal(await page.getByLabel('Title').first().getAttribute('required'), null, 'the form requires a title')
  },
  'edit-': async (page) => {
    await article(page, 5).getByText('Edit').click()
  },
  'stored-url-': async (page) => {
    await addAgain(page, letters[3])
  },
  'stale-edit-': async (page, { owner }) => {
    await article(page, 5).getByText('Edit').click()
    await article(page, 5).getByLabel('Title').fill('The night train, and why it is so slow')
    const other = await open(page.context().browser())
    for (const state of ['read', 'unread']) {
      await other.goto(`${owner}?all`)
      await article(other, 5).getByRole('button', { name: `Mark as ${state}`, exact: true }).click()
    }
    await other.close()
    await article(page, 5).getByRole('button', { name: 'Save' }).click()
    await page.getByText('This article changed').waitFor()
  },
  'full-': async (page, { full }) => {
    await page.goto(full)
    await page.getByText('Add an article').click()
    await add(page, ['https://parks.example.org/benches', 'Who decides where a park bench goes'])
    await page.getByText('This collection is full').waitFor()
  },
  'links-': async (page) => {
    await page.getByRole('link', { name: 'Created links' }).click()
    await page.getByRole('heading', { name: 'Created links' }).waitFor()
  },
  'revoke-': async (page) => {
    await page.getByRole('link', { name: 'Created links' }).click()
    await issued(page, 'Phone').getByText('Revoke', { exact: true }).first().click()
  },
  'same-name-': async (page, { owner }) => {
    await openTwoLinks(page, owner, 'Anna')
    await issued(page, 'Anna').last().getByText('Revoke', { exact: true }).first().click()
  },
  'revoked-': async (page, { owner }) => {
    await openTwoLinks(page, owner, 'Anna')
    await revoke(issued(page, 'Anna').last())
    await page.getByText('The link “Anna” was revoked').waitFor()
  },
  'start-': async (page, { create }) => {
    await page.goto(create())
  },
  'import-': async (page) => {
    await openImport(page)
  },
  'imported-': async (page, { create }) => {
    await page.goto(create())
    await openImport(page)
    await importFile(page, bookmarks)
    await page.getByRole('heading', { name: 'Import finished' }).waitFor()
  },
  'import-rejected-': async (page) => {
    await openImport(page)
    await importFile(page, bookmarks)
    await page.getByText('Nothing was imported').waitFor()
  },
  'delete-collection-': async (page) => {
    await openDeletion(page)
  },
  'deleted-collection-': async (page, { owner }) => {
    await page.goto(new URL('/deleted/collection', owner).href)
  },
  'share-': async (page) => {
    await page.getByRole('button', { name: 'Share this collection' }).click()
    await page.getByRole('heading', { name: 'Share this collection' }).waitFor()
  },
  'share-article-': async (page) => {
    await shareFirst(page)
  },
  'new-link-': async (page) => {
    await page.getByRole('button', { name: 'Share this collection' }).click()
    await page.getByLabel('mark articles as read').check()
    await page.getByRole('textbox', { name: 'Name, such as “Ben”' }).fill('Neighbors')
    await createLink(page)
  },
  'new-one-time-link-': async (page) => {
    await page.getByRole('button', { name: 'Share this collection' }).click()
    await createOneTimeLink(page, 'Alex')
  },
  'new-limited-link-': async (page) => {
    await page.getByRole('button', { name: 'Share this collection' }).click()
    await createLimitedLink(page, 3)
  },
  'one-time-': async (page, { owner }) => {
    await page.goto(await issue(owner, 'Alex', 7, 'read', 'collection', oneTime))
  },
  'opened-': async (page, { owner }) => {
    await page.goto(await issue(owner, 'Alex', 7, 'read', 'collection', oneTime))
    await page.getByRole('button', { name: 'Open the link' }).click()
    await page.getByText(openedNotice).waitFor()
  },
  // What a friend sees, who can’t change anything.
  'shared-': async (page, { owner }) => {
    await page.goto(await issue(owner, 'Book club', 7, 'read'))
  },
  'feed-link-': async (page) => {
    await openFeedForm(page)
    await page.getByRole('textbox', { name: 'Name, such as “Anna”' }).fill('Anna')
  },
  'new-feed-link-': async (page) => {
    await openFeedForm(page)
    await createFeedLink(page)
  },
  // The tag of the list also limits the feed, but not the link.
  'limited-feed-link-': async (page) => {
    await chooseTag(page, 'history')
    await openFeedForm(page)
    await page.getByText('The feed only contains').waitFor()
  },
  'new-limited-feed-link-': async (page) => {
    await chooseTag(page, 'history')
    await openFeedForm(page)
    await createFeedLink(page)
    await page.getByRole('link', { name: '/feed?tag=history' }).waitFor()
  },
  'feed-': async (page, { owner }) => {
    await page.goto(await issue(owner, 'Book club', 7, 'read'))
    await chooseTag(page, 'history')
    const feed = page.getByRole('link', { name: 'Feed of new articles that match your search' })
    await feed.scrollIntoViewIfNeeded()
    const response = await fetch(new URL(await feed.getAttribute('href'), owner))
    assert.equal(response.headers.get('content-type'), 'application/atom+xml; charset=utf-8')
    const problem = await page.evaluate((xml) => new DOMParser().parseFromString(xml, 'application/xml').querySelector('parsererror')?.textContent, await response.text())
    assert.equal(problem, undefined, 'the browser can’t parse the feed')
  },
  // The contributor submits a stored URL, whose receipt is the same, because a new one would take the last free place.
  'contribute-': async (page, { owner }) => {
    await page.getByRole('button', { name: 'Share this collection' }).click()
    await page.getByLabel('read all articles').uncheck()
    await page.getByLabel('add articles').check()
    await createLink(page)
    await page.goto(await page.getByRole('link', { name: new URL(owner).origin }).textContent())
    await add(page, [articles[0][0], 'A bell founder speaks'])
    await page.getByText('Your article was added, unless').waitFor()
    assert.equal(await page.getByRole('link').count(), 0, 'a link that only adds shows an article or a list')
  },
  // These contributors submit a stored URL too, which counts like a new one.
  'limited-': async (page, { owner }) => {
    await page.goto(await issueLimited(owner, 3))
    await page.getByText('This link can add at most 3 more articles.').waitFor()
  },
  'last-addition-': async (page, { owner }) => {
    await page.goto(await issueLimited(owner, 1))
    await add(page, articles[0])
    await page.getByText('This link can’t add any more articles.').waitFor()
  },
  'used-up-': async (page, { owner }) => {
    const link = await issueLimited(owner, 1)
    await page.goto(link)
    await submitAddition(link, articles[0])
    await add(page, articles[0])
    await page.getByText(usedUp).waitFor()
  },
  // The last states, because each of their screenshots marks another article as read.
  'stale-state-': async (page, { owner }) => {
    const other = await open(page.context().browser())
    await other.goto(owner)
    for (const reader of [other, page]) await reader.getByRole('button', { name: 'Mark as read', exact: true }).nth(20).click()
    await other.close()
    const { y } = await page.getByText('your last change was not saved').boundingBox()
    assert.ok(y >= 0 && y < 200, `the message about a read state is at ${y} pixels`)
  },
  'next-': async (page) => {
    await page.getByRole('button', { name: 'Mark as read', exact: true }).nth(20).click()
    await page.locator('li:target').waitFor()
  },
}

function article(page, index) {
  return listed(page, articles[index][1])
}

function listed(page, title) {
  return page.getByRole('listitem').filter({ has: page.getByRole('link', { name: title, exact: true }) })
}

async function chooseTag(page, tag) {
  await page.getByRole('combobox', { name: 'Tag' }).selectOption(tag)
  await page.getByRole('button', { name: 'Search' }).click()
  await page.getByText(`Only articles with the tag ${tag} `).waitFor()
}

// Submit the text with the key that phones show for such a field.
async function searchFor(page, text) {
  await page.getByRole('searchbox', { name: 'Search titles and URLs' }).fill(text)
  await page.keyboard.press('Enter')
  await page.getByText(`with “${text}” in their title or URL`).waitFor()
}

async function enter(page, [url, title]) {
  await page.getByLabel('URL', { exact: true }).fill(url)
  await page.getByLabel('Title').first().fill(title)
  return page.getByRole('button', { name: 'Add', exact: true })
}

async function add(page, added) {
  await (await enter(page, added)).click()
}

// Submit the URL of a stored article, and return the link to this article in the message.
async function addAgain(page, [url, title]) {
  await page.getByText('Add an article').click()
  await add(page, [url, 'Another title'])
  await page.getByText('already contains').waitFor()
  return page.locator('#url-problem').getByRole('link', { name: title, exact: true })
}

// Open the page with the form for a link to the first listed article, and return its title.
async function shareFirst(page) {
  const target = page.getByRole('listitem').first()
  const title = await target.getByRole('heading').textContent()
  await target.getByRole('button', { name: 'Share' }).click()
  await page.getByRole('heading', { name: 'Share this article' }).waitFor()
  assert.equal(await page.locator('strong').textContent(), title)
  return title
}

async function openDeletion(page) {
  await page.getByRole('link', { name: 'Delete this collection' }).click()
  await page.getByRole('heading', { name: 'Delete this collection' }).waitFor()
}

async function openImport(page) {
  await page.getByRole('link', { name: 'Import bookmarks' }).click()
  await page.getByRole('heading', { name: 'Import bookmarks' }).waitFor()
}

async function importFile(page, content) {
  await page.getByLabel('Bookmark file').setInputFiles({ name: 'bookmarks.html', mimeType: 'text/html', buffer: Buffer.from(content) })
  await page.getByRole('button', { name: 'Import' }).click()
}

// Press the button of a form with a required checkbox, which a browser only submits once it is checked.
async function submitUnconfirmed(page, button, confirmation) {
  const requests = []
  const record = (request) => requests.push(request.method())
  page.on('request', record)
  await button.click()
  await page.waitForTimeout(500)
  page.off('request', record)
  assert.deepEqual(requests, [], 'the browser submitted a deletion without a confirmation')
  assert.ok(await confirmation.evaluate((element) => element === document.activeElement), 'the browser asked for no confirmation')
}

async function openFeedForm(page) {
  await page.getByRole('link', { name: 'Create a feed link' }).click()
  await page.getByRole('heading', { name: 'In a feed reader' }).waitFor()
}

async function createFeedLink(page) {
  await createLink(page, 'Create feed link')
  await page.getByText('For a feed reader').waitFor()
}

async function createLink(page, button = 'Create link') {
  await page.getByRole('button', { name: button, exact: true }).click()
  await page.getByRole('heading', { name: /^New (one-time )?link / }).waitFor()
}

async function createOneTimeLink(page, name) {
  await page.getByLabel('Make it a one-time link').first().check()
  await page.getByRole('textbox', { name: 'Name, such as “Ben”' }).fill(name)
  await createLink(page)
}

async function createLimitedLink(page, additions) {
  await page.getByLabel('read all articles').uncheck()
  await page.getByLabel('add articles', { exact: true }).check()
  await page.getByLabel('Add at most this many articles').fill(`${additions}`)
  await page.getByRole('textbox', { name: 'Name, such as “Ben”' }).fill('Potluck')
  await createLink(page)
}

const oneTime = { 'one-time': 'yes' }
const openedNotice = 'Keep the address of this page'
const usedUp = 'so nothing was added now'

// Create a link below this one with a request like that of the form, and return its URL.
async function issue(address, name, days, permission, scope = 'collection', choices = {}) {
  const response = await fetch(`${address}/link`, { method: 'POST', body: new URLSearchParams({ name, days, permission, scope, ...choices }) })
  if (response.status !== 200) throw new Error(`Creating a link gave ${response.status}.`)
  return (await response.text()).match(/http:[^"]+\/b\/[^"]+/)[0]
}

function issueLimited(owner, additions) {
  return issue(owner, 'Potluck', 7, 'add', 'collection', { additions })
}

function database(owner, collections) {
  const identifier = Buffer.from(owner.split('.').at(-2), 'base64url').toString('hex').replace(/^(.{8})(.{4})(.{4})(.{4})/, '$1-$2-$3-$4-')
  return new DatabaseSync(path.join(collections, `${identifier}.sqlite`))
}

async function submitAddition(address, [url, title]) {
  const response = await fetch(`${address}/add`, { method: 'POST', body: new URLSearchParams({ url, title }), redirect: 'manual' })
  if (response.status !== 303) throw new Error(`Adding an article gave ${response.status}.`)
}

// Open a one-time link with a request like that of its form.
async function openOnce(address) {
  const [, opening] = (await (await fetch(address)).text()).match(/name="opening" value="([^"]+)"/)
  const response = await fetch(`${address}/open`, { method: 'POST', body: new URLSearchParams({ opening }), redirect: 'manual' })
  if (response.status !== 303) throw new Error(`Opening a link gave ${response.status}.`)
}

// The identifier of the first listed article.
async function firstArticle(address) {
  return (await (await fetch(address)).text()).match(/name="article" value="([^"]+)"/)[1]
}

// Change the tags of the first listed article with a request like that of its form.
async function tagFirst(address, tags) {
  const [, edition] = (await (await fetch(address)).text()).match(/name="edition" value="([^"]+)"/)
  const response = await fetch(`${address}/edit`, { method: 'POST', body: new URLSearchParams({ edition, tags: tags.join() }), redirect: 'manual' })
  if (response.status !== 303) throw new Error(`Changing tags gave ${response.status}.`)
}

const everything = 'read add title tags state delete delegate inspect revoke'

async function addLinks(owner) {
  const target = await firstArticle(owner)
  const phone = await issue(owner, 'Phone', 90, everything)
  await issue(phone, 'Neighbors', 30, 'read state')
  await issue(phone, '', 1, 'read', target)
  await issue(owner, 'Suggestions from the book club', 14, 'add', 'collection', { additions: 3 })
  await openOnce(await issue(owner, 'Sam', 7, 'read', 'collection', oneTime))
  await issue(owner, 'Alex', 7, 'read', 'collection', oneTime)
}

function issued(page, name) {
  return page.locator('main > ul > li').filter({ has: page.getByRole('heading', { name, exact: true }) })
}

// Open the list of links, in which two have this name.
async function openTwoLinks(page, owner, name) {
  await page.goto(`${owner}/links`)
  for (let count = await issued(page, name).count(); count < 2; count += 1) await issue(owner, name, 7, 'read')
  await page.reload()
}

async function revoke(entry) {
  await entry.locator('summary').click()
  await entry.getByLabel('Permanently revoke this link').check()
  await entry.getByRole('button', { name: 'Revoke' }).click()
}

// The page-design spec sets the width of the narrowest phone and the size of the smallest control.
async function checkLayout(page) {
  const layout = await page.evaluate(() => {
    const size = (control) => control.getBoundingClientRect()
    const small = (control) => size(control).width < 24 || size(control).height < 24
    const covered = (control) => {
      control.scrollIntoView({ block: 'center' })
      const { left, top, width, height } = size(control)
      return !control.contains(document.elementFromPoint(left + width / 2, top + height / 2))
    }
    const controls = [...document.querySelectorAll('a, button, input, select, summary')].filter((control) => control.checkVisibility())
    const split = (button) => [...button.textContent.matchAll(/\S+/g)].some(({ 0: word, index }) => {
      const range = document.createRange()
      range.setStart(button.firstChild, index)
      range.setEnd(button.firstChild, index + word.length)
      return range.getClientRects().length > 1
    })
    const names = (test) => controls.filter(test).map((control) => control.outerHTML.slice(0, 80))
    return { width: document.documentElement.scrollWidth, small: names(small), covered: names(covered), split: names((control) => control.matches('button') && split(control)) }
  })
  assert.deepEqual(layout, { width: 320, small: [], covered: [], split: [] })
}

// The rows of pixels on the page that belong to the element as a whole.
async function area(page, element) {
  const { x, y, width, height } = await element.boundingBox()
  const top = y + await page.evaluate(() => window.scrollY)
  return { x, y: Math.ceil(top), width, height: Math.floor(top + height) - Math.ceil(top) }
}

// An area looks the same if an element has another style.
async function checkSame(page, clip, element, style, message) {
  const shown = await page.screenshot({ fullPage: true, clip })
  await element.evaluate((node, changed) => Object.assign(node.style, changed), style)
  assert.ok(shown.equals(await page.screenshot({ fullPage: true, clip })), message)
  await element.evaluate((node, changed) => Object.keys(changed).forEach((name) => { node.style[name] = '' }), style)
}

// An element looks the same with and without another one, which must not draw over it.
async function checkUncovered(page, element, other, message) {
  await checkSame(page, await area(page, element), other, { opacity: 0 }, message)
}

// Another person can have chosen the title of the entry below.
async function checkPainting(page) {
  // Chromium smooths the triangle of a fold in another way if something else on the page changes.
  await page.evaluate(() => document.querySelectorAll('summary').forEach((fold) => { fold.style.listStyle = 'none' }))
  const entries = await page.locator('main > ul > li').all()
  for (const [index, below] of entries.slice(1).entries()) await checkUncovered(page, entries[index], below, `entry ${index + 2} covers the one above it`)
}

// Twice the size of the browser’s own text, or another multiple of it, on which the size of all text in the stylesheet depends.
async function enlargeText(page, factor = 2) {
  const session = await page.context().newCDPSession(page)
  const size = 16 * factor
  await session.send('Page.setFontSizes', { fontSizes: { standard: size, fixed: size } })
  assert.equal(await page.evaluate(() => getComputedStyle(document.body).fontSize), `${size}px`)
}

async function checkBothSizes(page) {
  await checkLayout(page)
  await enlargeText(page)
  await checkLayout(page)
  await enlargeText(page, 1)
}

// The forms for links to the collection and to articles with a title that can’t be broken into lines and with the longest one.
async function checkShare(browser, owner) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  await page.goto(owner)
  await page.getByRole('button', { name: 'Share this collection' }).click()
  await page.getByRole('heading', { name: 'Share this collection' }).waitFor()
  await checkLayout(page)
  for (const [, title] of [extremes[3], extremes[0]]) {
    await page.goto(owner)
    await listed(page, title).getByRole('button', { name: 'Share' }).click()
    await page.getByText(title).waitFor()
    await checkLayout(page)
  }
  await enlargeText(page)
  await checkLayout(page)
  await page.goBack()
  await page.getByRole('button', { name: 'Share this collection' }).click()
  await page.getByRole('heading', { name: 'Share this collection' }).waitFor()
  await checkLayout(page)
  await page.close()
}

// Links with extreme names to an article with such a title, and the revocation of one of them.
async function checkLinks(browser, owner) {
  const target = await firstArticle(owner)
  const names = ['W'.repeat(100), `m${'\u0300'.repeat(24)}`.repeat(2) + `m${'\u0e39'.repeat(24)}`.repeat(2), '\u{1f468}\u200d'.repeat(50)]
  let above = owner
  for (const name of names) above = await issue(above, name, 7, everything, target)
  const vietnamese = 'Ấn Độ Ễ'
  await issue(owner, vietnamese, 7, 'read')
  const page = await open(browser, { viewport: { width: 320, height: 640 }, deviceScaleFactor: 2 })
  await page.goto(owner)
  await page.getByRole('link', { name: 'Created links' }).click()
  await issued(page, names[2]).waitFor()
  await checkPainting(page)
  await checkLayout(page)
  const accented = issued(page, names[1])
  for (const line of await accented.locator('p, li').all()) await checkUncovered(page, line, accented.locator('h2'), 'the name of a link covers what it permits')
  const named = issued(page, vietnamese)
  await checkSame(page, await area(page, named), named.locator('h2'), { overflow: 'visible' }, 'the name of a link loses accents')
  for (const fold of await page.getByText('Revoke', { exact: true }).and(page.locator('summary')).all()) await fold.click()
  await checkBothSizes(page)
  const revoked = issued(page, names[1])
  const confirmation = revoked.getByLabel('Permanently revoke this link and the one that depends on it')
  await revoked.getByRole('button', { name: 'Revoke' }).click()
  assert.ok(await confirmation.evaluate((element) => element === document.activeElement), 'the browser asked for no confirmation')
  await confirmation.check()
  await revoked.getByRole('button', { name: 'Revoke' }).click()
  await revoked.waitFor({ state: 'detached' })
  const notice = page.locator('li:target')
  assert.ok((await notice.textContent()).includes(names[1]), 'the browser didn’t scroll to the notice about the revoked link')
  assert.equal((await fetch(above)).status, 404)
  await checkPainting(page)
  await checkUncovered(page, issued(page, names[0]), notice, 'the notice covers the next link')
  for (const name of [names[0], vietnamese]) {
    await revoke(issued(page, name))
    await notice.getByText(name).waitFor()
    await checkBothSizes(page)
  }
  await page.close()
}

// The tag after one that reverses the direction still stands to the right of it or below, and the comma after a tag directly behind it.
// No tag reaches beyond the end of its line, where the entry would cut it off.
// Neither a title nor a tag draws over the lines around it.
async function checkTags(page) {
  const [reversing, following] = await Promise.all([isolated, 'zebras'].map((tag) => page.locator('bdi').filter({ hasText: tag }).boundingBox()))
  assert.ok(following.y > reversing.y || following.x >= reversing.x + reversing.width, 'a tag changes the place of the next one')
  const strays = await page.evaluate(() => [...document.querySelectorAll('bdi')].filter((tag) => {
    const comma = document.createRange()
    if (!tag.nextSibling) return false
    comma.setStart(tag.nextSibling, 0)
    comma.setEnd(tag.nextSibling, 1)
    return Math.abs(comma.getBoundingClientRect().left - tag.getBoundingClientRect().right) > 1
  }).length)
  assert.equal(strays, 0, 'a comma is away from its tag')
  const cut = await page.evaluate(() => [...document.querySelectorAll('.tags bdi')].filter((tag) => tag.getBoundingClientRect().right > tag.closest('p').getBoundingClientRect().right + 1).length)
  assert.equal(cut, 0, 'a tag is cut off')
  const entry = listed(page, extremes[2][1])
  for (const part of ['h2', 'bdi']) await checkUncovered(page, entry.locator('p').first(), entry.locator(part), `the ${part} covers the line with the state`)
}

async function checkExtremes(browser, owner) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  // Only a read article can cover another one, because the folded corner already cuts off an unread one.
  await page.goto(owner)
  await listed(page, extremes[2][1]).getByRole('button', { name: 'Mark as read' }).click()
  await page.goto(`${owner}?all`)
  await checkLayout(page)
  await checkPainting(page)
  await checkTags(page)
  await page.goto(owner)
  await checkLayout(page)
  await page.getByText('Add an article').click()
  for (const fold of await page.getByText('Edit', { exact: true }).all()) await fold.click()
  await checkLayout(page)
  // A holder who may only change the read state sees no folds.
  await page.evaluate(() => document.querySelectorAll('details').forEach((fold) => fold.remove()))
  await checkLayout(page)
  await page.reload()

  for (const [, , [tag]] of extremes) {
    await chooseTag(page, tag)
    await checkBothSizes(page)
  }
  // Together with the tag that was chosen last, whose article contains none of these texts except the first one.
  const texts = ['\u{1f468}\u200d', 'W'.repeat(100), `m${'\u0300'.repeat(24)}`.repeat(4), 'two \u2069\u202e reversed']
  for (const text of texts) {
    await searchFor(page, text)
    await checkBothSizes(page)
  }
  // Going back must not show the last input beside a list with other limits.
  await page.goBack()
  const field = page.getByRole('searchbox', { name: 'Search titles and URLs' })
  await page.getByText(`with “${texts[2]}” in their title or URL`).waitFor()
  assert.equal(await field.inputValue(), texts[2], 'the form shows another text than the list has')
  await page.getByRole('link', { name: 'Clear the search' }).click()
  await field.waitFor()
  assert.equal(await field.inputValue(), '', 'the form shows a text although the list has none')
  for (const [, , [tag]] of extremes.slice(-2)) await chooseTag(page, tag)
  await page.goBack()
  const previous = extremes[extremes.length - 2][2][0]
  await page.getByText(`Only articles with the tag ${previous} are listed.`).waitFor()
  assert.equal(await page.getByRole('combobox', { name: 'Tag' }).inputValue(), previous, 'the form shows another tag than the list has')
  await page.getByRole('link', { name: 'Clear the search' }).click()
  await page.getByText(`Unread (${extremes.length - 1})`).waitFor()
  for (const fold of await page.getByText('Edit', { exact: true }).all()) await fold.click()

  const shortest = page.getByRole('listitem').filter({ has: page.getByRole('link', { name: 'i', exact: true }) })
  const confirmation = shortest.getByLabel('Delete this article permanently')
  await submitUnconfirmed(page, shortest.getByRole('button', { name: 'Delete' }), confirmation)
  await confirmation.check()
  await shortest.getByRole('button', { name: 'Delete' }).click()
  await shortest.waitFor({ state: 'detached' })
  await addAgain(page, extremes[3])
  await checkLayout(page)
  await page.goto(owner)
  const stored = await addAgain(page, extremes[2])
  const [message, link] = [await area(page, page.locator('#url-problem')), await area(page, stored)]
  await checkSame(page, { ...message, height: link.y - message.y - 1 }, stored, { opacity: 0 }, 'a title covers the message about a stored URL')
  await page.goto(owner)
  await addAgain(page, extremes[0])
  for (const fold of await page.getByText('Edit', { exact: true }).all()) await fold.click()
  await checkBothSizes(page)
  await page.close()
}

async function checkPages(browser, owner) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  await page.goto(owner)
  await checkLayout(page)
  const [, title] = letters[3]
  await (await addAgain(page, letters[3])).click()
  await page.waitForURL(`${owner}?all&page=3#*`)
  const target = page.locator('li:target')
  assert.equal(await target.getByRole('heading').textContent(), title)
  const { y, height } = await target.boundingBox()
  assert.ok(y >= 0 && y + height <= 640, 'the browser didn’t scroll to the article of a stored URL')
  await checkLayout(page)
  await page.getByRole('link', { name: 'Newer' }).click()
  await page.getByText('Page 2 of 3').waitFor()
  await checkBothSizes(page)
  await page.close()
}

// Mark three articles in a row as read, the last two with the keyboard, which continues at the next article each time.
async function checkPlace(browser, owner) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  await page.goto(owner)
  await listed(page, letters[80][1]).getByRole('button', { name: 'Mark as read' }).click()
  for (const index of [79, 78, 77]) {
    const [, title] = letters[index]
    const next = page.locator('li:target')
    await next.getByRole('heading', { name: title, exact: true }).waitFor()
    const { y } = await next.boundingBox()
    assert.ok(y >= 0 && y < 320, `after a submission, the next article is at ${y} pixels`)
    await page.keyboard.press('Tab')
    assert.equal(await page.evaluate(() => document.activeElement.textContent), title)
    if (index === 77) break
    await page.keyboard.press('Tab')
    await page.keyboard.press('Enter')
  }
  await page.getByText(`Unread (${common.length - 3})`).waitFor()
  await page.close()
}

// The browser submits the form for a link with none of these values, and moves the focus to their field.
async function checkRefused(page, field, values) {
  for (const value of values) {
    await field.fill(value)
    await page.getByRole('button', { name: 'Create link', exact: true }).click()
    assert.ok(await field.evaluate((element) => element === document.activeElement && !element.validity.valid), `the browser accepts “${value}”`)
  }
}

// Follow a new link, which opens in a new tab.
async function follow(page, link) {
  const [opened] = await Promise.all([page.waitForEvent('popup'), link.click()])
  await opened.waitForLoadState()
  return opened
}

// The browser only submits a lifetime within the limits. The shown link has to fit the page and to open the article that it was created for.
async function checkLink(browser, owner) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  await page.goto(owner)
  const title = await shareFirst(page)
  const days = page.getByLabel('Days until the link expires')
  await checkRefused(page, days, ['', '0', '1.5', '36501'])
  await days.fill('30')
  await createLink(page)
  await checkBothSizes(page)
  const shown = page.getByRole('link', { name: new URL(owner).origin })
  const address = await shown.textContent()
  const opened = await follow(page, shown)
  assert.equal(opened.url(), address)
  assert.equal(await opened.getByRole('listitem').getByRole('heading').textContent(), title)
  assert.equal(await opened.getByRole('button').count(), 0, 'a link that only reads offers a button')
  await opened.close()
  assert.equal(await shown.textContent(), address, 'the page with the new link is gone after somebody tried this link')
  await page.close()
}

// Prepare the page of a link, and click the button that this returns twice while the server is slow, so that the browser shows the second response.
// Wait for the text in it, and return where both responses lead.
async function clickTwice(page, link, prepare, text) {
  const { origin } = new URL(link)
  const targets = []
  const slow = http.createServer((request, response) => {
    request.pipe(http.request(origin + request.url, { method: request.method, headers: request.headers }, async (answer) => {
      if (request.method === 'POST') {
        targets.push(answer.headers.location)
        await new Promise((resolve) => setTimeout(resolve, 1000))
      }
      response.writeHead(answer.statusCode, answer.headers)
      answer.pipe(response)
    }))
  })
  await new Promise((resolve) => slow.unref().listen(0, '127.0.0.1', resolve))
  await page.goto(link.replace(origin, `http://127.0.0.1:${slow.address().port}`))
  const button = await prepare()
  await button.scrollIntoViewIfNeeded()
  const { x, y } = await button.boundingBox()
  // Chromium turns clicks without a pause between them into one submission.
  for (const pause of [100, 0]) {
    await page.mouse.click(x + 10, y + 10)
    await page.waitForTimeout(pause)
  }
  await page.getByText(text).waitFor()
  slow.close()
  return targets
}

// A one-time link opens once, with the keyboard, with a double click whose second response the browser shows, or with a reload after a busy moment.
async function checkOneTimeLink(browser, owner, collections) {
  const origin = new URL(owner).origin
  const page = await open(browser, { viewport: { width: 320, height: 640 } }, /status of 503/)
  await page.goto(owner)
  await page.getByRole('button', { name: 'Share this collection' }).click()
  await createOneTimeLink(page, 'Alex')
  await checkBothSizes(page)
  const shown = page.getByRole('link', { name: origin })
  const sent = await shown.textContent()
  await page.goto(sent)
  await page.getByRole('heading', { name: 'One-time link' }).waitFor()
  await checkBothSizes(page)
  for (const key of ['Tab', 'Enter']) await page.keyboard.press(key)
  await page.getByText(openedNotice).waitFor()
  await checkBothSizes(page)
  assert.deepEqual([(await fetch(sent)).status, (await fetch(page.url())).status], [404, 200])

  const button = page.getByRole('button', { name: 'Open the link' })
  const submissions = await clickTwice(page, await issue(owner, '', 1, 'read', 'collection', oneTime), () => button, openedNotice)
  assert.deepEqual([submissions.length, new Set(submissions).size], [2, 1], 'a double click sends other submissions')

  await page.goto(await issue(owner, '', 1, 'read', 'collection', oneTime))
  const writer = database(owner, collections)
  writer.exec('BEGIN IMMEDIATE')
  await button.click()
  await page.getByText('let the browser send the form again').waitFor()
  await checkBothSizes(page)
  writer.close()
  await page.reload()
  await page.getByText(openedNotice).waitFor()
  await page.close()
}

// The form shows the limit of additions and the notes about reading only while they matter, and an invalid limit always, since the browser asks for its correction.
async function checkNotes(page) {
  const [read, add] = [page.getByLabel('read all articles'), page.getByLabel('add articles', { exact: true })]
  const limit = page.getByLabel('Add at most this many articles')
  const parts = [limit, page.getByText('The link also shows all articles'), page.getByText('the link also has to allow reading')]
  const shown = async (expected) => assert.deepEqual(await Promise.all(parts.map((part) => part.isVisible())), expected)
  await shown([false, false, false])
  await add.check()
  await shown([true, true, false])
  await checkBothSizes(page)
  await read.uncheck()
  await shown([true, false, true])
  await checkBothSizes(page)
  await limit.fill('0')
  await add.uncheck()
  await shown([true, false, true])
  await limit.fill('')
  await shown([false, false, true])
  await add.check()
}

// A link for one article is created, adds this article, and is used up, which the browser shows after a double click with the submitted texts, and the list too.
async function checkLimitedLink(browser, owner) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  await page.goto(owner)
  await page.getByRole('button', { name: 'Share this collection' }).click()
  await checkNotes(page)
  await checkRefused(page, page.getByLabel('Add at most this many articles'), ['0', '1.5', '1001'])
  await createLimitedLink(page, 1)
  await page.getByText('add at most 1 more article').waitFor()
  await checkBothSizes(page)
  const link = await page.getByRole('link', { name: new URL(owner).origin }).textContent()
  await page.goto(link)
  await checkBothSizes(page)
  const [submitted] = extremes
  const targets = await clickTwice(page, link, () => enter(page, submitted), usedUp)
  assert.deepEqual(targets, [`${new URL(link).pathname}?added`, undefined], 'a double click has other results')
  assert.deepEqual(await page.locator('input').evaluateAll((fields) => fields.map((field) => field.value)), submitted.slice(0, 2))
  await checkBothSizes(page)
  await page.goto(`${owner}/links`)
  await issued(page, 'Potluck').getByText('add no more articles').waitFor()
  await checkBothSizes(page)
  await page.close()
}

// Delete a collection with the keyboard, and look at each page on the way.
async function checkDeletion(browser, owner) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  await page.goto(owner)
  await openDeletion(page)
  await checkLayout(page)
  const confirmation = page.getByLabel('Delete the collection')
  await submitUnconfirmed(page, page.getByRole('button', { name: 'Delete collection' }), confirmation)
  await enlargeText(page)
  await checkLayout(page)
  await confirmation.evaluate((element) => element.removeAttribute('required'))
  await page.getByRole('button', { name: 'Delete collection' }).click()
  await page.getByText('Nothing was deleted').waitFor()
  await checkLayout(page)
  await confirmation.focus()
  for (const key of ['Space', 'Tab', 'Enter']) await page.keyboard.press(key)
  await page.getByRole('heading', { name: 'Collection deleted' }).waitFor()
  assert.equal(new URL(page.url()).pathname, '/deleted/collection')
  await checkLayout(page)
  assert.equal((await fetch(owner)).status, 404, 'the link to a deleted collection still opens')
  await page.close()
}

// Move the bookmarks of a browser into a new collection and from there into another one, and look at each page on the way.
async function checkMove(browser, create) {
  const page = await open(browser, { viewport: { width: 320, height: 640 } })
  await page.goto(create())
  await checkBothSizes(page)
  await openImport(page)
  await checkBothSizes(page)
  const requests = []
  page.on('request', (request) => requests.push(request.method()))
  await page.getByRole('button', { name: 'Import' }).click()
  await page.waitForTimeout(500)
  assert.deepEqual(requests, [], 'the browser submitted the form without a file')
  await importFile(page, 'Not the right file')
  await page.getByText('this is no file with exported bookmarks').waitFor()
  await checkBothSizes(page)
  // The report also shows the longest names.
  await importFile(page, [bookmarks, bookmark(`ftp://${'w'.repeat(500)}`, 'W'.repeat(500)), bookmark(extremes[0][0], '')].join('\n'))
  await page.getByText('4 articles were added').waitFor()
  assert.deepEqual((await page.getByRole('listitem').allTextContents()).slice(0, 3), ['Holiday photos, http://photos.example.org:5000/ (line 9)', 'Advanced preferences, about:config (line 7)', 'javascript:void(document.title) (line 8)'])
  await checkBothSizes(page)

  await page.getByRole('link', { name: 'Back to your page' }).click()
  await page.getByText('Unread (4)').waitFor()
  const exported = await saved(page, 'Export bookmarks')
  await openDeletion(page)
  assert.equal(await saved(page, 'Export bookmarks'), exported)
  await page.goto(create())
  await openImport(page)
  await importFile(page, exported)
  await page.getByText('4 articles were added').waitFor()
  await page.getByRole('link', { name: 'Back to your page' }).click()
  assert.equal(await saved(page, 'Export bookmarks'), exported, 'the articles are different after a move')
  await page.close()
}

// The text of the file that the browser saves after a click on this link.
async function saved(page, name) {
  const [download] = await Promise.all([page.waitForEvent('download'), page.getByRole('link', { name }).click()])
  assert.equal(download.suggestedFilename(), 'bookmarks.html')
  return fs.readFileSync(await download.path(), 'utf8')
}

const problems = []

// Chromium also reports the status of a rejected submission, which the states cause on purpose.
async function open(browser, options, expected = /status of (409|422)/) {
  const page = await browser.newPage({ ...options, javaScriptEnabled: false })
  page.on('console', (message) => expected.test(message.text()) || problems.push(message.text()))
  return page
}

async function main(target) {
  const data = fs.mkdtempSync(path.join(os.tmpdir(), 'eselsohr-screenshots-'))
  const collections = path.join(data, 'collections')
  const port = await freePort()
  const env = {
    ...process.env,
    ESELSOHR_DATA_DIR: data,
    ESELSOHR_LISTEN: `127.0.0.1:${port}`,
    ESELSOHR_PUBLIC_ORIGIN: `http://127.0.0.1:${port}`,
    ESELSOHR_COLLECTION_QUOTA: `${quota}`,
  }
  const executable = execFileSync('cabal', ['list-bin', '-v0', 'exe:eselsohr'], { cwd: path.join(__dirname, '..'), encoding: 'utf8' }).trim()
  let server
  let browser
  try {
    fs.mkdirSync(collections)
    const create = () => execFileSync(executable, ['create-collection'], { env, encoding: 'utf8', timeout: 60000 }).match(/http:\S+/)[0]
    const [owner, extreme, full, unwanted] = [1, 2, 3, 4].map(create)
    server = spawn(executable, ['serve'], { env, stdio: ['ignore', 'ignore', 'pipe'] })
    await new Promise((resolve, reject) => {
      server.stderr.once('data', resolve)
      server.once('exit', () => reject(new Error('The server did not start.')))
    })
    for (const [collection, added] of [[owner, common], [extreme, extremes], [full, [...common, last]], [unwanted, articles]]) {
      for (const [url, title, tags] of added) {
        await submitAddition(collection, [url, title])
        if (tags) await tagFirst(collection, tags)
      }
    }

    fs.mkdirSync(target, { recursive: true })
    browser = await chromium.launch()
    await checkShare(browser, extreme)
    await checkLinks(browser, extreme)
    await checkOneTimeLink(browser, unwanted, collections)
    await checkLimitedLink(browser, extreme)
    await addLinks(owner)
    await Promise.all([checkExtremes(browser, extreme), checkPages(browser, owner), checkPlace(browser, owner), checkLink(browser, owner), checkMove(browser, create), checkDeletion(browser, unwanted)])
    const reader = await open(browser)
    await reader.goto(owner)
    await reader.getByRole('button', { name: 'Mark as read', exact: true }).nth(1).click()
    await reader.getByText(`Unread (${common.length - 4})`).waitFor()
    await reader.close()
    for (const [prefix, prepare] of Object.entries(states)) {
      for (const [name, options] of Object.entries(views)) {
        const page = await open(browser, options)
        await page.goto(owner)
        await prepare(page, { owner, full, create })
        await page.waitForLoadState()
        await page.screenshot({ path: path.join(target, `${prefix}${name}.png`), fullPage: ['share-', 'links-'].includes(prefix) })
        if (readme.includes(prefix + name)) {
          await frame(page)
          await page.screenshot({ path: path.join(target, `${prefix}${name}.webp`) })
        }
        await page.close()
      }
    }
    assert.deepEqual(problems, [], 'Chromium reported problems')
  } finally {
    await browser?.close()
    server?.kill()
    fs.rmSync(data, { recursive: true, force: true })
  }
}

// Separate the page from the README around it.
function frame(page) {
  return page.evaluate(() => {
    const style = new CSSStyleSheet()
    style.replaceSync('html::after { position: fixed; inset: 0; border: 1px solid #767676; content: ""; }')
    document.adoptedStyleSheets = [style]
  })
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
