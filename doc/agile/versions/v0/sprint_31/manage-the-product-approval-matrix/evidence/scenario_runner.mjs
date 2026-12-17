// Drives the scenario Verify the approval matrix screens, one function per step, and prints
// PASS or FAIL with what was seen. Playwright is resolved from projects/ores.web, so the
// script runs from anywhere: node scenario_runner.mjs [web base url].
import { mkdirSync, writeFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const here = path.dirname(fileURLToPath(import.meta.url));
const repo = path.resolve(here, '../../../../../../..');
const { chromium } = createRequire(path.join(repo, 'projects/ores.web/package.json'))('playwright');

const base = process.argv[2] || 'http://localhost:20801';
const PARTY = 'ACME Corporation UK plc';
const out = process.env.SCENARIO_OUT ?? path.join(tmpdir(), 'approvals-scenario');
mkdirSync(out, { recursive: true });
const browser = await chromium.launch();
const ctx = await browser.newContext({ baseURL: base, viewport: { width: 1400, height: 1000 }, locale: 'en-GB' });
const page = await ctx.newPage();
page.setDefaultTimeout(30_000);
const results = [];
const expect = (cond, what) => { if (!cond) throw new Error(what); };
async function step(name, fn) {
    try { const note = await fn(); results.push([name, 'PASS', note ?? '']); console.log('PASS', name, '--', note ?? ''); }
    catch (e) { results.push([name, 'FAIL', e.message]); console.log('FAIL', name, '--', e.message.split('\n')[0]); await page.screenshot({ path: `${out}/fail-${results.length}.png`, fullPage: true }).catch(() => {}); }
}

// The server closes a connection that stood idle for thirty seconds, and a read that reuses it
// at that moment loses its socket. A browser sends such a read again, and so does this.
async function read(address) {
    try { return await page.request.get(address); }
    catch (e) { if (!/ECONNRESET|socket hang up/.test(e.message)) throw e; return page.request.get(address); }
}
async function rows(address) {
    const answer = await read(address);
    expect(answer.status() === 200, `${address} answered ${answer.status()}`);
    return (await answer.json()).rows;
}
const partySet = async (id) => (await rows('/api/refdata/party-product-types')).filter((r) => r.party_id === id).map((r) => r.product_type_code).sort();
const deskSets = async () => rows('/api/refdata/business-unit-product-types');
const bookSet = async (id) => (await rows('/api/refdata/book-product-types')).filter((r) => r.book_id === id).map((r) => r.product_type_code).sort();
async function approvalsOf(id) {
    const answer = await read(`/api/books/${id}/product-approvals`);
    expect(answer.status() === 200, `the book's approvals answered ${answer.status()}`);
    return answer.json();
}
const same = (a, b) => a.length === b.length && a.every((v, i) => v === b[i]);

const panelOf = (on, title) => on.locator('section').filter({ has: on.getByRole('heading', { level: 3, name: title }) });
const rowOf = (on, panel, code) => panel.locator('tbody tr').filter({ has: on.locator('td:first-child', { hasText: new RegExp(`^${code}$`) }) });
async function find(on, panel, code) {
    await panel.getByRole('searchbox').fill(code);
    const row = rowOf(on, panel, code);
    await row.waitFor();
    return row;
}
// Save answers in one of two ways: the editor closes and Change is back, or the refusal stands above the foot.
async function save(panel) {
    await panel.getByRole('button', { name: 'Save' }).click();
    const refusal = panel.getByText('The set was not saved.');
    const closed = panel.getByRole('button', { name: 'Change' });
    await refusal.or(closed).first().waitFor();
    return (await refusal.isVisible()) ? (await refusal.innerText()).replace(/\s+/g, ' ') : 'saved';
}
async function openParty(on, id) {
    await on.goto(`/refdata/parties/${encodeURIComponent(id)}?tab=approvals`);
    const panel = panelOf(on, 'Market approvals');
    await panel.waitFor();
    return panel;
}
async function openBook(on, id) {
    await on.goto(`/refdata/books/${encodeURIComponent(id)}`);
    const panel = panelOf(on, 'Product types');
    await panel.getByRole('button', { name: 'Change' }).waitFor();
    return panel;
}
async function edit(on, id) {
    const panel = await openBook(on, id);
    await panel.getByRole('button', { name: 'Change' }).click();
    await panel.getByRole('button', { name: 'Save' }).waitFor();
    return panel;
}

let party; let other; let book; let start; let inherited; let dropped; let second; let deskType;

await step('Sign in as the tenant administrator, acting in the UK party', async () => {
    await page.goto('/sign-in');
    await page.locator('input[autocomplete="username"]').fill('tenant_admin@acme_corporation');
    await page.locator('input[autocomplete="current-password"]').fill('Secure-Password-123');
    await page.getByRole('button', { name: 'Sign in', exact: true }).click();
    const chooser = page.getByRole('heading', { name: 'Choose a party' });
    const account = page.getByRole('button', { name: 'Your account' });
    await chooser.or(account).first().waitFor();
    if (await chooser.isVisible()) await page.getByRole('main').getByRole('button').filter({ hasText: PARTY }).click();
    await account.waitFor();
    const parties = await rows('/api/refdata/parties');
    party = parties.find((p) => p.full_name === PARTY);
    other = parties.find((p) => p.full_name !== PARTY && p.restricts_product_types);
    expect(party && other, 'the tenant lacks the UK party or a second party that states a set');
    return `signed in; ${parties.length} parties, acting in ${PARTY}`;
});

if (!party) { console.log('\nThe sign-in failed, and every later step needs it.'); await browser.close(); process.exit(1); }

await step('List the party\'s set on its Market approvals tab', async () => {
    const stated = await partySet(party.id);
    expect(stated.length > 15, `the party states ${stated.length} types, and the step needs more than one page`);
    await page.goto(`/refdata/parties/${encodeURIComponent(party.id)}`);
    await page.getByRole('tab', { name: 'Market approvals' }).click();
    expect(/[?&]tab=approvals/.test(page.url()), `the address does not carry the tab: ${page.url()}`);
    const panel = panelOf(page, 'Market approvals');
    await panel.locator('tbody tr').first().waitFor();
    await panel.getByText('This party permits only the product types listed here.', { exact: true }).waitFor();
    const pager = await panel.getByText(/\d+–\d+ of \d+/).innerText();
    expect(pager.includes(`1–15 of ${stated.length}`), `the pager reads ${pager}, and the set holds ${stated.length}`);
    await panel.getByRole('searchbox').fill(stated[0]);
    await rowOf(page, panel, stated[0]).waitFor();
    const narrowed = await panel.locator('tbody tr').count();
    expect(narrowed < 15, `the search left ${narrowed} rows`);
    await page.screenshot({ path: `${out}/02-party-set.png`, fullPage: true });
    return `the state sentence; pager ${pager}; a search for ${stated[0]} left ${narrowed} row(s)`;
});

await step('Read one type of the set on the page that describes it', async () => {
    const panel = await openParty(page, party.id);
    await panel.locator('tbody tr').first().waitFor();
    const link = panel.getByRole('link').first();
    const code = await link.innerText();
    await link.click();
    await page.waitForURL(/\/trading\/products\/.+/);
    await page.getByRole('heading', { level: 3, name: 'What its form asks for' }).waitFor();
    const title = await page.getByRole('heading', { level: 1 }).innerText();
    return `${code} opened ${new URL(page.url()).pathname}, titled ${title}`;
});

await step('Read a book\'s set beside the set it inherits', async () => {
    const tree = await (await read('/api/books/tree')).json();
    for (const candidate of tree.books) {
        const sets = await approvalsOf(candidate.id);
        if (sets.allowed_product_types && sets.inherited_product_types && sets.allowed_product_types.length >= 3 &&
            same([...sets.allowed_product_types].sort(), [...sets.inherited_product_types].sort())) { book = candidate; inherited = [...sets.inherited_product_types].sort(); break; }
    }
    expect(book, 'no book of the party carries all of a stated inherited set of three or more types');
    start = await bookSet(book.id);
    expect(same(start, inherited), `the book's rows ${start} differ from the set it resolves to`);
    [dropped, second] = start;
    const panel = await openBook(page, book.id);
    const pager = await panel.getByText(/\d+–\d+ of \d+/).innerText();
    expect(pager.endsWith(`of ${inherited.length}`), `the pager reads ${pager}, and the book inherits ${inherited.length}`);
    await page.screenshot({ path: `${out}/04-book-set.png`, fullPage: true });
    return `book ${book.name} carries ${start.length} of the ${inherited.length} types it inherits; pager ${pager}`;
});

if (!book) { console.log('\nNo book fits, and every later step needs one.'); await browser.close(); process.exit(1); }

// Puts the book's set back through the editor when a failed step left it changed, so a failed run
// can be run again on the same database.
async function restore() {
    const now = await bookSet(book.id);
    if (same(now, start)) return false;
    const panel = await edit(page, book.id);
    const state = panel.getByLabel('The set it states');
    if (await state.inputValue() !== 'set') await state.selectOption('set');
    for (const code of start.filter((c) => !now.includes(c))) await (await find(page, panel, code)).getByRole('button', { name: 'Add' }).click();
    for (const code of now.filter((c) => !start.includes(c))) await (await find(page, panel, code)).getByRole('button', { name: 'Remove' }).click();
    const answer = await save(panel);
    expect(answer === 'saved', `the restore was refused: ${answer}`);
    return true;
}

await step('Delete a type from the book\'s set', async () => {
    const panel = await edit(page, book.id);
    await (await find(page, panel, dropped)).getByRole('button', { name: 'Remove' }).click();
    const answer = await save(panel);
    expect(answer === 'saved', answer);
    const now = await bookSet(book.id);
    expect(!now.includes(dropped) && now.length === start.length - 1, `the book carries ${now}`);
    const sets = await approvalsOf(book.id);
    expect(sets.inherited_product_types.includes(dropped), 'the dropped type left the inherited set');
    const again = await openBook(page, book.id);
    const pager = await again.getByText(/\d+–\d+ of \d+/).innerText();
    expect(pager.endsWith(`of ${inherited.length}`), `after the drop the pager reads ${pager}`);
    return `${dropped} removed and saved; the book carries ${now.length}, and the table still lists ${inherited.length}`;
});

await step('Create the row again: the book takes the type back', async () => {
    const panel = await edit(page, book.id);
    await (await find(page, panel, dropped)).getByRole('button', { name: 'Add' }).click();
    const answer = await save(panel);
    expect(answer === 'saved', answer);
    const now = await bookSet(book.id);
    expect(same(now, start), `the book carries ${now}`);
    return `${dropped} added and saved; the book carries its ${now.length} types again`;
});

await step('Discard writes nothing', async () => {
    const panel = await edit(page, book.id);
    await (await find(page, panel, dropped)).getByRole('button', { name: 'Remove' }).click();
    await panel.getByRole('button', { name: 'Discard' }).click();
    await panel.getByRole('button', { name: 'Change' }).waitFor();
    const now = await bookSet(book.id);
    expect(same(now, start), `the book carries ${now}`);
    return 'a staged removal was discarded, and the set is unchanged';
});

await step('Amend the set against a stale copy', async () => {
    const stale = await ctx.newPage();
    stale.setDefaultTimeout(30_000);
    const behind = await edit(stale, book.id);
    const ahead = await edit(page, book.id);
    await (await find(page, ahead, dropped)).getByRole('button', { name: 'Remove' }).click();
    const first = await save(ahead);
    expect(first === 'saved', `the first save: ${first}`);
    await (await find(stale, behind, second)).getByRole('button', { name: 'Remove' }).click();
    const late = await save(behind);
    await stale.screenshot({ path: `${out}/08-stale.png`, fullPage: true });
    await stale.close();
    const now = await bookSet(book.id);
    const refused = late !== 'saved';
    // Either answer keeps the first person's change: a refusal that says the set moved, or a save of the one row the second person changed.
    // The step fails on a lost change and on nothing else. Whether the stale editor must be warned is an open capture, and this step does not judge it.
    expect(!now.includes(dropped), `the stale save put ${dropped} back: the book carries ${now}`);
    expect(refused ? now.includes(second) : !now.includes(second), `the stale save answered "${late}" and the book carries ${now}`);
    return refused ? `the stale save was refused: ${late}` : `the stale save wrote its one change beside the first: the book carries ${now.join(', ')}`;
});

await step('Stop stating a set, then state it again', async () => {
    let panel = await edit(page, book.id);
    await panel.getByLabel('The set it states').selectOption('all');
    let answer = await save(panel);
    expect(answer === 'saved', answer);
    expect((await bookSet(book.id)).length === 0, 'rows stayed after the book stopped stating a set');
    panel = await openBook(page, book.id);
    await panel.getByText(/This book follows its (party|desk)/).waitFor();
    const follows = await panel.getByText(/This book follows its (party|desk)/).innerText();
    panel = await edit(page, book.id);
    await panel.getByLabel('The set it states').selectOption('set');
    for (const code of start) await (await find(page, panel, code)).getByRole('button', { name: 'Add' }).click();
    answer = await save(panel);
    expect(answer === 'saved', answer);
    const now = await bookSet(book.id);
    expect(same(now, start), `the book carries ${now}`);
    return `"${follows}"; then ${start.length} types stated again`;
});

await step('The party is refused a drop that a desk still permits', async () => {
    const desks = await deskSets();
    const stated = await partySet(party.id);
    deskType = desks.map((r) => r.product_type_code).find((code) => stated.includes(code));
    expect(deskType, 'no desk of the party permits a type the party states');
    const panel = await openParty(page, party.id);
    await panel.getByRole('button', { name: 'Change' }).click();
    await (await find(page, panel, deskType)).getByRole('button', { name: 'Remove' }).click();
    const answer = await save(panel);
    await page.screenshot({ path: `${out}/10-refusal.png`, fullPage: true });
    expect(answer !== 'saved', `the party dropped ${deskType} while a desk permits it`);
    expect(!/ERROR|CONTEXT|SQL|Repository/.test(answer), `the refusal is the store's report: ${answer}`);
    expect(answer.includes(deskType), `the refusal does not name ${deskType}: ${answer}`);
    await panel.getByRole('button', { name: 'Discard' }).click();
    expect(same(await partySet(party.id), stated), 'the refused save changed the party\'s set');
    return answer;
});

await step('A party the session does not act in says its set is not read here', async () => {
    const panel = await openParty(page, other.id);
    const notice = panel.getByText(/this session does not act in/);
    await notice.waitFor();
    expect(await panel.getByRole('button', { name: 'Change' }).count() === 0, 'the tab offers Change for another party');
    expect(await panel.getByText('This party permits nothing.').count() === 0, 'the tab says the other party permits nothing');
    return `${other.full_name}: ${(await notice.innerText()).replace(/\s+/g, ' ')}`;
});

await step('The tenant is as the scenario found it', async () => {
    const restored = results.some((r) => r[1] === 'FAIL') && await restore();
    const now = await bookSet(book.id);
    expect(same(now, start), `the book carries ${now}, and it started with ${start}`);
    const sets = await approvalsOf(book.id);
    expect(same([...sets.inherited_product_types].sort(), inherited), 'the inherited set moved');
    return `book ${book.name} carries its ${start.length} types${restored ? ', put back after a failed step' : ''}`;
});

await browser.close();
writeFileSync(`${out}/results.json`, JSON.stringify(results.map(([, status, note]) => [status, note]), null, 1));
const failed = results.filter((r) => r[1] === 'FAIL').length;
console.log(`\n${results.length - failed} of ${results.length} steps passed; screenshots in ${out}`);
process.exit(failed ? 1 : 0);
