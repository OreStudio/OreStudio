import { createRequire } from 'node:module';
import path from 'node:path';
const repo = process.argv[2];
const { chromium } = createRequire(path.join(repo, 'projects/ores.web/package.json'))('playwright');
const browser = await chromium.launch();
const page = await (await browser.newContext({ baseURL: 'http://localhost:20801' })).newPage();
await page.goto('/sign-in');
await page.locator('input[autocomplete="username"]').fill('tenant_admin@acme_corporation');
await page.locator('input[autocomplete="current-password"]').fill('Secure-Password-123');
await page.locator('input[autocomplete="current-password"]').press('Enter');
const chooser = page.getByRole('heading', { name: 'Choose a party' });
const account = page.getByRole('button', { name: 'Your account' });
await chooser.or(account).first().waitFor();
if (await chooser.isVisible()) await page.getByRole('main').getByRole('button').filter({ hasText: 'ACME Corporation UK plc' }).click();
await account.waitFor();
let failures = 0;
const read = async (label, address, check) => {
    const answer = await page.evaluate(async (a) => {
        const r = await fetch(a, { credentials: 'include' });
        return { status: r.status, body: await r.text() };
    }, address);
    let body = null;
    try { body = JSON.parse(answer.body); } catch { body = null; }
    const said = answer.status === 200 && body ? check(body) : `status ${answer.status}: ${answer.body.slice(0, 200)}`;
    const ok = answer.status === 200 && !String(said).startsWith('FAIL');
    if (!ok) failures += 1;
    console.log(`${ok ? 'PASS' : 'FAIL'} | ${label} | ${address} | ${said}`);
    return body;
};
const names = (b) => b.rows.map((r) => r.name);
const sorted = (list) => list.every((v, i) => i === 0 || list[i - 1].localeCompare(v) <= 0);
const page1 = await read('a page of books', '/api/refdata/books?offset=0&limit=5&search=&sort=name&descending=false', (b) =>
    b.rows.length === 5 && b.total > 5 && sorted(names(b)) ? `5 rows of ${b.total}, by name` : `FAIL rows ${b.rows.length} total ${b.total} ${names(b)}`);
await read('books, name descending', '/api/refdata/books?offset=0&limit=5&search=&sort=name&descending=true', (b) =>
    sorted([...names(b)].reverse()) ? `5 rows, by name descending` : `FAIL ${names(b)}`);
await read('books, a search', '/api/refdata/books?offset=0&limit=50&search=bond&sort=name&descending=false', (b) =>
    b.total > 0 && names(b).every((n) => /bond/i.test(n)) ? `${b.total} rows, each names bond` : `FAIL total ${b.total} ${names(b)}`);
await read('books, a search that matches nothing', '/api/refdata/books?offset=0&limit=50&search=zzzzqq&sort=name&descending=false', (b) =>
    b.total === 0 ? '0 rows' : `FAIL total ${b.total}`);
await read('books, status Active', '/api/refdata/books?offset=0&limit=200&search=&sort=name&descending=false&f.book_status=Active', (b) =>
    b.total > 0 && b.rows.every((r) => r.book_status === 'Active') ? `${b.total} rows, each Active` : `FAIL total ${b.total}`);
await read('books, status Closed', '/api/refdata/books?offset=0&limit=200&search=&sort=name&descending=false&f.book_status=Closed', (b) =>
    b.rows.every((r) => r.book_status === 'Closed') ? `${b.total} rows, each Closed` : `FAIL`);
const book = page1?.rows?.[0];
if (book) {
    await read('one book by key', `/api/refdata/books/key/${book.id}`, (b) => JSON.stringify(b).includes(book.name) ? `the book ${book.name}` : `FAIL ${JSON.stringify(b).slice(0, 200)}`);
    await read('the books under a portfolio', `/api/refdata/books/by/${book.parent_portfolio_id}`, (b) =>
        b.rows.length > 0 && b.rows.every((r) => r.parent_portfolio_id === book.parent_portfolio_id) ? `${b.rows.length} rows, each under the portfolio` : `FAIL ${b.rows.length}`);
    await read('one portfolio by key', `/api/refdata/portfolios/key/${book.parent_portfolio_id}`, (b) => JSON.stringify(b).includes(book.parent_portfolio_id) ? 'the portfolio of that book' : `FAIL ${JSON.stringify(b).slice(0, 200)}`);
}
await read('a page of portfolios', '/api/refdata/portfolios?offset=0&limit=5&search=&sort=name&descending=false', (b) =>
    b.rows.length > 0 && sorted(names(b)) ? `${b.rows.length} rows of ${b.total}, by name` : `FAIL ${names(b)}`);
await read('portfolios, a search', '/api/refdata/portfolios?offset=0&limit=50&search=rates&sort=name&descending=false', (b) =>
    names(b).every((n) => /rates/i.test(n)) ? `${b.total} rows, each names rates` : `FAIL ${names(b)}`);
await read('portfolios, status Active', '/api/refdata/portfolios?offset=0&limit=200&search=&sort=name&descending=false&f.status=Active', (b) =>
    b.total > 0 && b.rows.every((r) => r.status === 'Active') ? `${b.total} rows, each Active` : `FAIL total ${b.total}`);
console.log(`failures: ${failures}`);
await browser.close();
process.exit(failures === 0 ? 0 : 1);
