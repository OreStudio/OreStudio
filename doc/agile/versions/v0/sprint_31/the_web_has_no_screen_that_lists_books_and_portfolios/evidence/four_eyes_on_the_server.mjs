import { createRequire } from 'node:module';
import { randomUUID } from 'node:crypto';
import path from 'node:path';
const repo = process.argv[2];
const { chromium } = createRequire(path.join(repo, 'projects/ores.web/package.json'))('playwright');
const browser = await chromium.launch();
const signIn = async (username) => {
    const page = await (await browser.newContext({ baseURL: 'http://localhost:20801' })).newPage();
    await page.goto('/sign-in');
    await page.locator('input[autocomplete="username"]').fill(`${username}@acme_corporation`);
    await page.locator('input[autocomplete="current-password"]').fill('Secure-Password-123');
    await page.locator('input[autocomplete="current-password"]').press('Enter');
    const chooser = page.getByRole('heading', { name: 'Choose a party' });
    const account = page.getByRole('button', { name: 'Your account' });
    await chooser.or(account).first().waitFor();
    if (await chooser.isVisible()) await page.getByRole('main').getByRole('button').filter({ hasText: 'ACME Corporation UK plc' }).click();
    await account.waitFor();
    return page;
};
const call = (page, method, address, body) => page.evaluate(async ([m, a, b]) => {
    const r = await fetch(a, { method: m, credentials: 'include', headers: b ? { 'content-type': 'application/json', 'x-ores-request': '1' } : { 'x-ores-request': '1' }, body: b ? JSON.stringify(b) : undefined });
    const text = await r.text();
    let json = null;
    try { json = JSON.parse(text); } catch { json = null; }
    return { status: r.status, json, text: text.slice(0, 300) };
}, [method, address, body]);
let failures = 0;
const say = (ok, label, detail) => {
    if (!ok) failures += 1;
    console.log(`${ok ? 'PASS' : 'FAIL'} | ${label} | ${detail}`);
};
const maker = await signIn('tenant_admin');
const decider = await signIn('leanne.shaw');
const find = async (name) => (await call(maker, 'GET', `/api/refdata/portfolios?offset=0&limit=50&search=${encodeURIComponent(name)}&sort=name&descending=false`)).json?.rows ?? [];
const waitFor = async (name, present) => {
    for (let i = 0; i < 60; i += 1) {
        const rows = await find(name);
        if ((rows.length > 0) === present) return rows;
        await new Promise((r) => setTimeout(r, 1000));
    }
    return null;
};
const lineOf = (p, operation, baseVersion) => ({
    operation, entityId: p.id, baseVersion, partyId: p.party_id, name: p.name, description: p.description ?? '',
    parentPortfolioId: p.parent_portfolio_id ?? null, ownerUnitId: p.owner_unit_id ?? null, purposeType: p.purpose_type,
    aggregationCcy: p.aggregation_ccy, isVirtual: p.is_virtual ?? false, status: p.status, sandboxId: p.sandbox_id ?? null });
const decide = async (requestId, label) => {
    const queue = await call(decider, 'GET', '/api/requests?offset=0&limit=100');
    console.log(`NOTE | ${label}: the decider's queue answers status ${queue.status} ${queue.status === 200 ? '' : queue.text}`);
    const mine = await call(maker, 'GET', '/api/me/requests?offset=0&limit=100');
    const item = (mine.json?.items ?? []).find((r) => r.id === requestId);
    say(item?.stateCode === 'waiting', `${label}: the maker sees the request waiting`, item ? `version ${item.version}, state ${item.stateCode}` : `status ${mine.status} ${mine.text}`);
    const version = item?.version ?? 0;
    const own = await call(maker, 'POST', `/api/requests/${requestId}/decision`, { version, comment: 'My own request', decisionCode: 'approve', partCode: 'operations' });
    say(own.status >= 400 && own.json?.code !== 'invalid-request', `${label}: the maker cannot approve their own request`, `status ${own.status}: ${own.text}`);
    const done = await call(decider, 'POST', `/api/requests/${requestId}/decision`, { version, comment: 'Checked', decisionCode: 'approve', partCode: 'operations' });
    say(done.status === 204, `${label}: a second person approves`, `status ${done.status} ${done.text}`);
};

const page1 = await call(maker, 'GET', '/api/refdata/portfolios?offset=0&limit=200&search=&sort=name&descending=false');
const all = page1.json?.rows ?? [];
const parent = all.find((p) => all.some((c) => c.parent_portfolio_id === p.id));
say(Boolean(parent), 'a portfolio that holds a portfolio is found', parent ? parent.name : `rows ${all.length}`);
const name = `Four eyes evidence ${Date.now()}`;
const created = { id: randomUUID(), party_id: parent.party_id, name, description: 'Written by the slice 2 evidence script', parent_portfolio_id: parent.id,
    owner_unit_id: null, purpose_type: parent.purpose_type, aggregation_ccy: parent.aggregation_ccy, is_virtual: false, status: 'Active', sandbox_id: null };

const preview = await call(maker, 'POST', '/api/portfolio-changes/preview', { lines: [lineOf(created, 'put', 0)] });
say(preview.status === 200 && preview.json?.lines?.[0]?.refusal === '' && String(preview.json?.partCodes) === 'operations',
    'a preview of a new portfolio names operations and writes nothing', `status ${preview.status} parts ${preview.json?.partCodes} refusal "${preview.json?.lines?.[0]?.refusal}" ${preview.json ? '' : preview.text}`);
say((await find(name)).length === 0, 'the portfolio is not there after the preview', name);

const raise = await call(maker, 'POST', '/api/portfolio-changes', { reason: 'Open a portfolio for the evidence', lines: [lineOf(created, 'put', 0)] });
const requestId = raise.json?.requestId;
say(raise.status === 200 && Boolean(requestId), 'a raise answers a request', `status ${raise.status} request ${requestId} ${raise.json?.refusalMessage ?? raise.text}`);
say((await find(name)).length === 0, 'the portfolio is not there while the request waits', name);
const changes = await call(decider, 'GET', `/api/requests/${requestId}/changes`);
say(changes.status === 200 && JSON.stringify(changes.json).includes(name), 'the decider reads the proposed line', `status ${changes.status} ${changes.text.slice(0, 120)}`);
const checks = await call(decider, 'GET', `/api/requests/${requestId}/checks`);
say(checks.status === 200, 'the decider reads the checks', `status ${checks.status} ${checks.text.slice(0, 160)}`);
await decide(requestId, 'put');
const live = await waitFor(name, true);
say(Boolean(live), 'the portfolio is there after the approval', live ? `version ${live[0].version}, modified by ${live[0].modified_by}` : 'not found in 60 s');

const refusedParent = await call(maker, 'POST', '/api/portfolio-changes/preview', { lines: [lineOf(parent, 'delete', parent.version)] });
say(/holds/.test(refusedParent.json?.lines?.[0]?.refusal ?? ''), 'a removal of a portfolio that holds something is refused', `"${refusedParent.json?.lines?.[0]?.refusal}" ${refusedParent.json ? '' : refusedParent.text}`);

if (live) {
    const removal = await call(maker, 'POST', '/api/portfolio-changes', { reason: 'Remove the evidence portfolio', lines: [lineOf(live[0], 'delete', live[0].version)] });
    say(Boolean(removal.json?.requestId), 'a removal of an empty portfolio raises a request', `status ${removal.status} parts ${removal.json?.partCodes} ${removal.json?.refusalMessage ?? removal.text}`);
    if (removal.json?.requestId) {
        await decide(removal.json.requestId, 'delete');
        say(Boolean(await waitFor(name, false)), 'the portfolio is gone after the approval', name);
    }
}

const directName = `${name} direct`;
const direct = await call(maker, 'PUT', '/api/books/portfolios', { intent: { reason_code: 'system.update', commentary: 'A direct write' }, write: { ...created, id: randomUUID(), name: directName } });
say((await find(directName)).length === 0, 'the direct write wrote nothing', directName);
say(direct.json?.result?.code === 'approval_required', 'a direct write of a portfolio is refused', `status ${direct.status}: ${direct.text.slice(0, 160)}`);

const books = (await call(maker, 'GET', '/api/refdata/books?offset=0&limit=200&search=&sort=name&descending=false')).json?.rows ?? [];
const bookLine = (b, operation, over = {}) => ({
    operation, entityId: b.id, baseVersion: b.version, partyId: b.party_id, name: b.name, description: b.description ?? '',
    parentPortfolioId: b.parent_portfolio_id, ownerUnitId: b.owner_unit_id ?? null, functionalCurrency: b.functional_currency,
    glAccountRef: b.gl_account_ref ?? '', costCenter: b.cost_center ?? '', bookStatus: b.book_status, regulatoryBookType: b.regulatory_book_type,
    bookPurposeType: b.book_purpose_type, ledgerFeedType: b.ledger_feed_type, isSweepable: b.is_sweepable ?? false,
    restrictsProductTypes: b.restricts_product_types ?? false, ratesCentreCode: b.rates_centre_code ?? '', sandboxId: b.sandbox_id ?? null, ...over });
const removals = await call(maker, 'POST', '/api/book-changes/preview', { lines: books.map((b) => bookLine(b, 'delete')) });
const held = (removals.json?.lines ?? []).filter((l) => /holds trades/.test(l.refusal));
const free = (removals.json?.lines ?? []).filter((l) => l.refusal === '');
say(held.length > 0, 'a removal of a book that holds trades is refused', `${held.length} of ${books.length} books refused: "${held[0]?.refusal ?? removals.text}"; ${free.length} may go`);
say(String(removals.json?.partCodes) === 'operations', 'a removal of a book asks operations', `parts ${removals.json?.partCodes}`);

const bookOf = async (id) => (await call(maker, 'GET', `/api/refdata/books?offset=0&limit=200&search=&sort=name&descending=false`)).json?.rows?.find((b) => b.id === id);
const moveStatus = async (label, to) => {
    const b = await bookOf(books[0].id);
    const raised = await call(maker, 'POST', '/api/book-changes', { reason: `Evidence: ${label}`, lines: [bookLine(b, 'put', { bookStatus: to })] });
    say(Boolean(raised.json?.requestId) && String(raised.json?.partCodes) === 'operations', `book, ${label}: a raise answers a request for operations`, `status ${raised.status} parts ${raised.json?.partCodes} ${raised.json?.refusalMessage ?? ''}${raised.json?.lines?.[0]?.refusal ?? raised.text}`);
    if (!raised.json?.requestId) return;
    await decide(raised.json.requestId, `book, ${label}`);
    let now = null;
    for (let i = 0; i < 60; i += 1) {
        now = await bookOf(b.id);
        if (now?.book_status === to) break;
        await new Promise((r) => setTimeout(r, 1000));
    }
    say(now?.book_status === to, `book, ${label}: the book has the status after the approval`, `${b.name}: ${b.book_status} to ${now?.book_status}, version ${b.version} to ${now?.version}`);
    const only = (await call(maker, 'GET', `/api/refdata/books?offset=0&limit=200&search=&sort=name&descending=false&f.book_status=${to}`)).json?.rows ?? [];
    const others = (await call(maker, 'GET', `/api/refdata/books?offset=0&limit=200&search=&sort=name&descending=false&f.book_status=${b.book_status}`)).json?.rows ?? [];
    say(only.some((r) => r.id === b.id) && only.every((r) => r.book_status === to) && !others.some((r) => r.id === b.id),
        `book, ${label}: the status filter holds the book under ${to} and not under ${b.book_status}`, `${only.length} rows are ${to}, ${others.length} rows are ${b.book_status}`);
};
if (books.length > 0) {
    const was = books[0].book_status;
    await moveStatus('change the status', was === 'Active' ? 'Frozen' : 'Active');
    await moveStatus('restore the status', was);
}

console.log(`failures: ${failures}`);
await browser.close();
process.exit(failures === 0 ? 0 : 1);
