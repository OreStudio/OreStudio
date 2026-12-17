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
const mode = process.argv[3];
const maker = await signIn('tenant_admin');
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
const requestOf = async (requestId) => ((await call(maker, 'GET', '/api/me/requests?offset=0&limit=100')).json?.items ?? []).find((r) => r.id === requestId);

const stated = await call(maker, 'GET', '/api/approvals-mode');
console.log(`NOTE | the approvals mode the server states: ${stated.text}`);
const all = (await call(maker, 'GET', '/api/refdata/portfolios?offset=0&limit=200&search=&sort=name&descending=false')).json?.rows ?? [];
const parent = all.find((p) => all.some((c) => c.parent_portfolio_id === p.id));
const name = `Approvals mode evidence ${mode} ${Date.now()}`;
const created = { id: randomUUID(), party_id: parent.party_id, name, description: 'Written by the approvals mode evidence script', parent_portfolio_id: parent.id,
    owner_unit_id: null, purpose_type: parent.purpose_type, aggregation_ccy: parent.aggregation_ccy, is_virtual: false, status: 'Active', sandbox_id: null };
const raise = await call(maker, 'POST', '/api/portfolio-changes', { reason: 'Open a portfolio for the evidence', lines: [lineOf(created, 'put', 0)] });
const requestId = raise.json?.requestId;
say(raise.status === 200 && Boolean(requestId), 'a raise of a portfolio change answers a request', `status ${raise.status} request ${requestId} ${raise.json?.refusalMessage ?? raise.text}`);
const first = await requestOf(requestId);

if (mode === 'auto') {
    say(first?.autoApprovalCode === 'tenant' && first?.stateCode !== 'waiting', 'the request is approved by the tenant\'s mode on the raise', `state ${first?.stateCode}, rule "${first?.autoApprovalCode}"`);
    const live = await waitFor(name, true);
    say(Boolean(live), 'the portfolio is there with no second person', live ? `version ${live[0].version}` : 'not found in 60 s');
    if (live) {
        const removal = await call(maker, 'POST', '/api/portfolio-changes', { reason: 'Remove the evidence portfolio', lines: [lineOf(live[0], 'delete', live[0].version)] });
        say(Boolean(removal.json?.requestId), 'a removal raises a request', `status ${removal.status} ${removal.json?.refusalMessage ?? removal.text}`);
        say(Boolean(await waitFor(name, false)), 'the portfolio is gone with no second person', name);
    }
    const direct = await call(maker, 'PUT', '/api/books/portfolios', { intent: { reason_code: 'system.update', commentary: 'A direct write' }, write: { ...created, id: randomUUID(), name: `${name} direct` } });
    say(direct.json?.result?.code === 'approval_required' && (await find(`${name} direct`)).length === 0, 'a direct write is still refused, so every change leaves a request', `status ${direct.status}: ${direct.text.slice(0, 120)}`);

    const books = (await call(maker, 'GET', '/api/refdata/books?offset=0&limit=200&search=&sort=name&descending=false')).json?.rows ?? [];
    const book = books.find((b) => b.book_status === 'Active');
    const bookLine = (b, over = {}) => ({
        operation: 'put', entityId: b.id, baseVersion: b.version, partyId: b.party_id, name: b.name, description: b.description ?? '',
        parentPortfolioId: b.parent_portfolio_id, ownerUnitId: b.owner_unit_id ?? null, functionalCurrency: b.functional_currency,
        glAccountRef: b.gl_account_ref ?? '', costCenter: b.cost_center ?? '', bookStatus: b.book_status, regulatoryBookType: b.regulatory_book_type,
        bookPurposeType: b.book_purpose_type, ledgerFeedType: b.ledger_feed_type, isSweepable: b.is_sweepable ?? false,
        restrictsProductTypes: b.restricts_product_types ?? false, ratesCentreCode: b.rates_centre_code ?? '', sandboxId: b.sandbox_id ?? null, ...over });
    const bookNow = async () => ((await call(maker, 'GET', `/api/refdata/books?offset=0&limit=50&search=${encodeURIComponent(book.name)}&sort=name&descending=false&status=`)).json?.rows ?? []).find((b) => b.id === book.id);
    const bookWait = async (status) => {
        for (let i = 0; i < 60; i += 1) {
            const b = await bookNow();
            if (b?.book_status === status) return b;
            await new Promise((r) => setTimeout(r, 1000));
        }
        return null;
    };
    const freeze = await call(maker, 'POST', '/api/book-changes', { reason: 'Freeze the book for the evidence', lines: [bookLine(book, { bookStatus: 'Frozen' })] });
    say(Boolean(freeze.json?.requestId), 'a status change of a book raises a request', `status ${freeze.status} ${freeze.json?.refusalMessage ?? freeze.text}`);
    const frozen = await bookWait('Frozen');
    say(Boolean(frozen), 'the book is Frozen with no second person', frozen ? `${book.name}, version ${frozen.version}` : 'not Frozen in 60 s');
    if (frozen) {
        await call(maker, 'POST', '/api/book-changes', { reason: 'Restore the book after the evidence', lines: [bookLine(frozen, { bookStatus: 'Active' })] });
        say(Boolean(await bookWait('Active')), 'the book is Active again', book.name);
    }
} else {
    say(first?.stateCode === 'waiting' && !first?.autoApprovalCode, 'the request waits for a person', `state ${first?.stateCode}, rule "${first?.autoApprovalCode}"`);
    await new Promise((r) => setTimeout(r, 5000));
    say((await find(name)).length === 0, 'the portfolio is not there while the request waits', name);
    const withdrawn = await call(maker, 'DELETE', `/api/me/requests/${requestId}`, { version: first?.version ?? 0, comment: 'Evidence only' });
    say(withdrawn.status < 300, 'the maker withdraws the request', `status ${withdrawn.status} ${withdrawn.text}`);
}
console.log(`failures: ${failures}`);
await browser.close();
process.exit(failures ? 1 : 0);
