import { createRequire } from 'node:module';
import path from 'node:path';
const repo = process.argv[2];
const { chromium } = createRequire(path.join(repo, 'projects/ores.web/package.json'))('playwright');
const browser = await chromium.launch();
const signIn = async (username) => {
    const context = await browser.newContext({
        baseURL: 'http://localhost:20801',
        viewport: { width: 1400, height: 1000 },
    });
    const page = await context.newPage();
    await page.goto('/sign-in');
    await page.locator('input[autocomplete="username"]').fill(`${username}@acme_corporation`);
    await page.locator('input[autocomplete="current-password"]').fill('Secure-Password-123');
    await page.locator('input[autocomplete="current-password"]').press('Enter');
    const chooser = page.getByRole('heading', { name: 'Choose a party' });
    const account = page.getByRole('button', { name: 'Your account' });
    await chooser.or(account).first().waitFor();
    if (await chooser.isVisible()) {
        await page
            .getByRole('main')
            .getByRole('button')
            .filter({ hasText: 'ACME Corporation UK plc' })
            .click();
    }
    await account.waitFor();
    return page;
};
const call = (page, method, address, body) =>
    page.evaluate(
        async ([m, a, b]) => {
            const r = await fetch(a, {
                method: m,
                credentials: 'include',
                headers: b
                    ? { 'content-type': 'application/json', 'x-ores-request': '1' }
                    : { 'x-ores-request': '1' },
                body: b ? JSON.stringify(b) : undefined,
            });
            const text = await r.text();
            let json = null;
            try {
                json = JSON.parse(text);
            } catch {
                json = null;
            }
            return { status: r.status, json, text: text.slice(0, 300) };
        },
        [method, address, body],
    );
let failures = 0;
const say = (ok, label, detail = '') => {
    if (!ok) failures += 1;
    console.log(`${ok ? 'PASS' : 'FAIL'} | ${label} | ${detail}`);
};
const ok = (answer) => answer.status >= 200 && answer.status < 300;
const words = async (locator) => (await locator.innerText()).replace(/\s+/g, ' ').trim();
const maker = await signIn('tenant_admin');
const decider = await signIn('leanne.shaw');
const main = maker.getByRole('main');
const dialog = maker.getByRole('dialog');

const openBook = async (name) => {
    await maker.goto('/refdata/books');
    await maker.getByRole('searchbox').fill(name);
    await maker.locator('table tbody tr').filter({ hasText: name }).first().getByRole('cell').first().click();
    await maker.getByRole('heading', { level: 1, name }).waitFor();
};
const propose = async () => {
    await dialog.getByRole('button', { name: 'Propose', exact: true }).click();
    await dialog.waitFor({ state: 'detached', timeout: 15000 }).catch(() => undefined);
};
const requestIdOnPage = async () => {
    const link = main.locator('a[href^="/requests/"]').first();
    await link.waitFor({ timeout: 10000 });
    return (await link.getAttribute('href')).split('/').pop();
};
const approve = async (requestId) => {
    const view = await call(decider, 'GET', `/api/requests/${requestId}`);
    const parts = (view.json?.parts ?? []).filter((part) => part.stateCode === 'waiting' || part.decidedBy === '');
    let last = { status: 0, text: 'no part waits' };
    for (const part of parts.length > 0 ? parts : [{ code: 'operations' }]) {
        const now = await call(decider, 'GET', `/api/requests/${requestId}`);
        last = await call(decider, 'POST', `/api/requests/${requestId}/decision`, {
            version: now.json?.version,
            comment: 'Checked',
            decisionCode: 'approve',
            partCode: part.code,
        });
    }
    return last;
};
const fieldOf = async (label) =>
    words(main.locator('dt', { hasText: new RegExp(`^${label}$`) }).first().locator('xpath=following-sibling::dd[1]'));
const waitForField = async (label, wanted) => {
    for (let i = 0; i < 40; i += 1) {
        await maker.reload();
        await maker.getByRole('heading', { level: 1 }).waitFor();
        const now = await fieldOf(label).catch(() => '');
        if (now.includes(wanted)) return now;
        await maker.waitForTimeout(1000);
    }
    return fieldOf(label).catch(() => '');
};

const BOOK = 'Cable Spot Forward';
await openBook(BOOK);
say((await words(maker.getByText(/^(Editable|Read only)$/).first())) === 'Editable', 'the page of a book reads Editable for a person who may propose');

await maker.getByRole('button', { name: 'Edit', exact: true }).click();
await dialog.waitFor();
const dialogWords = await words(dialog);
say(dialogWords.includes('nothing changes until another person approves it'), 'ES-PROPOSE-01: the Edit dialog says nothing changes until another person approves', dialogWords.slice(-220));
say((await dialog.getByRole('button', { name: 'Propose', exact: true }).count()) === 1 && (await dialog.getByRole('button', { name: 'Save', exact: true }).count()) === 0, 'ES-PROPOSE-01: the control says Propose and not Save');
const description = `Cable spot and forward ${Date.now() % 100000}`;
await dialog.getByLabel('Description').fill(description);
await propose();
say((await words(main)).includes('needed no approval and is written'), 'a change of the description alone needs no request and is written at once', (await words(main)).slice(0, 0));
say((await waitForField('Description', description)).includes(description), 'the description is the one written');

await maker.getByRole('button', { name: 'Edit', exact: true }).click();
await dialog.waitFor();
await dialog.getByLabel('Status').selectOption({ value: 'Frozen' });
await propose();
const raisedWords = await words(main);
say(raisedWords.includes('Your proposal is raised'), 'ES-PROPOSE-02: a change of the status raises a request and the page says so', raisedWords.slice(0, 0));
const statusRequest = await requestIdOnPage();
say((await fieldOf('Status')).includes('Active'), 'the book stands as it was while the request waits', await fieldOf('Status'));

await maker.goto(`/requests/${statusRequest}`);
await maker.getByRole('heading', { level: 1 }).waitFor();
await maker.waitForTimeout(1500);
const requestWords = await words(main);
say(requestWords.includes(BOOK), 'ES-PROPOSE-02: the proposer opens the request and it names the book', requestWords.slice(0, 260));
await decider.goto(`/requests/${statusRequest}`);
await decider.getByRole('heading', { level: 1 }).waitFor();
await decider.waitForTimeout(1500);
const deciderWords = await words(decider.getByRole('main'));
say(deciderWords.includes(BOOK) && /tenant_admin|Tenant Admin/.test(deciderWords), 'ES-PROPOSE-03: the decider sees the request in the web, with who proposed it and what changes', deciderWords.slice(0, 260));
say(deciderWords.includes('Frozen'), 'ES-PROPOSE-03: the request shows the value the change would set', '');
const own = await call(maker, 'POST', `/api/requests/${statusRequest}/decision`, { version: (await call(maker, 'GET', `/api/requests/${statusRequest}`)).json?.version, comment: 'My own', decisionCode: 'approve', partCode: 'operations' });
say(!ok(own), 'the proposer cannot approve their own request', `status ${own.status} ${own.text.slice(0, 120)}`);
const decided = await approve(statusRequest);
say(ok(decided), 'the second person approves the request', `status ${decided.status} ${decided.text.slice(0, 120)}`);

await openBook(BOOK);
say((await waitForField('Status', 'Frozen')).includes('Frozen'), 'the book changes once the request is approved', await fieldOf('Status'));
await maker.getByRole('tab', { name: 'History' }).click();
await maker.getByRole('button', { name: /system activity/ }).waitFor();
await maker.getByText(/Proposed by/).first().waitFor({ timeout: 15000 }).catch(() => undefined);
const historyWords = await words(main);
const named = /Proposed by ([^,.]+), approved by ([^.]+)\./.exec(historyWords);
say(named !== null && /tenant_admin|Tenant Admin/.test(named[1]) && /leanne|Leanne/.test(named[2]), 'ES-PROPOSE-05: the history of the book names the proposer and the decider', named === null ? historyWords.slice(0, 300) : named[0]);
say((await main.locator(`a[href="/requests/${statusRequest}"]`).count()) > 0, 'ES-PROPOSE-05: the history leads to the request');

await maker.getByRole('tab', { name: 'Details' }).click();
await maker.getByRole('button', { name: 'Edit', exact: true }).click();
await dialog.waitFor();
await dialog.getByLabel('Status').selectOption({ value: 'Active' });
await propose();
const restore = await requestIdOnPage();
say(ok(await approve(restore)), 'the status is proposed back to Active and approved');
say((await waitForField('Status', 'Active')).includes('Active'), 'the book is Active again');

const PORTFOLIO = `Web drive ${Date.now() % 100000}`;
await maker.goto('/refdata/portfolios');
await maker.getByRole('button', { name: /^Add portfolio/ }).click();
await dialog.waitFor();
await dialog.getByLabel('Name').fill(PORTFOLIO);
const pick = async (label, wanted) => {
    const field = dialog.locator('label').filter({ hasText: new RegExp(`^${label}`) }).locator('select, button').first();
    const tag = await field.evaluate((element) => element.tagName);
    if (tag === 'SELECT') {
        const options = await field.locator('option').allInnerTexts();
        const option = options.find((text) => text.includes(wanted)) ?? options.find((text) => text.trim() !== '');
        await field.selectOption({ label: option });
        return;
    }
    await field.click();
    await maker.getByRole('listbox', { name: label }).getByRole('option').filter({ hasText: wanted }).first().click();
};
await pick('Parent portfolio', 'Global Portfolio');
await pick('Purpose', 'Risk');
await pick('Aggregation currency', 'GBP');
await dialog.getByLabel('Status').fill('Active');
await pick('Virtual', 'No');
await propose();
const addWords = (await dialog.count()) > 0 ? await words(dialog) : await words(main);
say(addWords.includes('Your proposal is raised'), 'Add portfolio raises a request', addWords.slice(-260));
const addRequest = await requestIdOnPage();
say(ok(await approve(addRequest)), 'the second person approves the new portfolio');
const find = async () => (await call(maker, 'GET', `/api/refdata/portfolios?offset=0&limit=50&search=${encodeURIComponent(PORTFOLIO)}&sort=name&descending=false`)).json?.rows ?? [];
let made = [];
for (let i = 0; i < 40 && made.length === 0; i += 1) {
    made = await find();
    if (made.length === 0) await maker.waitForTimeout(1000);
}
say(made.length === 1, 'the portfolio is there once the request is approved', `${made.length} row(s)`);

if (made.length === 1) {
    await maker.goto(`/refdata/portfolios/${made[0].id}`);
    await maker.getByRole('heading', { level: 1, name: PORTFOLIO }).waitFor();
    await maker.getByRole('button', { name: 'Delete', exact: true }).click();
    await dialog.waitFor();
    say((await words(dialog)).includes('cannot be removed'), 'the Delete dialog says what cannot be removed');
    await propose();
    const removal = await requestIdOnPage();
    say(ok(await approve(removal)), 'Delete raises a request and the second person approves it');
    let left = made;
    for (let i = 0; i < 40 && left.length > 0; i += 1) {
        left = await find();
        if (left.length > 0) await maker.waitForTimeout(1000);
    }
    say(left.length === 0, 'the portfolio is gone once the removal is approved', `${left.length} row(s)`);
}

await maker.goto('/refdata/portfolios');
await maker.getByRole('searchbox').fill('Cable and Sterling');
await maker.locator('table tbody tr').filter({ hasText: 'Cable and Sterling Portfolio' }).first().getByRole('cell').first().click();
await maker.getByRole('heading', { level: 1, name: 'Cable and Sterling Portfolio' }).waitFor();
await maker.getByRole('button', { name: 'Delete', exact: true }).click();
await dialog.waitFor();
await dialog.getByRole('button', { name: 'Propose', exact: true }).click();
await maker.waitForTimeout(2500);
const refusal = (await dialog.count()) > 0 ? await words(dialog) : '';
say(/holds|empty/i.test(refusal.slice(-300)) && (await dialog.count()) > 0, 'a portfolio that holds books is refused in the dialog, and nothing is raised', refusal.slice(-200));

console.log(failures === 0 ? 'ALL PASS' : `${failures} FAILED`);
await browser.close();
process.exit(failures === 0 ? 0 : 1);
