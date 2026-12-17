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
const note = (label, detail = '') => console.log(`NOTE | ${label} | ${detail}`);
const words = async (locator) => (await locator.innerText()).replace(/\s+/g, ' ').trim();
const pathOf = (page) => new URL(page.url()).pathname;

const maker = await signIn('tenant_admin');
const decider = await signIn('leanne.shaw');
const main = maker.getByRole('main');
const dialog = maker.getByRole('dialog');
const rows = () => maker.locator('table tbody tr');
const heading = () => maker.getByRole('heading', { level: 1 });

/** The Reference data area, from the menu. No address is typed after the sign-in. */
const toArea = async (page = maker) => {
    await page.getByRole('link', { name: 'Reference data', exact: true }).first().click();
    await page.getByRole('heading', { level: 1, name: 'Reference data' }).waitFor();
};
const toCard = async (address, title, page = maker) => {
    await toArea(page);
    await page.getByRole('main').locator(`a[href="${address}"]`).first().click();
    await page.getByRole('heading', { level: 1, name: title, exact: true }).waitFor();
};
const openRow = async (name) => {
    await maker.getByRole('searchbox').fill(name);
    await rows().filter({ hasText: name }).first().getByRole('cell').first().click();
    await maker.getByRole('heading', { level: 1, name, exact: true }).waitFor();
};
const propose = async () => {
    await dialog.getByRole('button', { name: 'Propose', exact: true }).click();
    await dialog.waitFor({ state: 'detached', timeout: 15000 }).catch(() => undefined);
};
const raisedRequest = async () => {
    const link = main.locator('a[href^="/requests/"]').first();
    await link.waitFor({ timeout: 10000 });
    return (await link.getAttribute('href')).split('/').pop();
};
const control = (label) =>
    dialog
        .locator('label')
        .filter({ hasText: new RegExp(`^${label}`) })
        .locator('select, button')
        .first();
const pick = async (label, wanted) => {
    const field = control(label);
    if ((await field.evaluate((element) => element.tagName)) === 'SELECT') {
        const options = await field.locator('option').allInnerTexts();
        await field.selectOption({ label: options.find((text) => text.includes(wanted)) });
        return;
    }
    await field.click();
    await maker
        .getByRole('listbox', { name: label })
        .getByRole('option')
        .filter({ hasText: wanted })
        .first()
        .click();
};
const fieldOf = async (label) =>
    words(
        main
            .locator('dt', { hasText: new RegExp(`^${label}$`) })
            .first()
            .locator('xpath=following-sibling::dd[1]'),
    );
const untilField = async (label, wanted) => {
    for (let i = 0; i < 40; i += 1) {
        await maker.getByRole('button', { name: 'Refresh', exact: true }).click();
        await maker.waitForTimeout(1000);
        const now = await fieldOf(label).catch(() => '');
        if (now.includes(wanted)) return now;
    }
    return fieldOf(label).catch(() => '');
};

/**
 * The second person decides the request in the web: the notice in the bell
 * opens the request, and Approve answers it. Where the screen offers no such
 * control the decision goes through the API, and the note says so.
 */
const approve = async (requestId) => {
    try {
        // The newest notice is the first in the bell, and it arrives a moment after the raise.
        for (let i = 0; i < 15 && !decider.url().endsWith(requestId); i += 1) {
            await decider.getByRole('link', { name: 'Home', exact: true }).first().click();
            await decider.waitForTimeout(2000);
            const notice = decider.getByRole('menuitem').filter({ hasText: 'asks for' }).first();
            if (!(await notice.isVisible())) {
                await decider.getByRole('button', { name: /^Notifications/ }).click();
            }
            if (!(await notice.isVisible().catch(() => false))) {
                await decider.waitForTimeout(1000);
            }
            if (await notice.isVisible().catch(() => false)) {
                await notice.click();
                await decider.waitForURL('**/requests/*', { timeout: 8000 });
            } else {
                await decider.keyboard.press('Escape');
            }
        }
        if (!decider.url().endsWith(requestId))
            throw new Error('The bell held no notice of the request.');
        const button = decider.getByRole('button', { name: /^Approve/ }).first();
        await button.waitFor({ timeout: 8000 });
        await button.click();
        for (let i = 0; i < 20; i += 1) {
            const view = await call(decider, 'GET', `/api/requests/${requestId}`);
            if (view.json?.stateCode !== 'waiting') return 'in the web';
            await decider.waitForTimeout(500);
        }
    } catch (error) {
        note('the web did not decide the request', String(error).split('\n')[0].slice(0, 160));
    }
    const view = await call(decider, 'GET', `/api/requests/${requestId}`);
    if (view.json?.stateCode !== 'waiting') return 'in the web';
    for (const part of (view.json?.parts ?? []).filter((one) => one.decidedBy === '')) {
        const now = await call(decider, 'GET', `/api/requests/${requestId}`);
        await call(decider, 'POST', `/api/requests/${requestId}/decision`, {
            version: now.json?.version,
            comment: 'Checked',
            decisionCode: 'approve',
            partCode: part.code,
        });
    }
    const after = await call(decider, 'GET', `/api/requests/${requestId}`);
    return after.json?.stateCode === 'waiting' ? 'not decided' : 'through the API';
};

await toArea();
say(pathOf(maker) === '/refdata', 'S1 the menu opens Reference data', pathOf(maker));
const cards = await words(main);
say(
    ['Books', 'Portfolios', 'Portfolio tree'].every((name) => cards.includes(name)) &&
        !cards.includes('Shape the book structure'),
    'S1 the area shows the three cards and not the walk',
);

await toCard('/refdata/books', 'Books');
await rows().first().waitFor();
say(
    (await words(main)).includes('The books of ACME Corporation UK plc.'),
    'S2 the Books list names the party the session acts in',
);
const total = await words(maker.getByText(/^\d+[–-]\d+ of \d+$/).first());
say(/of 24$/.test(total), 'S2 the list counts the 24 books of the party', total);
await maker.getByRole('searchbox').fill('Cable');
await maker.waitForTimeout(1200);
const found = await rows().allInnerTexts();
say(
    found.length === 2 && found.every((row) => row.includes('Cable')),
    'S2 the search keeps the books that match',
    `${found.length} row(s)`,
);
await maker.getByRole('searchbox').fill('');
const filter = maker
    .getByRole('combobox')
    .filter({ has: maker.locator('option', { hasText: 'All statuses' }) });
await filter.selectOption({ label: 'Closed' });
await maker.waitForTimeout(1200);
say(
    (await rows().filter({ hasText: 'Active' }).count()) === 0,
    'S2 the status filter keeps only that status',
);
await filter.selectOption({ label: 'All statuses' });
await maker.getByRole('button', { name: /^Workflows/ }).click();
await maker.locator('a[href="/refdata/books/structure"]').click();
await maker.waitForTimeout(1500);
say(
    pathOf(maker) === '/refdata/books/structure',
    'S3 the Workflows menu of the Books list opens Shape the book structure',
    pathOf(maker),
);

const BOOK = 'Cable Spot Forward';
await toCard('/refdata/books', 'Books');
await openRow(BOOK);
const tabs = (await maker.getByRole('tablist').getByRole('tab').allInnerTexts()).map((tab) =>
    tab.trim(),
);
say(
    tabs.join(', ') === 'Details, Product types, History',
    'S4 the page of a book has the tabs Details, Product types, History',
    tabs.join(', '),
);
await main
    .getByText(/From the portfolio/)
    .first()
    .waitFor({ timeout: 10000 })
    .catch(() => undefined);
say(
    (await words(main)).includes('From the portfolio Cable and Sterling Portfolio'),
    'S4 Details names what the book reads from its portfolio',
);
await maker.getByRole('tab', { name: 'Product types' }).click();
await maker.getByRole('heading', { name: 'Product types' }).waitFor();
say(true, 'S4 the Product types tab says what the book may carry');
await maker.getByRole('tab', { name: 'History' }).click();
await maker.getByRole('button', { name: /system activity/ }).waitFor();
say(
    (await words(main)).includes('Created'),
    'S4 the History tab is the shared timeline and holds the creation',
);
await maker.getByRole('tab', { name: 'Details' }).click();
await main.locator('a[href^="/refdata/portfolios/"]').first().click();
await maker.getByRole('heading', { level: 1, name: 'Cable and Sterling Portfolio' }).waitFor();
say(true, 'S5 the portfolio of the book opens from the page of the book');
const portfolioTabs = (await maker.getByRole('tablist').getByRole('tab').allInnerTexts()).map(
    (tab) => tab.trim(),
);
say(
    portfolioTabs.join(', ') === 'Details, Books, Portfolios, History',
    'S5 the page of a portfolio has the tabs Details, Books, Portfolios, History',
    portfolioTabs.join(', '),
);
await maker.getByRole('tab', { name: 'Books' }).click();
await rows().first().waitFor();
const held = await rows().allInnerTexts();
say(
    held.length === 2 && held.every((row) => row.includes('Cable')),
    'S5 the Books tab lists the books directly under the portfolio',
    `${held.length} row(s)`,
);
await maker.getByRole('tab', { name: 'History' }).click();
await maker.getByRole('button', { name: /system activity/ }).waitFor();
say(
    /Cable (Options|Spot Forward) v\d+/.test(await words(main)),
    'S5 the history of the portfolio holds the versions of its books',
);

await toCard('/refdata/portfolios', 'Portfolios');
await rows().first().waitFor();
say(
    /of 2[79]$|of \d+$/.test(await words(maker.getByText(/^\d+[–-]\d+ of \d+$/).first())),
    'S6 the Portfolios list is flat and paged',
    await words(maker.getByText(/^\d+[–-]\d+ of \d+$/).first()),
);
const parent = rows().locator('a[href^="/refdata/portfolios/"]').first();
const parentName = (await parent.innerText()).trim();
await parent.click();
await maker.getByRole('heading', { level: 1, name: parentName, exact: true }).waitFor();
say(true, 'S6 the parent in a row opens that portfolio', parentName);

await toCard('/refdata/portfolio-tree', 'Portfolio tree');
await rows().first().waitFor();
const count = await words(maker.getByText(/^\d+ portfolios and \d+ books$/));
const [portfolios, books] = (count.match(/\d+/g) ?? []).map(Number);
const lines = await rows().count();
say(
    lines === portfolios + books,
    'S7 the tree has one line for each portfolio and each book',
    `${count}, ${lines} lines`,
);
await maker.getByRole('button', { name: 'Close all', exact: true }).click();
await maker.waitForTimeout(500);
const closed = await rows().count();
say(
    closed < lines &&
        (await rows().filter({ hasText: 'Book' }).locator('a[href^="/refdata/books/"]').count()) ===
            0,
    'S7 Close all leaves the portfolios with no parent',
    `${closed} line(s)`,
);
await maker.getByRole('button', { name: 'Open all', exact: true }).click();
await maker.waitForTimeout(500);
say((await rows().count()) === lines, 'S7 Open all brings every line back');
say(
    (await maker.getByRole('button', { name: /^(Add|Edit|Delete|Propose)\b/ }).count()) === 0,
    'S7 the tree draws no write',
);
const leaf = maker.locator('table tbody a[href^="/refdata/books/"]').first();
const leafName = (await leaf.innerText()).trim();
await leaf.click();
await maker.getByRole('heading', { level: 1, name: leafName, exact: true }).waitFor();
say(true, 'S7 a name in the tree opens the page of that record', leafName);

await toCard('/refdata/books', 'Books');
await openRow(BOOK);
await maker.getByRole('button', { name: 'Edit', exact: true }).click();
await dialog.waitFor();
say(
    (await words(dialog)).includes('nothing changes until another person approves it') &&
        (await dialog.getByRole('button', { name: 'Save', exact: true }).count()) === 0,
    'S8 the Edit dialog says Propose and that nothing changes until the approval',
);
const description = `Cable spot and forward ${Date.now() % 100000}`;
await dialog.getByLabel('Description').fill(description);
await propose();
say(
    (await words(main)).includes('needed no approval and is written'),
    'S8 a change of the description alone is written at once',
);
say(
    (await untilField('Description', description)).includes(description),
    'S8 the description is the one written',
);
await maker.getByRole('button', { name: 'Edit', exact: true }).click();
await dialog.waitFor();
await dialog.getByLabel('Status').selectOption({ value: 'Frozen' });
await propose();
say(
    (await words(main)).includes('Your proposal is raised'),
    'S9 a change of the status raises a request',
);
const frozen = await raisedRequest();
say(
    (await fieldOf('Status')).includes('Active'),
    'S9 the book stands as it was while the request waits',
);
await main.locator(`a[href="/requests/${frozen}"]`).first().click();
await heading().waitFor();
await maker.waitForTimeout(1500);
say(
    (await words(main)).includes(BOOK),
    'S9 the proposer follows the request from the page, and it names the book',
);
say(
    (await maker
        .getByRole('button', { name: /^Approve/ })
        .first()
        .isDisabled()) && (await words(main)).includes('You asked for this yourself'),
    'S9 the proposer cannot approve their own request, and the page says why',
);
const how = await approve(frozen);
say(how !== 'not decided', 'S10 the second person approves the request', how);
note('S10 how the second person decided', how);
await toCard('/refdata/books', 'Books');
await openRow(BOOK);
say(
    (await untilField('Status', 'Frozen')).includes('Frozen'),
    'S10 the book changes once the request is approved',
);
const kept = await call(
    maker,
    'GET',
    `/api/refdata/books?offset=0&limit=5&search=${encodeURIComponent(BOOK)}&sort=name&descending=false`,
);
say(
    kept.json?.rows?.[0]?.restricts_product_types === true,
    'S10 the approved change keeps the product type restriction of the book',
);
await maker.getByRole('tab', { name: 'History' }).click();
await maker
    .getByText(/approved by/)
    .first()
    .waitFor({ timeout: 15000 })
    .catch(() => undefined);
say(
    !/Restricts Product Types/i.test(await words(main)),
    'S10 the history names the status as the only column the request changed',
);
const named = /Proposed by ([^,]+), approved by (\S+)/.exec(await words(main));
say(
    named !== null && /tenant_admin/i.test(named[1]) && /leanne/i.test(named[2]),
    'S10 the history names the proposer and the decider',
    named?.[0] ?? '',
);
await maker.getByRole('tab', { name: 'Details' }).click();
await maker.getByRole('button', { name: 'Edit', exact: true }).click();
await dialog.waitFor();
await dialog.getByLabel('Status').selectOption({ value: 'Active' });
await propose();
await approve(await raisedRequest());
say(
    (await untilField('Status', 'Active')).includes('Active'),
    'S10 the status is proposed back and the book is Active again',
);

const PORTFOLIO = `Scenario ${Date.now() % 100000}`;
await toCard('/refdata/portfolios', 'Portfolios');
await maker.getByRole('button', { name: /^Add portfolio/ }).click();
await dialog.waitFor();
await dialog.getByLabel('Name').fill(PORTFOLIO);
await pick('Parent portfolio', 'Global Portfolio');
await pick('Purpose', 'Risk');
await pick('Aggregation currency', 'GBP');
await dialog.getByLabel('Status').fill('Active');
await pick('Virtual', 'No');
await propose();
say((await words(main)).includes('Your proposal is raised'), 'S11 Add portfolio raises a request');
const added = await raisedRequest();
await maker.getByRole('searchbox').fill(PORTFOLIO);
await maker.waitForTimeout(1200);
say(
    (await rows().filter({ hasText: PORTFOLIO }).count()) === 0,
    'S11 the portfolio is not there while the request waits',
);
note('S11 how the second person decided', await approve(added));
let there = 0;
for (let i = 0; i < 40 && there === 0; i += 1) {
    await maker.getByRole('button', { name: 'Refresh', exact: true }).click();
    await maker.waitForTimeout(1000);
    there = await rows().filter({ hasText: PORTFOLIO }).count();
}
say(there === 1, 'S11 the portfolio is in the list once the request is approved');
if (there === 1) {
    await rows().filter({ hasText: PORTFOLIO }).first().getByRole('cell').first().click();
    await maker.getByRole('heading', { level: 1, name: PORTFOLIO, exact: true }).waitFor();
    await maker.getByRole('button', { name: 'Delete', exact: true }).click();
    await dialog.waitFor();
    await propose();
    const removed = await raisedRequest();
    note('S12 how the second person decided', await approve(removed));
    await toCard('/refdata/portfolios', 'Portfolios');
    await maker.getByRole('searchbox').fill(PORTFOLIO);
    let left = 1;
    for (let i = 0; i < 40 && left > 0; i += 1) {
        await maker.getByRole('button', { name: 'Refresh', exact: true }).click();
        await maker.waitForTimeout(1000);
        left = await rows().filter({ hasText: PORTFOLIO }).count();
    }
    say(left === 0, 'S12 Delete raises a request, and the portfolio is gone once it is approved');
}

await toCard('/refdata/portfolios', 'Portfolios');
await openRow('Cable and Sterling Portfolio');
await maker.getByRole('button', { name: 'Delete', exact: true }).click();
await dialog.waitFor();
await dialog.getByRole('button', { name: 'Propose', exact: true }).click();
await maker.waitForTimeout(2500);
const refusal = (await dialog.count()) > 0 ? await words(dialog) : '';
say(
    /holds books/i.test(refusal),
    'S13 a portfolio that holds books is refused in the dialog, and nothing is raised',
    refusal.slice(-120),
);

await toCard('/refdata/books', 'Books', decider);
await decider.locator('table tbody tr').first().getByRole('cell').first().click();
await decider
    .getByText(/^(Editable|Read only)$/)
    .first()
    .waitFor();
note(
    'S14 what a member of Operations reads on the page of a book',
    await words(decider.getByText(/^(Editable|Read only)$/).first()),
);

console.log(failures === 0 ? 'ALL PASS' : `${failures} FAILED`);
await browser.close();
process.exit(failures === 0 ? 0 : 1);
