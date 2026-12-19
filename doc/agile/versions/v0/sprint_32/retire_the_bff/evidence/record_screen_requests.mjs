/**
 * Opens the screens of a running ores.web and records each /api request they make.
 *
 * Usage: node record_screen_requests.mjs <web address> <repository root> <output.json>
 *
 * The crawl only follows links and never presses a button, so it writes nothing
 * a visit does not write. One record is kept for each method, route and query names.
 */
import { createRequire } from 'node:module';
import { readFileSync, writeFileSync } from 'node:fs';

const [base, repo, output] = process.argv.slice(2);
const { chromium } = createRequire(`${repo}/projects/ores.web/package.json`)('@playwright/test');
const PASSWORD = 'Secure-Password-123';
const PEOPLE = [
    { name: 'tenant_admin@acme_corporation', party: 'ACME Corporation UK plc' },
    { name: 'super_admin' },
];
const LINKS_PER_SHAPE = 2;
const MOST_PAGES = 350;
const TABS = 4;
const QUIET_MS = 400;
const MOST_WAIT_MS = 15_000;

const paths = readFileSync(`${repo}/projects/ores.web/packages/web/src/shell/paths.ts`, 'utf8');
const screens = ['/', ...paths.matchAll(/^ {4}\w+: '(\/[^']+)'/gm)].map((m) =>
    typeof m === 'string' ? m : m[1],
);
const shapeOf = (path) =>
    path
        .split('/')
        .map((part) => (/[0-9A-F-]{20,}|[A-Z]{2,}|\d|%/.test(part) ? '*' : part))
        .join('/');

/** The event stream and the browser's own log are not what a screen asks for, and neither reports an end. */
const isRead = (request) => {
    const path = new URL(request.url()).pathname;
    return path.startsWith('/api/') && !/^\/api\/(events|client-log)/.test(path);
};

/** Counts a tab's open requests. */
function watch(page) {
    const state = { open: 0, changed: Date.now() };
    const step = (by) => (request) => {
        if (!isRead(request)) return;
        state.open = Math.max(0, state.open + by);
        state.changed = Date.now();
    };
    page.on('request', step(1));
    page.on('requestfinished', step(-1));
    page.on('requestfailed', step(-1));
    return state;
}

/** Waits until the tab has had no open request for a short while. Returns false at the limit. */
async function settled(state) {
    const limit = Date.now() + MOST_WAIT_MS;
    while (Date.now() < limit) {
        if (state.open === 0 && Date.now() - state.changed >= QUIET_MS) return true;
        await new Promise((done) => setTimeout(done, 50));
    }
    return false;
}

const browser = await chromium.launch();
const requests = new Map();
for (const person of PEOPLE) {
    const context = await browser.newContext({ baseURL: base });
    const page = await context.newPage();
    context.on('request', (request) => {
        if (!isRead(request)) return;
        const url = new URL(request.url());
        const body = request.postData();
        const members = body === null ? '' : Object.keys(JSON.parse(body)).sort().join(',');
        const names = [...url.searchParams.keys()].sort().join(',');
        const key = [person.name, request.method(), shapeOf(url.pathname), names, members].join(' ');
        if (!requests.has(key))
            requests.set(key, {
                person: person.name,
                method: request.method(),
                address: url.pathname + url.search,
                body: body === null ? null : JSON.parse(body),
            });
    });
    await page.goto('/sign-in');
    await page.locator('input[autocomplete="username"]').fill(person.name);
    await page.locator('input[autocomplete="current-password"]').fill(PASSWORD);
    await page.getByRole('button', { name: 'Sign in', exact: true }).click();
    const chooser = page.getByRole('heading', { name: 'Choose a party' });
    const account = page.getByRole('button', { name: 'Your account' });
    await chooser.or(account).first().waitFor({ timeout: 60_000 });
    if (await chooser.isVisible())
        await page.getByRole('main').getByRole('button', { name: person.party }).first().click();
    await account.waitFor({ timeout: 60_000 });

    const queue = [...screens];
    const seen = new Map();
    let opened = 0;
    let busy = 0;
    const unsettled = [];
    const next = () => {
        while (queue.length > 0 && opened < MOST_PAGES) {
            const address = queue.shift();
            const tab = address.match(/tab=\w+/)?.[0] ?? '';
            const shape = shapeOf(address.split('?')[0]) + tab;
            const count = seen.get(shape) ?? 0;
            if (count >= LINKS_PER_SHAPE) continue;
            seen.set(shape, count + 1);
            opened += 1;
            if (opened % 50 === 0) console.log(`${person.name}: ${opened} pages`);
            return address;
        }
        return null;
    };
    const crawl = async () => {
        const tab = await context.newPage();
        const state = watch(tab);
        for (;;) {
            const address = next();
            if (address === null) {
                // Another tab can still find links.
                if (busy === 0) break;
                await new Promise((done) => setTimeout(done, 100));
                continue;
            }
            busy += 1;
            try {
                state.open = 0;
                state.changed = Date.now();
                await tab.goto(address, { waitUntil: 'domcontentloaded', timeout: 30_000 });
                if (!(await settled(state))) unsettled.push(address);
                const links = await tab
                    .locator('a[href^="/"]')
                    .evaluateAll((all) => all.map((a) => a.getAttribute('href')));
                for (const link of new Set(links)) if (!link.startsWith('/api')) queue.push(link);
            } catch (failure) {
                console.error(`${address}: ${failure.message.split('\n')[0]}`);
            } finally {
                busy -= 1;
            }
        }
        await tab.close();
    };
    await Promise.all(Array.from({ length: TABS }, crawl));
    if (unsettled.length > 0) console.log(`still reading at the limit: ${unsettled.join(' ')}`);
    console.log(`${person.name}: ${opened} pages, ${requests.size} requests so far`);
    await context.close();
}
await browser.close();
writeFileSync(output, JSON.stringify([...requests.values()], null, 1) + '\n');
