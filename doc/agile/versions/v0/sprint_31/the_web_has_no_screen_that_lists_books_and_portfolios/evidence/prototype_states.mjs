import { createRequire } from 'node:module';
import path from 'node:path';
const [repo, out] = process.argv.slice(2);
const { chromium } = createRequire(path.join(repo, 'projects/ores.web/package.json'))('playwright');
const page0 = 'file://' + path.join(repo, 'doc/prototypes/books/books-and-portfolios/index.html');
const browser = await chromium.launch();
const page = await (await browser.newContext({ viewport: { width: 1200, height: 900 } })).newPage();
const errors = [];
let targets = 0;
page.on('pageerror', (e) => errors.push(String(e)));
page.on('console', (m) => m.type() === 'error' && errors.push(m.text()));
await page.goto(page0);
const states = await page.locator('.rail a').allInnerTexts();
for (const s of states) {
    await page.goto(`${page0}?state=${s}`);
    await page.locator('.rail a.on').waitFor();
    const on = await page.locator('.rail a.on').innerText();
    const h = await page.locator('h1').first().innerText();
    const dialog = await page.locator('.dialog h2').count() ? await page.locator('.dialog h2').innerText() : '';
    console.log(`${s} | on=${on} | h1=${h} | dialog=${dialog} | rows=${await page.locator('tbody tr').count()}`);
    await page.screenshot({ path: path.join(out, `${s}.png`), fullPage: true });
    const links = await page.locator('a[href^="?state="], [data-go]').evaluateAll((els) =>
        els.map((el) => el.dataset.go ?? new URLSearchParams(el.getAttribute('href').slice(1)).get('state')),
    );
    for (const target of links) if (!states.includes(target)) errors.push(`${s} links to ${target}, which the rail does not hold`);
    targets += links.length;
}
console.log(`${states.length} states; ${targets} link targets, all in the rail unless listed; errors: ${errors.length}`, errors);
await browser.close();
