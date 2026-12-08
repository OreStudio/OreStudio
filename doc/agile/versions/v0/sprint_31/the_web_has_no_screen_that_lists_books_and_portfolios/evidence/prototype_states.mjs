import { createRequire } from 'node:module';
import path from 'node:path';
const [repo, out] = process.argv.slice(2);
const { chromium } = createRequire(path.join(repo, 'projects/ores.web/package.json'))('playwright');
const page0 = 'file://' + path.join(repo, 'doc/prototypes/books/books-and-portfolios/index.html');
const browser = await chromium.launch();
const page = await (await browser.newContext({ viewport: { width: 1200, height: 900 } })).newPage();
const errors = [];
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
}
console.log(`${states.length} states; errors: ${errors.length}`, errors);
await browser.close();
