// Claims the last day's free Part Two star ("Deliver"), which AoC offers once every other star of the year is earned.
// usage: node deliver.js <year> <lastDay>        (add --dry-run to only report what the page shows)
import { chromium } from 'playwright';
import { createAuthenticatedContext, hasAuthState } from './session.js';

const [yearArg, dayArg] = process.argv.slice(2).filter((a) => !a.startsWith('--'));
const dryRun = process.argv.includes('--dry-run');
const year = Number(yearArg);
const day = Number(dayArg);
if (!year || !day) {
  console.log('usage: node deliver.js <year> <lastDay> [--dry-run]');
  process.exit(1);
}
if (!hasAuthState()) {
  console.error('No saved session. Run "node session.js login" first.');
  process.exit(1);
}

const browser = await chromium.launch({ headless: true });
const context = await createAuthenticatedContext(browser);
const page = await context.newPage();

await page.goto(`https://adventofcode.com/${year}`);
const stars = (await page.locator('.star-count').first().textContent().catch(() => '')) || '';
console.log(`Calendar star count: ${stars.trim() || 'unknown'}`);

await page.goto(`https://adventofcode.com/${year}/day/${day}`);
const solvedBoth = await page.locator('p.day-success').count();
const form = page.locator('form[action$="/answer"]');
const article = (await page.locator('main').textContent()) || '';
const missing = /You don't seem to have enough stars|need \d+ more stars?/i.exec(article);

if (/Both parts of this puzzle are complete/i.test(article)) {
  console.log('Already complete: both parts of this day are done.');
} else if (missing) {
  console.log(`Not yet: ${missing[0]}`);
} else if ((await form.count()) === 0) {
  console.log(`No deliver form found (day-success markers: ${solvedBoth}).`);
} else if (dryRun) {
  console.log('Deliver form present (dry run, not clicked).');
} else {
  await form.locator('a, input[type="submit"], button').first().click();
  await page.waitForLoadState('load');
  const result = ((await page.locator('main article p').first().textContent()) || '').trim();
  console.log('Result:', result.slice(0, 300));
}

await browser.close();
