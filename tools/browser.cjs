// Shared settings for the browser checks. Run against a local Shiny process only.
const {chromium} = require(process.env.PLAYWRIGHT_MODULE || 'playwright');

async function launchTrialApp(defaultPort = 3876, checkErrors = true) {
  const port = Number(process.env.MERIDIAN_VALIDATION_PORT || defaultPort);
  if (!Number.isInteger(port) || port < 1 || port > 65535) throw Error('Invalid validation port');
  const channel = process.env.BROWSER_CHANNEL || (process.platform === 'win32' ? 'msedge' : undefined);
  const browser = await chromium.launch({channel, headless: true});
  const page = await browser.newPage({viewport: {width: 1600, height: 1100}, acceptDownloads: true});
  page.setDefaultTimeout(90000);
  page.on('pageerror', e => console.error('Browser error:', e.message));
  page.on('console', m => { if (m.type() === 'error') console.error('Console error:', m.text(), m.location().url); });
  page.on('response', r => { if (r.status() >= 400) console.warn('HTTP', r.status(), r.url()); });
  await page.goto('http://127.0.0.1:' + port);
  const errors = async () => {
    const messages = await page.locator('.shiny-output-error:visible,.shiny-notification-error:visible').allTextContents();
    if (messages.length) throw Error(messages.join('; '));
  };
  const idle = async () => {
    // Let debounced input changes reach Shiny before checking for recalculation.
    await page.waitForTimeout(350);
    await page.waitForFunction(() => window.Shiny && !document.documentElement.classList.contains('shiny-busy') &&
      !Array.from(document.querySelectorAll('.recalculating')).some(x => x.getClientRects().length));
    if (checkErrors) await errors();
  };
  const select = async (id, value) => {
    await page.locator('#' + id).evaluate((el, v) => {
      if (el.selectize) el.selectize.setValue(v);
      else window.jQuery(el).val(v).trigger('change');
    }, value);
    await idle();
  };
  return {browser, page, idle, select, errors};
}

module.exports = {launchTrialApp};
