const assert = require('node:assert/strict');
const path = require('node:path');
const fs = require('node:fs');
const { chromium } = require(path.join(process.env.CODEX_NODE_MODULES, 'playwright'));
const base = 'http://127.0.0.1:8118/teaching/';
const output = path.resolve('tmp/niort-checks');
fs.mkdirSync(output, {recursive:true});

(async () => {
  const browser = await chromium.launch({executablePath:'C:/Program Files/Google/Chrome/Application/chrome.exe', headless:true});
  try {
    for (const [width, id, both] of [[390,'000002',false],[1440,'000001',true]]) {
      const context = await browser.newContext({viewport:{width,height:900},colorScheme:'light'});
      const page = await context.newPage();
      page.setDefaultTimeout(5000);
      const check = async step => {
        assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth+1));
        await page.screenshot({path:path.join(output,step+'-'+width+'.png'),fullPage:true});
      };
      await page.goto(base);
      await page.locator('.button[href="http://localhost:8119/"]').first().click();
      await page.getByLabel('Student ID').waitFor();
      await check('access');
      await page.getByLabel('Student ID').fill(id);
      await page.keyboard.press('Enter');
      const inbox = page.locator('.inbox code');
      await inbox.waitFor();
      const pin = await inbox.textContent();
      assert(/^[0-9]{8}$/.test(pin));
      assert.equal((await context.request.get('http://localhost:8119/open/0')).status(),401);
      assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth+1));
      await page.getByLabel('Verification code').fill(pin);
      await page.keyboard.press('Enter');
      await page.waitForURL('http://localhost:8119/courses');
      assert.equal(await page.locator('a[href="/courses/metrics"]').count(), Number(both));
      assert.equal(await page.evaluate(() => localStorage.length+sessionStorage.length), 0);
      assert.equal(await page.evaluate(() => document.cookie), '');
      await check('courses');
      await page.locator('a[href="/courses/micro"]').click();
      await check('micro');
      const [tab] = await Promise.all([page.waitForEvent('popup'),page.locator('a[href^="/open/"]').first().click()]);
      await tab.getByText('Supply and demand').waitFor();
      await tab.close();
      const [download] = await Promise.all([page.waitForEvent('download'),page.locator('a[href^="/download/"]').first().click()]);
      assert.equal(download.suggestedFilename(),'example.html');
      assert.equal(await download.failure(),null);
      await page.getByText('← All my courses').click();
      if (both) await page.locator('a[href="/courses/metrics"]').click();
      await page.getByText('Sign out').click();
      await page.getByLabel('Student ID').waitFor();
      await page.getByText('← Teaching').click();
      await page.waitForURL(base);
      await context.close();
      console.log(width,'PASS');
    }
  } finally { await browser.close(); }
})().catch(err=>{console.error(err);process.exitCode=1;});
