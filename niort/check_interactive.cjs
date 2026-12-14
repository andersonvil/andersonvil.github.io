const assert = require('node:assert/strict');
const path = require('node:path');
const { chromium } = require(path.join(process.env.CODEX_NODE_MODULES,'playwright'));
const pages = JSON.parse(require('node:fs').readFileSync(0,'utf8'));
(async () => {
  const browser = await chromium.launch({executablePath:'C:/Program Files/Google/Chrome/Application/chrome.exe',headless:true});
  try {
    for(const width of [390,1440]) {
      // Each context is new. The portal CSP already isolates all course scripts.
      const context = await browser.newContext({viewport:{width,height:900}});
      await context.route('**/*',route=>{
        const url = new URL(route.request().url());
        if (url.origin !== 'https://test.invalid' || !pages[url.pathname]) return route.abort();
        return route.fulfill(pages[url.pathname]);
      });
      const page = await context.newPage();
      const errors = [];
      page.on('pageerror',err=>errors.push(err.name));
      let quizzes=0,questions=0,overflow=0,files=0;
      for(const name of Object.keys(pages)){
        await page.goto('https://test.invalid'+name);
        const result = await page.evaluate(()=>{
          let count=0,wide=0;
          const measure=()=>{if(document.documentElement.scrollWidth>innerWidth+1) wide++;};
          measure();
          if(document.querySelector('#go')){
            document.querySelector('#go').click();
            while(document.querySelector('.opt')){
              if(++count>150) throw Error('Loop');
              document.querySelector('.opt').click();
              measure();
              document.querySelector('#next').click();
            }
            if(!document.querySelector('#again')) throw Error('Missing results');
          }
          return {count,wide,links:document.querySelectorAll('a[href^="/download/"]').length};
        });
        if(result.count) quizzes++;
        questions+=result.count;
        overflow+=result.wide;
        files+=result.links;
      }
      console.log({width,quizzes,questions,overflow,files,errors:errors.length});
      if(errors.length) console.log([...new Set(errors)].slice(0,3));
      assert.equal(quizzes,2);
      assert.equal(files,104);
      assert.equal(errors.length,0);
      assert.equal(overflow,0);
      await context.close();
    }
  } finally {await browser.close();}
})().catch(err=>{console.error(err.message);process.exitCode=1;});
