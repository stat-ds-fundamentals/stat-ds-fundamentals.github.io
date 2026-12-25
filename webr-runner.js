// Run R code blocks in the browser with webR.
// Every block marked with the class "webr-chunk" gets a Run button.
// All blocks on a page share one R session, so run them from top to bottom.
const BASE = window.WEBR_BASE || 'https://webr.r-wasm.org/latest/';

const status = document.getElementById('webr-status');
const setStatus = (t) => { if (status) status.textContent = t; };

let webR = null;
let ready = null;                 // started on the first click, so the page loads fast
function startR() {
  if (!ready) {
    setStatus('Starting R in your browser (first time only, a few seconds)…');
    ready = import(BASE + 'webr.mjs')
      .then(async ({ WebR }) => {
        webR = new WebR({ baseUrl: BASE });
        await webR.init();
        setStatus('R is running. Run the blocks from top to bottom.');
      })
      .catch((e) => { setStatus('Could not start R: ' + (e.message || e)); ready = null; throw e; });
  }
  return ready;
}

let queue = Promise.resolve();   // run one block at a time

async function runBlock(code, out, figs, btn) {
  btn.disabled = true; btn.textContent = 'Running…';
  out.textContent = ''; figs.innerHTML = '';
  let shelter = null;
  try {
    await startR();
    const pkgs = [...code.matchAll(/library\(\s*([A-Za-z0-9.]+)\s*\)/g)].map(m => m[1]);
    if (pkgs.length) {
      out.textContent = 'Installing ' + pkgs.join(', ') + '…';
      await webR.installPackages(pkgs, { quiet: true });
      out.textContent = '';
    }
    shelter = await new webR.Shelter();
    const res = await shelter.captureR(code, {
      withAutoprint: true, captureStreams: true, captureConditions: false,
      captureGraphics: { width: 720, height: 480 }
    });
    out.textContent = res.output.map(o => o.data).join('\n');
    for (const img of res.images) {
      const c = document.createElement('canvas');
      c.width = img.width; c.height = img.height;
      c.getContext('2d').drawImage(img, 0, 0);
      figs.appendChild(c);
    }
  } catch (e) {
    out.textContent += (out.textContent ? '\n' : '') + 'Error: ' + (e.message || e);
  } finally {
    if (shelter) shelter.purge();
    btn.disabled = false; btn.textContent = 'Run again';
  }
}

document.querySelectorAll('.webr-chunk').forEach((chunk) => {
  const codeEl = chunk.querySelector('code');
  codeEl.setAttribute('contenteditable', 'true');
  codeEl.setAttribute('spellcheck', 'false');
  const bar = document.createElement('div'); bar.className = 'webr-bar';
  const btn = document.createElement('button'); btn.textContent = 'Run'; btn.className = 'webr-run';
  const hint = document.createElement('span'); hint.className = 'webr-hint';
  hint.textContent = 'You can edit the code above before running it.';
  bar.append(btn, hint);
  const out = document.createElement('pre'); out.className = 'webr-out';
  const figs = document.createElement('div'); figs.className = 'webr-figs';
  chunk.append(bar, out, figs);
  btn.addEventListener('click', () => {
    queue = queue.then(() => runBlock(codeEl.textContent, out, figs, btn));
  });
});
setStatus('Press Run under a block to start R in your browser.');
