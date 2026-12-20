// The 6502 computer book: theme, search, copy buttons, contents highlighting.

function toggleTheme() {
  const t = document.documentElement.dataset.theme === 'dark' ? 'light' : 'dark';
  document.documentElement.dataset.theme = t;
  localStorage.setItem('theme', t);
}

// ---------------------------------------------------------------- copy buttons
document.querySelectorAll('.code').forEach((box) => {
  if (box.classList.contains('listing')) return;
  const b = document.createElement('button');
  b.className = 'copy';
  b.textContent = 'Copy';
  b.onclick = () => {
    navigator.clipboard.writeText(box.querySelector('code').innerText).then(() => {
      b.textContent = 'Copied';
      setTimeout(() => (b.textContent = 'Copy'), 1200);
    });
  };
  box.appendChild(b);
});

// ---------------------------------------------------------------- "On this page"
(() => {
  const links = [...document.querySelectorAll('nav.toc a')];
  if (!links.length) return;
  const targets = links.map((a) => document.getElementById(decodeURIComponent(a.hash.slice(1))));
  const onScroll = () => {
    let k = 0;
    targets.forEach((t, i) => { if (t && t.getBoundingClientRect().top < 120) k = i; });
    links.forEach((a, i) => a.classList.toggle('active', i === k));
  };
  addEventListener('scroll', onScroll, { passive: true });
  onScroll();
})();

// Keep the current chapter visible in the sidebar.
document.querySelector('nav.side a.current')?.scrollIntoView({ block: 'center' });
document.querySelectorAll('nav.side a').forEach((a) => a.addEventListener('click', () => document.body.classList.remove('nav-open')));

// ---------------------------------------------------------------- search
(() => {
  const q = document.getElementById('q');
  const box = document.getElementById('results');
  const index = window.SEARCH_INDEX || [];
  const root = window.SITE_ROOT || '';
  let sel = -1;

  const escHtml = (s) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
  const escRe = (s) => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

  function search(text) {
    const words = text.toLowerCase().split(/\s+/).filter(Boolean);
    if (!words.length) return [];
    const res = [];
    for (const e of index) {
      const h = e.h.toLowerCase(), x = e.x.toLowerCase(), p = e.p.toLowerCase();
      let score = 0;
      for (const w of words) {
        const inH = h.includes(w), inP = p.includes(w);
        const n = x.split(w).length - 1;
        if (!inH && !inP && !n) { score = 0; break; }
        score += (inH ? 20 : 0) + (inP ? 5 : 0) + Math.min(n, 10);
      }
      if (score) res.push({ e, score });
    }
    return res.sort((a, b) => b.score - a.score).slice(0, 25);
  }

  function snippet(x, words) {
    const lx = x.toLowerCase();
    let at = -1;
    for (const w of words) { at = lx.indexOf(w); if (at >= 0) break; }
    const start = Math.max(0, at - 60);
    let s = (start ? '… ' : '') + x.slice(start, start + 170) + (x.length > start + 170 ? ' …' : '');
    s = escHtml(s);
    for (const w of words) s = s.replace(new RegExp(escRe(escHtml(w)), 'gi'), (m) => `<mark>${m}</mark>`);
    return s;
  }

  function show() {
    const text = q.value.trim();
    if (!text) { box.hidden = true; return; }
    const words = text.toLowerCase().split(/\s+/).filter(Boolean);
    const res = search(text);
    sel = -1;
    box.innerHTML = res.length
      ? res.map(({ e }) => `<a href="${root}${e.u}"><div class="rp">${escHtml(e.p)}</div><div class="rh">${escHtml(e.h)}</div><div class="rx">${snippet(e.x, words)}</div></a>`).join('')
      : '<div class="none">Nothing found.</div>';
    box.hidden = false;
  }

  q.addEventListener('input', show);
  q.addEventListener('focus', show);
  q.addEventListener('keydown', (ev) => {
    const items = [...box.querySelectorAll('a')];
    if (ev.key === 'ArrowDown' || ev.key === 'ArrowUp') {
      ev.preventDefault();
      sel = Math.max(0, Math.min(items.length - 1, sel + (ev.key === 'ArrowDown' ? 1 : -1)));
      items.forEach((a, i) => a.classList.toggle('sel', i === sel));
      items[sel]?.scrollIntoView({ block: 'nearest' });
    } else if (ev.key === 'Enter') {
      (items[sel] || items[0])?.click();
    } else if (ev.key === 'Escape') {
      q.blur(); box.hidden = true;
    }
  });
  document.addEventListener('click', (ev) => { if (!ev.target.closest('.search')) box.hidden = true; });
  document.addEventListener('keydown', (ev) => {
    if (ev.key === '/' && document.activeElement !== q) { ev.preventDefault(); q.focus(); }
  });
})();
