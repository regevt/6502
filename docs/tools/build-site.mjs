#!/usr/bin/env node
// Builds the book in docs/ into a static site in docs/site/.
//
//   node docs/tools/build-site.mjs        (or: make docs)
//
// The Markdown files stay the source: edit them, then rebuild. docs/book.json
// lists the parts and chapters. Links to .md chapters become links to their
// pages; links to other files in the projects folder (programs, firmware
// sources) become pages that show the file with syntax colouring. The site
// works from file:// with no server, and has no outside dependencies.

import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { markdown } from './md.mjs';
import { highlight, langOf } from './highlight.mjs';

const TOOLS = path.dirname(fileURLToPath(import.meta.url));
const DOCS = path.resolve(TOOLS, '..');
const PROJECT = path.resolve(DOCS, '..');
const PROJECTS = path.resolve(PROJECT, '..');          // sibling repositories, for links outside this one

// A source file's name on the site: from the repository's root, so the
// checkout's folder name (6502-repo here, 6502 on GitHub) does not matter.
const sourceName = (abs) =>
  abs.startsWith(PROJECT + path.sep) ? path.relative(PROJECT, abs) : path.relative(PROJECTS, abs);
const OUT = path.join(DOCS, 'site');
const book = JSON.parse(fs.readFileSync(path.join(DOCS, 'book.json'), 'utf8'));

const warnings = [];
const warn = (m) => warnings.push(m);

// ---------------------------------------------------------------- the pages

/** Book pages in reading order: { src, out, title, part } */
const pages = [];
const pageBySrc = new Map();
function addPage(rel, part) {
  const src = path.join(DOCS, rel);
  if (!fs.existsSync(src)) { warn(`missing chapter ${rel}`); return; }
  const outRel = rel.replace(/(^|\/)README\.md$/, '$1index.md').replace(/\.md$/, '.html');
  const title = (fs.readFileSync(src, 'utf8').match(/^#\s+(.*)$/m) || [, rel])[1].replace(/`/g, '');
  const p = { src, out: path.join(OUT, outRel), outRel, title, part };
  pages.push(p);
  pageBySrc.set(src, p);
}
addPage(book.home, null);
for (const part of book.parts) {
  if (part.intro) addPage(part.intro, part);
  for (const c of part.chapters) addPage(c, part);
}

/** Other files linked from the book: shown as source pages, or copied. */
const sources = new Map();   // abs path -> { out, outRel }
const assets = new Map();    // abs path -> out path
const IMAGE = /\.(png|jpe?g|gif|svg|webp)$/i;
const TEXT = /\.(s|inc|asm|c|h|pio|cfg|json|txt|md|mjs|js|ts|py|bas|cmake)$|(^|\/)(Makefile|CMakeLists\.txt|LICENSE|NOTICE)$/i;

function outFor(abs) {
  if (abs.startsWith(DOCS + path.sep)) return path.join(OUT, path.relative(DOCS, abs));
  return path.join(OUT, 'source', sourceName(abs));
}

function rel(fromOut, toOut) {
  let r = path.relative(path.dirname(fromOut), toOut).split(path.sep).join('/');
  return r || path.basename(toOut);
}

function makeRewriter(srcFile, outFile) {
  return (url, isImage) => {
    if (/^(https?:|mailto:|#)/.test(url)) return url;
    const [p, hash = ''] = url.split('#');
    const abs = path.resolve(path.dirname(srcFile), decodeURI(p));
    const h = hash ? '#' + hash : '';
    if (pageBySrc.has(abs)) return rel(outFile, pageBySrc.get(abs).out) + h;
    if (!abs.startsWith(PROJECTS + path.sep) || !fs.existsSync(abs)) {
      warn(`${path.relative(DOCS, srcFile)}: broken link ${url}`);
      return url;
    }
    if (fs.statSync(abs).isDirectory()) {
      const readme = ['README.md', 'index.md'].map((f) => path.join(abs, f)).find((f) => pageBySrc.has(f));
      if (readme) return rel(outFile, pageBySrc.get(readme).out) + h;
      warn(`${path.relative(DOCS, srcFile)}: link to a folder ${url}`);
      return url;
    }
    if (isImage || IMAGE.test(abs) || !TEXT.test(abs)) {
      const out = outFor(abs);
      assets.set(abs, out);
      return rel(outFile, out);
    }
    if (!sources.has(abs)) {
      const out = outFor(abs) + '.html';
      sources.set(abs, { out, done: false });
    }
    return rel(outFile, sources.get(abs).out) + h;
  };
}

// ---------------------------------------------------------------- template

const esc = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');

function sidebar(current, outFile) {
  const link = (p) => {
    const cls = p === current ? ' class="current"' : '';
    const num = p.title.match(/^(\d+|[A-Z])\.\s+(.*)$/);
    const label = num ? `<span class="num">${num[1]}</span>${esc(num[2])}` : esc(p.title);
    return `<li><a${cls} href="${rel(outFile, p.out)}">${label}</a></li>`;
  };
  let html = `<ul class="nav-top">${link(pages[0])}</ul>`;
  for (const part of book.parts) {
    const ps = pages.filter((p) => p.part === part);
    const open = ps.includes(current) ? ' open' : '';
    html += `<details class="nav-part"${open}><summary>${esc(part.title)}</summary><ul>${ps.map(link).join('')}</ul></details>`;
  }
  return html;
}

function layout({ outFile, title, body, current, toc, prev, next, crumbs }) {
  const root = rel(outFile, path.join(OUT, 'index.html')).replace(/index\.html$/, '');
  const tocHtml = toc && toc.length > 1
    ? `<nav class="toc" aria-label="On this page"><div class="toc-title">On this page</div><ul>${toc.map((h) =>
      `<li class="l${h.level}"><a href="#${h.id}">${h.text}</a></li>`).join('')}</ul></nav>` : '';
  const pager = (prev || next) ? `<nav class="pager">${prev ? `<a class="prev" href="${rel(outFile, prev.out)}"><span>Previous</span>${esc(prev.title)}</a>` : '<span></span>'}${next ? `<a class="next" href="${rel(outFile, next.out)}"><span>Next</span>${esc(next.title)}</a>` : ''}</nav>` : '';
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${esc(title)} · ${esc(book.title)}</title>
<link rel="stylesheet" href="${root}assets/book.css">
<script>document.documentElement.dataset.theme = localStorage.getItem('theme') || (matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light');</script>
</head>
<body>
<header class="top">
  <button class="menu" aria-label="Show the contents" onclick="document.body.classList.toggle('nav-open')">☰</button>
  <a class="brand" href="${root}index.html"><span class="chip">6502</span><span class="bt">${esc(book.title)}</span></a>
  <div class="search"><input id="q" type="search" placeholder="Search  ( / )" autocomplete="off" aria-label="Search the book"><div id="results" hidden></div></div>
  <button class="theme" aria-label="Light or dark" onclick="toggleTheme()">◐</button>
</header>
<div class="shell">
  <nav class="side" aria-label="Contents">${sidebar(current, outFile)}</nav>
  <main>
    ${crumbs ? `<div class="crumbs">${crumbs}</div>` : ''}
    <article>${body}</article>
    ${pager}
    <footer>Built from the Markdown in <code>docs/</code> by <code>docs/tools/build-site.mjs</code>.</footer>
  </main>
  ${tocHtml}
</div>
<script>window.SITE_ROOT = ${JSON.stringify(root)};</script>
<script src="${root}assets/search-index.js"></script>
<script src="${root}assets/book.js"></script>
</body>
</html>
`;
}

// Strip the Markdown files' own "← previous · Contents · next →" lines.
const stripNav = (s) => s.split('\n').filter((l) => !/^\[←[^\n]*\]\([^)]*\)\s*·|^\[Contents\]\(README\.md\)\s*·/.test(l.trim())).join('\n');

function write(file, content) {
  fs.mkdirSync(path.dirname(file), { recursive: true });
  fs.writeFileSync(file, content);
}

// ---------------------------------------------------------------- build

fs.rmSync(OUT, { recursive: true, force: true });
const index = [];

function sectionsForSearch(html, headings, url, pageTitle) {
  // split the HTML at h2/h3 ids and index the text of each section
  const parts = html.split(/(?=<h[1-3] id=")/);
  for (const part of parts) {
    const m = part.match(/^<h([1-3]) id="([^"]+)">(.*?)<\/h\1>/s);
    const text = part.replace(/<a class="anchor"[^>]*>#<\/a>/g, '').replace(/<pre[\s\S]*?<\/pre>/g, (c) => ' ' + c.replace(/<[^>]+>/g, ' ') + ' ')
      .replace(/<[^>]+>/g, ' ').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&amp;/g, '&').replace(/&quot;/g, '"')
      .replace(/\s+/g, ' ').trim();
    index.push({
      p: pageTitle,
      h: m ? m[3].replace(/<[^>]+>/g, '').replace(/#$/, '') : pageTitle,
      u: url + (m && m[1] !== '1' ? '#' + m[2] : ''),
      x: text.slice(0, 4000),
    });
  }
}

// `<!-- include: path -->` on its own line pulls in another Markdown file
// (without its title), so files kept elsewhere can be chapters too.
function includes(text, file) {
  return text.replace(/^<!-- include: (.+?) -->\s*$/gm, (_, inc) => {
    const abs = path.resolve(path.dirname(file), inc);
    if (!fs.existsSync(abs)) { warn(`${path.relative(DOCS, file)}: missing include ${inc}`); return ''; }
    return fs.readFileSync(abs, 'utf8').replace(/^\uFEFF?\s*#\s+[^\n]*\n/, '');
  });
}

pages.forEach((p, k) => {
  const src = includes(stripNav(fs.readFileSync(p.src, 'utf8')), p.src);
  const { html, headings } = markdown(src, { rewriteLink: makeRewriter(p.src, p.out), highlight });
  const toc = headings.filter((h) => h.level === 2 || h.level === 3);
  const crumbs = p.part ? esc(p.part.title) : '';
  write(p.out, layout({ outFile: p.out, title: p.title, body: html, current: p, toc, prev: pages[k - 1], next: pages[k + 1], crumbs }));
  sectionsForSearch(html, headings, p.outRel, p.title);
});

// Source pages (and the files they link to in turn, for Markdown sources).
let pending;
while ((pending = [...sources.entries()].filter(([, s]) => !s.done)).length) {
  for (const [abs, s] of pending) {
    s.done = true;
    const name = sourceName(abs);
    const raw = fs.readFileSync(abs, 'utf8');
    let body;
    if (/\.md$/i.test(abs)) {
      body = markdown(raw, { rewriteLink: makeRewriter(abs, s.out), highlight }).html;
    } else {
      const lines = raw.replace(/\n$/, '').split('\n');
      const code = highlight(raw.replace(/\n$/, ''), langOf(abs)).split('\n');
      body = `<h1 class="file">${esc(path.basename(abs))}</h1>
<p class="filepath">${esc(name)} · ${lines.length} lines · <a href="${esc(path.basename(abs))}" download>download</a></p>
<div class="code listing"><pre><code>${code.map((l, n) => `<span class="ln" id="L${n + 1}">${n + 1}</span>${l}`).join('\n')}</code></pre></div>`;
      write(s.out.replace(/\.html$/, ''), raw);
    }
    write(s.out, layout({ outFile: s.out, title: path.basename(abs), body, crumbs: 'Source file', current: null }));
  }
}

for (const [abs, out] of assets) write(out, fs.readFileSync(abs));

// Static assets
for (const f of fs.readdirSync(path.join(TOOLS, 'assets'))) write(path.join(OUT, 'assets', f), fs.readFileSync(path.join(TOOLS, 'assets', f)));
write(path.join(OUT, 'assets', 'search-index.js'), 'window.SEARCH_INDEX = ' + JSON.stringify(index) + ';\n');

console.log(`${pages.length} chapters, ${sources.size} source pages, ${assets.size} files -> ${path.relative(process.cwd(), OUT) || '.'}/index.html`);
if (warnings.length) {
  console.log(`${warnings.length} warning(s):`);
  for (const w of warnings) console.log('  ' + w);
  process.exitCode = 1;
}
