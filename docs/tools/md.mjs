// A small Markdown to HTML converter for this book: no dependencies.
//
// Covers what the book uses: headings (with GitHub-style ids), paragraphs,
// fenced code, tables, block quotes, lists (with continuation lines and one
// level of nesting), horizontal rules, inline code, bold, italic, links,
// images and `\|` in tables. `rewriteLink(url)` lets the caller map .md links
// to .html pages.

/** GitHub's id for a heading's raw Markdown text. */
export function headingId(raw) {
  // GitHub drops markup characters but keeps underscores that are part of words.
  const text = raw.replace(/`/g, '').replace(/\*\*/g, '').replace(/\[([^\]]*)\]\([^)]*\)/g, '$1');
  return text.trim().toLowerCase().replace(/[^\w\- ]/g, '').replace(/ /g, '-');
}

// `&` stays as is when it already starts an entity (`&amp;`, `&#8594;`), as on GitHub.
const esc = (s) => s.replace(/&(?!#?\w+;)/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
const escAttr = (s) => esc(s).replace(/"/g, '&quot;');

export function inline(text, ctx) {
  const codes = [];
  let s = text.replace(/\\\|/g, '\u0001');
  // code spans first, so nothing inside them is touched
  s = s.replace(/(`+)([\s\S]*?[^`])\1(?!`)/g, (_, _t, code) => {
    codes.push(`<code>${esc(code.trim() === '' ? code : code.replace(/^ (.*) $/, '$1'))}</code>`);
    return `\u0000${codes.length - 1}\u0000`;
  });
  s = esc(s);
  // images, then links
  s = s.replace(/!\[([^\]]*)\]\(([^)\s]+)\)/g, (_, alt, url) =>
    `<img src="${escAttr(ctx.rewriteLink(url, true))}" alt="${escAttr(alt)}" loading="lazy">`);
  s = s.replace(/\[([^\]]+)\]\(([^)\s]+)\)/g, (_, label, url) => {
    const href = ctx.rewriteLink(url, false);
    const ext = /^https?:/.test(url) ? ' target="_blank" rel="noopener"' : '';
    return `<a href="${escAttr(href)}"${ext}>${label}</a>`;
  });
  // bare URLs
  s = s.replace(/(^|[\s(])(https?:\/\/[^\s<)]+)/g, (_, pre, url) => `${pre}<a href="${url}" target="_blank" rel="noopener">${url}</a>`);
  s = s.replace(/\*\*([^*]+?)\*\*/g, '<strong>$1</strong>');
  s = s.replace(/(^|[^A-Za-z*])\*([^*\s][^*]*?)\*(?![A-Za-z*])/g, '$1<em>$2</em>');
  s = s.replace(/(^|[^\w])_([^_\s][^_]*?)_(?![\w])/g, '$1<em>$2</em>');
  s = s.replace(/ {2,}$/gm, '<br>');
  s = s.replace(/\u0000(\d+)\u0000/g, (_, i) => codes[+i]);
  return s.replace(/\u0001/g, '|');
}

function splitRow(line) {
  let l = line.trim().replace(/\\\|/g, '\u0001');
  if (l.startsWith('|')) l = l.slice(1);
  if (l.endsWith('|')) l = l.slice(0, -1);
  return l.split('|').map((c) => c.trim().replace(/\u0001/g, '\\|'));
}

/**
 * Convert Markdown to HTML. Returns { html, headings: [{level, id, text}] }.
 * ctx: { rewriteLink(url, isImage), highlight(code, lang) }
 */
export function markdown(src, ctx) {
  const lines = src.replace(/\r\n/g, '\n').split('\n');
  const headings = [];
  const usedIds = new Map();
  const out = [];
  let i = 0;

  const isBlank = (l) => /^\s*$/.test(l);
  const listRe = /^(\s*)([-*]|\d+\.)\s+(.*)$/;

  function block(ls) {
    return markdown(ls.join('\n'), { ...ctx, _ids: usedIds, _headings: headings }).html;
  }

  while (i < lines.length) {
    const line = lines[i];

    if (isBlank(line)) { i++; continue; }

    // fenced code
    let m = line.match(/^(\s*)(`{3,}|~{3,})\s*([\w+-]*)\s*$/);
    if (m) {
      const fence = m[2];
      const indent = m[1].length;
      const lang = m[3];
      const body = [];
      i++;
      while (i < lines.length && !lines[i].trim().startsWith(fence)) {
        body.push(lines[i].slice(Math.min(indent, lines[i].search(/\S|$/))));
        i++;
      }
      i++;
      const code = body.join('\n');
      out.push(`<div class="code"><pre class="lang-${lang || 'text'}"><code>${ctx.highlight(code, lang)}</code></pre></div>`);
      continue;
    }

    // heading
    m = line.match(/^(#{1,6})\s+(.*?)\s*#*\s*$/);
    if (m) {
      const level = m[1].length;
      let id = headingId(m[2]);
      const ids = ctx._ids || usedIds;
      if (ids.has(id)) { const n = ids.get(id) + 1; ids.set(id, n); id = `${id}-${n}`; } else ids.set(id, 0);
      const html = inline(m[2], ctx);
      (ctx._headings || headings).push({ level, id, text: html.replace(/<[^>]+>/g, '') });
      const anchor = level > 1 ? `<a class="anchor" href="#${id}" aria-label="Link to this section">#</a>` : '';
      out.push(`<h${level} id="${id}">${html}${anchor}</h${level}>`);
      i++;
      continue;
    }

    // horizontal rule
    if (/^\s*([-*_])(\s*\1){2,}\s*$/.test(line)) { out.push('<hr>'); i++; continue; }

    // table
    if (line.trim().startsWith('|') && i + 1 < lines.length && /^\s*\|?\s*:?-{3,}/.test(lines[i + 1])) {
      const head = splitRow(line);
      const aligns = splitRow(lines[i + 1]).map((c) => (c.startsWith(':') && c.endsWith(':') ? 'center' : c.endsWith(':') ? 'right' : ''));
      i += 2;
      const rows = [];
      while (i < lines.length && lines[i].trim().startsWith('|')) rows.push(splitRow(lines[i++]));
      const cell = (tag, c, k) => `<${tag}${aligns[k] ? ` style="text-align:${aligns[k]}"` : ''}>${inline(c, ctx)}</${tag}>`;
      // A row with a single cell in a wider table is a group heading across the table.
      const row = (r) => (r.length === 1 && head.length > 1
        ? `<tr class="group"><td colspan="${head.length}">${inline(r[0], ctx)}</td></tr>`
        : '<tr>' + r.map((c, k) => cell('td', c, k)).join('') + '</tr>');
      out.push('<div class="table"><table><thead><tr>' + head.map((c, k) => cell('th', c, k)).join('') + '</tr></thead><tbody>' +
        rows.map(row).join('') + '</tbody></table></div>');
      continue;
    }

    // block quote
    if (/^\s*>/.test(line)) {
      const body = [];
      while (i < lines.length && /^\s*>/.test(lines[i])) body.push(lines[i++].replace(/^\s*> ?/, ''));
      const inner = block(body);
      const note = /^<p><strong>(Warning|Status|Not built yet|Note)/i.exec(inner);
      const cls = note ? (/warning/i.test(note[1]) ? 'callout warn' : 'callout') : 'callout';
      out.push(`<blockquote class="${cls}">${inner}</blockquote>`);
      continue;
    }

    // list
    m = line.match(listRe);
    if (m && m[1].length < 4) {
      const ordered = /\d/.test(m[2]);
      const baseIndent = m[1].length;
      const items = [];
      let cur = null;
      while (i < lines.length) {
        const l = lines[i];
        const lm = l.match(listRe);
        if (lm && lm[1].length === baseIndent && /\d/.test(lm[2]) === ordered) {
          cur = [lm[3]];
          items.push(cur);
          i++;
          continue;
        }
        if (isBlank(l)) {
          // a blank line ends the list unless the next line continues it
          const next = lines[i + 1];
          if (next !== undefined && (/^\s{2,}\S/.test(next) || (next.match(listRe) && next.match(listRe)[1].length === baseIndent))) {
            cur.push('');
            i++;
            continue;
          }
          break;
        }
        if (/^\s+\S/.test(l) || (cur && !lm && !/^\s*(#|\||>|```)/.test(l))) {
          cur.push(l.replace(/^\s{1,4}/, ''));
          i++;
          continue;
        }
        break;
      }
      const start = ordered ? Number(m[2].replace('.', '')) : 1;
      const tag = ordered ? 'ol' : 'ul';
      const lis = items.map((it) => {
        const loose = it.includes('');
        if (it.length === 1 || (!loose && !it.slice(1).some((x) => listRe.test(x) || /^```/.test(x.trim())))) {
          return `<li>${inline(it.join(' '), ctx)}</li>`;
        }
        // first line is the item's text; the rest are its own blocks
        const html = block(it);
        return `<li>${html}</li>`;
      });
      out.push(`<${tag}${ordered && start !== 1 ? ` start="${start}"` : ''}>${lis.join('')}</${tag}>`);
      continue;
    }

    // paragraph
    const para = [];
    while (i < lines.length && !isBlank(lines[i]) &&
      !/^(#{1,6}\s|\s*```|\s*>|\s*\|)/.test(lines[i]) &&
      !(para.length && listRe.test(lines[i]) && lines[i].match(listRe)[1].length < 4)) {
      para.push(lines[i++]);
    }
    const text = para.join('\n');
    const only = text.trim().match(/^!\[([^\]]*)\]\(([^)\s]+)\)$/);
    if (only) {
      out.push(`<figure>${inline(text.trim(), ctx)}${only[1] ? `<figcaption>${esc(only[1])}</figcaption>` : ''}</figure>`);
    } else {
      out.push(`<p>${inline(text, ctx)}</p>`);
    }
  }
  return { html: out.join('\n'), headings };
}
