/* Books and portfolios prototype.
 *
 * One page, mock data, no server. The address is the state:
 *   ?state=cards | books | books-search | books-none | books-workflows | books-reader |
 *          book | book-product-types | book-history | book-history-revert |
 *          book-edit |
 *          book-edit-refused | book-edit-stale | book-add |
 *          portfolios | tree | tree-closed |
 *          portfolio | portfolio-books | portfolio-portfolios |
 *          portfolio-history | portfolio-history-revert | portfolio-edit |
 *          portfolio-add
 *
 * The History tab also takes &sys=hide, the toggle of system activity.
 *
 * A row, a tab and a link move between states. A branch of the tree opens
 * and closes in place. Save and Add state that
 * nothing is written. The design note beside this folder names the rule each
 * part follows, the questions the owner rules on, and what is fake.
 */

const PARTY = 'ACME Corporation UK plc';

const portfolios = [
    { name: 'Global Markets', parent: null, purpose: 'Risk', ccy: 'GBP', status: 'Active', virtual: false, unit: 'Markets', version: 2 },
    { name: 'FX Options', parent: 'Global Markets', purpose: 'Risk', ccy: 'GBP', status: 'Active', virtual: false, unit: 'FX Desk', version: 4 },
    { name: 'Rates', parent: 'Global Markets', purpose: 'Risk', ccy: 'EUR', status: 'Active', virtual: false, unit: 'Rates Desk', version: 3 },
    { name: 'Treasury', parent: null, purpose: 'Regulatory', ccy: 'GBP', status: 'Active', virtual: false, unit: 'Treasury', version: 5 },
    { name: 'What-if FX', parent: 'FX Options', purpose: 'Analysis', ccy: 'GBP', status: 'Active', virtual: true, unit: 'FX Desk', version: 1 },
];

const books = [
    { name: 'Cable Options', portfolio: 'FX Options', status: 'Active', regulatory: 'Trading', purpose: 'Market making', ccy: 'GBP', version: 7 },
    { name: 'Euro Options', portfolio: 'FX Options', status: 'Active', regulatory: 'Trading', purpose: 'Market making', ccy: 'EUR', version: 2 },
    { name: 'GBP Rates', portfolio: 'Rates', status: 'Active', regulatory: 'Trading', purpose: 'Market making', ccy: 'GBP', version: 5 },
    { name: 'Liquidity Buffer Bonds', portfolio: 'Treasury', status: 'Active', regulatory: 'Banking', purpose: 'Liquidity', ccy: 'GBP', version: 9 },
    { name: 'Rates Hedging', portfolio: 'Rates', status: 'Closed', regulatory: 'Banking', purpose: 'Hedging', ccy: 'EUR', version: 6 },
    { name: 'Structural FX', portfolio: 'Treasury', status: 'Dormant', regulatory: 'Banking', purpose: 'Hedging', ccy: 'USD', version: 3 },
];

const BOOK = books[0];
const PORTFOLIO = portfolios[1];

const stateOrder = [
    'cards', 'books', 'books-search', 'books-none', 'books-workflows', 'books-reader',
    'book', 'book-product-types', 'book-history', 'book-history-revert', 'book-edit', 'book-edit-refused', 'book-edit-stale', 'book-add', 'book-delete',
    'portfolios', 'tree', 'tree-closed',
    'portfolio', 'portfolio-books', 'portfolio-portfolios', 'portfolio-history', 'portfolio-history-revert', 'portfolio-edit', 'portfolio-add', 'portfolio-delete',
];

function current() {
    const requested = new URLSearchParams(window.location.search).get('state');
    return stateOrder.includes(requested) ? requested : 'cards';
}

const esc = (text) => String(text).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;');
const go = (state, text, cls = 'link') => `<a class="${cls}" href="?state=${state}">${esc(text)}</a>`;
const dash = '<span class="tag off">—</span>';
const LOADED = 'Loaded 10:42';

/* The icon of each action, one per idea, as RS-ICON-01 asks. */
function icon(name) {
    const paths = {
        refresh: 'M4 4v5h5M20 20v-5h-5M5.6 15A7 7 0 0 0 18.4 9M18.4 15A7 7 0 0 1 5.6 9',
        add: 'M12 5v14M5 12h14',
        edit: 'M4 20h4l10-10-4-4L4 16v4zM13 7l4 4',
        save: 'M5 3h11l3 3v15H5zM8 3v6h7V3M8 21v-7h8v7',
        cancel: 'M6 6l12 12M18 6L6 18',
        history: 'M3 12a9 9 0 1 0 3-6.7M3 4v5h5M12 7v5l3 3',
        revert: 'M3 10h10a5 5 0 1 1 0 10H9M3 10l4-4M3 10l4 4',
        delete: 'M4 7h16M9 7V4h6v3M6 7l1 13h10l1-13',
        propose: 'M7 17L17 7M9 7h8v8',
        workflows: 'M5 4h6v5H5zM13 15h6v5h-6zM8 9v4a2 2 0 0 0 2 2h3',
    };
    return `<svg class="icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="${paths[name]}"/></svg>`;
}
const PROPOSE_LINE = `<p class="propose">Nothing changes until another person approves.</p>`;
const refresh = `<div class="refresh"><button>${icon('refresh')} Refresh</button><span>${LOADED}</span></div>`;

function statusTag(status) {
    const tone = status === 'Active' ? 'up' : status === 'Closed' ? 'off' : 'warn';
    return `<span class="tag ${tone}">${status}</span>`;
}

function rail(active) {
    return `<div class="rail">${stateOrder
        .map((k) => `<a href="?state=${k}" class="${k === active ? 'on' : ''}">${k}</a>`)
        .join('')}</div>`;
}

function crumbs(trail) {
    return `<div class="crumbs">${trail.join(' / ')}</div>`;
}

function pager(shown, total) {
    const more = shown === total ? 'disabled' : '';
    return `<div class="pager"><span>1–${shown} of ${total}</span>
        <div><button disabled>First</button><button disabled>Previous</button><button ${more}>Next</button><button ${more}>Last</button>
        <label>Page size <select><option>15</option><option>30</option><option>50</option></select></label></div></div>`;
}

/* The list header of RS-LIST-03: Refresh, then Workflows, then Add. A reader
 * sees neither Workflows nor Add. */
function listHeader(title, sentence, writer, menuOpen, addState) {
    const menu = menuOpen
        ? `<div class="menu">${go('books', 'Shape the book structure', '')}
             <small>&nbsp;&nbsp;Be led through one book: its portfolio, its classification and its rights.</small></div>`
        : '';
    return `<div class="head"><div><h1>${title}</h1><p class="lead">${sentence}</p></div>
        <div class="actions">${refresh}
        ${writer ? `<button data-menu>${icon('workflows')} Workflows ▾</button><button class="primary" data-go="${addState}">${icon('add')} Add</button>${menu}` : ''}
        </div></div>`;
}

function booksList(state) {
    const searching = state === 'books-search';
    const none = state === 'books-none';
    const rows = none ? [] : searching ? books.filter((b) => /rates/i.test(b.name)) : books;
    const query = none ? 'zebra' : searching ? 'rates' : '';
    const body = rows
        .map(
            (b) => `<tr class="row" data-go="book"><td>${go('book', b.name)}</td>
                <td>${go('portfolio', b.portfolio)}</td><td>${statusTag(b.status)}</td>
                <td>${b.regulatory}</td><td>${b.purpose}</td><td class="code">${b.ccy}</td></tr>`,
        )
        .join('');
    return `${crumbs(['Reference data', 'Books'])}
    ${listHeader('Books', `The books of ${PARTY}. Each sits under one portfolio.`, state !== 'books-reader', state === 'books-workflows', 'book-add')}
    <div class="card">
      <div class="toolbar"><input type="search" placeholder="Search…" value="${query}" aria-label="Search books">
        <select aria-label="Status"><option>All statuses</option><option>Active</option><option>Dormant</option><option>Closed</option></select></div>
      ${searching || none ? `<p class="hint unanswered">Not yet answered by the server: the book list has no filter for a name or a status.</p>` : ''}
      <table><thead><tr><th>Name <span class="sort">▲</span></th><th class="unanswered" title="Orders by a name on another record">Portfolio</th>
        <th>Status</th><th>Regulatory type</th><th>Purpose</th><th>Currency</th></tr></thead><tbody>${body}</tbody></table>
      ${none ? `<p class="empty">No books match the search. ${go('books', 'Clear the search')}</p>` : pager(rows.length, rows.length)}
    </div>
    ${state === 'books-reader' ? `<p class="hint">A person who holds only <code>refdata::books:read</code> sees no Workflows and no Add.</p>` : ''}`;
}

function portfoliosFrame(sentence, body) {
    return `${crumbs(['Reference data', 'Portfolios'])}
    ${listHeader('Portfolios', sentence, true, false, 'portfolio-add')}
    <div class="card">
      <div class="toolbar"><input type="search" placeholder="Search…" aria-label="Search portfolios"></div>
      ${body}
    </div>`;
}

function treeRows(parent, depth, hidden, closed) {
    const cell = (inner) => `<td style="padding-left:${0.5 + depth * 1.4}rem">${inner}</td>`;
    const under = portfolios.filter((p) => p.parent === parent);
    const leaves = books.filter((b) => b.portfolio === parent);
    return (
        under
            .map((p) => {
                const shut = closed.includes(p.name);
                return `<tr data-depth="${depth}" ${hidden ? 'hidden' : ''}>
                ${cell(`<button class="twist" data-twist aria-expanded="${!shut}" aria-label="${shut ? 'Open' : 'Close'} ${esc(p.name)}">${shut ? '▸' : '▾'}</button>${go('portfolio', p.name)}`)}
                <td>${p.virtual ? '<span class="tag">Virtual portfolio</span>' : '<span class="tag">Portfolio</span>'}</td>
                <td>${p.purpose}</td><td class="code">${p.ccy}</td><td>${statusTag(p.status)}</td></tr>
                ${treeRows(p.name, depth + 1, hidden || shut, closed)}`;
            })
            .join('') +
        leaves
            .map(
                (b) => `<tr data-depth="${depth}" ${hidden ? 'hidden' : ''}>
                ${cell(`<span class="twist"></span>${go('book', b.name)}`)}
                <td><span class="tag off">Book</span></td><td>${b.purpose}</td><td class="code">${b.ccy}</td><td>${statusTag(b.status)}</td></tr>`,
            )
            .join('')
    );
}

function portfoliosTree(state) {
    const closed = state === 'tree-closed' ? ['Global Markets'] : [];
    return `${crumbs(['Reference data', 'Portfolio tree'])}
    <div class="head"><div><h1>Portfolio tree</h1><p class="lead">The portfolios of ${PARTY}, each with the portfolios and the books under it.</p></div>
      <div class="actions">${refresh}</div></div>
    <div class="card">
      <div class="toolbar"><input type="search" placeholder="Search…" aria-label="Search the tree"></div>
      <table class="tree"><thead><tr><th>Name</th><th>Kind</th><th>Purpose</th><th>Currency</th><th>Status</th></tr></thead>
          <tbody>${treeRows(null, 0, false, closed)}</tbody></table>
        <div class="pager"><span>${portfolios.length} portfolios, ${books.length} books</span>
          <div><button data-fold="open">Open all</button><button data-fold="close">Close all</button></div></div>
    </div>
    <p class="hint">The tree reads one answer the server gives today, <code>/api/books/tree</code>. It is not paged and not sorted: a branch lists its portfolios, then its books, each by name. A name opens the record's page. The tree changes nothing: Add is on the two lists, and Edit and Delete are on the record's page.</p>`;
}

/* The three cards of Reference data that lead to a book or a portfolio. */
function cards() {
    const card = (state, title, words) => `<a class="tile" href="?state=${state}"><b>${title}</b><span>${words}</span></a>`;
    return `${crumbs(['Reference data'])}
    <div class="head"><div><h1>Reference data</h1><p class="lead">The cards of the book structure. The other cards of the page are not drawn.</p></div></div>
    <div class="tiles">
      ${card('books', 'Books', 'Every book, with its portfolio, its status and its classification.')}
      ${card('portfolios', 'Portfolios', 'Every portfolio, with its parent, its purpose and its currency.')}
      ${card('tree', 'Portfolio tree', 'The portfolios as a hierarchy, with the books under each.')}
    </div>
    <p class="hint">The card Shape the book structure is gone. The walk is under Workflows on the Books list.</p>`;
}

function portfoliosList() {
    const body = portfolios
        .map(
            (p) => `<tr class="row" data-go="portfolio"><td>${go('portfolio', p.name)}</td>
                <td>${p.parent ? go('portfolio', p.parent) : dash}</td><td>${p.purpose}</td>
                <td class="code">${p.ccy}</td><td>${statusTag(p.status)}</td><td>${p.virtual ? '<span class="tag">Virtual</span>' : dash}</td></tr>`,
        )
        .join('');
    return `${portfoliosFrame(
        `The portfolios of ${PARTY}. A portfolio holds books and other portfolios.`,
        `<table><thead><tr><th>Name <span class="sort">▲</span></th><th>Parent portfolio</th><th>Purpose</th>
        <th>Aggregation currency</th><th>Status</th><th>Virtual</th></tr></thead><tbody>${body}</tbody></table>
      ${pager(portfolios.length, portfolios.length)}`,
    )}
    <p class="hint">The list is flat, with the parent as a column and a link. The card Portfolio tree draws the same portfolios as a hierarchy.</p>`;
}

function tabs(names, active) {
    return `<div class="tabs">${names
        .map(([state, label]) => `<a href="?state=${state}" class="${state === active ? 'on' : ''}">${label}</a>`)
        .join('')}</div>`;
}

function fact(label, value) {
    return `<div><dt>${label}</dt><dd>${value}</dd></div>`;
}

/* The history of a record is one stream of entries, newest first, as the
 * Entity screen specification's section History and the timeline draws it. */
const SERVICE = 'ores_refdata_service';
const bookEvents = [
    { version: 7, kind: 'Changed', at: '2026-12-02T09:14:22Z', by: 'amina.okafor', reason: 'Rectification', decider: 'tenant_admin', note: 'Reopened after the desk review.', changes: [['Status', 'Dormant', 'Active']] },
    { version: 6, kind: 'Changed', at: '2026-11-27T15:40:03Z', by: 'amina.okafor', reason: 'Non-material update', decider: 'tenant_admin', note: 'A clearer description.', changes: [['Description', 'Cable vol book', 'Cable options, London']] },
    { version: 5, kind: 'Changed', at: '2026-11-27T11:02:47Z', by: 'tenant_admin', reason: 'Rectification', decider: 'amina.okafor', note: 'The ledger moved the cost centre.', changes: [['Cost centre', 'CC-410', 'CC-412']] },
    { version: 4, kind: 'Changed', at: '2026-11-20T02:10:09Z', by: SERVICE, reason: 'External data import', note: 'Written by the nightly ledger feed.', changes: [] },
    { version: 3, kind: 'Changed', at: '2026-11-12T14:26:51Z', by: 'amina.okafor', reason: 'Lifecycle event', note: 'No trades since October.', changes: [['Status', 'Active', 'Dormant']] },
    { version: 2, kind: 'Changed', at: '2026-11-05T08:55:30Z', by: 'tenant_admin', reason: 'Reorganisation', note: '', changes: [['Owner unit', 'Markets', 'FX Desk']] },
    { version: 1, kind: 'Created', at: '2026-11-03T10:21:15Z', by: 'tenant_admin', reason: 'New record', note: '', changes: [] },
].map((e) => ({ ...e, record: 'book Cable Options', go: 'book' }));
const bookFields = [['Name', 'Cable Options'], ['Portfolio', 'FX Options'], ['Status', 'Active'], ['Functional currency', 'GBP'], ['Owner unit', 'Markets'], ['Regulatory type', 'Trading'], ['Purpose', 'Market making']];

const portfolioEvents = [
    ...[
        { version: 4, kind: 'Changed', at: '2026-11-20T16:02:31Z', by: 'tenant_admin', reason: 'Rectification', note: 'The desk reports in sterling.', changes: [['Aggregation currency', 'USD', 'GBP']] },
        { version: 3, kind: 'Changed', at: '2026-11-10T09:31:12Z', by: 'tenant_admin', reason: 'Reorganisation', note: '', changes: [['Owner unit', 'Markets', 'FX Desk']] },
        { version: 2, kind: 'Changed', at: '2026-11-04T13:47:05Z', by: 'tenant_admin', reason: 'Non-material update', note: '', changes: [['Description', 'FX options', 'FX options, all desks']] },
        { version: 1, kind: 'Created', at: '2026-11-03T10:05:44Z', by: 'tenant_admin', reason: 'New record', note: '', changes: [] },
    ].map((e) => ({ ...e, record: 'portfolio FX Options', go: 'portfolio' })),
    ...bookEvents,
    ...[
        { version: 2, kind: 'Changed', at: '2026-11-18T10:12:40Z', by: 'amina.okafor', reason: 'Rectification', note: '', changes: [['Purpose', 'Hedging', 'Market making']] },
        { version: 1, kind: 'Created', at: '2026-11-04T13:52:18Z', by: 'tenant_admin', reason: 'New record', note: '', changes: [] },
    ].map((e) => ({ ...e, record: 'book Euro Options', go: 'book' })),
].sort((x, y) => y.at.localeCompare(x.at));
const portfolioFields = [['Name', 'FX Options'], ['Parent portfolio', 'Global Markets'], ['Purpose', 'Risk'], ['Aggregation currency', 'USD'], ['Owner unit', 'Markets'], ['Status', 'Active']];

const KIND_COLOUR = { Created: 'var(--ok)', Changed: 'var(--accent)' };
const hidesSystem = () => new URLSearchParams(window.location.search).get('sys') === 'hide';

/* The shared timeline: the toggle, the event chart, then the entries.
 * ES-HIST-01 to ES-HIST-18 and ES-HIST-30 to ES-HIST-36 name each part. */
function timeline({ state, events, fields, gaps }) {
    const hide = hidesSystem();
    const shown = hide ? events.filter((e) => e.by !== SERVICE) : events;
    const dayOf = (at) => at.slice(0, 10);
    const utc = (at, options) => new Date(at).toLocaleString('en-GB', { timeZone: 'UTC', ...options });
    const longDay = (at) => utc(at, { weekday: 'long', day: 'numeric', month: 'long', year: 'numeric' });
    const stamp = (at) => utc(at, { day: 'numeric', month: 'short', year: 'numeric', hour: '2-digit', minute: '2-digit' });
    const current = new Set();
    const seen = new Set();
    for (const e of events) {
        if (!seen.has(e.record)) current.add(e);
        seen.add(e.record);
    }

    const days = [];
    if (shown.length) {
        const last = new Date(dayOf(shown[0].at) + 'T00:00:00Z');
        for (let d = new Date(dayOf(shown[shown.length - 1].at) + 'T00:00:00Z'); d <= last; d = new Date(d.getTime() + 86400000)) days.push(d.toISOString().slice(0, 10));
    }
    const perDay = Object.fromEntries(days.map((d) => [d, {}]));
    const perKind = {};
    for (const e of shown) {
        perDay[dayOf(e.at)][e.kind] = (perDay[dayOf(e.at)][e.kind] ?? 0) + 1;
        perKind[e.kind] = (perKind[e.kind] ?? 0) + 1;
    }
    const total = (kinds) => Object.values(kinds).reduce((sum, n) => sum + n, 0);
    const max = Math.max(1, ...days.map((d) => total(perDay[d])));
    const chart = `<div class="chart">
        <div class="bars" style="--max:${max}">${days
            .map((d) => {
                const n = total(perDay[d]);
                return `<button class="bar" data-day="${d}" title="${d}: ${n} ${n === 1 ? 'entry' : 'entries'}" aria-label="${d}: ${n} ${n === 1 ? 'entry' : 'entries'}"><span class="stack" style="--n:${n}">${Object.entries(perDay[d])
                    .map(([kind, count]) => `<i style="flex:${count};background:${KIND_COLOUR[kind]}" title="${kind} ${count}"></i>`)
                    .join('')}</span></button>`;
            })
            .join('')}</div>
        <div class="chart-foot"><span>${shown.length ? stamp(shown[shown.length - 1].at) : ''}</span><span>Times in UTC</span><span>${shown.length ? stamp(shown[0].at) : ''}</span></div>
        <div class="legend">${Object.entries(perKind)
            .map(([kind, n]) => `<span><i style="background:${KIND_COLOUR[kind]}"></i>${kind} ${n}</span>`)
            .join('')}</div></div>`;

    let day = '';
    const rows = shown
        .map((e) => {
            const divider = dayOf(e.at) !== day ? `<li class="day">${longDay(e.at)}</li>` : '';
            day = dayOf(e.at);
            const service = e.by === SERVICE;
            const initials = e.by.split(/[._]/).map((part) => part[0]).join('').slice(0, 2).toUpperCase();
            const names = e.changes.map(([f]) => f).join(', ');
            const table = (head, body) => `<details><summary>Details</summary><table class="changes">${head}<tbody>${body}</tbody></table></details>`;
            const detail = e.changes.length
                ? table('<thead><tr><th>Field</th><th>Was</th><th>Now</th></tr></thead>', e.changes.map(([f, was, now]) => `<tr><td>${esc(f)}</td><td class="old">${esc(was)}</td><td class="new">${esc(now)}</td></tr>`).join(''))
                : e.kind === 'Changed'
                  ? `<p class="none">No changes</p>`
                  : table('', fields[e.go].map(([f, v]) => `<tr><td>${esc(f)}</td><td class="new">${esc(v)}</td></tr>`).join(''));
            return `${divider}<li class="entry" data-day="${dayOf(e.at)}">
              <div class="gutter"><span>${e.at.slice(11, 19)}</span>${current.has(e) ? `<span class="current" role="img" aria-label="Current version" title="Current version">✓</span>` : ''}</div>
              <div class="thread"><span class="dot" style="border-color:${KIND_COLOUR[e.kind]}"></span></div>
              <div class="body">
                <div class="entry-head">
                  <span class="avatar" title="${esc(e.by)}">${initials}</span>
                  <span class="kind" style="border-color:${KIND_COLOUR[e.kind]};color:${KIND_COLOUR[e.kind]}">${e.kind}</span>
                  <span class="record">${go(e.go, e.record)} v${e.version}</span>
                  <span class="reason">${esc(e.reason)}</span>
                  ${service ? `<span class="actor">${esc(e.by)}</span>` : `<a class="link actor" href="#">${esc(e.by)}</a>`}
                  ${names ? `<span class="what">${esc(names)}</span>` : ''}
                  <span class="when">${stamp(e.at)}</span>
                </div>
                ${e.decider ? `<p class="decided">Proposed by ${esc(e.by)} · approved by <a class="link" href="#">${esc(e.decider)}</a></p>` : ''}
                ${e.note ? `<p class="note">${esc(e.note)}</p>` : ''}
                ${detail}
                ${current.has(e) ? '' : `<div class="entry-actions"><button data-go="${state}-revert">${icon('revert')} Revert</button></div>`}
              </div></li>`;
        })
        .join('');
    return `<div class="timeline">
      <div class="tl-bar"><a class="toggle" href="?state=${state}${hide ? '' : '&sys=hide'}">${hide ? 'Show system activity' : 'Hide system activity'}</a></div>
      ${chart}
      <ol class="entries">${rows}</ol>
      ${gaps.length ? `<div class="notice"><b>What this history cannot show</b><ul>${gaps.map((g) => `<li>${esc(g)}</li>`).join('')}</ul></div>` : ''}</div>`;
}

const historyFields = { book: bookFields, portfolio: portfolioFields };

function history(kind) {
    return kind === 'book'
        ? timeline({ state: 'book-history', events: bookEvents, fields: historyFields, gaps: [] })
        : timeline({
              state: 'portfolio-history',
              events: portfolioEvents,
              fields: historyFields,
              gaps: ['A book that left this portfolio, by a move or by its close, is not read. Its changes while it was here do not appear.'],
          });
}

/* The revert dialog of RS-HIST-02. */
function revertDialog(kind) {
    const book = kind === 'book';
    const name = book ? BOOK.name : PORTFOLIO.name;
    const now = book ? BOOK.version : PORTFOLIO.version;
    const to = book ? 5 : 3;
    const back = book
        ? [['Status', 'Active', 'Dormant'], ['Description', 'Cable options, London', 'Cable vol book']]
        : [['Aggregation currency', 'GBP', 'USD']];
    return `<div class="veil"><div class="dialog" role="dialog" aria-modal="true">
      <h2>Revert ${name} to version ${to}</h2>
      <p class="loaded">Written against version ${now}, the current version</p>
      <p class="state">The values of version ${to} are written back as a new version, version ${now + 1}. No version is lost.</p>
      ${PROPOSE_LINE}
      <table class="changes"><thead><tr><th>Field</th><th>Now</th><th>After the revert</th></tr></thead><tbody>${back
          .map(([f, is, was]) => `<tr><td>${f}</td><td class="old">${esc(is)}</td><td class="new">${esc(was)}</td></tr>`)
          .join('')}</tbody></table>
      <div class="form" style="margin-top:1rem">${reasonFields(false)}</div>
      <div class="foot"><button data-go="${kind}-history">${icon('cancel')} Cancel</button><button class="primary" data-save>${icon('propose')} Propose</button></div>
    </div></div>`;
}

function bookPage(state) {
    const tab = state === 'book-product-types' ? state : state === 'book-history' ? state : 'book';
    let body;
    if (tab === 'book') {
        body = `<dl class="facts">
            ${fact('Portfolio', go('portfolio', BOOK.portfolio))}${fact('Status', statusTag(BOOK.status))}
            ${fact('Functional currency', BOOK.ccy)}${fact('Owner unit', 'FX Desk')}
            ${fact('Regulatory type', BOOK.regulatory)}${fact('Purpose', BOOK.purpose)}
            ${fact('Ledger feed', 'Daily')}${fact('Rates centre', 'London')}
            ${fact('GL account reference', 'GL-20410')}${fact('Cost centre', 'CC-412')}
            ${fact('Sweepable', 'Yes')}${fact('Description', 'Cable options, London')}</dl>
          <div class="reads"><h3>Read from the portfolio ${esc(BOOK.portfolio)}. The book copies none of these.</h3>
            <dl class="facts">${fact('Aggregation currency', 'GBP')}${fact('Sandbox', dash)}${fact('Who may see it', go('portfolio', 'The rights of the portfolio'))}</dl></div>
          <p class="last">Last changed by amina.okafor on 2026-12-02 09:14 · Rectification</p>`;
    } else if (tab === 'book-product-types') {
        body = `<p class="state">This book <b>narrows</b> what its desk permits.</p>
          <table><thead><tr><th>Product type</th><th>Name</th><th>Desk permits</th><th>This book carries</th></tr></thead><tbody>
            <tr><td class="code">FxForward</td><td>FX forward</td><td><span class="tag up">yes</span></td><td>${dash}</td></tr>
            <tr><td class="code">FxOption</td><td>FX option</td><td><span class="tag up">yes</span></td><td><span class="tag up">yes</span></td></tr>
          </tbody></table>
          <p class="hint">The panel is the one the web draws today, moved into a tab. Its own gaps are captures and are not redrawn here.</p>`;
    } else {
        body = history('book');
    }
    return `${crumbs(['Reference data', go('books', 'Books'), esc(BOOK.name)])}
    <div class="head"><div><h1>${BOOK.name}</h1><p class="lead">${BOOK.name} · version ${BOOK.version}</p></div>
      <div class="actions"><span class="mark">Editable</span>${refresh}<button data-go="book-edit">${icon('edit')} Edit</button><button data-go="book-delete">${icon('delete')} Delete</button></div></div>
    ${tabs([['book', 'Details'], ['book-product-types', 'Product types'], ['book-history', 'History']], tab)}
    <div class="card">${body}</div>`;
}

function portfolioPage(state) {
    const tab = ['portfolio-books', 'portfolio-portfolios', 'portfolio-history'].includes(state) ? state : 'portfolio';
    let body;
    if (tab === 'portfolio') {
        body = `<dl class="facts">
            ${fact('Parent portfolio', go('portfolio', PORTFOLIO.parent))}${fact('Status', statusTag(PORTFOLIO.status))}
            ${fact('Purpose', PORTFOLIO.purpose)}${fact('Aggregation currency', PORTFOLIO.ccy)}
            ${fact('Owner unit', PORTFOLIO.unit)}${fact('Virtual', 'No')}
            ${fact('Sandbox', dash)}${fact('Description', 'FX options, all desks')}</dl>
          <p class="last">Last changed by tenant_admin on 2026-11-20 16:02 · Rectification</p>`;
    } else if (tab === 'portfolio-books') {
        const rows = books.filter((b) => b.portfolio === PORTFOLIO.name);
        body = `<table><thead><tr><th>Name</th><th>Status</th><th>Regulatory type</th><th>Purpose</th><th>Currency</th><th></th></tr></thead><tbody>${rows
            .map(
                (b) => `<tr><td>${go('book', b.name)}</td><td>${statusTag(b.status)}</td><td>${b.regulatory}</td><td>${b.purpose}</td>
                <td class="code">${b.ccy}</td><td style="text-align:right"><button class="ghost" data-go="book-history">${icon('history')} History</button><button class="ghost" data-go="book-edit">${icon('edit')} Edit</button><button class="ghost" data-go="book-delete">${icon('delete')} Delete</button></td></tr>`,
            )
            .join('')}</tbody></table>
          <div class="picker"><button data-go="book-add">${icon('add')} Add</button></div>
          <p class="hint">Add opens the book's dialog with this portfolio given. A row offers History, Edit and Delete.</p>`;
    } else if (tab === 'portfolio-portfolios') {
        const rows = portfolios.filter((p) => p.parent === PORTFOLIO.name);
        body = `<table><thead><tr><th>Name</th><th>Purpose</th><th>Aggregation currency</th><th>Status</th><th>Virtual</th></tr></thead><tbody>${rows
            .map(
                (p) => `<tr><td>${go('portfolio', p.name)}</td><td>${p.purpose}</td><td class="code">${p.ccy}</td>
                <td>${statusTag(p.status)}</td><td>${p.virtual ? '<span class="tag">Virtual</span>' : dash}</td></tr>`,
            )
            .join('')}</tbody></table>
          <p class="hint">The portfolios directly under this one. A name opens that portfolio's page. No rule of the standard draws a record's children of its own kind: this tab is the proposal.</p>`;
    } else {
        body = history('portfolio');
    }
    return `${crumbs(['Reference data', go('portfolios', 'Portfolios'), esc(PORTFOLIO.name)])}
    <div class="head"><div><h1>${PORTFOLIO.name}</h1><p class="lead">${PORTFOLIO.name} · version ${PORTFOLIO.version}</p></div>
      <div class="actions"><span class="mark">Editable</span>${refresh}<button data-go="portfolio-edit">${icon('edit')} Edit</button><button data-go="portfolio-delete">${icon('delete')} Delete</button></div></div>
    ${tabs([['portfolio', 'Details'], ['portfolio-books', 'Books'], ['portfolio-portfolios', 'Portfolios'], ['portfolio-history', 'History']], tab)}
    <div class="card">${body}</div>
    <p class="hint">Who may see this portfolio is not drawn. The rights belong to the Access group; until it has a screen, the workflow's rights step holds them.</p>`;
}

/* The remove dialog of RS-WRITE-25, as a proposal. */
function deleteDialog(kind) {
    const book = kind === 'book';
    const name = book ? BOOK.name : PORTFOLIO.name;
    return `<div class="veil"><div class="dialog" role="dialog" aria-modal="true">
      <h2>Delete ${name}?</h2>
      <p class="loaded">${LOADED} · version ${book ? BOOK.version : PORTFOLIO.version}</p>
      ${PROPOSE_LINE}
      <p class="state">${book ? 'The book leaves the Books list, its portfolio and the tree.' : 'The portfolio leaves the Portfolios list and the tree.'} Its history stays, and each version can still be read.</p>
      <div class="notice warn unanswered">Not yet answered by the server: ${book ? 'whether a book that holds trades may be deleted.' : 'what a delete does to the 2 books and the 1 portfolio under it.'}</div>
      <div class="form">${field('Reason', select(['Record created in error', 'Duplicate record', 'No longer in use'], 'No longer in use'))}
        ${field('Commentary', '<input type="text" value="">')}</div>
      <div class="foot"><button data-go="${kind}">${icon('cancel')} Cancel</button><button class="primary" data-save>${icon('propose')} Propose</button></div>
    </div></div>`;
}

function field(label, control, extra = '', cls = '') {
    return `<div class="field ${cls}"><label>${label}</label>${control}${extra}</div>`;
}

const select = (options, chosen) =>
    `<select>${options.map((o) => `<option ${o === chosen ? 'selected' : ''}>${o}</option>`).join('')}</select>`;

function reasonFields(adding) {
    if (adding) return `<div class="field wide"><div class="fixed">Written with the reason New record. A new record offers no other.</div></div>`;
    return `${field('Change reason', select(['Rectification', 'Lifecycle event', 'Reorganisation'], 'Rectification'))}
            ${field('Commentary', '<input type="text" value="">')}`;
}

function bookDialog(state) {
    const adding = state === 'book-add';
    const refused = state === 'book-edit-refused';
    const stale = state === 'book-edit-stale';
    const title = adding ? 'Add book' : `Edit ${BOOK.name}`;
    const status = refused ? 'Closed' : BOOK.status;
    return `<div class="veil"><div class="dialog" role="dialog" aria-modal="true">
      <h2>${title}</h2>
      <p class="loaded">${adding ? 'A new book of ' + PARTY : LOADED + ' · version ' + BOOK.version}</p>
      ${PROPOSE_LINE}
      ${stale ? `<div class="notice warn"><b>This book changed while the dialog was open.</b> amina.okafor saved version 8 at 10:44: cost centre CC-412 → CC-415. Your proposal was refused. <button data-go="book-edit">Take the new values</button> <button class="ghost">Keep my edit</button></div>` : ''}
      <div class="form">
        ${field('Name', adding ? '<input type="text" value="">' : `<input type="text" value="${BOOK.name}" disabled>`, adding ? '' : '<div class="fixed">The name is the key and is fixed.</div>')}
        ${field('Portfolio', select(portfolios.map((p) => p.name), adding ? 'FX Options' : BOOK.portfolio))}
        ${field('Status', select(['Active', 'Dormant', 'Closed'], status), refused ? '<div class="bad">A book cannot go from Active to Closed. Make it Dormant first.</div>' : '', refused ? 'err' : '')}
        ${field('Functional currency', select(['GBP', 'EUR', 'USD'], 'GBP'))}
        ${field('Regulatory type', select(['Trading', 'Banking'], 'Trading'))}
        ${field('Purpose', select(['Market making', 'Hedging', 'Liquidity'], 'Market making'))}
        ${field('Ledger feed', select(['Daily', 'Intraday', 'None'], 'Daily'))}
        ${field('Owner unit', select(['FX Desk', 'Rates Desk', 'Treasury', 'Markets'], 'FX Desk'), '<div class="fixed">A unit outside the portfolio\'s ancestry is refused by the server.</div>')}
        ${field('Rates centre', select(['London', 'Frankfurt', 'New York'], 'London'))}
        ${field('GL account reference', `<input type="text" value="${adding ? '' : 'GL-20410'}">`)}
        ${field('Cost centre', `<input type="text" value="${adding ? '' : 'CC-412'}">`)}
        ${field('Sweepable', select(['Yes', 'No'], 'Yes'))}
        ${field('Description', `<textarea rows="2">${adding ? '' : 'Cable options, London'}</textarea>`, '', 'wide')}
        ${reasonFields(adding)}
      </div>
      <div class="foot"><button data-go="${adding ? 'books' : 'book'}">${icon('cancel')} Cancel</button><button class="primary" data-save>${icon('propose')} Propose</button></div>
    </div></div>`;
}

function portfolioDialog(adding) {
    return `<div class="veil"><div class="dialog" role="dialog" aria-modal="true">
      <h2>${adding ? 'Add portfolio' : 'Edit ' + PORTFOLIO.name}</h2>
      <p class="loaded">${adding ? 'A new portfolio of ' + PARTY : LOADED + ' · version ' + PORTFOLIO.version}</p>
      ${PROPOSE_LINE}
      <div class="form">
        ${field('Name', adding ? '<input type="text" value="">' : `<input type="text" value="${PORTFOLIO.name}" disabled>`, adding ? '' : '<div class="fixed">The name is the key and is fixed.</div>')}
        ${field('Parent portfolio', select(['None', 'Global Markets', 'Treasury'], adding ? 'None' : 'Global Markets'))}
        ${field('Purpose', select(['Risk', 'Regulatory', 'Analysis'], 'Risk'))}
        ${field('Aggregation currency', select(['GBP', 'EUR', 'USD'], 'GBP'))}
        ${field('Owner unit', select(['FX Desk', 'Rates Desk', 'Treasury', 'Markets'], 'FX Desk'))}
        ${field('Status', select(['Active', 'Closed'], 'Active'))}
        ${field('Description', `<textarea rows="2">${adding ? '' : 'FX options, all desks'}</textarea>`, '', 'wide')}
        ${reasonFields(adding)}
      </div>
      <p class="hint">Virtual and the sandbox are not asked: the server sets them when a sandbox is opened.</p>
      <div class="foot"><button data-go="${adding ? 'portfolios' : 'portfolio'}">${icon('cancel')} Cancel</button><button class="primary" data-save>${icon('propose')} Propose</button></div>
    </div></div>`;
}

/* Opens or closes one branch. A branch closed inside it stays closed when the
 * branch above it opens again. */
function fold(twist, open) {
    const row = twist.closest('tr');
    const depth = Number(row.dataset.depth);
    twist.setAttribute('aria-expanded', String(open));
    twist.textContent = open ? '▾' : '▸';
    let shutBelow = null;
    for (let next = row.nextElementSibling; next && Number(next.dataset.depth) > depth; next = next.nextElementSibling) {
        const at = Number(next.dataset.depth);
        if (shutBelow !== null && at > shutBelow) continue;
        shutBelow = null;
        next.hidden = !open;
        const inner = next.querySelector('[data-twist]');
        if (open && inner && inner.getAttribute('aria-expanded') !== 'true') shutBelow = at;
    }
}

function screen(state) {
    if (state.startsWith('books')) return booksList(state);
    if (state.startsWith('tree')) return portfoliosTree(state);
    if (state === 'portfolios') return portfoliosList();
    if (state === 'book-add') return booksList('books') + bookDialog(state);
    if (state === 'cards') return cards();
    if (state === 'book-delete') return bookPage('book') + deleteDialog('book');
    if (state === 'portfolio-delete') return portfolioPage('portfolio') + deleteDialog('portfolio');
    if (state === 'book-history-revert') return bookPage('book-history') + revertDialog('book');
    if (state === 'portfolio-history-revert') return portfolioPage('portfolio-history') + revertDialog('portfolio');
    if (state.startsWith('book-edit')) return bookPage('book') + bookDialog(state);
    if (state === 'portfolio-add') return portfoliosList() + portfolioDialog(true);
    if (state === 'portfolio-edit') return portfolioPage('portfolio') + portfolioDialog(false);
    if (state.startsWith('portfolio')) return portfolioPage(state);
    return bookPage(state);
}

function render() {
    const state = current();
    document.getElementById('app').innerHTML = `${rail(state)}${screen(state)}`;
    document.querySelectorAll('[data-go]').forEach((el) =>
        el.addEventListener('click', (event) => {
            if (event.target.closest('a')) return;
            window.location.search = `?state=${el.dataset.go}`;
        }),
    );
    document.querySelectorAll('[data-menu]').forEach((el) =>
        el.addEventListener('click', () => {
            window.location.search = `?state=${state === 'books-workflows' ? 'books' : 'books-workflows'}`;
        }),
    );
    document.querySelectorAll('.bar').forEach((bar) =>
        bar.addEventListener('click', () => {
            const at = Date.parse(bar.dataset.day);
            const entries = [...document.querySelectorAll('.entry')];
            const nearest = entries.reduce((best, e) => (Math.abs(Date.parse(e.dataset.day) - at) < Math.abs(Date.parse(best.dataset.day) - at) ? e : best));
            nearest.scrollIntoView({ behavior: 'smooth', block: 'center' });
            nearest.classList.add('marked');
            setTimeout(() => nearest.classList.remove('marked'), 1500);
        }),
    );
    document.querySelectorAll('[data-twist]').forEach((el) => el.addEventListener('click', () => fold(el, el.getAttribute('aria-expanded') !== 'true')));
    document.querySelectorAll('[data-fold]').forEach((el) =>
        el.addEventListener('click', () => {
            const open = el.dataset.fold === 'open';
            const twists = [...document.querySelectorAll('[data-twist]')];
            (open ? twists : twists.reverse()).forEach((twist) => fold(twist, open));
        }),
    );
    document.querySelectorAll('[data-save]').forEach((el) =>
        el.addEventListener('click', () => {
            el.closest('.dialog').insertAdjacentHTML(
                'beforeend',
                `<div class="hint">Nothing is written in the prototype. In the build the proposal goes to Requests: the proposer sees its state there and may withdraw it, and another person approves or declines it.</div>`,
            );
        }),
    );
}

render();
