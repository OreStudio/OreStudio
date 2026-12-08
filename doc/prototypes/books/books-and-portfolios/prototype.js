/* Books and portfolios prototype.
 *
 * One page, mock data, no server. The address is the state:
 *   ?state=books | books-search | books-none | books-workflows | books-reader |
 *          book | book-product-types | book-history | book-edit |
 *          book-edit-refused | book-edit-stale | book-add |
 *          portfolios | portfolio | portfolio-books | portfolio-portfolios |
 *          portfolio-history | portfolio-edit | portfolio-add
 *
 * A row, a tab and a link move between states. Save and Add state that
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
    'books', 'books-search', 'books-none', 'books-workflows', 'books-reader',
    'book', 'book-product-types', 'book-history', 'book-edit', 'book-edit-refused', 'book-edit-stale', 'book-add',
    'portfolios', 'portfolio', 'portfolio-books', 'portfolio-portfolios', 'portfolio-history', 'portfolio-edit', 'portfolio-add',
];

function current() {
    const requested = new URLSearchParams(window.location.search).get('state');
    return stateOrder.includes(requested) ? requested : 'books';
}

const esc = (text) => String(text).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;');
const go = (state, text, cls = 'link') => `<a class="${cls}" href="?state=${state}">${esc(text)}</a>`;
const dash = '<span class="tag off">—</span>';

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
    return `<div class="pager"><span>1–${shown} of ${total}</span>
        <div><button disabled>Previous</button><button ${shown === total ? 'disabled' : ''}>Next</button></div></div>`;
}

/* The list header of RS-LIST-03: Refresh, then Workflows, then Add. A reader
 * sees neither Workflows nor Add. */
function listHeader(title, sentence, writer, menuOpen, addState) {
    const menu = menuOpen
        ? `<div class="menu">${go('books', 'Shape the book structure', '')}
             <small>&nbsp;&nbsp;Be led through one book: its portfolio, its classification and its rights.</small></div>`
        : '';
    return `<div class="head"><div><h1>${title}</h1><p class="lead">${sentence}</p></div>
        <div class="actions"><button>Refresh</button>
        ${writer ? `<button data-menu>Workflows ▾</button><button class="primary" data-go="${addState}">Add</button>${menu}` : ''}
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

function portfoliosList() {
    const body = portfolios
        .map(
            (p) => `<tr class="row" data-go="portfolio"><td>${go('portfolio', p.name)}</td>
                <td>${p.parent ? go('portfolio', p.parent) : dash}</td><td>${p.purpose}</td>
                <td class="code">${p.ccy}</td><td>${statusTag(p.status)}</td><td>${p.virtual ? '<span class="tag">Virtual</span>' : dash}</td></tr>`,
        )
        .join('');
    return `${crumbs(['Reference data', 'Portfolios'])}
    ${listHeader('Portfolios', `The portfolios of ${PARTY}. A portfolio holds books and other portfolios.`, true, false, 'portfolio-add')}
    <div class="card">
      <div class="toolbar"><input type="search" placeholder="Search…" aria-label="Search portfolios"></div>
      <table><thead><tr><th>Name <span class="sort">▲</span></th><th>Parent portfolio</th><th>Purpose</th>
        <th>Aggregation currency</th><th>Status</th><th>Virtual</th></tr></thead><tbody>${body}</tbody></table>
      ${pager(portfolios.length, portfolios.length)}
    </div>
    <p class="hint">The list is flat. The parent is a column and a link, and the tree stays in the workflow.</p>`;
}

function tabs(names, active) {
    return `<div class="tabs">${names
        .map(([state, label]) => `<a href="?state=${state}" class="${state === active ? 'on' : ''}">${label}</a>`)
        .join('')}</div>`;
}

function fact(label, value) {
    return `<div><dt>${label}</dt><dd>${value}</dd></div>`;
}

function history(kind) {
    const versions =
        kind === 'book'
            ? [
                  ['7', 'current', 'amina.okafor', 'Rectification', 'book_status: Dormant → Active'],
                  ['6', '', 'amina.okafor', 'Non-material update', 'description: "Cable vol book" → "Cable options, London"'],
                  ['5', '', 'tenant_admin', 'Rectification', 'cost_center: CC-410 → CC-412'],
              ]
            : [
                  ['4', 'current', 'tenant_admin', 'Rectification', 'aggregation_ccy: USD → GBP'],
                  ['3', '', 'tenant_admin', 'A book under it changed', 'Cable Options: version 6 → 7'],
              ];
    return `<ul class="timeline">${versions
        .map(
            ([n, mark, who, reason, diff]) => `<li><b>Version ${n}</b> ${mark ? '<span class="tag">Current</span>' : '<button class="ghost">Revert</button>'}
            <div class="who">${who} · ${reason}</div><div class="diff">${diff}</div></li>`,
        )
        .join('')}</ul>`;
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
      <div class="actions"><span class="mark">Editable</span><button data-go="book-edit">Edit</button></div></div>
    ${tabs([['book', 'Details'], ['book-product-types', 'Product types'], ['book-history', 'History']], tab)}
    <div class="card">${body}</div>
    <p class="hint">No Delete: a book closes by its status and keeps its trades and its history.</p>`;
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
                <td class="code">${b.ccy}</td><td style="text-align:right"><button class="ghost" data-go="book-history">History</button><button class="ghost" data-go="book-edit">Edit</button></td></tr>`,
            )
            .join('')}</tbody></table>
          <div class="picker"><button data-go="book-add">Add</button></div>
          <p class="hint">Add opens the book's dialog with this portfolio given. A row offers History and Edit, and no Delete.</p>`;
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
      <div class="actions"><span class="mark">Editable</span><button data-go="portfolio-edit">Edit</button></div></div>
    ${tabs([['portfolio', 'Details'], ['portfolio-books', 'Books'], ['portfolio-portfolios', 'Portfolios'], ['portfolio-history', 'History']], tab)}
    <div class="card">${body}</div>
    <p class="hint">Who may see this portfolio is not drawn. The rights belong to the Access group; until it has a screen, the workflow's rights step holds them.</p>`;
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
      <p class="loaded">${adding ? 'A new book of ' + PARTY : 'Loaded at 10:42 · version ' + BOOK.version}</p>
      ${stale ? `<div class="notice warn"><b>This book changed while the dialog was open.</b> amina.okafor saved version 8 at 10:44: cost centre CC-412 → CC-415. Your save was refused. <button data-go="book-edit">Take the new values</button> <button class="ghost">Keep my edit</button></div>` : ''}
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
      <div class="foot"><button data-go="${adding ? 'books' : 'book'}">Cancel</button><button class="primary" data-save>${adding ? 'Add' : 'Save'}</button></div>
    </div></div>`;
}

function portfolioDialog(adding) {
    return `<div class="veil"><div class="dialog" role="dialog" aria-modal="true">
      <h2>${adding ? 'Add portfolio' : 'Edit ' + PORTFOLIO.name}</h2>
      <p class="loaded">${adding ? 'A new portfolio of ' + PARTY : 'Loaded at 10:42 · version ' + PORTFOLIO.version}</p>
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
      <div class="foot"><button data-go="${adding ? 'portfolios' : 'portfolio'}">Cancel</button><button class="primary" data-save>${adding ? 'Add' : 'Save'}</button></div>
    </div></div>`;
}

function screen(state) {
    if (state.startsWith('books')) return booksList(state);
    if (state === 'portfolios') return portfoliosList();
    if (state === 'book-add') return booksList('books') + bookDialog(state);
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
    document.querySelectorAll('[data-save]').forEach((el) =>
        el.addEventListener('click', () => {
            el.closest('.dialog').insertAdjacentHTML(
                'beforeend',
                `<div class="hint">Nothing is written in the prototype. The states on the rail are the design.</div>`,
            );
        }),
    );
}

render();
