/*
 * Static prototype of the party's fixings manager, first tab. Mock data only;
 * no request leaves the page. The acts change the rows in memory, so a person
 * can walk a fixing from stated to in force to out of force.
 *
 *   ?state=empty        a party that stated nothing
 *   ?show=<state>       waiting | in_force | ended
 *   ?class=<class>      the fixings of one asset class, such as fx or ir
 *   ?find=<text>        ?as=maker|checker
 */

const q = new URLSearchParams(location.search);
const empty = q.get('state') === 'empty';
let show = q.get('show') ?? 'all';
let cls = q.get('class') ?? 'all';
let find = (q.get('find') ?? '').toLowerCase();
let me = q.get('as') === 'checker' ? 'p.nakamura' : 'm.oduya';

const PARTY = 'Acme Corporation UK';

/* The fixing series the platform holds, and the days it states. */
const SERIES = [
    { uri: 'oresmd://ir/USD?type=fixing&index=ibor&name=SOFR&tenor=1M', label: 'USD SOFR 1M',
      days: { '2026-12-01': '0.039436', '2026-12-02': '0.039441', '2026-12-04': '0.039450' } },
    { uri: 'oresmd://ir/GBP?type=fixing&index=ibor&name=SONIA&tenor=1M', label: 'GBP SONIA 1M',
      days: { '2026-11-18': '0.041200' } },
    { uri: 'oresmd://ir/PLN?type=fixing&index=ibor&name=WIBOR&tenor=6M', label: 'PLN WIBOR 6M',
      days: { '2026-12-01': '0.056003', '2026-12-02': '0.056010' } },
    { uri: 'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD', label: 'EUR/USD',
      days: { '2026-12-01': '1.090100' } },
    { uri: 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1600LON&ccy=BRL', label: 'USD/BRL',
      days: { '2026-12-01': '5.412000', '2026-12-02': '5.398000' } }
];

/* The class is the address's own: the part after the scheme. Each desk works
   its own fixings, so the page splits on it. The page names no class itself:
   it offers All and every class the party's fixings and the series hold. */
const classOf = (uri) => uri.slice('oresmd://'.length).split('/')[0];
const className = (k) => k.length <= 3 ? k.toUpperCase() : k[0].toUpperCase() + k.slice(1);
const classes = () => [...new Set([...SERIES, ...ROWS].map((x) => classOf(x.uri)))].sort();

/* The seeded change reasons of the fixing category, as the store names them. */
const REASONS = {
    'fixing.not_published': 'No publisher stated a value for the day',
    'fixing.publisher_correction': 'The publisher corrected its value and the correction has not arrived',
    'fixing.contractual_fallback': 'The trade\'s terms name a fallback for the day',
    'fixing.other': 'Another reason, which the explanation states'
};
const WITHDRAW_REASONS = {
    'fixing.stated_in_error': 'The fixing was stated in error',
    'fixing.platform_value_arrived': 'The platform now states the day'
};

/* One row is one statement: the request that states it is its identity. */
let ROWS = empty ? [] : [
    { request: 'a7f3-0040', uri: 'oresmd://fx/USD?type=fixing&index=fx&source=WMR1600LON&ccy=BRL', day: '2026-12-03', value: '5.405000',
      reason: 'fixing.not_published', by: 'k.adeyemi', at: '2026-12-07 08:55',
      explanation: 'The 16:00 London fix for BRL was not published on 3 December. Value from the PTAX page.',
      state: 'waiting', log: [] },
    { request: 'a7f3-0041', uri: SERIES[1].uri, day: '2026-12-03', value: '0.041150',
      reason: 'fixing.not_published', by: 'm.oduya', at: '2026-12-07 09:12',
      explanation: 'The SONIA curve feed was stopped on 19 November. Value taken from the Bank of England page.',
      state: 'waiting', log: [] },
    { request: 'a7f3-0038', uri: SERIES[1].uri, day: '2026-12-02', value: '0.041180',
      reason: 'fixing.not_published', by: 'm.oduya', at: '2026-12-04 16:40',
      explanation: 'The SONIA curve feed was stopped on 19 November. Value taken from the Bank of England page.',
      state: 'in_force', log: [['2026-12-04 17:05', 'p.nakamura authorised the fixing.']] },
    { request: 'a7f3-0035', uri: SERIES[0].uri, day: '2026-12-02', value: '0.039500',
      reason: 'fixing.contractual_fallback', by: 'p.nakamura', at: '2026-12-03 11:20',
      explanation: 'The confirmation of trade IRS-20418 names the dealer poll as the fallback; the poll gave this value.',
      state: 'in_force', log: [['2026-12-03 11:48', 'm.oduya authorised the fixing.']] },
    { request: 'a7f3-0031', uri: SERIES[0].uri, day: '2026-12-02', value: '0.039480',
      reason: 'fixing.contractual_fallback', by: 'p.nakamura', at: '2026-12-03 09:02',
      explanation: 'The confirmation of trade IRS-20418 names the dealer poll as the fallback.',
      state: 'overridden', log: [['2026-12-03 09:30', 'm.oduya authorised the fixing.'],
                                 ['2026-12-03 11:48', 'Request a7f3-0035 replaced it.']] },
    { request: 'a7f3-0027', uri: SERIES[2].uri, day: '2026-12-03', value: '0.056100',
      reason: 'fixing.not_published', by: 'm.oduya', at: '2026-12-03 18:01',
      explanation: 'WIBOR page was late; value read at 18:00.',
      state: 'out_of_force', withdrawal: { request: 'a7f3-0033', state: 'approved' },
      log: [['2026-12-03 18:20', 'p.nakamura authorised the fixing.'],
            ['2026-12-04 08:10', 'm.oduya asked for it to leave force: the platform now states the day.'],
            ['2026-12-04 08:25', 'p.nakamura approved the withdrawal. The day reads the platform again.']] },
    { request: 'a7f3-0022', uri: SERIES[3].uri, day: '2026-12-01', value: '1.090400',
      reason: 'fixing.publisher_correction', by: 'm.oduya', at: '2026-12-01 15:30',
      explanation: 'Thought the ECB had restated the day.',
      state: 'declined', log: [['2026-12-01 16:02', 'p.nakamura declined: the ECB page shows 1.0901.']] }
];

const STATES = {
    waiting:      ['never', 'Waits on a second person', 'Not in force. The trades read what they read before.'],
    held:         ['never', 'Held', 'A decider put the request on hold. Not in force.'],
    in_force:     ['ok',    'In force', 'A second person authorised it. The party\'s trades fix the day at this value.'],
    overridden:   ['off',   'Overridden', 'Authorised, and a later statement of the same day replaced it.'],
    out_of_force: ['off',   'Out of force', 'Authorised, then taken out of force by an approved withdrawal.'],
    declined:     ['bad',   'Declined', 'A second person declined it. It never fixed a trade.'],
    withdrawn:    ['off',   'Taken back', 'The person who stated it took the request back before a decision.'],
    expired:      ['off',   'Expired', 'Nobody decided it in time.']
};

const el = (id) => document.getElementById(id);
const esc = (s) => String(s).replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));
const series = (uri) => SERIES.find((s) => s.uri === uri);
const label = (uri) => series(uri)?.label ?? uri;
const platform = (uri, day) => series(uri)?.days[day] ?? '';
const now = () => '2026-12-07 ' + new Date().toTimeString().slice(0, 5);
const nextRequest = () => 'a7f3-' + String(42 + ROWS.length).padStart(4, '0');

function badge(row) {
    const [cls, text] = STATES[row.state];
    const waits = row.withdrawal?.state === 'waiting'
        ? ' <span class="badge never">withdrawal waits</span>' : '';
    return `<span class="badge ${cls}"><span class="dot"></span>${text}</span>${waits}`;
}

function shown(row) {
    const group = row.state === 'waiting' || row.state === 'held' ? 'waiting'
        : row.state === 'in_force' ? 'in_force' : 'ended';
    if (show !== 'all' && show !== group) return false;
    if (cls !== 'all' && cls !== classOf(row.uri)) return false;
    const text = [label(row.uri), row.uri, row.by, row.request, row.day].join(' ').toLowerCase();
    return !find || text.includes(find);
}

function draw() {
    el('party').textContent = PARTY;
    el('who').innerHTML = ['m.oduya', 'p.nakamura'].map((p) =>
        `<button aria-checked="${p === me}" data-who="${p}">signed in as ${p}</button>`).join('');

    const waiting = ROWS.filter((r) => r.state === 'waiting' || r.withdrawal?.state === 'waiting');
    const perClass = classes()
        .map((k) => [className(k), waiting.filter((r) => classOf(r.uri) === k).length])
        .filter(([, n]) => n > 0).map(([t, n]) => `${n} ${t}`).join(', ');
    el('waits').hidden = waiting.length === 0;
    el('waits').innerHTML = `<div class="title">${waiting.length} request${waiting.length === 1 ? ' waits' : 's wait'} on a second person: ${perClass}</div>
        A fixing is in force, or out of it, when a person who did not ask approves its request in the inbox.
        The person who asked cannot approve it.`;

    const rows = ROWS.filter(shown);
    el('sub').textContent = ROWS.length === 0 ? 'this party stated no fixing'
        : `${rows.length} of ${ROWS.length} statements`;
    el('filters').innerHTML = [['all', 'All asset classes'], ...classes().map((k) => [k, className(k)])]
        .map(([k, t]) => `<button aria-pressed="${cls === k}" data-cls="${k}">${t}</button>`).join('')
        + '<span class="faint">·</span>'
        + [['all', 'All'], ['waiting', 'Waiting'], ['in_force', 'In force'], ['ended', 'Ended']]
        .map(([k, t]) => `<button aria-pressed="${show === k}" data-show="${k}">${t}</button>`).join('');

    el('rows').querySelector('tbody').innerHTML = rows.length === 0
        ? `<tr><td colspan="9" class="muted">${ROWS.length === 0
            ? 'This party stated no fixing. Its trades fix on what the platform states. Use <b>State a fixing</b> for a day the platform did not state, or a value the party agreed.'
            : 'No statement matches.'}</td></tr>`
        : rows.map((r) => {
            const p = platform(r.uri, r.day);
            const acts = [`<button data-open="${r.request}">Open request</button>`];
            if (r.state === 'in_force' && !r.withdrawal) acts.push(`<button data-withdraw="${r.request}">Withdraw</button>`);
            return `<tr class="pick" data-row="${r.request}">
                <td><b>${esc(label(r.uri))}</b><span class="sub mono">${esc(r.uri)}</span></td>
                <td><span class="badge">${className(classOf(r.uri))}</span></td>
                <td class="mono">${r.day}</td>
                <td class="num mono">${r.value}</td>
                <td class="num mono ${p ? '' : 'faint'}">${p || 'no day'}</td>
                <td>${badge(r)}</td>
                <td>${esc(r.by)}<span class="sub mono">${r.at}</span></td>
                <td>${esc(REASONS[r.reason])}</td>
                <td class="acts">${acts.join(' ')}</td></tr>`;
        }).join('');

    el('legend').innerHTML = ['waiting', 'in_force', 'overridden', 'out_of_force', 'declined']
        .map((k) => `<div><span class="badge ${STATES[k][0]}"><span class="dot"></span>${STATES[k][1]}</span> ${STATES[k][2]}</div>`).join('')
        + '<div class="muted">The platform\'s value is what a publisher stated. This page reads it and never writes it.</div>';
}

function openRow(request) {
    const r = ROWS.find((x) => x.request === request);
    el('one').hidden = false;
    el('one-title').textContent = `${label(r.uri)} on ${r.day}`;
    el('one-sub').textContent = `request ${r.request}`;
    const p = platform(r.uri, r.day);
    const log = [[r.at, `${r.by} stated ${r.value}.`], ...r.log];
    el('one-body').innerHTML = `<div class="kv">
        <span class="k">State</span><span>${badge(r)}</span>
        <span class="k">Party's value</span><span class="mono">${r.value}</span>
        <span class="k">Platform's value</span><span class="mono">${p || 'the platform states no value for this day'}</span>
        <span class="k">The trades read</span><span>${r.state === 'in_force' ? `the party's value, ${r.value}` : p ? `the platform's value, ${p}` : 'whatever else is in force for the day, or nothing'}</span>
        <span class="k">Reason</span><span>${esc(REASONS[r.reason])}</span>
        <span class="k">Explanation</span><span>${esc(r.explanation)}</span>
        <span class="k">Address</span><span class="mono">${esc(r.uri)}</span>
      </div>
      <div class="timeline">${log.map(([at, what]) =>
          `<div class="row"><span class="at">${at}</span><span class="what">${esc(what)}</span></div>`).join('')}</div>`;
}

function stateDialog(refusal = '') {
    const d = el('dialog');
    d.hidden = false;
    d.innerHTML = `<h2>State a fixing for ${PARTY}${cls === 'all' ? '' : ', ' + className(cls)}</h2>
      <div class="fields">
        <label>Fixing<select id="f-uri">${SERIES.filter((s) => cls === 'all' || classOf(s.uri) === cls).map((s) => `<option value="${esc(s.uri)}">${s.label}</option>`).join('')}</select></label>
        <label>Day<input id="f-day" type="date" value="2026-12-03"></label>
        <label>Value<input id="f-value" class="mono" placeholder="0.0412" size="12"></label>
        <label>Reason<select id="f-reason">${Object.entries(REASONS).map(([k, t]) => `<option value="${k}">${t}</option>`).join('')}</select></label>
        <label class="wide">Explanation: where the value came from. The person who authorises it reads this.
          <textarea id="f-why"></textarea></label>
      </div>
      <div class="says" id="f-says"></div>
      <div class="refusal">${esc(refusal)}</div>
      <div class="foot"><button class="act" data-cancel>Cancel</button>
        <button class="act primary" data-state>Ask for authorisation</button></div>`;
    const says = () => {
        const p = platform(el('f-uri').value, el('f-day').value);
        el('f-says').textContent = p
            ? `The platform states ${p} for this day. Once authorised, your value is read before it, for this party's trades only. The platform's value is not changed.`
            : 'The platform states no value for this day. Once authorised, your value is what this party\'s trades fix at.';
    };
    el('f-uri').onchange = says; el('f-day').onchange = says; says();
}

function submitStatement() {
    const uri = el('f-uri').value, day = el('f-day').value;
    const value = el('f-value').value.trim(), why = el('f-why').value.trim();
    if (!/^-?[0-9]+(\.[0-9]+)?$/.test(value)) return stateDialog('State the value as a decimal number, such as 0.0425.');
    if (!why) return stateDialog('Explain where the value came from, so the person who authorises it reads why.');
    const waits = ROWS.find((r) => r.uri === uri && r.day === day && r.state === 'waiting');
    if (waits) return stateDialog(`Request ${waits.request} already states this fixing for the day and waits on a decider. Withdraw it, or wait for its decision, before stating another value.`);
    ROWS.unshift({ request: nextRequest(), uri, day, value, reason: el('f-reason').value, by: me, at: now(),
                   explanation: why, state: 'waiting', log: [] });
    el('dialog').hidden = true; draw();
}

function withdrawDialog(request, refusal = '') {
    const r = ROWS.find((x) => x.request === request);
    const d = el('dialog');
    d.hidden = false;
    d.innerHTML = `<h2>Take ${label(r.uri)} on ${r.day} out of force</h2>
      <div class="says">The fixing stays in force until a second person approves. The trades then read
        ${platform(r.uri, r.day) ? `the platform's value, ${platform(r.uri, r.day)}` : 'the party\'s earlier fixing for the day, or nothing'}.</div>
      <div class="fields">
        <label>Reason<select id="w-reason">${Object.entries(WITHDRAW_REASONS).map(([k, t]) => `<option value="${k}">${t}</option>`).join('')}</select></label>
        <label class="wide">Explanation<textarea id="w-why"></textarea></label>
      </div>
      <div class="refusal">${esc(refusal)}</div>
      <div class="foot"><button class="act" data-cancel>Cancel</button>
        <button class="act primary" data-withdraw-go="${request}">Ask for the withdrawal</button></div>`;
}

function submitWithdrawal(request) {
    const why = el('w-why').value.trim();
    if (!why) return withdrawDialog(request, 'Explain why the fixing leaves force, so the person who approves it reads why.');
    const r = ROWS.find((x) => x.request === request);
    r.withdrawal = { request: nextRequest(), state: 'waiting' };
    r.log.push([now(), `${me} asked for it to leave force: ${WITHDRAW_REASONS[el('w-reason').value].toLowerCase()}.`]);
    el('dialog').hidden = true; draw();
}

document.addEventListener('click', (e) => {
    const t = e.target.closest('button, tr.pick');
    if (!t) return;
    const d = t.dataset;
    if (t.id === 'state') return stateDialog();
    if (t.id === 'one-close') { el('one').hidden = true; return; }
    if ('cancel' in d) { el('dialog').hidden = true; return; }
    if ('state' in d) return submitStatement();
    if (d.withdrawGo) return submitWithdrawal(d.withdrawGo);
    if (d.withdraw) return withdrawDialog(d.withdraw);
    if (d.open) return alert(`This opens request ${d.open} in the inbox, where a second person approves or declines it, and where the person who asked takes it back.`);
    if (d.show) { show = d.show; return draw(); }
    if (d.cls) { cls = d.cls; return draw(); }
    if (d.who) { me = d.who; return draw(); }
    if (d.row) return openRow(d.row);
});
el('search').value = find;
el('search').oninput = (e) => { find = e.target.value.toLowerCase(); draw(); };
draw();
