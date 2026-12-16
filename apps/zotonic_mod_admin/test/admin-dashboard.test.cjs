// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

function fixture(t) {
    const row = (name, pos) => `<li data-position="${pos}">
        <input type="checkbox" name="panel_id" value="${name}" data-inherited="1" checked>
        <small data-visibility hidden></small><button type="button" data-reset-panel></button>
        <button type="button" data-move="up">Up</button>
        <button type="button" data-settings aria-expanded="false"></button>
        <div class="dashboard-options" hidden></div></li>`;
    const dom = new JSDOM(`<form>
        <button type="button" id="dashboard-query-toggle"></button>
        <div id="dashboard-query-picker" hidden>
            <input><button type="button" data-close></button><div data-results></div>
        </div>
        <template id="dashboard-field-reset"><button></button></template>
        <button type="button" id="dashboard-reset-order"></button>
        <ul id="dashboard-panels">${row('first', 1)}${row('second', 2)}</ul>
    </form>`, {runScripts: 'outside-only'});
    const w = dom.window;
    t.after(() => w.close());
    w.matchMedia = () => ({matches: true});
    w.$ = () => ({sortable() {}});
    w.eval(readFileSync(join(__dirname, '../priv/lib/js/z.admin-dashboard.js'), 'utf8'));
    w.z_admin_dashboard(w.document.querySelector('form'));
    return w;
}

test('Escape closes the picker and returns focus without dismissing Customize', t => {
    const w = fixture(t);
    const picker = w.document.querySelector('#dashboard-query-picker');
    const toggle = w.document.querySelector('#dashboard-query-toggle');
    let dismissed = false;
    w.document.addEventListener('keydown', () => { dismissed = true; });
    toggle.click();
    assert.equal(w.document.activeElement, picker.querySelector('input'));
    w.document.activeElement.dispatchEvent(new w.KeyboardEvent('keydown', {key: 'Escape', bubbles: true}));
    assert.equal(dismissed, false);
    assert.equal(picker.hidden, true);
    assert.equal(w.document.activeElement, toggle);
});

test('moving a row keeps focus and reset restores inherited order with reduced motion', t => {
    const w = fixture(t);
    const list = w.document.querySelector('#dashboard-panels');
    const reset = w.document.querySelector('#dashboard-reset-order');
    const up = list.lastElementChild.querySelector('[data-move]');
    const order = () => new w.FormData(list.closest('form')).getAll('panel_id').join(',');
    up.click();
    assert.equal(order(), 'second,first');
    assert.equal(w.document.activeElement, up);
    assert.equal(reset.hidden, false);
    reset.click();
    assert.equal(order(), 'first,second');
    assert.equal(reset.hidden, true);
    assert.equal(w.document.activeElement, list.querySelector('input'));
});
