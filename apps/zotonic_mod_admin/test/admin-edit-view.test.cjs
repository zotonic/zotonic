// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

const template = readFileSync(join(__dirname, '../priv/templates/_admin_edit_view.tpl'), 'utf8');
const script = template.match(/{% javascript %}([\s\S]*?){% endjavascript %}/)[1]
    .replace(/{{ _"([^"]+)"[^}]*}}/g, (_, text) => text.replace(/&amp;/g, '&'));
const tick = () => new Promise(resolve => setImmediate(resolve));

function fixture(t) {
    const dom = new JSDOM('<button id="save_view_nav"></button><div id="editcol"></div>',
        { runScripts: 'outside-only' });
    const w = dom.window;
    t.after(() => w.close());
    w.eval(readFileSync(join(__dirname, '../../zotonic_mod_base/priv/lib/js/apps/jquery-latest.js'), 'utf8'));
    w.eval(readFileSync(join(__dirname, '../../zotonic_mod_base/priv/lib/js/apps/jquery-ui-latest.min.js'), 'utf8'));
    w.eval(readFileSync(join(__dirname, '../../zotonic_mod_base/priv/lib/js/modules/z.formdirty.js'), 'utf8'));
    let views = 0;
    w.z_event = name => { assert.equal(name, 'admin-edit-view'); views++; };
    const loadForm = () => {
        w.document.getElementById('editcol').innerHTML = `<form id="rscform">
            <input type="hidden" name="blocks[].rsc_id" value="1">
            <button type="submit" id="save_view"></button>
            <button type="submit" id="save_view_float"></button></form>`;
        w.$('#rscform').formdirty();
        w.eval(script);
        return w.document.getElementById('rscform');
    };
    const labels = expected => w.document.querySelectorAll('button')
        .forEach(button => assert.equal(button.textContent, expected));
    return { w, loadForm, labels, views: () => views };
}

test('frontend loads without a form and synchronizes labels across form replacement', async t => {
    const f = fixture(t);
    f.w.eval(script);
    const first = f.loadForm();
    f.labels('View');
    first.setAttribute('data-formdirty', 'true');
    await tick();
    f.labels('Save & view');
    const second = f.loadForm();
    f.labels('View');
    second.setAttribute('data-formdirty', 'true');
    await tick();
    f.labels('Save & view');
    second.removeAttribute('data-formdirty');
    await tick();
    f.labels('View');
});

test('unchanged buttons view directly; changed forms retain submission', t => {
    const f = fixture(t);
    const form = f.loadForm();
    for (const id of ['save_view', 'save_view_float']) {
        const event = f.w.$.Event('click');
        f.w.$('#' + id).trigger(event);
        assert.equal(event.isDefaultPrevented(), true);
    }
    assert.equal(f.views(), 2);
    form.setAttribute('data-formdirty', 'true');
    let submissions = 0;
    form.addEventListener('submit', event => { event.preventDefault(); submissions++; });
    f.w.document.getElementById('save_view').click();
    assert.equal(submissions, 1);
    assert.equal(f.views(), 2);
});

test('View flushes a silent hidden-field mutation before deciding whether to save', t => {
    const f = fixture(t);
    const form = f.loadForm();
    let submissions = 0;
    form.addEventListener('submit', event => { event.preventDefault(); submissions++; });
    f.w.$('input[name="blocks[].rsc_id"]').val('42');
    // Click in the same task, before MutationObserver delivery.
    f.w.document.getElementById('save_view').click();
    assert.equal(submissions, 1);
    assert.equal(f.views(), 0);
    assert.equal(form.hasAttribute('data-formdirty'), true);
});
