// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

const template = readFileSync(join(__dirname, '../priv/templates/_admin_edit_view.tpl'), 'utf8');
const dialog = template.match(/<template[\s\S]*?<\/template>/)[0]
    .replace(/{_ (.*?) _}/g, '$1');
const script = template.match(/{% javascript %}([\s\S]*?){% endjavascript %}/)[1]
    .replace(/{{ _"([^"]+)"[^}]*}}/g, (_, text) => text.replace(/&amp;/g, '&'));
const tick = () => new Promise(resolve => setImmediate(resolve));

function fixture(t) {
    const dom = new JSDOM(dialog + '<button id="save_view_nav"></button><div id="editcol"></div>',
        { runScripts: 'outside-only', pretendToBeVisual: true });
    const w = dom.window;
    t.after(() => w.close());
    w.eval(readFileSync(join(__dirname, '../../zotonic_mod_base/priv/lib/js/apps/jquery-latest.js'), 'utf8'));
    w.eval(readFileSync(join(__dirname, '../../zotonic_mod_base/priv/lib/js/apps/jquery-ui-latest.min.js'), 'utf8'));
    w.eval(readFileSync(join(__dirname, '../../zotonic_mod_base/priv/lib/js/modules/z.formdirty.js'), 'utf8'));
    w.z_translate = text => text;
    w.z_editor_add = w.z_editor_remove = () => {};
    w.HTMLDialogElement.prototype.showModal = function() { this.open = true; };
    w.HTMLDialogElement.prototype.close = function() { this.open = false; };
    w.eval(readFileSync(join(__dirname, '../../zotonic_mod_base/priv/lib/js/modules/z.dialog.js'), 'utf8'));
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
    const labels = dirty => w.document.querySelectorAll('button').forEach(button => {
        assert.equal(button.textContent, dirty ? '● View' : 'View');
        assert.equal(!!button.querySelector('.text-danger[aria-hidden="true"]'), dirty);
    });
    return { w, loadForm, labels, views: () => views };
}

test('frontend loads without a form and synchronizes labels across form replacement', async t => {
    const f = fixture(t);
    f.w.eval(script);
    const first = f.loadForm();
    f.labels(false);
    first.setAttribute('data-formdirty', 'true');
    await tick();
    f.labels(true);
    const second = f.loadForm();
    f.labels(false);
    second.setAttribute('data-formdirty', 'true');
    await tick();
    f.labels(true);
    second.removeAttribute('data-formdirty');
    await tick();
    f.labels(false);
});

test('clean buttons view directly and Save & view submits with the original button', t => {
    const f = fixture(t);
    const form = f.loadForm();
    for (const id of ['save_view', 'save_view_float']) {
        const event = f.w.$.Event('click');
        f.w.$('#' + id).trigger(event);
        assert.equal(event.isDefaultPrevented(), true);
    }
    assert.equal(f.views(), 2);
    form.setAttribute('data-formdirty', 'true');
    const submissions = [];
    form.addEventListener('submit', event => {
        event.preventDefault();
        submissions.push(event.submitter.id);
    });
    f.w.document.getElementById('save_view_float').click();
    assert.deepEqual(submissions, []);
    f.w.document.querySelector('dialog [data-view="save"]').click();
    assert.deepEqual(submissions, ['save_view_float']);
    assert.equal(form.hasAttribute('data-formdirty'), true);
    assert.equal(f.views(), 2);
});

test('frontend Cancel preserves edits and Discard & view leaves without submitting', t => {
    const f = fixture(t);
    const form = f.loadForm();
    const nav = f.w.document.getElementById('save_view_nav');
    nav.onclick = () => f.w.$('#save_view').click();
    let submissions = 0;
    form.addEventListener('submit', event => { event.preventDefault(); submissions++; });
    f.w.$('input[name="blocks[].rsc_id"]').val('42');
    // Click in the same task, before MutationObserver delivery.
    nav.click();
    f.w.document.querySelector('dialog .modal-footer [data-dismiss]').click();
    assert.equal(f.views(), 0);
    assert.equal(form.hasAttribute('data-formdirty'), true);
    assert.equal(form.elements[0].value, '42');
    nav.click();
    f.w.document.querySelector('dialog [data-view="discard"]').click();
    assert.equal(submissions, 0);
    assert.equal(f.views(), 1);
    assert.equal(form.hasAttribute('data-formdirty'), false);
});

test('Save & view keeps invalid edits on the page', t => {
    const f = fixture(t);
    const form = f.loadForm();
    form.insertAdjacentHTML('afterbegin', '<input name="title" required>');
    let invalid = false;
    form.elements.title.oninvalid = () => { invalid = true; };
    f.w.document.getElementById('save_view').click();
    f.w.document.querySelector('dialog [data-view="save"]').click();
    assert.equal(invalid, true);
    assert.equal(form.hasAttribute('data-formdirty'), true);
    assert.equal(f.views(), 0);
});
