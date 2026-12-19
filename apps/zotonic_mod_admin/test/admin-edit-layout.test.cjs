// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

const script = readFileSync(join(__dirname, '../priv/lib/js/admin-edit-layout.js'), 'utf8');

function fixture(t, widgets = '', timezone = '') {
    const dom = new JSDOM(`
        <html lang="en"><div class="admin-container">
        <header class="edit-masthead"></header>
        <form id="rscform" data-edit-view="content">
            <div class="edit-toolbar">
                <button type="button" data-edit-target="content"></button>
                <button type="button" data-edit-target="connections"></button>
                <button type="button" data-edit-target="tools"></button>
            </div>
            <div class="edit-publishing">
                <button type="button" class="edit-date-jump" hidden></button>
                <button type="button" class="edit-status" data-draft="Draft"></button>
                <input type="checkbox" name="is_published"><input type="checkbox" name="is_featured">
                <button type="button" data-edit-panel aria-controls="period"></button>
                <span data-period-summary data-from="From" data-until="Until" data-empty="No dates set"></span>
                <button type="button" data-edit-panel aria-controls="edit-access"></button>
                <span data-access-summary></span>
                <div class="edit-popover" id="period" hidden>
                    <input type="date" name="dt:ymd:0:publication_start" value="2025-01-02">
                    <input type="date" name="dt:ymd:1:publication_end">
                    ${timezone}
                </div>
                <div class="edit-popover" id="edit-access" hidden></div>
            </div>
            <div id="poststuff">
                ${widgets}
                <details class="edit-dates" data-prominent>
                    <summary><span data-date-label>Event dates</span><span data-date-summary data-from="From" data-all-day="All day"></span></summary>
                    <input type="date" name="dt:ymd:0:date_start" value="2027-06-12">
                    <input type="checkbox" name="date_is_all_day">
                    ${timezone ? '<button type="button" data-timezone-jump>UTC</button>' : ''}
                </details>
                <div id="edit-contains"><button type="button">Add</button></div>
            </div>
            <div id="connections"><button type="button" hidden data-edit-jump="edit-contains"></button><ul id="sortable"></ul></div>
            <div id="tools"><details><input name="module_field"></details></div>
        </form></div>`, { runScripts: 'outside-only' });
    const w = dom.window;
    t.after(() => w.close());
    w.ResizeObserver = class { observe() {} };
    w.requestAnimationFrame = fn => fn();
    w.HTMLElement.prototype.scrollIntoView = () => {};
    w.eval(script);
    return selector => w.document.querySelector(selector);
}

test('switches preserve drafts, scroll position and sortable identity', t => {
    const el = fixture(t);
    const list = el('#sortable');
    el('#poststuff').scrollTop = 320;
    el('#tools input').value = 'unsaved';
    el('[data-edit-target=connections]').click();
    assert.equal(el('form').dataset.editView, 'connections');
    assert.equal(el('[data-edit-jump]').hidden, false);
    el('[data-edit-jump]').click();
    assert.equal(el('form').dataset.editView, 'content');
    assert.equal(el('#poststuff').scrollTop, 320);
    assert.equal(el('#sortable'), list);
    assert.equal(el('#tools input').value, 'unsaved');
    assert.equal(el('form').querySelectorAll('[name=module_field]').length, 1);
});

test('validation reveals module fields and publication panels', t => {
    const el = fixture(t);
    const w = el('form').ownerDocument.defaultView;
    el('#tools input').dispatchEvent(new w.CustomEvent('z:validation-failed', {
        detail: { fields: [el('#tools input')] }
    }));
    assert.equal(el('form').dataset.editView, 'tools');
    assert.ok(el('#tools details').open);
    el('[aria-controls=edit-access]').click();
    assert.equal(el('#edit-access').hidden, false);
    el('#period input').dispatchEvent(new w.Event('invalid'));
    assert.equal(el('#edit-access').hidden, true);
    assert.equal(el('#period').hidden, false);
    el('#period').dispatchEvent(new w.KeyboardEvent('keydown', { key: 'Escape', bubbles: true }));
    assert.ok(el('#period').hidden);
});

test('compact event shortcut tracks edits separately from publication dates', t => {
    const el = fixture(t);
    const w = el('form').ownerDocument.defaultView;
    el('#poststuff').scrollTop = 200;
    el('#poststuff').dispatchEvent(new w.Event('scroll'));
    assert.ok(el('.edit-publishing.is-compact'));
    el('[name=date_is_all_day]').click();
    assert.match(el('.edit-date-jump').textContent, /2027.*All day/);
    assert.match(el('.edit-status').textContent, /Draft.*2025/);
    el('.edit-date-jump').click();
    assert.ok(el('.edit-dates').open);
    assert.equal(w.document.activeElement, el('.edit-dates input'));
});

test('publication summary follows open and bounded periods outside the button', t => {
    const el = fixture(t);
    const summary = el('[data-period-summary]');
    const setDate = (selector, value) => {
        const input = el(selector);
        input.value = value;
        input.dispatchEvent(new input.ownerDocument.defaultView.Event('change', { bubbles: true }));
    };
    assert.equal(summary.closest('button'), null);
    assert.match(summary.textContent, /^From .*2025/);
    setDate('#period input:last-child', '2026-03-05');
    assert.match(summary.textContent, /2025 – .*2026/);
    setDate('#period input', '');
    assert.match(summary.textContent, /^Until .*2026/);
    setDate('#period input:last-child', '');
    assert.equal(summary.textContent, 'No dates set');
});

test('access summary ignores group fields outside the ACL panel', t => {
    const el = fixture(t, '<select name="content_group_id"><option>Unrelated group</option></select>');
    assert.equal(el('[data-access-summary]').textContent, '');
    assert.doesNotMatch(el('.edit-status').textContent, /Unrelated group/);
});

test('access summary follows the ACL provider label or selected visibility', t => {
    const el = fixture(t);
    const panel = el('#edit-access');
    const summary = el('[data-access-summary]');
    const change = () => panel.dispatchEvent(new panel.ownerDocument.defaultView.Event('change', { bubbles: true }));
    panel.innerHTML = '<fieldset data-access-label="Editorial"><select name="privacy"><option>Private</option></select></fieldset>';
    change();
    assert.equal(summary.textContent, 'Editorial');
    panel.innerHTML = '<select name="visible_for"><option>Everyone</option><option>Members</option></select>';
    el('[name=visible_for]').selectedIndex = 1;
    change();
    assert.equal(summary.textContent, 'Members');
    assert.match(el('.edit-status').textContent, /Members/);
    panel.innerHTML = '<select data-access-label name="audience"><option>Staff</option></select>';
    change();
    assert.equal(summary.textContent, 'Staff');
});

test('widget hints follow active translations, fallback fields and flags', async t => {
    const el = fixture(t, `
        <div class="widget">
            <span data-summary-fields="seo_title|seo_desc" data-empty="Search details"
                  data-flag="seo_noindex" data-flag-label="No indexing"></span>
            <div class="tab-pane active" id="en"><input name="seo_title$en"></div>
            <div class="tab-pane" id="nl"><textarea name="seo_desc$nl">Welkom</textarea></div>
            <input type="checkbox" name="seo_noindex">
        </div>`);
    const hint = el('[data-summary-fields]');
    const w = hint.ownerDocument.defaultView;
    assert.equal(hint.textContent, 'Search details');
    el('#en input').value = 'Welcome';
    el('#en input').dispatchEvent(new w.Event('input', { bubbles: true }));
    assert.equal(hint.textContent, 'Welcome');
    el('#en').classList.remove('active');
    el('#nl').classList.add('active');
    await Promise.resolve();
    assert.equal(hint.textContent, 'Welkom');
    el('[name=seo_noindex]').click();
    assert.equal(hint.textContent, 'No indexing · Welkom');
});

test('address hint combines entered location fields with the selected country label', t => {
    const el = fixture(t, `
        <div class="widget">
            <span data-summary-fields="address_city address_country|website"></span>
            <input name="address_city" value="Gent">
            <select name="address_country"><option value="be">Belgium</option></select>
            <input name="website" value="example.org">
        </div>`);
    assert.equal(el('[data-summary-fields]').textContent, 'Gent, Belgium');
});

test('Dates reveals the collapsed time zone selector in the publication panel', t => {
    const el = fixture(t, '', '<div class="widget" hidden><select id="rsc-tz" name="tz"><option>UTC</option></select></div>');
    const w = el('form').ownerDocument.defaultView;
    w.$ = widget => ({
        data: key => key === 'z-adminwidget' && { show: () => { widget.hidden = false; } }
    });
    el('.edit-dates').open = true;
    el('#poststuff').scrollTop = 320;
    el('#poststuff').dispatchEvent(new w.Event('scroll'));
    el('[data-timezone-jump]').click();
    assert.equal(el('.edit-status').getAttribute('aria-expanded'), 'true');
    assert.equal(el('#period').hidden, false);
    assert.equal(el('#period .widget').hidden, false);
    assert.equal(w.document.activeElement, el('#rsc-tz'));
    assert.equal(el('.edit-dates').open, true);
});
