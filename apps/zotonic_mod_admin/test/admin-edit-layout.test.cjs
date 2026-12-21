// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

const script = readFileSync(join(__dirname, '../priv/lib/js/admin-edit-layout.js'), 'utf8');

function fixture(t, widgets = '', timezone = '', note = '') {
    const dom = new JSDOM(`
        <html lang="en"><div class="admin-container">
        <form id="rscform" data-edit-view="content">
            <header class="edit-masthead">
                <div id="edit_admin_header"></div>
                <button class="edit-compact-title" data-untitled="Untitled" type="button" hidden></button>
                <div class="edit-actions">${note}</div>
            </header>
            <div class="edit-toolbar">
                <button type="button" data-edit-target="content"></button>
                <button type="button" data-edit-target="connections"></button>
                <button type="button" data-edit-target="tools"></button>
            </div>
            <div class="edit-publishing">
                <button type="button" class="edit-date-jump" hidden></button>
                <button type="button" data-edit-panel aria-expanded="false" aria-controls="period">
                    <span class="edit-status" data-draft="Draft" data-published="Published"></span>
                    <span data-period-summary data-from="From" data-until="Until" data-empty="No dates set"></span>
                </button>
                <button type="button" data-edit-panel aria-controls="edit-access">
                    <span data-access-summary></span>
                </button>
                <div class="edit-popover" id="period" hidden>
                    <div class="edit-flags">
                        <input type="checkbox" name="is_published"><input type="checkbox" name="is_featured">
                    </div>
                    <input type="date" name="dt:ymd:0:publication_start" value="2025-01-02">
                    <input type="date" name="dt:ymd:1:publication_end">
                    ${timezone}
                </div>
                <div class="edit-popover" id="edit-access" hidden></div>
            </div>
            <div id="poststuff" style="overflow-y:auto">
                ${widgets}
                <details class="edit-dates" data-prominent>
                    <summary><span data-date-label>Event dates</span><span data-date-summary data-from="From" data-all-day="All day"></span></summary>
                    <input type="date" name="dt:ymd:0:date_start" value="2027-06-12">
                    <input type="checkbox" name="date_is_all_day">
                    ${timezone ? '<button type="button" data-timezone-jump>UTC</button>' : ''}
                </details>
                <div id="edit-contains"><button type="button">Add</button></div>
            </div>
            <div id="connections">
                <h3>Connections
                    <button type="button" data-edit-shortcut="connections" hidden></button>
                    <button type="button" data-edit-shortcut="content" hidden></button>
                </h3>
                <button type="button" hidden data-edit-jump="edit-contains"></button>
                <ul id="sortable"></ul>
            </div>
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

test('the Connections heading expands and collapses with tab focus and restored scroll', t => {
    const el = fixture(t);
    const expand = el('[data-edit-shortcut=connections]');
    const collapse = el('[data-edit-shortcut=content]');
    const content = el('[data-edit-target=content]');
    el('#poststuff').scrollTop = 320;
    assert.equal(collapse.hidden, true);
    const tab = el('[data-edit-target=connections]');
    assert.equal(expand.hidden, false);
    expand.click();
    assert.equal(el('form').dataset.editView, 'connections');
    assert.equal(tab.getAttribute('aria-pressed'), 'true');
    assert.equal(tab.ownerDocument.activeElement, tab);
    assert.equal(expand.hidden, true);
    assert.equal(collapse.hidden, false);
    el('#poststuff').scrollTop = 0;
    collapse.click();
    assert.equal(el('form').dataset.editView, 'content');
    assert.equal(el('#poststuff').scrollTop, 320);
    assert.equal(content.ownerDocument.activeElement, content);
    assert.equal(collapse.hidden, true);
    assert.equal(expand.hidden, false);
});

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
    el('#period input[type=date]').dispatchEvent(new w.Event('invalid'));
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
    assert.match(el('.edit-status').textContent, /Draft/);
    assert.match(el('[data-period-summary]').textContent, /2025/);
    el('.edit-date-jump').click();
    assert.ok(el('.edit-dates').open);
    assert.equal(w.document.activeElement, el('.edit-dates input'));
});

test('publication summary follows open and bounded periods inside the button', t => {
    const el = fixture(t);
    const summary = el('[data-period-summary]');
    const setDate = (selector, value) => {
        const input = el(selector);
        input.value = value;
        input.dispatchEvent(new input.ownerDocument.defaultView.Event('change', { bubbles: true }));
    };
    assert.equal(summary.closest('button'), el('[aria-controls=period]'));
    assert.match(summary.textContent, /^From .*2025/);
    setDate('#period input[name="dt:ymd:1:publication_end"]', '2026-03-05');
    assert.match(summary.textContent, /2025 – .*2026/);
    setDate('#period input[type=date]', '');
    assert.match(summary.textContent, /^Until .*2026/);
    setDate('#period input[name="dt:ymd:1:publication_end"]', '');
    assert.equal(summary.textContent, 'No dates set');
});

test('access summary ignores group fields outside the ACL panel', t => {
    const el = fixture(t, '<select name="content_group_id"><option>Unrelated group</option></select>');
    assert.equal(el('[data-access-summary]').textContent, '');
    assert.doesNotMatch(el('.edit-status').textContent, /Unrelated group/);
});

test('clicking the period and access summaries toggles their respective panels', t => {
    const el = fixture(t);
    const access = el('#edit-access');
    access.innerHTML = '<select name="content_group_id"><option>Editorial</option></select>';
    access.dispatchEvent(new access.ownerDocument.defaultView.Event('change', { bubbles: true }));
    el('[data-period-summary]').click();
    assert.equal(el('#period').hidden, false);
    el('[data-access-summary]').click();
    assert.equal(el('#period').hidden, true);
    assert.equal(access.hidden, false);
    el('[data-access-summary]').click();
    assert.equal(access.hidden, true);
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
    assert.doesNotMatch(el('.edit-status').textContent, /Members/);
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
    assert.equal(el('[aria-controls=period]').getAttribute('aria-expanded'), 'true');
    assert.equal(el('#period').hidden, false);
    assert.equal(el('#period .widget').hidden, false);
    assert.equal(w.document.activeElement, el('#rsc-tz'));
    assert.equal(el('.edit-dates').open, true);
});

test('the toolbar follows the visible translation, draft title and scroll boundary', async t => {
    const el = fixture(t, `
        <div id="translation-tabs"></div>
        <div id="edit-basics">
            <div class="tab-pane active" id="nl"><textarea class="field-title">Titel</textarea></div>
            <div class="tab-pane" id="en"><textarea class="field-title">Title</textarea></div>
        </div>`);
    const content = el('#poststuff');
    const w = content.ownerDocument.defaultView;
    const compact = el('.edit-compact-title');
    const input = el('#nl textarea');
    el('#translation-tabs').getBoundingClientRect = () => ({ bottom: 40 });
    input.getClientRects = () => [{}];
    input.getBoundingClientRect = () => ({ bottom: 135 - content.scrollTop });
    input.value = 'Gewijzigde titel';
    input.dispatchEvent(new w.Event('input'));
    assert.equal(compact.hidden, true);
    content.scrollTop = 96;
    content.dispatchEvent(new w.Event('scroll'));
    assert.equal(compact.hidden, false);
    assert.equal(compact.title, input.value);
    el('[data-edit-target=connections]').click();
    assert.equal(compact.textContent, input.value);
    content.scrollTop = 0; // A hidden scroller may lose its position.
    el('[data-edit-target=content]').click();
    assert.equal(content.scrollTop, 96);
    compact.click();
    assert.equal(content.scrollTop, 0);
    assert.equal(w.document.activeElement, input);
    assert.equal(compact.hidden, true);
    el('#nl').classList.remove('active');
    el('#en').classList.add('active');
    await Promise.resolve();
    el('[data-edit-target=tools]').click();
    assert.equal(compact.hidden, false);
    assert.equal(compact.textContent, 'Title');
    assert.equal(input.value, 'Gewijzigde titel');
});

test('status and dates share a panel independent of access settings', t => {
    const el = fixture(t);
    el('.edit-status').click();
    assert.equal(el('#period').hidden, false);
    el('[name=is_published]').click();
    assert.match(el('.edit-status').textContent, /Published/);
    assert.equal(el('#period').hidden, false);
    el('[data-period-summary]').click();
    assert.equal(el('#period').hidden, true);
    el('[data-period-summary]').click();
    assert.equal(el('#period').hidden, false);
    el('[aria-controls=edit-access]').click();
    assert.equal(el('#period').hidden, true);
    assert.equal(el('#edit-access').hidden, false);
});

test('live notes reuse a single edit button across the strip, header and views', async t => {
    const el = fixture(t, '', '', '<div id="admin-rsc-note"><div><button id="rsc-note-btn"></button></div></div>');
    const live = el('#admin-rsc-note > div');
    const w = live.ownerDocument.defaultView;
    assert.ok(el('.edit-actions #rsc-note-btn'));
    live.innerHTML = `<button type="button" id="rsc-note-btn"><span id="edit-note-text">First
        Second</span></button><button type="button" class="edit-note-toggle" aria-expanded="false" hidden></button>`;
    await Promise.resolve();
    const button = el('#rsc-note-btn');
    const toggle = el('.edit-note-toggle');
    assert.equal(el('.edit-toolbar + #admin-rsc-note #rsc-note-btn'), button);
    assert.equal(toggle.hidden, false);
    toggle.click();
    assert.equal(toggle.getAttribute('aria-expanded'), 'true');
    el('#poststuff').scrollTop = 300;
    el('#poststuff').dispatchEvent(new w.Event('scroll'));
    assert.equal(el('.edit-actions #rsc-note-btn'), button);
    for (const view of ['connections', 'tools']) {
        el('[data-edit-target=' + view + ']').click();
        assert.equal(el('.edit-toolbar + #admin-rsc-note #rsc-note-btn'), button);
    }
    el('[data-edit-target=content]').click();
    assert.equal(el('.edit-actions #rsc-note-btn'), button);
    el('#poststuff').scrollTop = 0;
    el('#poststuff').dispatchEvent(new w.Event('scroll'));
    assert.equal(el('.edit-toolbar + #admin-rsc-note #rsc-note-btn'), button);
    live.innerHTML = '<button id="rsc-note-btn"></button>';
    await Promise.resolve();
    assert.ok(el('.edit-actions #rsc-note-btn'));
    assert.equal(el('.edit-toolbar + #admin-rsc-note'), null);
});

test('live header indicators link only to available Details widgets', async t => {
    const el = fixture(t);
    const header = el('#edit_admin_header');
    const indicator = '<span data-edit-details="username-password" title="User account">User</span>';
    header.innerHTML = indicator;
    await Promise.resolve();
    assert.equal(el('.edit-details-jump'), null);

    el('#tools').innerHTML = '<div id="username-password" class="do_adminwidget"><button class="widget-toggle"></button></div>';
    const widget = el('#username-password');
    let opened = false;
    header.ownerDocument.defaultView.$ = node => ({
        data: key => node === widget && key === 'z-adminwidget' && { show() { opened = true; } }
    });
    header.innerHTML = indicator;
    await Promise.resolve();
    const button = el('.edit-details-jump');
    assert.equal(button.getAttribute('aria-controls'), widget.id);
    button.click();
    assert.equal(el('form').dataset.editView, 'tools');
    assert.ok(opened);
    assert.equal(header.ownerDocument.activeElement, el('.widget-toggle'));

    header.innerHTML = '';
    await Promise.resolve();
    assert.equal(el('.edit-details-jump'), null);
});
