// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

function templateScripts(name) {
    const source = readFileSync(join(__dirname, '../priv/templates', name), 'utf8');
    return [...source.matchAll(/{% javascript %}([\s\S]*?){% endjavascript %}/g)]
        .map(match => match[1]).join('\n')
        .replace(/{%[\s\S]*?%}/g, '')
        .replace(/{{ #block }}/g, 'new-block')
        .replace(/{{[\s\S]*?}}/g, '1');
}

function fixture(t) {
    const block = id => `<li id="${id}" class="block"><div class="widget"></div>
        <a class="block-remove"></a><a class="block-up"></a><a class="block-down"></a></li>`;
    const dom = new JSDOM(`<form id="edit"><div id="edit-blocks-wrapper">
        <ul id="edit-blocks">${block('first')}${block('second')}</ul>
        </div></form>${readFileSync(join(__dirname, '../priv/templates/_admin_undo.tpl'), 'utf8')}`, { runScripts: 'outside-only' });
    const w = dom.window;
    t.after(() => w.close());
    const load = path => w.eval(readFileSync(join(__dirname, '../../', path), 'utf8'));
    load('zotonic_mod_base/priv/lib/js/apps/jquery-latest.js');
    load('zotonic_mod_base/priv/lib/js/apps/jquery-ui-latest.min.js');
    load('zotonic_mod_base/priv/lib/js/modules/z.formdirty.js');
    load('zotonic_mod_admin/priv/lib/js/admin-undo.js');
    load('zotonic_mod_admin/priv/lib/js/admin-block-undo.js');
    w.$.fx.off = true;
    w.scrollBy = w.z_editor_save = w.z_editor_remove = w.z_editor_add =
        w.z_editor_init = w.z_admin_ensure_block_names = () => {};
    let confirmation;
    w.z_dialog_confirm = options => { confirmation = options; };
    const form = w.$('#edit').formdirty();
    let editorChanges = 0;
    form.on('z:editorChange.adminEditVersion', () => editorChanges++);
    w.eval(templateScripts('_admin_edit_blocks.tpl'));
    return { w, form, block, confirm: () => confirmation.on_confirm(),
        dirty: () => form.is('[data-formdirty]'), changes: () => editorChanges };
}

test('block initialization stays clean; inserting a new block marks edits', t => {
    const f = fixture(t);
    assert.equal(f.dirty(), false);
    f.w.$('#edit-blocks').append(f.block('new-block'));
    f.w.eval(templateScripts('_admin_edit_block_li.tpl'));
    assert.equal(f.dirty(), true);
    assert.equal(f.changes(), 1);
});

test('removing a block marks edits only after confirmation', t => {
    const f = fixture(t);
    f.w.$('#first .block-remove').trigger('click');
    assert.equal(f.dirty(), false);
    f.confirm();
    assert.equal(f.w.$('#first').length, 0);
    assert.equal(f.dirty(), true);
    assert.equal(f.changes(), 1);
});

for (const [id, direction] of [['first', 'down'], ['second', 'up']]) {
    test(`moving a block ${direction} marks edits`, t => {
        const f = fixture(t);
        f.w.$(`#${id} .block-${direction}`).trigger('click');
        assert.equal(f.w.$('#edit-blocks > li').first().attr('id'), 'second');
        assert.equal(f.dirty(), true);
        assert.equal(f.changes(), 1);
    });
}

test('dragging a block marks edits when sorting finishes', t => {
    const f = fixture(t);
    const list = f.w.$('#edit-blocks');
    const ui = { item: f.w.$('#second') };
    list.sortable('option', 'start').call(list[0], {}, ui);
    list.prepend(ui.item);
    list.sortable('option', 'stop').call(list[0], {}, ui);
    assert.equal(f.dirty(), true);
    assert.equal(f.changes(), 1);
});

for (const disconnect of [false, true]) {
    test(`${disconnect ? 'disconnecting' : 'connecting'} a page block marks edits`, t => {
        const f = fixture(t);
        f.w.$('#first').append(`<div class="block-page">
            <input type="hidden" name="blocks[].rsc_id" value="${disconnect ? '42' : ''}">
            <div class="rsc-item-wrapper" id="page-preview"></div>
            <a class="page-connect" href="#"></a><a class="page-disconnect" href="#"></a>
            </div>`);
        const notifications = [];
        f.w.z_notify = (message, args) => notifications.push({ message, args });
        f.w.z_event = () => {};
        assert.equal(f.dirty(), false);
        if (disconnect) {
            f.w.$('#first .page-disconnect').trigger('click');
        } else {
            f.w.$('#first .page-connect').trigger('click');
            assert.equal(f.dirty(), false);
            f.w.zAdminBlockConnectDone({ object_id: 42 });
        }
        assert.equal(f.w.$('#first input').val(), disconnect ? '' : '42');
        assert.equal(f.dirty(), true);
        assert.equal(f.changes(), 1);
        assert.equal(notifications.length, disconnect ? 0 : 1);
        if (!disconnect) assert.equal(notifications[0].args.z_target_id, 'page-preview');
    });
}
