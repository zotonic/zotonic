const {test} = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');

function setup() {
    const calls = [];
    let operation;
    const wrapper = {dataset: {deleted: 'Deleted', restored: 'Restored', moved: 'Moved', moveUndone: 'Move undone'}};
    const parent = {isConnected: true, insertBefore(item, sibling) {
        assert.equal(item, node); assert.equal(sibling, next); node.isConnected = true; calls.push('restore');
    }};
    const next = {parentElement: parent};
    const node = {isConnected: true, parentElement: parent, nextElementSibling: next,
        translations: {en: 'Unsaved content', nl: 'Onbewaarde inhoud'}, closest: () => wrapper};
    const context = {window: {zAdminUndo: {show(value) { operation = value; }}},
        jQuery: item => ({detach() { item.isConnected = false; }, remove() { calls.push('dispose'); },
            trigger() { return this; }}),
        z_editor_save: () => calls.push('save'), z_editor_remove: () => calls.push('remove'),
        z_editor_add: () => calls.push('add')};
    vm.runInNewContext(fs.readFileSync(require.resolve('../priv/lib/js/admin-block-undo.js'), 'utf8'), context);
    return {context, node, parent, next, calls, operation: () => operation};
}

test('block deletion offers shared undo with the original content and position', () => {
    const {context, node, calls, operation} = setup();
    context.window.zAdminDeleteBlock(node);
    assert.equal(node.isConnected, false);
    assert.equal(operation().message, 'Deleted');
    assert.equal(operation().undo(), true);
    assert.equal(node.isConnected, true);
    assert.deepEqual(node.translations, {en: 'Unsaved content', nl: 'Onbewaarde inhoud'});
    assert.deepEqual(calls, ['save', 'remove', 'restore', 'add']);
    context.window.zAdminDeleteBlock(node);
    operation().discard();
    assert.equal(calls.at(-1), 'dispose');
});

test('reorder undo preserves later edits and dismissing a move never deletes the block', () => {
    const {context, node, parent, next, calls, operation} = setup();
    const item = {node, parent, next};
    context.window.zAdminBlockPosition = () => ({parent, next});
    context.window.zAdminBlockMoved(item);
    assert.equal(operation(), undefined);
    context.window.zAdminBlockPosition = () => ({parent, next: null});
    context.window.zAdminBlockMoved(item);
    node.translations.en = 'Later edit';
    assert.equal(operation().undo(), true);
    assert.equal(node.translations.en, 'Later edit');
    assert.deepEqual(calls, ['save', 'remove', 'restore', 'add']);
    operation().discard();
    assert.equal(calls.includes('dispose'), false);
    node.isConnected = false;
    assert.equal(operation().undo(), false);
});

test('disconnect undo restores the preview but does not overwrite a new connection', () => {
    const {context, operation} = setup();
    const input = {value: '42'}, connect = {}, disconnect = {}, previewNode = {};
    let restored = false, disposed = false;
    const contents = {detach() { return this; }, remove() { disposed = true; }};
    const preview = {contents: () => contents, empty() { return this; }, append(value) {
        assert.equal(value, contents); restored = true;
    }};
    const block = {isConnected: true, dataset: {disconnected: 'Disconnected', connectionRestored: 'Restored'},
        closest: () => ({}), querySelector: selector => selector.startsWith('input') ? input
            : selector === '.page-connect' ? connect : selector === '.page-disconnect' ? disconnect : previewNode};
    context.jQuery = node => node === previewNode ? preview : {trigger() { return this; }};
    const trigger = {closest: () => block};
    context.window.zAdminDisconnectPage(trigger);
    assert.equal(input.value, '');
    assert.equal(connect.hidden, false);
    assert.equal(operation().undo(), true);
    assert.equal(input.value, '42');
    assert.equal(restored, true);
    context.window.zAdminDisconnectPage(trigger);
    input.value = '99';
    assert.equal(operation().undo(), false);
    assert.equal(input.value, '99');
    operation().discard();
    assert.equal(disposed, true);
});
