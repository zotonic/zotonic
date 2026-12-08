const {test} = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');

function setup() {
    const handlers = {}, timers = new Map();
    let nextTimer = 0, hovered = false;
    const control = name => ({addEventListener: (type, fn) => { handlers[name + ':' + type] = fn; },
        focus() { document.activeElement = this; }});
    const undo = control('undo'), dismiss = control('dismiss'), status = {};
    const banner = {hidden: true, matches: () => hovered,
        contains: element => element === undo || element === dismiss,
        addEventListener: (type, fn) => { handlers[type] = fn; },
        querySelector: selector => selector === '[role="status"]' ? status
            : selector === '.admin-undo-action' ? undo : dismiss};
    const document = {activeElement: null, body: {append() {}},
        getElementById: () => ({content: {firstElementChild: {cloneNode: () => banner}}})};
    const context = {window: {}, document, queueMicrotask: fn => fn(),
        setTimeout: (fn, delay) => { timers.set(++nextTimer, {fn, delay}); return nextTimer; },
        clearTimeout: id => timers.delete(id)};
    vm.runInNewContext(fs.readFileSync(require.resolve('../priv/lib/js/admin-undo.js'), 'utf8'), context);
    return {api: context.window.zAdminUndo, handlers, timers, banner, undo, dismiss, status, document,
        hover(value) { hovered = value; handlers[value ? 'mouseenter' : 'mouseleave'](); }};
}

test('one shared banner replaces operations and disposes retained data exactly once', () => {
    const {api, handlers, timers, banner, status} = setup();
    let discarded = 0, restored = 0;
    api.show({message: 'Block deleted', discard: () => discarded++, undo() {}});
    api.show({message: 'Question moved', undone: 'Move undone',
        discard: () => discarded++, undo() { restored++; return true; }});
    assert.equal(discarded, 1);
    assert.equal(status.textContent, 'Question moved');
    assert.equal([...timers.values()][0].delay, 15000);
    handlers['undo:click']();
    assert.equal(restored, 1);
    assert.equal(status.textContent, 'Move undone');
    assert.equal([...timers.values()][0].delay, 4000);
    api.dismiss();
    assert.equal(discarded, 1, 'successful undo does not discard restored nodes');
    assert.equal(banner.hidden, true);
});

test('expiry pauses for hover and focus, and failed undo releases retained content', () => {
    const {api, handlers, timers, hover, undo, dismiss, document, banner} = setup();
    let discarded = 0;
    const operation = {message: 'Deleted', undo: () => false, discard: () => discarded++};
    api.show(operation);
    hover(true);
    assert.equal(timers.size, 0);
    document.activeElement = undo;
    handlers.focusin();
    hover(false);
    assert.equal(timers.size, 0, 'leaving hover does not expire a focused banner');
    document.activeElement = null;
    handlers.focusout();
    assert.equal(timers.size, 1);
    handlers['undo:click']();
    assert.equal(discarded, 1);
    assert.equal(banner.hidden, true);
    api.show({...operation, undo: () => true});
    document.activeElement = undo;
    handlers['undo:click']();
    assert.equal(document.activeElement, dismiss);
    assert.equal(undo.hidden, true);
    document.activeElement = null;
    handlers.focusout();
    [...timers.values()][0].fn();
    assert.equal(banner.hidden, true);
    assert.equal(discarded, 1);
});
