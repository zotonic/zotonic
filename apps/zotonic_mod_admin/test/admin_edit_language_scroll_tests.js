const {test} = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');

test('language switching follows the corresponding field through delayed layout changes and stops on user input', () => {
    const handlers = {}, inputs = {}, frames = new Map();
    let nextFrame = 0, scrollY = 500, targetTop = 850, resize;
    const target = {isConnected: true, getClientRects: () => [1],
        getBoundingClientRect: () => ({top: targetTop - scrollY})};
    const nextPane = {classList: {contains: name => name === 'edit-language-nl'}};
    const pane = {classList: {contains: name => name === 'edit-language-en'},
        parentElement: {children: [nextPane]}, querySelectorAll: () => [anchor]};
    const anchor = {isConnected: true, getClientRects: () => [1],
        getBoundingClientRect: () => ({top: 100, bottom: 400, height: 300}),
        closest: () => pane, querySelector: () => ({id: 'rsc-body--en'})};
    const form = {querySelector: () => null, querySelectorAll: () => [anchor]};
    const document = {
        getElementById: id => id === 'rscform' ? form : id === 'rsc-body--nl' ? {closest: () => target} : null,
        querySelectorAll: () => [], addEventListener: (type, fn) => { inputs[type] = fn; }
    };
    const window = {innerHeight: 900, scrollBy: ({top}) => { scrollY += top; }};
    const context = {document, window,
        jQuery: () => ({on: (name, selector, fn) => { handlers[name.split('.')[0]] = fn; }}),
        requestAnimationFrame: fn => { frames.set(++nextFrame, fn); return nextFrame; },
        cancelAnimationFrame: id => frames.delete(id),
        setTimeout: () => 1, clearTimeout() {},
        ResizeObserver: class { constructor(fn) { resize = fn; } observe() {} disconnect() {} }
    };
    vm.runInNewContext(fs.readFileSync(require.resolve('../priv/lib/js/admin-edit-language-scroll.js'), 'utf8'), context);
    const tab = lang => ({closest: selector => selector === 'li' ? {getAttribute: () => lang} : form});
    const change = () => handlers.show.call(tab('nl'), {relatedTarget: tab('en')});
    const flush = () => { const callbacks = [...frames.values()]; frames.clear(); callbacks.forEach(fn => fn()); };
    change();
    // Synchronized tabs must not replace the original anchor.
    change();
    handlers.shown.call(tab('nl'));
    flush();
    assert.equal(target.getBoundingClientRect().top, 100);
    targetTop += 200;
    resize();
    flush();
    assert.equal(target.getBoundingClientRect().top, 100);
    inputs.wheel();
    targetTop += 100;
    resize();
    flush();
    assert.equal(target.getBoundingClientRect().top, 200);
});
