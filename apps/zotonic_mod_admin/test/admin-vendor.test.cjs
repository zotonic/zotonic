// Run with NODE_PATH pointing to Tiptap's node_modules directory.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

const asset = path => readFileSync(join(__dirname, '../..', path), 'utf8');

function page(t) {
    const { window } = new JSDOM('', { runScripts: 'outside-only' });
    t.after(() => window.close());
    return window;
}

const admin = 'zotonic_mod_admin/priv/lib/js/bootstrap3/bootstrap';
const shared = 'zotonic_mod_bootstrap/priv/lib/bootstrap/js/bootstrap';

test('admin and shared Bootstrap assets stay in sync', () => {
    for (const suffix of ['.js', '.min.js']) {
        assert.ok(asset(admin + suffix) === asset(shared + suffix), suffix);
    }
});

for (const suffix of ['.js', '.min.js']) {
    test('Bootstrap sanitizes loading labels and restores button text ' + suffix, async t => {
        const w = page(t);
        w.eval(asset('zotonic_mod_base/priv/lib/js/apps/jquery-latest.min.js'));
        w.eval(asset(admin + suffix));
        const button = w.$('<button>Save</button>').attr('data-loading-text', '<b data-note="temp">Saving</b>');
        const input = w.$('<input type="button">').attr('data-loading-text', 'Saving');
        const tick = () => new Promise(resolve => w.setTimeout(resolve, 0));
        button.button('loading');
        input.button('loading');
        await tick();
        assert.equal(button.html(), '<b>Saving</b>');
        assert.equal(input.val(), 'Saving');
        button.button('reset');
        await tick();
        assert.equal(button.text(), 'Save');
        assert.equal(button.prop('disabled'), false);
    });

    test('Bootstrap filters rich labels and falls back to text ' + suffix, t => {
        const w = page(t);
        w.eval(asset('zotonic_mod_base/priv/lib/js/apps/jquery-latest.min.js'));
        w.eval(asset(admin + suffix));
        const label = '<b data-note="temp">Help</b>';
        const options = { html: true, title: label, content: label, trigger: 'manual' };
        const tooltip = w.$('<button>').tooltip(options).data('bs.tooltip');
        const popover = w.$('<button>').popover(options).data('bs.popover');
        const labels = () => tooltip.tip().find('.tooltip-inner')
            .add(popover.tip().find('.popover-title, .popover-content')).get();
        tooltip.setContent();
        popover.setContent();
        assert.equal(labels().length, 3);
        for (const el of labels()) assert.equal(el.innerHTML, '<b>Help</b>');

        // Simulate a DOM without the detached document API in this window only.
        w.document.implementation.createHTMLDocument = undefined;
        tooltip.setContent();
        popover.setContent();
        for (const el of labels()) {
            assert.equal(el.childElementCount, 0);
            assert.equal(el.textContent, label);
        }
    });
}

test('Prism highlights the six bundled languages', t => {
    const w = page(t);
    w.Prism = { manual: true };
    w.eval(asset('zotonic_mod_base/priv/lib/js/prism.js'));
    const samples = {
        markup: '<p>Hello</p>', css: 'p { color: red }', clike: 'if (a) return;',
        javascript: 'const x = 1;', erlang: 'ok() -> true.', json: '{"ok":true}'
    };
    for (const [language, source] of Object.entries(samples)) {
        const code = w.document.createElement('code');
        code.className = 'language-' + language;
        code.textContent = source;
        w.Prism.highlightElement(code);
        assert.ok(code.querySelector('.token'), language);
        assert.equal(code.textContent, source);
    }
});
