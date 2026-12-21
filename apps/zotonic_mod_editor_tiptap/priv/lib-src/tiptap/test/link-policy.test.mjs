// Exercise the shared policy adapter against the bundled TinyMCE, not a mock.
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { JSDOM } from 'jsdom';

const root = new URL('../../../../../', import.meta.url);
const scripts = await Promise.all([
    'zotonic_mod_editor_tinymce/priv/lib/js/tinymce-5.10.2/tinymce/tinymce.min.js',
    'zotonic_mod_editor_tinymce/priv/lib/js/tinymce-5.10.2/tinymce/themes/silver/theme.min.js',
    'zotonic_mod_editor_tinymce/priv/lib/js/tinymce-5.10.2/tinymce/icons/default/icons.min.js',
    'zotonic_mod_editor_tinymce/priv/lib/js/tinymce-5.10.2/tinymce/plugins/link/plugin.min.js',
    'zotonic_mod_base/priv/lib/js/z.editor-link-policy.js'
].map(path => readFile(new URL(path, root), 'utf8')));

test('translation dialogs use fresh resource approvals without reloading the overview', () => {
    const dom = new JSDOM('<form data-id="42"><textarea></textarea></form>', {
        url: 'https://local.test', runScripts: 'outside-only'
    });
    const w = dom.window;
    try {
        w.eval(scripts.at(-1));
        const url = 'https://example.test/?a=1&b=2';
        const form = w.document.querySelector('form');
        w.z_editor_link_policy.configure({ id: 42, urls: [], can_approve: true }, {});
        form.dataset.linkPolicy = JSON.stringify({ id: 42, urls: [url], can_approve: true });
        const policy = w.z_editor_link_policy.forField(form.querySelector('textarea'));
        assert.equal(policy.follows(url), true);
        policy.set(url, false);
        assert.equal(form.elements.namedItem('link_follow_url_list').value, '');
    } finally {
        w.close();
    }
});

test('TinyMCE link dialog approves a URL and undo restores nofollow', { timeout: 5000 }, async () => {
    const dom = new JSDOM('<!doctype html><html><body><form><textarea id="body"></textarea></form></body></html>', {
        url: 'https://local.test', runScripts: 'outside-only', pretendToBeVisual: true
    });
    const w = dom.window;
    w.matchMedia = () => ({ matches: false, addListener() {}, removeListener() {} });
    w.scrollTo = () => {};
    w.focus = () => {};
    w.Range.prototype.getBoundingClientRect = () => ({ top: 0, bottom: 0, left: 0, right: 0, width: 0, height: 0 });
    scripts.forEach(script => w.eval(script));
    w.z_editor_link_policy.configure({ id: null, can_approve: true, nofollow: true, noreferrer: true, urls: [] }, {
        allow: 'Allow follow', scope: 'Whole page', follow: 'Follow', nofollow: 'Nofollow', local: 'Local'
    });
    const textarea = w.document.querySelector('textarea');
    textarea.value = '<p><a href="https://external.test/page">Link</a></p>';
    try {
        const [editor] = await w.tinymce.init({ target: textarea, plugins: 'link', skin: false,
            content_css: false, menubar: false, toolbar: 'link',
            setup: editor => w.z_editor_link_policy.tinyMCE(editor, textarea) });
        assert.match(editor.getContent(), /nofollow/);
        // Exercise the real paste preprocessing event before replacement enters history.
        editor.selection.select(editor.getBody().querySelector('a'));
        const paste = editor.fire('PastePreProcess', { content: '<a href="https://external.test/page">Pasted</a>' });
        editor.undoManager.transact(() => editor.setContent('<p>' + paste.content + '</p>'));
        const policy = w.z_editor_link_policy.forField(textarea);
        assert.equal(policy.follows('https://external.test/page'), false);
        assert.match(editor.getContent(), /nofollow/);
        editor.undoManager.undo();
        editor.undoManager.redo();
        assert.equal(policy.follows('https://external.test/page'), false);
        editor.selection.select(editor.getBody().querySelector('a'));
        editor.execCommand('mceLink');
        await new Promise(resolve => w.setTimeout(resolve, 20));
        const dialog = w.document.querySelector('[role="dialog"]');
        assert.match(dialog.textContent, /Allow follow/);
        const checkbox = dialog.querySelector('input[type="checkbox"]');
        const help = w.document.getElementById(checkbox.getAttribute('aria-describedby'));
        assert.equal(help.textContent, 'Whole page');
        assert.ok(checkbox.compareDocumentPosition(help) & w.Node.DOCUMENT_POSITION_FOLLOWING);
        dialog.querySelector('input[type="checkbox"]').click();
        [...dialog.querySelectorAll('button')].find(button => button.textContent === 'Save').click();
        await new Promise(resolve => w.setTimeout(resolve, 20));
        const field = w.document.querySelector('[name="link_follow_url_list"]');
        assert.equal(field.value, 'https://external.test/page');
        assert.doesNotMatch(editor.getContent(), /nofollow/);
        assert.match(editor.getContent(), /noreferrer/);
        editor.undoManager.undo();
        assert.equal(field.value, '');
        assert.match(editor.getContent(), /nofollow/);
        editor.undoManager.redo();
        assert.equal(field.value, 'https://external.test/page');
    } finally { w.tinymce.remove(); w.close(); }
});

async function tinyPage(config = {}) {
    const w = new JSDOM('<!doctype html><form><textarea id="one"></textarea><textarea id="two"></textarea></form>', {
        url: 'https://local.test', runScripts: 'outside-only', pretendToBeVisual: true
    }).window;
    w.matchMedia = () => ({ matches: false, addListener() {}, removeListener() {} });
    w.scrollTo = w.focus = () => {};
    w.Range.prototype.getBoundingClientRect = () => ({ top: 0, bottom: 0, left: 0, right: 0, width: 0, height: 0 });
    scripts.forEach(script => w.eval(script));
    w.z_editor_link_policy.configure({ id: null, can_approve: true, nofollow: true,
        noreferrer: true, urls: [], ...config }, {
        allow: 'Allow follow', scope: 'Whole page', follow: 'Follow', nofollow: 'Nofollow', local: 'Local'
    });
    w.document.querySelectorAll('textarea').forEach(el => { el.value = '<p>Hello</p>'; });
    const editors = [];
    for (const target of w.document.querySelectorAll('textarea')) {
        editors.push(...await w.tinymce.init({ target, plugins: 'link', skin: false,
            content_css: false, menubar: false, toolbar: 'link',
            setup: editor => w.z_editor_link_policy.tinyMCE(editor, target) }));
    }
    editors.forEach(editor => {
        Object.defineProperty(editor.getWin().HTMLElement.prototype, 'innerText', {
            configurable: true, get() { return this.textContent; }
        });
        editor.getWin().focus = () => {};
    });
    const policy = w.z_editor_link_policy.forField(w.document.querySelector('textarea'));
    return { w, editors, policy, close() { w.tinymce.remove(); w.close(); } };
}

async function insertApproved(p, editor, url) {
    editor.selection.select(editor.getBody().querySelector('p'), true);
    editor.execCommand('mceLink');
    await new Promise(resolve => p.w.setTimeout(resolve, 20));
    const dialog = p.w.document.querySelector('[role="dialog"]');
    const input = dialog.querySelector('input[type="url"], input[type="text"]');
    input.value = url;
    input.dispatchEvent(new p.w.Event('input', { bubbles: true }));
    input.dispatchEvent(new p.w.Event('change', { bubbles: true }));
    const checkbox = dialog.querySelector('input[type="checkbox"]');
    if (!checkbox.checked) checkbox.click();
    [...dialog.querySelectorAll('button')].find(button => button.textContent === 'Save').click();
    await new Promise(resolve => p.w.setTimeout(resolve, 20));
}

test('TinyMCE insertion undo restores the previous approval and redo reapplies it', async () => {
    const url = 'https://external.test/new';
    for (const existing of [false, true]) {
        const p = await tinyPage({ urls: existing ? [url] : [] });
        try {
            const editor = p.editors[0];
            await insertApproved(p, editor, url);
            assert.equal(p.policy.follows(url), true);
            assert.match(editor.getContent(), /external.test/);
            editor.undoManager.undo();
            assert.doesNotMatch(editor.getContent(), /external.test/);
            assert.equal(p.policy.follows(url), existing);
            editor.undoManager.redo();
            assert.equal(p.policy.follows(url), true);
            assert.match(editor.getContent(), /external.test/);
        } finally { p.close(); }
    }
});

test('TinyMCE paste approvals follow history while ordinary deletion preserves them', async () => {
    const url = 'https://external.test/paste';
    const p = await tinyPage({ nofollow: false });
    try {
        const editor = p.editors[0];
        const paste = editor.fire('PastePreProcess', { content: `<a href="${url}">Pasted</a>` });
        editor.undoManager.transact(() => editor.setContent('<p>' + paste.content + '</p>'));
        assert.equal(p.policy.follows(url), true);
        editor.undoManager.undo();
        assert.equal(p.policy.follows(url), false);
        editor.undoManager.redo();
        assert.equal(p.policy.follows(url), true);
        editor.undoManager.transact(() => editor.setContent('<p>Deleted</p>'));
        assert.equal(p.policy.follows(url), true);
    } finally { p.close(); }
});

test('TinyMCE undo does not overwrite a later decision in another editor', async () => {
    const url = 'https://external.test/shared';
    const p = await tinyPage();
    try {
        await insertApproved(p, p.editors[0], url);
        await insertApproved(p, p.editors[1], url);
        p.editors[0].undoManager.undo();
        assert.equal(p.policy.follows(url), true);
        p.editors[0].undoManager.redo();
        assert.equal(p.policy.follows(url), true);
    } finally { p.close(); }
});
