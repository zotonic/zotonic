/* Run with NODE_PATH pointing to the Tiptap package's node_modules (jsdom). */
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');
const lib = join(__dirname, '../priv/lib/js');

async function fixture(t, center = true) {
    const dom = new JSDOM('<style>.modal-dialog { height: 200px; margin-top: 30px }</style>', {
        pretendToBeVisual: true, runScripts: 'outside-only'
    });
    t.after(() => dom.window.close());
    const { window } = dom;
    let height = 200, viewport = 800, scroll = 0;
    Object.defineProperty(window.document.documentElement, 'clientHeight', { get: () => viewport });
    Object.defineProperty(window, 'innerHeight', { get: () => viewport });
    const observers = [];
    const frames = new Map();
    let sequence = 0;
    window.requestAnimationFrame = fn => { frames.set(++sequence, fn); return sequence; };
    window.cancelAnimationFrame = id => frames.delete(id);
    window.ResizeObserver = class {
        constructor(callback) { this.callback = callback; observers.push(this); }
        observe() {}
        disconnect() { this.disconnected = true; }
    };
    window.HTMLElement.prototype.getClientRects = function() {
        return this.isConnected && this.style.display !== 'none'
            && (this.tagName !== 'DIALOG' || this.open) ? [{}] : [];
    };
    window.HTMLElement.prototype.getBoundingClientRect = function() {
        const top = parseFloat(this.style.marginTop || '30') - scroll;
        return { top, bottom: top + height, height };
    };
    window.eval(readFileSync(join(lib, 'apps/jquery-latest.js'), 'utf8'));
    const $ = window.jQuery;
    $.ui = { dialog: {} };
    $.widget = () => {};
    window.eval(readFileSync(join(__dirname,
        '../../zotonic_mod_admin/priv/lib-src/admin-bootstrap3/bootstrap-sass-3.4.1/assets/javascripts/bootstrap/modal.js'), 'utf8'));
    const wired = readFileSync(join(__dirname, '../../zotonic_mod_wires/priv/lib/js/apps/zotonic-wired.js'), 'utf8');
    window.eval(wired.slice(wired.indexOf('function z_dialog_open('), wired.indexOf('function z_dialog_overlay_open(')));
    window.z_editor_add = window.z_editor_remove = () => {};
    window.z_translate = text => text;
    // Model the native API, including jQuery's accidental invocation of show().
    window.HTMLDialogElement.prototype.show = function() { this.open = true; };
    window.HTMLDialogElement.prototype.showModal = function() {
        if (this.open) throw new Error('Already open as a non-modal dialog');
        this.open = true;
    };
    window.HTMLDialogElement.prototype.close = function() {
        this.open = false;
        this.dispatchEvent(new window.Event('close'));
    };
    window.eval(readFileSync(join(lib, 'modules/z.dialog.js'), 'utf8'));
    $.dialogAdd({ text: '<p>Body</p>', center });
    await new Promise(resolve => setTimeout(resolve, 10));
    const modal = window.document.querySelector('.modal-dialog');
    const flush = () => {
        const callbacks = [...frames.values()];
        frames.clear();
        callbacks.forEach(fn => fn());
    };
    flush();
    return { $, window, modal, observers, frames, flush,
        margin: () => parseFloat(window.getComputedStyle(modal).marginTop),
        grow(value) { height = value; observers.forEach(o => o.callback()); flush(); },
        resize(value) { viewport = value; window.dispatchEvent(new window.Event('resize')); flush(); },
        scroll(value) { scroll = value; }
    };
}

test('growth moves only enough to fit; fitting growth and shrink leave position unchanged', async t => {
    const f = await fixture(t);
    const initial = f.margin();
    f.grow(300);
    assert.equal(f.margin(), initial);
    f.grow(600);
    assert.equal(f.margin(), 170);
    f.grow(250);
    assert.equal(f.margin(), 170);
    f.grow(1000);
    assert.equal(f.margin(), 30);
});

test('viewport resize reclaims space without recentering when the viewport grows', async t => {
    const f = await fixture(t);
    f.resize(400);
    assert.equal(f.margin(), 170);
    f.resize(900);
    assert.equal(f.margin(), 170);
});

test('scrolled dialogs do not move their top farther out of view', async t => {
    const f = await fixture(t);
    const initial = f.margin();
    f.scroll(initial);
    f.grow(1200);
    assert.equal(f.margin(), initial);
});

test('center false is not observed or moved', async t => {
    const f = await fixture(t, false);
    assert.equal(f.observers.length, 0);
    f.resize(100);
    assert.equal(f.margin(), 30);
});

test('removal disconnects the observer and cancels pending placement', async t => {
    const f = await fixture(t);
    f.observers[0].callback();
    assert.equal(f.frames.size, 1);
    f.$.dialogRemove(f.$('#zmodal'));
    assert.equal(f.observers[0].disconnected, true);
    assert.equal(f.frames.size, 0);
    f.resize(400);
    assert.equal(f.frames.size, 0);
});


test('native modal lifecycle bubbles once and hide can veto all close paths', async t => {
    const f = await fixture(t);
    const dialog = f.$('#zmodal');
    assert.equal(dialog[0].tagName, 'DIALOG');
    assert.equal(dialog[0].open, true);
    assert.equal(dialog.attr('aria-labelledby'), 'zmodal-title');
    let hides = 0, hidden = 0;
    f.$(f.window.document).on('hide.bs.modal', () => hides++);
    f.$(f.window.document).on('hidden.bs.modal', () => hidden++);
    dialog.on('hide.bs.modal.block', event => event.preventDefault());
    f.$.dialogClose();
    assert.equal(dialog[0].open, true);
    assert.equal(hidden, 0);
    assert.equal(f.$.dialogAdd({text: 'replacement'}), undefined);
    assert.equal(f.window.document.querySelectorAll('#zmodal').length, 1);
    dialog.off('.block');
    dialog.modal('hide');
    assert.equal(hides, 3);
    assert.equal(hidden, 1);
    assert.equal(dialog[0].isConnected, false);
    assert.equal(f.window.document.body.style.overflow, '');
});

test('Escape closes only the top dialog and respects keyboard false', async t => {
    const f = await fixture(t);
    const child = f.$.dialogAdd({text: 'child', level: 'top', keyboard: false});
    child[0].dispatchEvent(new f.window.Event('cancel', {cancelable: true}));
    assert.equal(child[0].open, true);
    f.$.dialogClose();
    assert.equal(f.$('#zmodal')[0].open, true);
    assert.equal(f.window.document.body.style.overflow, 'hidden');
    f.$('#zmodal')[0].dispatchEvent(new f.window.Event('cancel', {cancelable: true}));
    assert.equal(f.window.document.querySelectorAll('dialog').length, 0);
    assert.equal(f.window.document.body.style.overflow, '');
});

test('closing a level cleans up children first and allows opening from hidden', async t => {
    const f = await fixture(t);
    f.$.dialogAdd({text: 'child', level: 'top'});
    const closed = [];
    f.$(f.window.document).on('hidden.bs.modal', event => closed.push(event.target.id));
    f.$('#zmodal').on('hidden.bs.modal', () => f.$.dialogAdd({text: 'next'}));
    f.$.dialogClose({level: 0});
    assert.deepEqual(closed, ['zmodal-1', 'zmodal']);
    assert.equal(f.$('#zmodal .modal-body').text(), 'next');
    assert.equal(f.window.document.body.style.overflow, 'hidden');
});

test('backdrop dismissal requires a press outside and respects static/false', async t => {
    const f = await fixture(t);
    for (const backdrop of ['static', false, true]) {
        const dialog = f.$.dialogAdd({text: '<button>Inside</button>', backdrop});
        dialog.find('button').last()[0].dispatchEvent(new f.window.Event('pointerdown', {bubbles: true}));
        dialog[0].click();
        assert.equal(dialog[0].open, true);
        dialog[0].dispatchEvent(new f.window.Event('pointerdown', {bubbles: true}));
        dialog[0].click();
        assert.equal(dialog[0].open, backdrop !== true);
    }
});

test('confirm/alert callbacks are scoped, explicit and respect close vetoes', async t => {
    const f = await fixture(t);
    const wired = readFileSync(join(__dirname, '../../zotonic_mod_wires/priv/lib/js/apps/zotonic-wired.js'), 'utf8');
    f.window.eval(wired.slice(wired.indexOf('function z_dialog_open('), wired.indexOf('function z_dialog_overlay_open(')));
    let first = 0, second = 0, cancelled = 0;
    f.window.z_dialog_confirm({text: 'first', on_confirm: () => first++});
    f.window.z_dialog_confirm({text: 'second', on_confirm: () => second++, on_cancel: () => cancelled++});
    f.$('#zmodal-2 .z-dialog-ok-button').trigger('click');
    assert.equal(second, 1);
    assert.equal(first, 0);
    f.$('#zmodal-1').on('hide.bs.modal.block', event => event.preventDefault());
    f.$('#zmodal-1 .z-dialog-ok-button').trigger('click');
    assert.equal(first, 0);
    f.$('#zmodal-1').off('.block');
    f.$('#zmodal-1 .z-dialog-ok-button').trigger('click');
    assert.equal(first, 1);
    f.window.z_dialog_alert({text: 'alert', on_confirm: () => second++});
    f.$('#zmodal')[0].dispatchEvent(new f.window.Event('cancel', {cancelable: true}));
    assert.equal(second, 1);
    assert.equal(cancelled, 0);
});

test('header dragging excludes controls, captures the pointer and stops recentering', async t => {
    const f = await fixture(t);
    const header = f.modal.querySelector('.modal-header');
    let captured;
    header.setPointerCapture = id => { captured = id; };
    header.hasPointerCapture = id => captured === id;
    header.releasePointerCapture = () => { captured = undefined; };
    f.modal.getBoundingClientRect = () => ({left: parseFloat(f.modal.style.marginLeft || '0'),
        top: f.margin(), width: 400, bottom: f.margin() + 200});
    const pointer = (target, type, x, y) => {
        const event = new f.window.Event(type, {bubbles: true, cancelable: true});
        Object.assign(event, {button: 0, isPrimary: true, pointerId: 1, clientX: x, clientY: y});
        target.dispatchEvent(event);
    };
    pointer(header.querySelector('button'), 'pointerdown', 10, 10);
    assert.equal(captured, undefined);
    pointer(header, 'pointerdown', 10, 10);
    assert.equal(captured, 1);
    pointer(header, 'pointermove', 60, 50);
    assert.equal(f.$('#zmodal').hasClass('z-dialog-dragged'), true);
    assert.equal(parseFloat(f.modal.style.marginLeft), 50);
    const margin = f.margin();
    f.grow(1000);
    assert.equal(f.margin(), margin);
    pointer(header, 'pointerup', 60, 50);
    assert.equal(captured, undefined);
    f.resize(100);
    assert.ok(f.margin() <= 92);
});

test('notifications follow the active dialog and survive its removal', async t => {
    const f = await fixture(t);
    f.window.eval(readFileSync(join(lib, 'modules/z.notice.js'), 'utf8'));
    f.$.fx.off = true;
    f.$.noticeAdd({text: 'Validation failed', stay: true});
    const notices = f.window.document.querySelector('.notice-wrap');
    assert.equal(notices.parentElement.id, 'zmodal');
    f.$.dialogAdd({text: 'child', level: 'top'});
    assert.equal(notices.parentElement.id, 'zmodal-1');
    f.$.dialogClose();
    assert.equal(notices.parentElement.id, 'zmodal');
    f.$.dialogClose();
    assert.equal(notices.parentElement, f.window.document.body);
    assert.match(notices.textContent, /Validation failed/);
});


function bootstrapDialog(f, level) {
    const dialog = f.$('<div class="modal" tabindex="-1"><div class="modal-dialog"><div class="modal-content">Bootstrap</div></div></div>')
        .appendTo(f.window.document.body);
    if (level !== undefined) dialog.attr('data-modal-level', level);
    return dialog.modal({show: true});
}

test('z_dialog_close hides a hard-coded Bootstrap dialog without removing its markup', async t => {
    const f = await fixture(t);
    f.window.z_dialog_close(0);
    const dialog = bootstrapDialog(f);
    assert.equal(f.window.document.querySelectorAll('.modal-backdrop').length, 1);
    f.window.z_dialog_close();
    assert.equal(dialog.data('bs.modal').isShown, false);
    assert.equal(dialog[0].isConnected, true);
    assert.equal(dialog[0].style.display, 'none');
    assert.equal(f.window.document.querySelectorAll('.modal-backdrop').length, 0);
    assert.equal(f.window.document.body.classList.contains('modal-open'), false);
    // Hidden template markup must not block a later native dialog.
    assert.ok(f.$.dialogAdd({text: 'Native again'}));
});

test('Bootstrap close vetoes are respected, including delegated handlers', async t => {
    const f = await fixture(t);
    f.window.z_dialog_close(0);
    const dialog = bootstrapDialog(f, 2);
    const veto = event => event.preventDefault();
    f.$(f.window.document).on('hide.bs.modal.block', '.modal', veto);
    assert.equal(f.$.dialogClose({level: 0}), false);
    assert.equal(dialog.data('bs.modal').isShown, true);
    assert.equal(f.$.dialogAdd({text: 'Must not replace blocked dialog'}), undefined);
    f.$(f.window.document).off('.block');
    f.window.z_dialog_close('top');
    assert.equal(dialog.data('bs.modal').isShown, false);
});

test('level close works across Bootstrap and native dialogs in descending order', async t => {
    const f = await fixture(t);
    f.window.z_dialog_close(0);
    const parent = bootstrapDialog(f);
    const child = f.$.dialogAdd({text: 'Native child', level: 'top'});
    assert.equal(child.attr('data-modal-level'), '1');
    f.window.z_dialog_close('top');
    assert.equal(child[0].isConnected, false);
    assert.equal(parent.data('bs.modal').isShown, true);
    f.$.dialogAdd({text: 'Native child again', level: 'top'});
    const closed = [];
    f.$(f.window.document).on('hide.bs.modal', event => closed.push(event.target.tagName));
    f.window.z_dialog_close(0);
    assert.deepEqual(closed, ['DIALOG', 'DIV']);
    assert.equal(parent.data('bs.modal').isShown, false);
    assert.equal(f.window.document.querySelectorAll('dialog[open], .modal-backdrop').length, 0);
    assert.equal(f.window.document.body.classList.contains('modal-open'), false);
});

test('survey deletion warnings leave questions, pages and references unchanged on Cancel, X and Escape', async t => {
    for (const kind of ['question', 'page']) {
        for (const dismissal of ['cancel', 'close', 'escape', 'custom', 'custom-jumps-only']) {
            const f = await fixture(t);
            const {window, $} = f;
            const surveyLib = join(__dirname, '../../zotonic_mod_survey/priv/lib/js');
            window.eval(readFileSync(join(surveyLib, 'admin_survey_editor_tools.js'), 'utf8'));
            window.eval(readFileSync(join(surveyLib, 'admin_survey_question_editor.js'), 'utf8'));
            const form = window.document.createElement('form');
            form.innerHTML = '<div id="survey"><ol class="pages">'
                + '<li class="page" id="page"><ul class="question-list"><li class="block" id="question">'
                + '<input class="block-name" value="question"></li><li class="block"><input class="block-name" value="neighbour"></li></ul></li>'
                + '<li class="page"><ul class="question-list"><li class="block" id="destination">'
                + '<input class="block-name" value="destination"></li></ul>'
                + '<input class="jump-target" value="question"><input class="jump-condition" value="question == 1"></li>'
                + '</ol></div>';
            window.document.body.append(form);
            const root = form.firstElementChild;
            const tools = Object.assign(Object.create(window.ZSurveyEditorTools.prototype), {
                root, pages: root.firstElementChild, cache: new Map([['question == 1', {status: 'ok', variables: ['question']}]]), refresh() {}, schedule() {},
                entries: [...root.querySelectorAll('.block')].map((node, index) => ({
                    node, name: node.querySelector('.block-name').value, page: index + 1, title: 'Question text'
                })),
                text: {pageNr: 'Page {n}', chooseReplacement: 'Choose another question', deleteUpdateConditions: 'Update conditions', page: 'Page', deleteRedirect: 'Redirect', deleteKeepTargets: 'Keep',
                    deleteNext: 'Next', deletePrevious: 'Previous', deleteNextPage: 'Next page', deletePreviousPage: 'Previous page',
                    deleteReferences: 'References', deletePageReferences: 'References', renameJumpsTargets: 'Jumps',
                    renameJumpsConditions: 'Conditions', deleteConditions: 'Review', deletePageReview: 'Review',
                    deleteReferencedTitle: 'Delete?', deleteReferencedPageTitle: 'Delete page?',
                    deleteQuestion: 'Delete', deletePage: 'Delete page', deleteCancel: 'Cancel'}
            });
            window.z_survey_editor_tools = tools;
            let undo;
            window.zAdminUndo = {show(operation) { undo = operation; }};
            window.z_editor_save = () => {
                if (!dismissal.startsWith('custom')) assert.fail('Dismissal must not start deletion');
            };
            const editor = Object.create(window.ZSurveyEditor.prototype);
            const before = form.innerHTML;
            editor[kind + '_delete'](kind);
            const dialog = [...window.document.querySelectorAll('dialog[open]')].at(-1);
            assert(dialog.textContent.includes('References'));
            if (kind === 'question') {
                const heading = dialog.querySelector('.survey-delete-question');
                assert.equal(heading.querySelector('strong').textContent, 'question');
                assert.equal(heading.querySelector('span').textContent, 'Question text');
                assert.equal(dialog.querySelector('.confirm').firstElementChild, heading);
            }
            // Selecting a redirect must not apply it before explicit confirmation.
            const radio = dialog.querySelector('input[type="radio"][value="1"]');
            assert(radio);
            radio.checked = true;
            radio.dispatchEvent(new window.Event('change', {bubbles: true}));
            assert.equal(form.innerHTML, before);
            if (dismissal.startsWith('custom')) {
                const replacement = dialog.querySelector('.survey-delete-replacement input[type="text"]');
                replacement.value = 'destination';
                replacement.dispatchEvent(new window.Event('change', {bubbles: true}));
                if (dismissal === 'custom-jumps-only') dialog.querySelector('.survey-delete-replacement input[type="checkbox"]').checked = false;
                const deletedNode = root.querySelector('#' + kind);
                $(dialog).find('.z-dialog-ok-button').trigger('click');
                assert.equal(deletedNode.isConnected, false);
                assert.equal(root.querySelector('.jump-target').value, 'destination');
                assert.equal(root.querySelector('.jump-condition').value,
                    dismissal === 'custom' ? 'destination == 1' : 'question == 1');
                assert.equal(undo.undo(), true);
                assert.equal(deletedNode.isConnected, true);
                assert.equal(root.querySelector('.jump-target').value, 'question');
                assert.equal(root.querySelector('.jump-condition').value, 'question == 1');
                continue;
            }
            if (dismissal === 'escape') dialog.dispatchEvent(new window.Event('cancel', {cancelable: true}));
            else $(dialog).find(dismissal === 'cancel' ? '.z-dialog-cancel-button' : '.close').trigger('click');
            assert.equal(dialog.open, false);
            assert.equal(form.innerHTML, before);
            assert.equal(root.querySelector('#' + kind).isConnected, true);
        }
    }
});

test('survey condition-reference rows update from cached validation without rebuilding unchanged controls', async t => {
    const f = await fixture(t);
    const {window} = f;
    window.eval(readFileSync(join(__dirname, '../../zotonic_mod_survey/priv/lib/js/admin_survey_editor_tools.js'), 'utf8'));
    const pages = window.document.createElement('ol');
    pages.innerHTML = '<li class="page"><ul class="question-list"><li class="block">'
        + '<header class="survey-question-heading"></header></li></ul></li>'
        + '<li class="page"><div class="page-jump"><input class="jump-condition" value="age &gt; 18"></div></li>';
    window.document.body.append(pages);
    const question = pages.querySelector('.block'), condition = pages.querySelector('input');
    let destination;
    const tools = Object.assign(Object.create(window.ZSurveyEditorTools.prototype), {
        pages, entries: [{node: question, name: 'age'}], cache: new Map(),
        text: {page: 'Page', conditionsFrom: 'Conditions on:', incomingConditionHelp: 'Go to condition'},
        go(node) { destination = node; }
    });
    tools.renderIncomingJumps();
    assert.equal(question.querySelector('.survey-incoming-conditions'), null);
    tools.cache.set(condition.value, {variables: ['age']});
    tools.renderIncomingJumps();
    const control = question.querySelector('.survey-incoming-conditions button');
    assert.equal(control.textContent, 'Page 2');
    control.click();
    assert.equal(destination, condition.parentElement);
    tools.renderIncomingJumps();
    assert.equal(question.querySelector('button'), control);
    condition.value = 'country == "age"';
    tools.cache.set(condition.value, {variables: ['country']});
    tools.renderIncomingJumps();
    assert.equal(question.querySelector('.survey-incoming-conditions'), null);
});

test('outline condition indicators update in place with accessible source pages', async t => {
    const f = await fixture(t);
    const {window} = f;
    window.eval(readFileSync(join(__dirname, '../../zotonic_mod_survey/priv/lib/js/admin_survey_editor_tools.js'), 'utf8'));
    const node = window.document.createElement('li');
    const control = window.document.createElement('button');
    control.title = 'age';
    control.innerHTML = '<span class="survey-outline-name">age</span>';
    const row = window.document.createElement('li');
    row.append(control);
    const entry = {node, name: 'age'};
    let opened;
    const tools = Object.assign(Object.create(window.ZSurveyEditorTools.prototype), {
        entries: [entry], incomingJumps: new Map([[entry, new Map([[1, {}]])]]),
        openReferences(node, kind) { opened = kind; }, outlineButtons: new Map([[node, control]]),
        incomingConditionSources: new Map([['age', new Map([[10, {}], [2, {}]])]]),
        text: {page: 'Page', jumpsFrom: 'Jumps from:', conditionsFrom: 'Conditions on:'}
    });
    tools.updateOutlineReferences();
    const indicator = row.querySelector('.survey-outline-condition');
    assert.equal(indicator.getAttribute('aria-label'), 'Conditions on: Page 2, Page 10');
    assert(row.querySelector('.survey-outline-incoming'));
    tools.updateOutlineReferences();
    assert.equal(row.querySelector('.survey-outline-condition'), indicator);
    assert.equal(indicator.tagName, 'BUTTON');
    indicator.click();
    assert.equal(opened, 'condition');
    row.querySelector('.survey-outline-incoming').click();
    assert.equal(opened, 'incoming');
    assert.equal(control.querySelector('button'), null);
    tools.incomingConditionSources.clear();
    tools.updateOutlineReferences();
    assert.equal(row.querySelector('.survey-outline-condition'), null);
    assert.equal(control.title, 'age');
});

test('outline reference dialogs list every source and navigate to the selected jump or condition', async t => {
    const f = await fixture(t);
    const {window} = f;
    window.eval(readFileSync(join(__dirname, '../../zotonic_mod_survey/priv/lib/js/admin_survey_editor_tools.js'), 'utf8'));
    const pages = window.document.createElement('ol');
    pages.innerHTML = '<li class="page"><ul><li class="block"><input class="block-name" value="age"></li></ul></li>'
        + '<li class="page"><div class="page-jump"><input class="jump-target" value="age"><input class="jump-condition" value="age &gt; 18"></div>'
        + '<div class="page-jump"><input class="jump-target" value="age"><input class="jump-condition" value="age &lt; 10"></div></li>';
    window.document.body.append(pages);
    const node = pages.querySelector('.block');
    let destination;
    const tools = Object.assign(Object.create(window.ZSurveyEditorTools.prototype), {
        pages, entries: [{node, name: 'age'}],
        cache: new Map([['age > 18', {variables: ['age']}], ['age < 10', {variables: ['age']}]]),
        text: {page: 'Page', pageJump: 'Page jump', renameJumpsTargets: 'Incoming jumps', renameJumpsConditions: 'Conditions'},
        go(input) { destination = input; }
    });
    for (const kind of ['incoming', 'condition']) {
        tools.openReferences(node, kind);
        const dialog = [...window.document.querySelectorAll('dialog[open]')].at(-1);
        const links = dialog.querySelectorAll('[data-reference-index]');
        assert.equal(links.length, 2);
        assert(links[1].textContent.includes('Page 2'));
        assert(links[1].textContent.includes('age < 10'));
        links[1].click();
        assert.equal(destination, pages.querySelectorAll(kind === 'condition' ? '.jump-condition' : '.jump-target')[1]);
        assert.equal(dialog.open, false);
    }
});

test('blank custom-button and conditional-jump destinations are problems, but unused jump rows are allowed', async t => {
    const f = await fixture(t);
    const {window} = f;
    window.eval(readFileSync(join(__dirname, '../../zotonic_mod_survey/priv/lib/js/admin_survey_editor_tools.js'), 'utf8'));
    const pages = window.document.createElement('ol');
    pages.innerHTML = '<li class="page"><ul><li class="block"><input class="block-name" value="button">'
        + '<div><input id="button-target" name="blocks[].target"></div></li></ul>'
        + '<div class="jump-list"><div class="page-jump"><div><input id="condition" class="jump-condition" value="true"></div>'
        + '<div><input id="jump-target" class="jump-target"></div></div></div></li>';
    window.document.body.append(pages);
    const panel = window.document.createElement('aside');
    panel.innerHTML = '<ul class="survey-problem-list"></ul><span class="survey-problem-count"></span><span class="survey-validation-status"></span>';
    const block = pages.querySelector('.block');
    const tools = Object.assign(Object.create(window.ZSurveyEditorTools.prototype), {
        root: pages, pages, tools: panel, entries: [{node: block, name: 'button', page: 1}],
        cache: new Map([['true', {status: 'ok', variables: []}]]),
        text: {missingDestination: 'Choose a destination.', page: 'Page', pageJump: 'Page jump', valid: 'Valid'}
    });
    const buttonTarget = pages.querySelector('#button-target'), jumpTarget = pages.querySelector('#jump-target');
    for (const empty of ['', '   ']) {
        buttonTarget.value = jumpTarget.value = empty;
        tools.renderProblems();
        assert.equal(panel.querySelectorAll('li').length, 2);
        assert.equal(buttonTarget.getAttribute('aria-invalid'), 'true');
        assert.equal(jumpTarget.getAttribute('aria-invalid'), 'true');
    }
    buttonTarget.value = 'submit';
    pages.querySelector('.jump-condition').value = '   ';
    tools.renderProblems();
    assert.equal(panel.querySelectorAll('li').length, 0);
    assert.equal(jumpTarget.getAttribute('aria-invalid'), 'false');
    for (const value of ['stop', 'submit', 'button']) {
        buttonTarget.value = jumpTarget.value = value;
        tools.renderProblems();
        assert.equal(panel.querySelectorAll('li').length, 0);
    }
});

test('conditions show linked question names and text while preserving unchanged controls', async t => {
    const f = await fixture(t);
    const {window} = f;
    window.eval(readFileSync(join(__dirname, '../../zotonic_mod_survey/priv/lib/js/admin_survey_editor_tools.js'), 'utf8'));
    const parent = window.document.createElement('div');
    const input = window.document.createElement('input');
    parent.append(input);
    const node = window.document.createElement('li');
    let destination;
    const tools = Object.assign(Object.create(window.ZSurveyEditorTools.prototype), {
        text: {page: 'Page', questionsUsed: 'Questions used:'}, go(question) { destination = question; }
    });
    const entries = [{node, name: 'age', page: 3, title: 'What is your age? <not markup>'}];
    tools.renderConditionQuestions(input, entries);
    const control = parent.querySelector('button');
    assert.equal(control.querySelector('.survey-item-name').textContent, 'Page 3 · age');
    assert.equal(control.querySelector('.survey-item-caption').textContent, entries[0].title);
    assert.equal(control.querySelector('not'), null);
    control.click();
    assert.equal(destination, node);
    tools.renderConditionQuestions(input, entries);
    assert.equal(parent.querySelector('button'), control);
    tools.renderConditionQuestions(input, []);
    assert.equal(parent.querySelector('.survey-condition-questions'), null);
});

async function surveyDeletionFixture(t, {expression = 'question == 1', result, replacement = 'replacement'} = {}) {
    const f = await fixture(t);
    const {window, $} = f;
    window.eval(readFileSync(join(__dirname, '../../zotonic_mod_survey/priv/lib/js/admin_survey_editor_tools.js'), 'utf8'));
    const form = window.document.createElement('form');
    form.innerHTML = '<div><ol><li class="page" id="deleted-page"><ul class="question-list">'
        + '<li class="block" id="deleted-question"><input class="block-name" value="question"></li></ul></li>'
        + '<li class="page"><ul class="question-list"><li class="block" id="replacement"><input class="block-name"></li></ul>'
        + '<div class="page-jump"><input class="jump-target" value="question"><input class="jump-condition"></div></li></ol></div>';
    window.document.body.append(form);
    const root = form.firstElementChild, pages = root.firstElementChild;
    const target = pages.querySelector('.jump-target'), condition = pages.querySelector('.jump-condition');
    const question = pages.querySelector('#deleted-question'), page = pages.querySelector('#deleted-page');
    pages.querySelector('#replacement input').value = replacement;
    condition.value = expression;
    let undo;
    window.z_editor_save = window.z_editor_remove = window.z_editor_add = () => {};
    window.zAdminUndo = {show(value) { undo = value; }};
    const tools = Object.assign(Object.create(window.ZSurveyEditorTools.prototype), {
        root, pages, cache: new Map(result ? [[expression, result]] : []), refresh() {}, schedule() {},
        entries: [...pages.querySelectorAll('.block')].map((node, index) => ({
            node, name: node.querySelector('.block-name').value, page: index + 1, title: 'Question text'
        })),
        text: {page: 'Page', pageNr: 'Page {n}', chooseReplacement: 'Choose another question', deleteUpdateConditions: 'Update conditions',
            deleteUncheckedConditions: 'Some conditions could not be checked yet.',
            deleteUnrewritableConditions: 'Nothing was deleted. These expressions could not be updated safely.',
            deleteChooseValidReplacement: 'Nothing was deleted. Choose a valid replacement.',
            deleteRedirect: 'Redirect', deleteKeepTargets: 'Keep', deleteNext: 'Next', deletePrevious: 'Previous',
            deleteNextPage: 'Next page', deletePreviousPage: 'Previous page', deleteReferences: 'References', deletePageReferences: 'References',
            renameJumpsTargets: 'Jumps', renameJumpsConditions: 'Conditions', deleteConditions: 'Review', deletePageReview: 'Review',
            deleteReferencedTitle: 'Delete?', deleteReferencedPageTitle: 'Delete page?', deleteQuestion: 'Delete', deletePage: 'Delete page', deleteCancel: 'Cancel'}
    });
    const topDialog = () => [...window.document.querySelectorAll('dialog[open]')].at(-1);
    return {...f, form, tools, target, condition, question, page, topDialog, undo: () => undo};
}

test('deleting questions or pages warns about encoded conditions before validation completes or fails', async t => {
    for (const kind of ['question', 'page']) {
        for (const status of [undefined, 'pending', 'unavailable', 'error']) {
            const f = await surveyDeletionFixture(t, {expression: 'question == &#39;yes&#39;', result: status ? {status} : undefined});
            // No incoming jump: the uncertain condition must be sufficient to stop deletion.
            f.target.value = 'submit';
            f.tools.deleteItem(f[kind]);
            const dialog = f.topDialog();
            assert(dialog.textContent.includes('Some conditions could not be checked yet.'));
            assert(dialog.textContent.includes('Conditions'));
            assert.equal(f[kind].isConnected, true);
            f.$(dialog).find('.z-dialog-cancel-button').trigger('click');
            assert.equal(f[kind].isConnected, true);
            assert.equal(f.condition.value, 'question == &#39;yes&#39;');
            assert.equal(f.undo(), undefined);
        }
    }
});

test('unrewritable selected condition updates block deletion and all jump changes atomically', async t => {
    const cases = [
        {replacement: 'new-name', expression: 'question > 1', result: {status: 'ok', variables: ['question']}},
        {replacement: 'and', expression: 'question > 1', result: {status: 'ok', variables: ['question']}},
        {replacement: 'replacement', expression: 'question == &#39;yes&#39;', result: {status: 'ok', variables: ['question']}},
        {replacement: 'replacement', expression: 'question > 1', result: {status: 'pending'}}
    ];
    for (const kind of ['question', 'page']) {
        for (const options of cases) {
            const f = await surveyDeletionFixture(t, options);
            f.tools.deleteItem(f[kind]);
            let dialog = f.topDialog();
            const input = dialog.querySelector('.survey-delete-replacement input[type="text"]');
            input.value = options.replacement;
            input.dispatchEvent(new f.window.Event('change', {bubbles: true}));
            assert(dialog.querySelector('.survey-delete-replacement input[type="checkbox"]').checked);
            f.$(dialog).find('.z-dialog-ok-button').trigger('click');
            assert.equal(f[kind].isConnected, true);
            assert.equal(f.target.value, 'question');
            assert.equal(f.condition.value, options.expression);
            assert.equal(f.undo(), undefined);
            dialog = f.topDialog();
            assert(dialog.textContent.includes('Nothing was deleted.'));
            assert(dialog.textContent.includes(options.expression));
            assert(dialog.textContent.includes('Page 2'));
            // Explicitly leaving conditions unchanged remains available on retry.
            f.$(dialog).find('.z-dialog-ok-button').trigger('click');
            f.tools.deleteItem(f[kind]);
            dialog = f.topDialog();
            const retryInput = dialog.querySelector('.survey-delete-replacement input[type="text"]');
            retryInput.value = options.replacement;
            retryInput.dispatchEvent(new f.window.Event('change', {bubbles: true}));
            dialog.querySelector('.survey-delete-replacement input[type="checkbox"]').checked = false;
            f.$(dialog).find('.z-dialog-ok-button').trigger('click');
            assert.equal(f[kind].isConnected, false);
            assert.equal(f.target.value, options.replacement);
            assert.equal(f.condition.value, options.expression);
            assert.equal(f.undo().undo(), true);
            assert.equal(f[kind].isConnected, true);
            assert.equal(f.target.value, 'question');
        }
    }
});
