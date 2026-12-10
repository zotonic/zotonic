// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

function fixture(t) {
    const dom = new JSDOM(`<form id="form"><div id="widget"><div class="widget-content" style="display:none">
        <ul><li class="active"><a href="#first" data-toggle="tab">First</a></li>
        <li><a href="#second" data-toggle="tab">Second</a></li></ul>
        <div class="tab-content"><div id="first" class="tab-pane active"></div>
        <div id="second" class="tab-pane"><input id="field" value="bad"></div></div>
        </div></div></form>`, { pretendToBeVisual: true, runScripts: 'outside-only' });
    t.after(() => dom.window.close());
    const w = dom.window;
    const load = path => w.eval(readFileSync(join(__dirname, '../../', path), 'utf8'));
    load('zotonic_mod_base/priv/lib/js/apps/jquery-latest.js');
    load('zotonic_mod_admin/priv/lib/js/bootstrap3/bootstrap.js');
    load('zotonic_mod_wires/priv/lib/js/modules/livevalidation-1.3.js');
    load('zotonic_mod_admin/priv/lib/js/admin-validation.js');
    let opened = 0, scrolled = 0;
    w.$('#widget').data('z-adminwidget', { show() { opened++; w.$('.widget-content').show(); } });
    w.HTMLElement.prototype.getClientRects = function() {
        return w.$('.widget-content').css('display') !== 'none' && w.$('#second').hasClass('active') ? [{}] : [];
    };
    w.HTMLElement.prototype.scrollIntoView = () => { scrolled++; };
    const field = w.document.getElementById('field');
    const validator = new w.LiveValidation(field);
    w.$(field).data("z_live_validation", validator);
    validator.add(w.Validate.Length, { minimum: 6, tooShortMessage: 'Minimaal 6 tekens.' });
    const form = w.LiveValidationForm.getInstance(w.document.getElementById('form'));
    return { w, field, validator, form, opened: () => opened, scrolled: () => scrolled };
}

test('failed submit opens the widget and inactive tab, then focuses the error', async t => {
    const f = fixture(t);
    let submitted = false;
    f.form.onValidSubmit = () => { submitted = true; };
    f.form.element.dispatchEvent(new f.w.Event('submit', { bubbles: true, cancelable: true }));
    await new Promise(resolve => setTimeout(resolve, 150));
    assert.equal(submitted, false);
    assert.equal(f.opened(), 1);
    assert.equal(f.w.$('#second').hasClass('active'), true);
    assert.equal(f.w.document.activeElement, f.field);
    assert.ok(f.scrolled() > 0);
    assert.match(f.form.element.textContent, /Minimaal 6 tekens/);
});

test('field validation while typing does not navigate away from the active tab', t => {
    const f = fixture(t);
    f.validator.validate();
    assert.equal(f.opened(), 0);
    assert.equal(f.w.$('#first').hasClass('active'), true);
});

test('async failure reveals the field and retains custom form callbacks', async t => {
    const f = fixture(t);
    let callback = 0;
    f.form.onInvalid = () => callback++;
    f.validator.validationFailed = true;
    f.form.submitWaitForAsync = [f.validator];
    f.form.asyncResult(f.validator, false);
    await new Promise(resolve => setTimeout(resolve, 30));
    assert.equal(callback, 1);
    assert.equal(f.opened(), 1);
    assert.equal(f.w.document.activeElement, f.field);
});

test('empty custom messages do not fall back to English', t => {
    const f = fixture(t);
    assert.throws(() => f.w.Validate.Length('x', { minimum: 6, tooShortMessage: '' }), error => error.message === '');
});
