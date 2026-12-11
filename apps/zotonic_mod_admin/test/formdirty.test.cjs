// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

function fixture(t) {
    const dom = new JSDOM('<form id="edit"><input name="title"><input name="z_edit_version" value="1"></form>',
        { runScripts: 'outside-only' });
    const w = dom.window;
    t.after(() => w.close());
    const load = path => w.eval(readFileSync(join(__dirname, '../../', path), 'utf8'));
    load('zotonic_mod_base/priv/lib/js/apps/jquery-latest.js');
    load('zotonic_mod_base/priv/lib/js/apps/jquery-ui-latest.min.js');
    load('zotonic_mod_base/priv/lib/js/modules/z.formdirty.js');
    w.cotonic = { broker: { subscribe() {}, unsubscribe() {},
        call: () => Promise.resolve({ payload: { status: 'ok', result: 1 } }) } };
    load('zotonic_mod_admin/priv/lib/js/z.admin-edit-version.js');
    const form = w.$('#edit').formdirty();
    w.z_admin_edit_version.watch('edit', 12);
    const navigate = () => {
        const event = new w.Event('beforeunload', { cancelable: true });
        w.dispatchEvent(event);
        return event.defaultPrevented;
    };
    return { w, form, navigate,
        edit: () => form.find('[name=title]').trigger('input'),
        submit: () => form.trigger('z:formSubmit'),
        saved: version => w.z_admin_edit_version.saved('edit', 12, version) };
}

test('typing without blur protects navigation; initialization stays clean', t => {
    const f = fixture(t);
    assert.equal(f.navigate(), false);
    f.edit();
    assert.equal(f.navigate(), true);
    f.form.formdirty(); // Reinitialization must not reset the dirty state.
    assert.equal(f.navigate(), true);
});

test('failed saves and unacknowledged submissions keep protecting edits', t => {
    const f = fixture(t);
    f.edit(); f.submit();
    assert.equal(f.navigate(), true);
    f.saved(null);
    assert.equal(f.navigate(), true);
});

test('successful save clears dirty state before Save and View navigation', t => {
    const f = fixture(t);
    f.edit(); f.submit(); f.saved(2);
    assert.equal(f.navigate(), false);
    assert.equal(f.form.attr('data-formdirty'), undefined);
});

test('changes made during saving remain dirty after acknowledgement', t => {
    const f = fixture(t);
    f.edit(); f.submit(); f.edit(); f.saved(2);
    assert.equal(f.navigate(), true);
    f.submit(); f.saved(3);
    assert.equal(f.navigate(), false);
});

test('rich editor events and multiple forms are protected independently', t => {
    const f = fixture(t);
    const other = f.w.$('<form><textarea></textarea></form>').appendTo('body').formdirty();
    other.trigger('z:editorChange');
    f.edit(); f.submit(); f.saved(2);
    assert.equal(f.navigate(), true);
    other.remove();
    assert.equal(f.navigate(), false);
});

test('detached and destroyed widgets do not block navigation', t => {
    const f = fixture(t);
    f.edit(); f.form.detach();
    assert.equal(f.navigate(), false);
    f.form.appendTo('body').formdirty('destroy');
    assert.equal(f.navigate(), false);
});

const mutationsDelivered = () => new Promise(resolve => setImmediate(resolve));

test('adding, removing and reordering controls mark the form dirty', async t => {
    const f = fixture(t);
    f.form.append('<div id="block"><input name="blocks[].name" value="new"></div>');
    await mutationsDelivered();
    assert.equal(f.navigate(), true);
    f.submit(); f.saved(2);
    assert.equal(f.navigate(), false);
    f.form.prepend(f.form.find('#block'));
    await mutationsDelivered();
    assert.equal(f.navigate(), true);
    f.submit(); f.saved(3);
    f.form.find('#block').remove();
    await mutationsDelivered();
    assert.equal(f.navigate(), true);
});

test('silent hidden value updates are observed and notify edit-version listeners', async t => {
    const f = fixture(t);
    f.form.append('<input type="hidden" name="blocks[].rsc_id" value="1">');
    f.submit(); f.saved(2);
    let changes = 0;
    f.form.on('z:editorChange.test', () => changes++);
    f.form.find('[name="blocks[].rsc_id"]').val('42');
    await mutationsDelivered();
    assert.equal(changes, 1);
    assert.equal(f.navigate(), true);
});

test('presentation changes, bookkeeping and disabled templates stay clean', async t => {
    const f = fixture(t);
    f.form.append('<div><span>Validation message</span><input name="template" disabled></div>');
    f.form.find('[name=title]').wrap('<div class="editor-wrapper"></div>');
    f.form.find('[name=z_edit_version]').attr('value', '2');
    f.form.find('[name=title]').attr('placeholder', 'Title').hide();
    await mutationsDelivered();
    assert.equal(f.navigate(), false);
});

test('pending mutations are flushed before submit and save acknowledgement', t => {
    const f = fixture(t);
    f.form.append('<input name="added">');
    f.submit(); f.saved(2);
    assert.equal(f.navigate(), false);
    f.submit();
    f.form.append('<input name="added-during-save">');
    f.saved(3);
    assert.equal(f.navigate(), true);
});

test('changing select options and enabling submitted fields mark dirty', async t => {
    const f = fixture(t);
    f.form.append('<select name="choice"><option value="1">One</option></select><input name="extra" disabled>');
    f.submit(); f.saved(2);
    f.form.find('select').append('<option value="2">Two</option>');
    await mutationsDelivered();
    assert.equal(f.navigate(), true);
    f.submit(); f.saved(3);
    f.form.find('[name=extra]').prop('disabled', false);
    await mutationsDelivered();
    assert.equal(f.navigate(), true);
});

test('destroying the widget disconnects mutation tracking', async t => {
    const f = fixture(t);
    f.form.formdirty('destroy');
    f.form.append('<input name="new">');
    await mutationsDelivered();
    assert.equal(f.form.is('[data-formdirty]'), false);
});
