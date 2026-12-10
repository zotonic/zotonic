// Run with: node --test apps/zotonic_mod_wires/test/livevalidation-select.test.js
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { runInNewContext } = require('node:vm');
const { join } = require('node:path');
const context = {};
runInNewContext(readFileSync(join(__dirname, '../priv/lib/js/modules/livevalidation-1.3.js'), 'utf8'), context);
const { LiveValidation, Validate } = context;
const wired = readFileSync(join(__dirname, '../priv/lib/js/apps/zotonic-wired.js'), 'utf8');
const start = wired.indexOf('  $.fieldValue = function');
const end = wired.indexOf('\n  };', start) + 5;
const serializer = { $: {} };
runInNewContext(wired.slice(start, end), serializer);
function select(multiple, values) {
    return { name: 'choices', type: multiple ? 'select-multiple' : 'select-one',
        tagName: 'SELECT', multiple, selectedIndex: values.length ? 0 : -1,
        options: values.map(value => ({ value, selected: true, disabled: false,
            parentElement: { tagName: 'SELECT' } })) };
}
function value(element) {
    return LiveValidation.prototype.getValue.call({ elementType: LiveValidation.SELECT, element });
}
test('multi-select validation and submission retain all selected values', () => {
    const el = select(true, ['alpha', 'beta']);
    assert.deepEqual(Array.from(value(el)), ['alpha', 'beta']);
    assert.deepEqual(Array.from(serializer.$.fieldValue(el)), ['alpha', 'beta']);
    assert.equal(Validate.Presence(value(el)), true);
});
test('required multi-select rejects no selection and empty placeholders', () => {
    assert.deepEqual(Array.from(value(select(true, []))), []);
    assert.throws(() => Validate.Presence(value(select(true, []))));
    assert.throws(() => Validate.Presence(value(select(true, ['']))));
    assert.equal(serializer.$.fieldValue(select(true, [])), null);
});
test('disabled options and option groups are omitted from successful values', () => {
    const el = select(true, ['alpha', 'beta', 'gamma']);
    el.options[1].disabled = true;
    el.options[2].parentElement = { tagName: 'OPTGROUP', disabled: true };
    assert.deepEqual(Array.from(value(el)), ['alpha']);
    assert.deepEqual(Array.from(serializer.$.fieldValue(el)), ['alpha']);
});
test('single select retains its scalar contract', () => {
    const el = select(false, ['alpha']);
    assert.equal(value(el), 'alpha');
    assert.equal(serializer.$.fieldValue(el), 'alpha');
    assert.equal(value(select(false, [])), '');
});


function validate(element, validations) {
    const validator = Object.create(LiveValidation.prototype);
    Object.assign(validator, {
        element, elementType: LiveValidation.SELECT, validations,
        displayMessageWhenEmpty: false
    });
    return validator.doValidations(true);
}

test('optional empty multi-select passes format validation', () => {
    const validations = [{ type: Validate.Format, params: { pattern: /^[a-z]+$/ } }];
    assert.equal(validate(select(true, []), validations), true);
    assert.equal(validate(select(true, ['']), validations), true);
    assert.equal(validate(select(true, ['alpha', 'beta']), validations), true);
    assert.equal(validate(select(true, ['alpha', '123']), validations), false);
    assert.equal(validate(select(true, []), [
        ...validations, { type: Validate.Presence, params: {} }
    ]), false);
});

test('inclusion validates every selected option', () => {
    const validations = [{ type: Validate.Inclusion, params: { within: ['alpha', 'beta'] } }];
    assert.equal(validate(select(true, ['alpha', 'beta']), validations), true);
    assert.equal(validate(select(true, ['alpha', 'unknown']), validations), false);
    assert.equal(validate(select(true, []), validations), true);
    assert.equal(validate(select(false, ['alpha']), validations), true);
    assert.equal(validate(select(false, ['unknown']), validations), false);
});

test('custom and asynchronous validators still receive the complete array once', () => {
    for (const result of [true, false, 'async']) {
        let calls = 0;
        const validations = [{ type: Validate.Custom, params: { against: values => {
            calls++;
            assert.deepEqual(Array.from(values), ['alpha', 'beta']);
            return result;
        } } }];
        assert.equal(validate(select(true, ['alpha', 'beta']), validations), result);
        assert.equal(calls, 1);
    }
});
