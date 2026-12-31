const {test} = require('node:test');
const assert = require('node:assert/strict');
const {parse, format, label, monthDays} = require('../priv/lib/js/admin_survey_date_limit.js');

test('the notations of z_datetime:to_datetime/1 are read and saved in one notation', () => {
    for (const [value, saved] of [
        ['', ''], ['  ', ''], ['today', 'today'], ['now', 'today'],
        ['tomorrow', '+1 day'], ['yesterday', '-1 day'],
        ['-5 year', '-5 years'], ['+ 2 weeks', '+2 weeks'], ['+1 month', '+1 month'], ['-week', '-1 week'],
        ['2026-12-22', '2026-12-22'], ['2026/1/5', '2026-01-05'],
        ['22-12-2026', '2026-12-22'], ['22/12/2026', '2026-12-22']
    ]) {
        assert.equal(format(parse(value)), saved, value);
    }
});

test('a value that is not a limit is kept as it is', () => {
    for (const value of ['12/22/2026', '31-02-2026', '22.12.2026', '+monday', '5', 'Today']) {
        assert.equal(parse(value).kind, 'unknown', value);
        assert.equal(format(parse(value)), value);
    }
});

test('the label follows the language', () => {
    const text = {none: 'Geen grens', today: 'Vandaag'};
    assert.equal(label(parse('-5 years'), 'en', text), '5 years ago');
    assert.equal(label(parse('-5 years'), 'nl', text), '5 jaar geleden');
    assert.equal(label(parse('+1 week'), 'nl', text), 'over 1 week');
    assert.equal(label(parse('2026-12-22'), 'nl', text), '22 december 2026');
    assert.equal(label(parse(''), 'nl', text), 'Geen grens');
    assert.equal(label(parse('today'), 'nl', text), 'Vandaag');
});

test('a month starts on Monday', () => {
    const december = monthDays(2026, 12);
    assert.deepEqual(december.slice(0, 3), [null, 1, 2]);
    assert.equal(december.at(-1), 31);
    assert.equal(monthDays(2028, 2).at(-1), 29);
});
