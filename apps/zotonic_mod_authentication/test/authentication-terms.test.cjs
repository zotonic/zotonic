// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');
const tick = () => new Promise(resolve => setImmediate(resolve));
const html = '<form data-terms-agreement data-token="signed"><input type="checkbox" name="agree" required><p data-terms-error hidden></p><button type="button" data-terms-logoff>Log out</button><button type="submit">Agree</button></form>';
const prompt = (user = 42, revision = 'one') => ({required: true, user_id: user, revision, html, title: '<Updated terms>'});
async function fixture(t) {
    const dom = new JSDOM('<body><input id="unsaved" value="keep me"></body>', {runScripts: 'outside-only'});
    t.after(() => dom.window.close());
    const w = dom.window, subscriptions = new Map(), calls = [], publications = [], opens = [];
    let handler = async () => ({status: 'ok', result: prompt()});
    w.cotonic = {ready: Promise.resolve(), broker: {
        subscribe: (topic, fn) => subscriptions.set(topic, fn),
        publish: (topic, payload) => publications.push({topic, payload}),
        call: async (topic, payload) => { calls.push({topic, payload}); return {payload: await handler(topic, payload)}; }
    }};
    w.jQuery = {
        dialogAdd: options => {
            opens.push(options);
            const element = w.document.createElement('dialog');
            element.innerHTML = options.text;
            w.document.body.append(element);
            return {0: element, attr: () => '1'};
        },
        dialogClose: () => w.document.querySelector('dialog')?.remove()
    };
    const source = readFileSync(join(__dirname, '../priv/lib/js/z.authentication-terms.js'), 'utf8');
    w.eval(source);
    await tick();
    return {w, calls, opens, publications, subscriptions,
        handler: fn => {handler = fn;},
        auth: (user = 42) => subscriptions.get('model/auth/event/auth')({payload: {is_authenticated: !!user, user_id: user}}),
        form: () => w.document.querySelector('form'),
        submit: () => {
            const form = w.document.querySelector('form');
            form.elements.agree.checked = true;
            form.dispatchEvent(new w.Event('submit', {bubbles: true, cancelable: true}));
        }
    };
}

test('auth and reconnect checks show one non-dismissible dialog and preserve the page', async t => {
    const f = await fixture(t);
    f.auth(); await tick(); f.auth(); await tick();
    f.subscriptions.get('bridge/origin/status')({payload: {is_connected: true}}); await tick();
    assert.equal(f.opens.length, 1);
    assert.equal(f.opens[0].backdrop, 'static');
    assert.equal(f.opens[0].keyboard, false);
    assert.equal(f.opens[0].title, '&lt;Updated terms&gt;');
    assert.equal(f.w.document.querySelector('#unsaved').value, 'keep me');
});

test('acceptance sends explicit consent and closes only after server success', async t => {
    const f = await fixture(t);
    f.auth(); await tick();
    let finish;
    f.handler(topic => topic.endsWith('/accept') ? new Promise(resolve => {finish = resolve;}) :
        {status: 'ok', result: {required: false, user_id: 42}});
    f.submit(); f.submit(); await tick();
    assert(f.form());
    assert.equal(f.calls.filter(c => c.topic.endsWith('/accept')).length, 1);
    assert.equal(f.calls.at(-1).payload.agree, true);
    assert.equal(f.calls.at(-1).payload.token, 'signed');
    finish({status: 'ok'}); await tick(); await tick();
    assert.equal(f.form(), null);
});

test('failed writes retain the prompt and enable retry', async t => {
    const f = await fixture(t);
    f.auth(); await tick();
    f.handler(async topic => topic.endsWith('/accept') ? {status: 'error', error: 'db_error'} : {status: 'ok', result: prompt()});
    f.submit(); await tick(); await tick();
    assert.equal(f.form().querySelector('[data-terms-error]').hidden, false);
    assert.equal(f.form().querySelector('[type=submit]').disabled, false);
});

test('changed terms get a fresh unchecked form', async t => {
    const f = await fixture(t);
    f.auth(); await tick();
    f.handler(async topic => topic.endsWith('/accept') ? {status: 'error', error: 'terms_changed'} : {status: 'ok', result: prompt(42, 'two')});
    f.submit(); await tick(); await tick();
    assert.equal(f.opens.length, 2);
    assert.equal(f.form().elements.agree.checked, false);
});

test('old account responses cannot open a dialog after switching users', async t => {
    const f = await fixture(t);
    let finish;
    f.handler(() => new Promise(resolve => {finish = resolve;}));
    f.auth(); await tick();
    f.auth(43);
    f.handler(async () => ({status: 'ok', result: prompt(43)}));
    finish({status: 'ok', result: prompt(42)}); await tick(); await tick();
    assert.equal(f.opens.length, 1);
    f.auth(null); await tick();
    assert.equal(f.form(), null);
});

test('log out uses the auth worker and acceptance in another tab clears the prompt', async t => {
    const f = await fixture(t);
    f.auth(); await tick();
    f.form().querySelector('[data-terms-logoff]').click();
    assert.equal(f.publications[0].topic, 'model/auth/post/logoff');
    f.handler(async () => ({status: 'ok', result: {required: false, user_id: 42}}));
    f.auth(); await tick();
    assert.equal(f.form(), null);
});
