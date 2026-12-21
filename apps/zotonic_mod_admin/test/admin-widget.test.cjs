// Run with NODE_PATH pointing to a node_modules directory containing jsdom.
const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const { JSDOM } = require('jsdom');

async function fixture(t, markup) {
    const dom = new JSDOM(markup, { runScripts: 'outside-only' });
    const w = dom.window;
    t.after(() => w.close());
    const load = path => w.eval(readFileSync(join(__dirname, '../../', path), 'utf8'));
    load('zotonic_mod_base/priv/lib/js/apps/jquery-latest.js');
    load('zotonic_mod_base/priv/lib/js/apps/jquery-ui-latest.min.js');
    load('zotonic_mod_admin/priv/lib/js/modules/z.adminwidget.js');
    w.z_translate = text => text;
    const listeners = new Map();
    w.cotonic = { broker: {
        call: async () => ({ payload: false }),
        subscribe: (topic, fn) => listeners.set(topic, fn),
        publish: (topic, payload) => listeners.get(topic.replace('/post/', '/event/'))({ payload })
    }};
    const $ = w.$;
    $.fx.off = true;
    $('.do_adminwidget').each(function() { $(this).adminwidget({ minifier: true }); });
    await Promise.resolve();
    return $;
}

test('collapsible module headers keep tools separate and follow stored visibility', async t => {
    const $ = await fixture(t, `
        <div class="widget do_adminwidget" id="module">
            <div class="widget-header"><span>Metadata</span>
                <div class="widget-header-tools"><a href="#help">Help</a></div>
            </div>
            <div class="widget-content">Fields</div>
        </div>`);
    const header = $('.widget-header');
    const toggle = header.children().first();
    assert.ok(toggle.is('button.widget-toggle[type=button]'));
    assert.equal(toggle.attr('aria-expanded'), 'false');
    assert.equal($('.widget-content').css('display'), 'none');
    header.find('a').trigger('click');
    assert.equal(toggle.attr('aria-expanded'), 'false');
    header.find('span').trigger('click');
    assert.equal(toggle.attr('aria-expanded'), 'true');
    assert.notEqual($('.widget-content').css('display'), 'none');
    toggle.trigger('click');
    assert.equal(toggle.attr('aria-expanded'), 'false');
    $('#module').adminwidget('show', true);
    assert.equal(toggle.attr('aria-expanded'), 'true');
    $('#module').adminwidget();
    assert.equal($('.widget-toggle').length, 1);
});

test('static headers and native Dates have no JS toggle, nested widgets stay independent', async t => {
    const $ = await fixture(t, `
        <div class="widget" id="static"><div class="widget-header">Fixed</div></div>
        <div class="widget do_adminwidget" id="parent">
            <div class="widget-header">Parent</div>
            <div class="widget-content">
                <details class="widget"><summary class="widget-header">Dates</summary></details>
                <div class="widget do_adminwidget" id="child">
                    <div class="widget-header">Child</div>
                    <div class="widget-content">Fields</div>
                </div>
            </div>
        </div>`);
    $('#static').adminwidget({ minifier: false });
    assert.equal($('#static .widget-toggle, summary .widget-toggle').length, 0);
    $('#parent > .widget-header').trigger('click');
    assert.equal($('#child .widget-toggle').attr('aria-expanded'), 'false');
    assert.equal($('#child .widget-content').css('display'), 'none');
});
