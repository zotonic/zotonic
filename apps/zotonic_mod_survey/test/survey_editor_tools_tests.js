const {test} = require('node:test');
const assert = require('node:assert/strict');
const {destinations, targetIssue, matches, outlineScrollSpeed} = require('../priv/lib/js/admin_survey_editor_tools.js');

test('destinations include duplicates on all pages but exclude reserved actions and empty names', () => {
    const entries = [
        {name: 'early', page: 1}, {name: 'next', page: 2},
        {name: 'duplicate', page: 2}, {name: 'duplicate', page: 3},
        {name: 'stop', page: 3}, {name: '', page: 4}, {name: 'submit', page: 4}
    ];
    assert.deepEqual(destinations(entries), entries.slice(0, 4));
    assert.equal(targetIssue(entries, 'duplicate'), 'ambiguous');
    assert.equal(targetIssue(entries, 'next'), null);
    assert.equal(targetIssue(entries, 'deleted'), 'missing');
    assert.equal(targetIssue(entries, 'submit'), null);
    assert.equal(targetIssue(entries, 'stop'), null);
    assert.equal(targetIssue(entries, ''), null);
});

test('duplicates are ambiguous regardless of their position', () => {
    const entries = [{name: 'same', page: 1}, {name: 'same', page: 3}];
    assert.deepEqual(destinations(entries), entries);
    assert.equal(targetIssue(entries, 'same'), 'ambiguous');
});

test('search supports question names, page numbers and translated text', () => {
    const entry = {search: '12 pregnancy Are you pregnant? Êtes-vous enceinte?'};
    assert(matches(entry, ' PREGNANCY '));
    assert(matches(entry, '12'));
    assert(matches(entry, 'ÊTES-VOUS'));
    assert(!matches(entry, 'missing'));
});

test('outline edge scrolling accelerates towards either edge and stops outside the panel', () => {
    const rect = {left: 100, right: 400, top: 200, bottom: 600};
    assert.equal(outlineScrollSpeed(rect, 200, 400), 0);
    assert.equal(outlineScrollSpeed(rect, 200, 200), -600);
    assert.equal(outlineScrollSpeed(rect, 200, 600), 600);
    assert.equal(outlineScrollSpeed(rect, 200, 230), -300);
    assert.equal(outlineScrollSpeed(rect, 200, 570), 300);
    assert.equal(outlineScrollSpeed(rect, 99, 590), 0);
    assert.equal(outlineScrollSpeed(rect, 401, 210), 0);
    assert.equal(outlineScrollSpeed(rect, 200, 601), 0);
    assert.equal(outlineScrollSpeed(rect, 200, 199), 0);
    assert.equal(outlineScrollSpeed({...rect, bottom: 200}, 200, 200), 0);
});

test('drag scrolling continues without pointer movement and cleans up for pages and questions', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const kind of ['page', 'question']) {
        let pageOptions, questionOptions, mouseMoves = 0, refreshed = 0;
        let frameId = 0;
        const frames = new Map();
        const document = {};
        const nav = {isConnected: true, scrollTop: 100,
            getBoundingClientRect: () => ({left: 0, right: 200, top: 0, bottom: 400})};
        const list = {parentElement: nav, children: []};
        const questions = {sortable(value) {
            if (value === 'refreshPositions') refreshed++;
            else questionOptions = value;
            return this;
        }};
        const wrapper = {data() { return this; }, find: () => questions, sortable(value) {
            if (value === 'refreshPositions') refreshed++;
            else pageOptions = value;
            return this;
        }};
        const jQuery = target => target === document ? {trigger(event) {
            mouseMoves++;
            (kind === 'page' ? pageOptions : questionOptions).sort(event);
        }} : wrapper;
        jQuery.Event = (type, props) => ({type, ...props});
        const context = {window: {scrollX: 0, scrollY: 0}, document, jQuery,
            setTimeout, clearTimeout,
            requestAnimationFrame(fn) { frames.set(++frameId, fn); return frameId; },
            cancelAnimationFrame(id) { frames.delete(id); }};
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const editor = {collapsedPages: new WeakSet()};
        context.window.ZSurveyEditorTools.prototype.enableOutlineSorting.call(editor, list);
        const options = kind === 'page' ? pageOptions : questionOptions;
        const tick = time => {
            const [id, fn] = frames.entries().next().value;
            frames.delete(id);
            fn(time);
        };
        options.start({pageX: 100, pageY: 390});
        tick(0);
        tick(20);
        tick(40);
        assert.equal(nav.scrollTop, 120, kind + ': scrolls continuously');
        assert.equal(mouseMoves, 2);
        assert.equal(refreshed, 4);
        options.sort({pageX: 100, pageY: 10});
        tick(60);
        assert.equal(nav.scrollTop, 110, kind + ': scrolls upward');
        options.sort({pageX: 300, pageY: 390});
        tick(80);
        assert.equal(nav.scrollTop, 110, kind + ': stops outside overview');
        options.deactivate();
        assert.equal(frames.size, 0, kind + ': cancels animation on drag end');
    }
});

test('current question reveals its page and scrolls only when outside the outline viewport', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const context = {window: {}};
    vm.createContext(context, {codeGeneration: {strings: false, wasm: false}});
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const reveal = context.window.ZSurveyEditorTools.prototype.revealOutlineQuestion;
    const page = {}, node = {closest: () => page};
    let rect = {top: 220, bottom: 250};
    const nav = {scrollTop: 100, clientTop: 0, clientHeight: 100,
        getBoundingClientRect: () => ({top: 100, bottom: 200})};
    const editor = {outlineSearch: {value: ''}, collapsedPages: new WeakSet([page]), manuallyExpandedPages: new WeakSet(),
        outlineButtons: new Map([[node, {getBoundingClientRect: () => rect}]]),
        tools: {querySelector: () => nav},
        setPageExpanded(p, expanded) {assert.equal(expanded, true); this.collapsedPages.delete(p);}};
    reveal.call(editor, node);
    assert(!editor.collapsedPages.has(page));
    assert.equal(nav.scrollTop, 154);
    rect = {top: 120, bottom: 150};
    reveal.call(editor, node);
    assert.equal(nav.scrollTop, 154, 'visible question does not shift navigation');
    rect = {top: 70, bottom: 100};
    reveal.call(editor, node);
    assert.equal(nav.scrollTop, 120, 'scrolls upward to reveal the question');
    editor.collapsedPages.add(page);
    editor.outlineDragging = true;
    reveal.call(editor, node);
    assert(editor.collapsedPages.has(page), 'does not interfere with dragging');
    editor.outlineDragging = false;
    editor.outlineSearch.value = 'search';
    reveal.call(editor, node);
    assert(editor.collapsedPages.has(page), 'preserves filtered navigation');
    assert.equal(nav.scrollTop, 120);
});


test('scroll following collapses the previous page but respects manual expansion', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const context = {window: {}};
    vm.createContext(context, {codeGeneration: {strings: false, wasm: false}});
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const prototype = context.window.ZSurveyEditorTools.prototype;
    const pages = [{}, {}, {}];
    const nodes = pages.map(page => ({closest: () => page}));
    const nav = {clientHeight: 0, getBoundingClientRect: () => ({})};
    const editor = Object.assign(Object.create(prototype), {
        outlineSearch: {value: ''}, collapsedPages: new WeakSet(pages),
        manuallyExpandedPages: new WeakSet(), pages: {children: pages},
        outlineButtons: new Map(nodes.map(node => [node, {}])),
        tools: {querySelector: () => nav}
    });
    editor.revealOutlineQuestion(nodes[0]);
    assert(!editor.collapsedPages.has(pages[0]));
    editor.revealOutlineQuestion(nodes[1]);
    assert(editor.collapsedPages.has(pages[0]));
    assert(!editor.collapsedPages.has(pages[1]));
    editor.setPageExpanded(pages[1], true);
    editor.revealOutlineQuestion(nodes[2]);
    assert(!editor.collapsedPages.has(pages[1]), 'manually expanded page stays open');
    editor.revealOutlineQuestion(nodes[0]);
    assert(editor.collapsedPages.has(pages[2]), 'automatic page closes when scrolling back');
    editor.setAllPagesExpanded(true);
    editor.revealOutlineQuestion(nodes[2]);
    assert(pages.every(page => !editor.collapsedPages.has(page)), 'Expand all preserves all pages');
    editor.setAllPagesExpanded(false);
    editor.revealOutlineQuestion(nodes[0]);
    editor.revealOutlineQuestion(nodes[1]);
    assert(editor.collapsedPages.has(pages[0]), 'Collapse all clears manual expansion choices');
});

test('question-page disclosure hides content without replacing it and keeps accessible state', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const context = {window: {}};
    vm.createContext(context, {codeGeneration: {strings: false, wasm: false}});
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const classes = new Set(), attributes = {};
    const sections = ['questions', 'jumps'].map(name => ({
        matches: selector => selector.split(', ').includes('.' + name), hidden: false
    }));
    const page = {id: 'page-1', children: sections,
        classList: {toggle(name, on) {if (on) classes.add(name); else classes.delete(name);}},
        querySelector: () => ({setAttribute(name, value) {attributes[name] = value;}})};
    const setExpanded = context.window.ZSurveyEditorTools.prototype.setQuestionPageExpanded;
    setExpanded(page, false);
    assert(classes.has('survey-page-collapsed'));
    assert(sections.every(section => section.hidden));
    assert.equal(attributes['aria-expanded'], 'false');
    assert.equal(attributes['aria-controls'], 'page-1-questions page-1-jumps');
    setExpanded(page, true);
    assert(!classes.has('survey-page-collapsed'));
    assert(sections.every(section => !section.hidden));
    assert.equal(attributes['aria-expanded'], 'true');
    assert.equal(page.children, sections);
});

test('bulk question expansion anchors the invoking page using its natural position', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const context = {window: {}};
    vm.createContext(context, {codeGeneration: {strings: false, wasm: false}});
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const update = context.window.ZSurveyEditorTools.prototype.setQuestionPagesExpanded;
    for (const expanded of [true, false]) {
        let naturalTop = 100, scrolled, selected, focused;
        const header = {getBoundingClientRect: () => ({top: 100}),
            querySelector: () => ({focus: options => {focused = options.preventScroll;}})};
        const anchor = {querySelector: () => header, getBoundingClientRect: () => ({top: naturalTop})};
        const pages = [{}, anchor, {}];
        const changes = [];
        const editor = {pages: {children: pages}, viewable: {top: 100}, resizeColumns() {},
            setQuestionPageExpanded(page, value) {
                changes.push([page, value]);
                naturalTop = expanded ? 4100 : -900;
            },
            scrollContainer: {scrollBy(options) {scrolled = options;}},
            selectOutline(page) {selected = page;}};
        update.call(editor, expanded, anchor);
        assert.equal(changes.length, 3);
        assert(changes.every(([, value]) => value === expanded));
        assert.equal(scrolled.top, expanded ? 4000 : -1000);
        assert.equal(scrolled.behavior, 'instant');
        assert.equal(selected, anchor);
        assert.equal(focused, true);
    }
});

test('flow resolves backward and duplicate destinations from the start, preserving ordered rules', () => {
    const {flowRoutes} = require('../priv/lib/js/admin_survey_editor_tools.js');
    const entries = [{name: 'same', page: 1}, {name: 'same', page: 2}];
    const pages = [
        {buttons: [], rules: [{condition: 'answer == 1', target: 'same'}]},
        {buttons: [{target: 'same'}, {target: 'stop'}], rules: [
            {condition: '', target: 'submit'}, {condition: 'answer', target: 'missing'}
        ]}
    ];
    const routes = flowRoutes(pages, entries);
    assert.equal(routes[0][0].entry, entries[0]);
    assert.equal(routes[0][0].issue, 'ambiguous');
    assert.equal(routes[0][1].page, 2);
    assert.equal(routes[1][0].page, 1);
    assert.equal(routes[1][1].terminal, 'stop');
    assert.equal(routes[1][2].terminal, 'submit');
    assert.equal(routes[1][3].issue, 'missing');
    assert.equal(routes[1][3].shadowed, true);
    assert(!routes[1].some(route => route.kind === 'next'));
});

test('flow keeps fall-through for missing destinations and ends at submit', () => {
    const {flowRoutes} = require('../priv/lib/js/admin_survey_editor_tools.js');
    const routes = flowRoutes([{buttons: [], rules: [{condition: 'answer', target: ''}]}], []);
    assert.equal(routes[0][0].issue, 'missing');
    assert.deepEqual(routes[0][1], {kind: 'next', terminal: 'submit'});
});

test('flow graph renders with bundled Viz and safely quotes labels, loops and warnings', () => {
    const {flowDot, flowRoutes} = require('../priv/lib/js/admin_survey_editor_tools.js');
    const fs = require('node:fs');
    const vm = require('node:vm');
    const text = {page: 'Page', unnamed: 'Unnamed', flowAlways: 'Always', flowButton: 'Button',
        flowOtherwise: 'Otherwise', flowNext: 'Continue', stop: 'Stop', submit: 'Submit', missing: 'Missing'};
    const name = '日本語 العربية é quote " and \\ slash <script>&';
    const entries = [{name, page: 1}, {name, page: 2}];
    const pages = [
        {entries: [entries[0]], buttons: [], rules: [{condition: 'answer == "yes"', target: name}]},
        {entries: [entries[1]], buttons: [{target: 'stop'}], rules: [{condition: '', target: 'missing'}]}
    ];
    const dot = flowDot(pages, flowRoutes(pages, entries), text);
    assert(dot.includes('constraint=false'));
    assert(dot.includes('日本語'));
    assert(dot.includes('style="dashed"'));
    assert(dot.includes('color="#b87400"'));
    // Use the browser branch of the existing Viz bundle (Node's branch prints SVG to stdout).
    const context = {window: {}, XMLHttpRequest: function () {}, console};
    vm.createContext(context, {codeGeneration: {strings: false, wasm: false}});
    vm.runInContext(fs.readFileSync(require.resolve('../../zotonic_mod_base/priv/lib/js/viz.js'), 'utf8'), context);
    const svg = context.Viz(dot, 'svg');
    assert(svg.includes('<svg'));
    assert(svg.includes('flow&#45;page&#45;1'));
    assert(svg.includes('flow&#45;edge&#45;0&#45;0'));
    assert(!svg.includes('<script>'));
    assert(svg.includes('&lt;script&gt;'));
});

test('move undo restores original nodes and preserves later edits, without resurrecting deleted items', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const calls = [];
    const context = {window: {}, document: {}, setTimeout: () => 1, clearTimeout() {},
        jQuery: node => ({node, trigger: name => calls.push(name)}),
        z_editor_save: () => calls.push('save'), z_editor_remove: () => calls.push('remove'),
        z_editor_add: () => calls.push('add')};
    vm.createContext(context);
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const undoMove = context.window.ZSurveyEditorTools.prototype.undoMove;
    for (const kind of ['question', 'page', 'jump']) {
        calls.length = 0;
        let inserted;
        const parent = {insertBefore(node, next) { inserted = {node, next}; }};
        const next = {parentElement: parent};
        const node = {kind, value: 'edited after moving'};
        const move = {node, parent, next};
        const editor = {pages: {contains: () => true}, root: {closest: () => ({})}, schedule() {}};
        const restored = undoMove.call(editor, move);
        assert.equal(inserted.node, node);
        assert.equal(inserted.next, next);
        assert.equal(node.value, 'edited after moving');
        assert.deepEqual(calls, ['save', 'remove', 'add', 'z:editorChange']);
        assert.equal(restored, true);
        inserted = null;
        editor.pages.contains = () => false;
        assert.equal(undoMove.call(editor, move), false);
        assert.equal(inserted, null);
    }
});

test('deletion undo retains the complete page, question, jump or answer and restores it before its original sibling', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const kind of ['question', 'page', 'jump', 'answer']) {
        const calls = [];
        let attached = true, change, renumbered = 0;
        const parent = {insertBefore(item, sibling) {
            assert.equal(item, node);
            assert.equal(sibling, next);
            attached = true;
        }};
        const next = {parentElement: parent};
        const node = {kind, parentElement: parent, nextElementSibling: next,
            style: {display: 'none'}, children: [{value: 'unsaved translated content'}]};
        const context = {window: {}, document: {}, setTimeout: () => 1, clearTimeout() {},
            jQuery: item => ({detach() { assert.equal(item, node); attached = false; }, trigger() {}}),
            z_editor_save: () => calls.push('save'), z_editor_remove: () => calls.push('remove'),
            z_editor_add: () => calls.push('add')};
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const prototype = context.window.ZSurveyEditorTools.prototype;
        const editor = {pages: {contains: item => item === parent || (item === node && attached)},
            root: {closest: () => ({})}, schedule() {}, offerMoveUndo(value) { change = value; }};
        prototype.deleteItem.call(editor, node, () => renumbered++);
        assert.equal(attached, false);
        assert.equal(node.style.display, '');
        assert.deepEqual(calls, ['save', 'remove']);
        assert.equal(prototype.undoMove.call(editor, change), true);
        assert.equal(attached, true);
        assert.equal(node.children[0].value, 'unsaved translated content');
        assert.deepEqual(calls, ['save', 'remove', 'add']);
        assert.equal(renumbered, 2);
    }
});

test('sticky survey offsets are relative to the frontend scrollport, while navigation stays viewport-relative', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const body = {};
    const header = {getClientRects: () => [1], getBoundingClientRect: () => ({height: 50}),
        style: {position: 'fixed', top: '0px'}};
    const context = {window: {innerHeight: 800}, document: {body, querySelectorAll: () => [header]},
        getComputedStyle: element => element.style};
    vm.createContext(context);
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const resize = context.window.ZSurveyEditorTools.prototype.resizeColumns;
    for (const nested of [false, true]) {
        const properties = new Map();
        const parent = nested ? {parentElement: body, clientTop: 2, clientHeight: 748,
            style: {overflowY: 'auto'}, getBoundingClientRect: () => ({top: 50})} : body;
        const root = {isConnected: true, clientWidth: 900, parentElement: parent,
            getClientRects: () => [1], getBoundingClientRect: () => ({top: -200}),
            classList: {toggle() {}}, style: {getPropertyValue: key => properties.get(key),
                setProperty: (key, value) => properties.set(key, value)}};
        const editor = {root};
        resize.call(editor);
        assert.equal(properties.get('--survey-outline-top'), nested ? '0px' : '50px');
        assert.equal(editor.viewable.top, nested ? 52 : 50);
        assert.equal(editor.viewable.bottom, 800);
        assert.equal(properties.get('--survey-outline-height'), nested ? '732px' : '734px');
    }
});
