const {test} = require('node:test');
const assert = require('node:assert/strict');
const {destinations, targetIssue, matches, outlineScrollSpeed} = require('../priv/lib/js/admin_survey_editor_tools.js');

test('recommended question identifiers start with an ASCII letter and contain only letters, digits and underscores', () => {
    const {isQuestionIdentifier} = require('../priv/lib/js/admin_survey_editor_tools.js');
    for (const name of ['a', 'Z', 'question1', 'Question_2', 'a_b_C09']) {
        assert.equal(isQuestionIdentifier(name), true, name);
    }
    for (const name of ['', '1question', '_question', 'question-name', 'question.name',
        'two words', 'école', ' question', 'question ', 'question\n']) {
        assert.equal(isQuestionIdentifier(name), false, JSON.stringify(name));
    }
});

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
    const editor = {outlineSearch: {value: ''}, collapsedPages: new WeakSet([page]),
        closedPages: new WeakSet(), manuallyExpandedPages: new WeakSet(),
        outlineButtons: new Map([[node, {closest: () => null, getBoundingClientRect: () => rect}]]),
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
        outlineSearch: {value: ''}, collapsedPages: new WeakSet(pages), closedPages: new WeakSet(),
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
    const text = {pageNr: 'Page {n}', unnamed: 'Unnamed', flowAlways: 'Always', flowButton: 'Button',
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
    entries[0].disabled = true;
    entries[1].disabled = true;
    pages[1].buttons[0].source = entries[1];
    const disabledDot = flowDot(pages, flowRoutes(pages, entries), {...text, disabled: 'Disabled'});
    const disabledSvg = context.Viz(disabledDot, 'svg');
    assert(disabledSvg.includes('[Disabled]'));
    assert(disabledSvg.includes('[Disabled]'));
    assert(disabledDot.includes('color="#888888", style="dotted"'));
    assert(disabledSvg.includes('&lt;script&gt;'));
    assert(!disabledSvg.includes('<script>'));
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
        const node = {kind, matches: selector => selector === '.block' && kind === 'question', parentElement: parent, nextElementSibling: next,
            style: {display: 'none'}, children: [{value: 'unsaved translated content'}]};
        const context = {window: {}, document: {}, setTimeout: () => 1, clearTimeout() {},
            jQuery: item => ({detach() { assert.equal(item, node); attached = false; }, trigger() {}}),
            z_editor_save: () => calls.push('save'), z_editor_remove: () => calls.push('remove'),
            z_editor_add: () => calls.push('add')};
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const prototype = context.window.ZSurveyEditorTools.prototype;
        const target = {value: 'next'};
        const editor = {pages: {contains: item => item === target || item === parent || (item === node && attached)},
            root: {closest: () => ({})}, offerDeleteQuestion() { return false; }, schedule() {}, offerMoveUndo(value) { change = value; }};
        prototype.deleteItem.call(editor, node, () => renumbered++);
        assert.equal(attached, false);
        assert.equal(node.style.display, '');
        assert.deepEqual(calls, ['save', 'remove']);
        change.referenceChanges = [{target, value: 'original', next: 'next'}];
        target.value = 'later';
        assert.equal(prototype.undoMove.call(editor, change), false);
        assert.equal(attached, false);
        target.value = 'next';
        assert.equal(prototype.undoMove.call(editor, change), true);
        assert.equal(target.value, 'original');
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
        if (nested) {
            const tabs = {getClientRects: () => [1], getBoundingClientRect: () => ({height: 40}),
                style: {position: 'sticky', top: '0px'}};
            parent.contains = element => element === tabs;
            context.document.querySelectorAll = () => [header, tabs];
            resize.call(editor);
            assert.equal(properties.get('--survey-outline-top'), '40px');
            assert.equal(editor.viewable.top, 92);
            assert.equal(properties.get('--survey-outline-height'), '692px');
        }
    }
});

test('incoming jumps group source pages and resolve duplicate names from the start', () => {
    const {incomingJumps} = require('../priv/lib/js/admin_survey_editor_tools.js');
    const first = {name: 'destination'}, duplicate = {name: 'destination'}, other = {name: 'other'};
    const jumps = [
        {target: 'destination', page: 1, node: 'page jump'},
        {target: ' destination ', page: 1, node: 'button jump'},
        {target: 'destination', page: 3, node: 'conditional jump'},
        {target: 'other', page: 2},
        ...['', 'stop', 'submit', 'missing'].map(target => ({target, page: 4}))
    ];
    const incoming = incomingJumps([first, duplicate, other], jumps);
    assert.deepEqual([...incoming.get(first).keys()], [1, 3]);
    assert.equal(incoming.get(first).get(1).node, 'page jump');
    assert.equal(incoming.has(duplicate), false);
    assert.equal(incoming.size, 2);
    assert.equal(incomingJumps([first, other], [{target: 'other', page: 5}]).has(first), false);
    assert.equal(incomingJumps([duplicate, first], jumps).has(first), false);
});

test('renaming jump targets respects first-match destinations and rejects invalid replacements', () => {
    const {renamedJumpTargets} = require('../priv/lib/js/admin_survey_editor_tools.js');
    const node = {}, duplicate = {}, other = {};
    const targets = [{value: 'old'}, {value: ' old '}, {value: 'elsewhere'}];
    const entries = [{node, name: 'new'}, {node: duplicate, name: 'old'}];
    assert.deepEqual(renamedJumpTargets(entries, node, 'old', 'new', targets), targets.slice(0, 2));
    assert.deepEqual(renamedJumpTargets([{node: duplicate, name: 'old'}, ...entries], node, 'old', 'new', targets), []);
    assert.deepEqual(renamedJumpTargets([{node: other, name: 'new'}, ...entries], node, 'old', 'new', targets), []);
    for (const name of ['', 'old', 'stop', 'submit']) {
        assert.deepEqual(renamedJumpTargets(entries, node, 'old', name, targets), []);
    }
});

test('rename prompt updates targets only after confirmation and preserves later edits', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const action of ['confirm', 'decline', 'target-edited', 'question-edited', 'target-deleted', 'condition-edited', 'condition-only']) {
        let prompt, refreshed = 0;
        const events = [];
        const context = {document: {getElementById: () => null},
            window: {z_dialog_confirm(options) { prompt = options; }, zAdminUndo: {show() {}}},
            Event: class { constructor(type) { this.type = type; } },
            jQuery() { return {text(value) { this.value = value; return this; },
                html() { return this.value.replaceAll('<', '&lt;').replaceAll('>', '&gt;'); }}; }
        };
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const node = {querySelector: () => input};
        const input = {value: '<new>', isConnected: true, closest: () => node};
        const target = {value: 'old', isConnected: true, dispatchEvent(event) { events.push(event.type); }};
        const condition = {value: 'old == 1', isConnected: true, dispatchEvent() {}};
        if (action.startsWith('condition')) input.value = 'new';
        const editor = {pageNumber: field => field.page || 1, questionNames: new WeakMap([[input, 'old']]),
            pages: {querySelectorAll: selector => selector === '.question-list > .block' ? [node]
                : selector === '.jump-condition' ? [condition] : action === 'condition-only' ? [] : [target],
                contains: () => true},
            text: {pageNr: 'Page {n}', renameJumpsTitle: 'Update?', renameJumpsText: 'Update these references?',
                renameJumpsTargets: 'Incoming jumps', renameJumpsConditions: 'Condition expressions',
                renameJumpsUpdate: 'Update', renameJumpsKeep: 'Keep'}, refresh() { refreshed++; }};
        context.window.ZSurveyEditorTools.prototype.offerRenameJumps.call(editor, input);
        assert(prompt.text.includes(action.startsWith('condition')
            ? '<code>new</code>' : '<code>&lt;new&gt;</code>'));
        assert.equal(prompt.text.includes('Incoming jumps'), action !== 'condition-only');
        assert.equal(prompt.text.includes('Condition expressions'), action.startsWith('condition'));
        assert(!prompt.text.includes('<strong>0</strong>'));
        assert.equal(target.value, 'old');
        if (action === 'condition-edited') condition.value = 'later == 1';
        if (action === 'target-edited') target.value = 'different';
        if (action === 'question-edited') input.value = 'later';
        if (action === 'target-deleted') target.isConnected = false;
        if (action !== 'decline') prompt.on_confirm();
        assert.equal(target.value, action === 'condition-edited' ? 'new' : action === 'confirm' ? '<new>' : action === 'target-edited' ? 'different' : 'old');
        assert.deepEqual(events, ['confirm', 'condition-edited'].includes(action) ? ['input', 'change'] : []);
        assert.equal(condition.value, action === 'condition-only' ? 'new == 1'
            : action === 'condition-edited' ? 'later == 1' : 'old == 1');
        if (action === 'decline') assert.equal(refreshed, 0);
    }
});

test('rename Undo restores the label and all targets together without another prompt or overwriting later edits', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const conflict of [null, 'label', 'target', 'condition', 'deleted']) {
        let prompt, operation, prompts = 0;
        const events = [];
        const context = {document: {getElementById: () => null},
            window: {z_dialog_confirm(options) { prompt = options; prompts++; },
                zAdminUndo: {show(value) { operation = value; }}},
            Event: class { constructor(type) { this.type = type; } },
            jQuery() { return {text(value) { this.value = value; return this; }, html() { return this.value; }}; }
        };
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const offer = context.window.ZSurveyEditorTools.prototype.offerRenameJumps;
        const node = {querySelector: () => input};
        const input = {value: 'new', isConnected: true, closest: () => node,
            dispatchEvent(event) {
                events.push(['label', event.type]);
                if (event.type === 'change') offer.call(editor, input);
            }};
        const targets = ['old', ' old '].map(value => ({value, isConnected: true,
            dispatchEvent(event) { events.push(['target', event.type]); }}));
        const conditions = [{value: 'old == \"old\"', isConnected: true, dispatchEvent() {}}];
        const editor = {pageNumber: field => field.page || 1, questionNames: new WeakMap([[input, 'old']]),
            pages: {querySelectorAll: selector => selector === '.question-list > .block' ? [node] : selector === '.jump-condition' ? conditions : targets,
                contains: field => field.isConnected},
            text: {pageNr: 'Page {n}', renameJumpsTitle: 'Update?', renameJumpsText: 'Update these references?',
                renameJumpsTargets: 'Incoming jumps', renameJumpsConditions: 'Condition expressions',
                renameJumpsUpdate: 'Update', renameJumpsKeep: 'Keep',
                renameJumpsDone: 'Renamed', renameJumpsUndone: 'Restored'}, refresh() {}};
        offer.call(editor, input);
        prompt.on_confirm();
        assert.equal(operation.message, 'Renamed');
        assert.deepEqual(targets.map(target => target.value), ['new', 'new']);
        assert.equal(conditions[0].value, 'new == \"old\"');
        if (conflict === 'condition') conditions[0].value = 'later';
        if (conflict === 'label') input.value = 'later';
        if (conflict === 'target') targets[0].value = 'later';
        if (conflict === 'deleted') targets[0].isConnected = false;
        const before = [input.value, ...targets.map(target => target.value)];
        assert.equal(operation.undo(), !conflict);
        assert.deepEqual([input.value, ...targets.map(target => target.value)],
            conflict ? before : ['old', 'old', ' old ']);
        assert.equal(conditions[0].value, conflict === 'condition' ? 'later' : conflict ? 'new == \"old\"' : 'old == \"old\"');
        assert.equal(prompts, 1);
        if (!conflict) {
            assert.equal(editor.questionNames.get(input), 'old');
            assert(events.some(([field, type]) => field === 'label' && type === 'change'));
        }
    }
});


test('condition renaming changes whole root variables, preserving strings, filters and properties', () => {
    const {renameCondition} = require('../priv/lib/js/admin_survey_editor_tools.js');
    assert.equal(renameCondition('old == "old" and older != old_2 or old|default:old', 'old', 'new'),
        'new == "old" and older != old_2 or new|default:new');
    assert.equal(renameCondition('old.old == other[old] and other|old == `old`', 'old', 'new'),
        'new.old == other[new] and other|old == `old`');
    for (const expression of ['old == "unfinished', 'old == &quot;old&quot;', '{old key=old}', '#old']) {
        assert.equal(renameCondition(expression, 'old', 'new'), expression);
    }
    for (const name of ['bad-name', 'and', '1new']) {
        assert.equal(renameCondition('old == 1', 'old', name), 'old == 1');
    }
});

test('reserved question names are rejected before updating references', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    let alert, refreshed = 0;
    const context = {
        window: {z_dialog_alert(options) { alert = options; }},
        jQuery() { return {text(value) { this.value = value; return this; }, html() { return this.value; }}; }
    };
    vm.createContext(context);
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    for (const name of ['stop', 'submit', ' stop ']) {
        const input = {value: name};
        const editor = {questionNames: new WeakMap([[input, 'original']]),
            text: {reservedTitle: 'Reserved', reserved: 'Choose another name.'},
            refresh() { refreshed++; }};
        context.window.ZSurveyEditorTools.prototype.offerRenameJumps.call(editor, input);
        assert.equal(input.value, 'original');
        assert.equal(editor.questionNames.get(input), 'original');
        assert.equal(alert.text, 'Choose another name.');
    }
    assert.equal(refreshed, 3);
});

test('referenced deletion offers only neighbouring destinations and preserves later target edits', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const action of ['next', 'previous', 'keep', 'cancel', 'edited', 'no-neighbours', 'conditions-only', 'all-disabled', 'disabled-after-open']) {
        let prompt, selection, deleted;
        const document = {createElement(tag) {
            return {options: [], append(option) { this.options.push(option); }, outerHTML: '<select></select>',
                addEventListener(type, callback) { selection = callback; }};
        }, getElementById() { return {addEventListener(type, callback) { selection = callback; }}; }};
        const context = {window: {z_dialog_confirm(options) { prompt = options; }}, document,
            jQuery() { return {text(value) { this.value = value; return this; }, html() { return this.value; }}; }};
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const parent = {};
        const block = (name, disabled = false) => ({parentElement: parent, contains: () => false, disabled,
            querySelector(selector) { return selector === 'input.block-name' ? {value: name} : this.disabled ? {} : null; }});
        const previous = block('previous'), node = block('question'), next = block('next');
        if (action !== 'no-neighbours') {
            node.previousElementSibling = block('disabledPrevious', true);
            node.previousElementSibling.previousElementSibling = previous;
            node.nextElementSibling = block('disabledNext', true);
            node.nextElementSibling.nextElementSibling = next;
        }
        if (action === 'all-disabled') previous.disabled = next.disabled = true;
        const target = {value: ' question '};
        const condition = {value: 'question == 1'};
        const entries = [previous, node.previousElementSibling, node, node.nextElementSibling, next].filter(Boolean)
            .map(node => ({node, name: node.querySelector('input.block-name').value}));
        const editor = {entries, refresh() {}, cache: new Map(),
            pageLabel: context.window.ZSurveyEditorTools.prototype.pageLabel,
            caption: context.window.ZSurveyEditorTools.prototype.caption,
            deletionReferenceSummary: context.window.ZSurveyEditorTools.prototype.deletionReferenceSummary,
            redirectChoicesHtml: context.window.ZSurveyEditorTools.prototype.redirectChoicesHtml,
            setupDeletionReplacement: () => ({changes: () => []}),
            pageNumber: field => field.page || 1,
            pages: {contains: () => true, querySelectorAll: selector =>
                selector === '.question-list > .block' ? [previous, node, next]
                : selector === '.jump-condition' ? [condition] : action === 'conditions-only' ? [] : [target]},
            text: {chooseReplacement: 'Choose another', pageNr: 'Page {n}', deleteKeepTargets: 'Keep', deleteNext: 'Next', deletePrevious: 'Previous',
                deleteReferences: 'References', renameJumpsTargets: 'Jumps', renameJumpsConditions: 'Conditions',
                deleteConditions: 'Review expressions', deleteRedirect: 'Redirect', deleteReferencedTitle: 'Delete?',
                deleteQuestion: 'Delete', deleteCancel: 'Cancel'},
            deleteItem(node, afterChange, changes) { deleted = changes; }};
        const offered = context.window.ZSurveyEditorTools.prototype.offerDeleteQuestion.call(editor, node);
        assert.equal(offered, true);
        assert(prompt.text.includes('Review expressions'));
        assert(prompt.text.includes('type="radio"'));
        selection({target: {value: ['next', 'edited', 'disabled-after-open', 'all-disabled'].includes(action) ? '1' : action === 'previous' ? '2' : '0'}});
        if (action === 'disabled-after-open') next.disabled = true;
        if (action === 'edited') target.value = 'changed';
        if (action !== 'cancel') prompt.on_confirm();
        assert.equal(target.value, ['next', 'previous'].includes(action) ? action
            : action === 'edited' ? 'changed' : ' question ');
        assert.equal(condition.value, 'question == 1');
        if (action === 'cancel') assert.equal(deleted, undefined);
        else assert.equal(deleted.length, ['next', 'previous'].includes(action) ? 1 : 0);
        if (deleted?.length) assert.equal(deleted[0].value, ' question ');
    }
});

test('page deletion warns about external references only and waits for confirmation', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const scenario of ['both', 'jump', 'condition', 'internal', 'duplicate', 'none']) {
        let prompt, deleted;
        const context = {document: {getElementById: () => null}, window: {z_dialog_confirm(options) { prompt = options; }},
            jQuery() { return {text(value) { this.value = value; return this; }, html() { return this.value; }}; }};
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const question = {}, other = {};
        const jump = {value: 'question'}, internalJump = {value: 'question'};
        const condition = {value: 'question == 1'}, internalCondition = {value: 'question == 2'};
        const page = {contains: node => [question, internalJump, internalCondition].includes(node)};
        const entries = [{name: 'question', node: question}];
        if (scenario === 'duplicate') entries.unshift({name: 'question', node: other});
        const editor = {entries, refresh() {}, cache: new Map(),
            pageLabel: context.window.ZSurveyEditorTools.prototype.pageLabel,
            caption: context.window.ZSurveyEditorTools.prototype.caption,
            deletionReferenceSummary: context.window.ZSurveyEditorTools.prototype.deletionReferenceSummary,
            redirectChoicesHtml: context.window.ZSurveyEditorTools.prototype.redirectChoicesHtml,
            setupDeletionReplacement: () => ({changes: () => []}),
            pageNumber: field => field.page || 1,
            pages: {contains: () => true, querySelectorAll: selector => selector === '.jump-condition'
                ? ['both', 'condition'].includes(scenario) ? [condition, internalCondition] : [internalCondition]
                : ['both', 'jump', 'duplicate'].includes(scenario) ? [jump, internalJump] : [internalJump]},
            text: {pageNr: 'Page {n}', chooseReplacement: 'Choose another', deleteRedirect: 'Redirect', deleteKeepTargets: 'Keep', deletePageReferences: 'References', renameJumpsTargets: 'Jumps',
                renameJumpsConditions: 'Conditions', deletePageReview: 'Review references',
                deleteReferencedPageTitle: 'Delete page?', deletePage: 'Delete', deleteCancel: 'Cancel'},
            deleteItem(...args) { deleted = args; }};
        const afterChange = () => {};
        const offered = context.window.ZSurveyEditorTools.prototype.offerDeletePage.call(editor, page, afterChange);
        assert.equal(offered, ['both', 'jump', 'condition'].includes(scenario));
        assert.equal(deleted, undefined);
        if (offered) {
            assert.equal(prompt.text.includes('Jumps'), scenario !== 'condition');
            assert.equal(prompt.text.includes('Conditions'), scenario !== 'jump');
            assert(!prompt.text.includes('<strong>2</strong>'));
            prompt.on_confirm();
            assert.equal(deleted[0], page);
            assert.equal(deleted[1], afterChange);
            assert.equal(deleted[2].length, 0);
        }
    }
});

test('page deletion skips empty and disabled-only pages to redirect to enabled questions and records original targets for Undo', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const action of ['next', 'previous', 'keep', 'cancel', 'edited-target', 'renamed-destination', 'empty', 'duplicate', 'all-disabled', 'disabled-after-open', 'enabled-between-after-open']) {
        let prompt, select, onSelect, deleted;
        const document = {createElement(tag) {
            const element = {options: [], append(option) { this.options.push(option); }, outerHTML: '<select></select>'};
            if (tag === 'select') select = element;
            return element;
        }, getElementById() { return {addEventListener(type, callback) { onSelect = callback; }}; }};
        const context = {window: {z_dialog_confirm(options) { prompt = options; }}, document,
            jQuery() { return {text(value) { this.value = value; return this; }, html() { return this.value; }}; }};
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
        const block = (name, disabled = false) => ({input: {value: name}, disabled,
            querySelector(selector) { return selector === 'input.block-name' ? this.input : this.disabled ? {} : null; }});
        const previous = block('previous'), question = block('question'), second = block('second'), next = block('next');
        const disabledPrevious = block('disabledPrevious', true), disabledNext = block('disabledNext', true);
        const previousPage = {querySelectorAll: () => action === 'empty' ? [] : [disabledPrevious, previous]};
        const nextPage = {querySelectorAll: () => action === 'empty' ? [] : [disabledNext, next]};
        if (action === 'all-disabled') previous.disabled = next.disabled = true;
        const skippedPrevious = block('skippedPrevious', true), skippedNext = block('skippedNext', true);
        const disabledPreviousPage = {querySelectorAll: () => [skippedPrevious], previousElementSibling: previousPage};
        const disabledNextPage = {querySelectorAll: () => [skippedNext], nextElementSibling: nextPage};
        const emptyPreviousPage = {querySelectorAll: () => [], previousElementSibling: disabledPreviousPage};
        const emptyNextPage = {querySelectorAll: () => [], nextElementSibling: disabledNextPage};
        const page = {contains: node => [question, second].includes(node),
            previousElementSibling: emptyPreviousPage, nextElementSibling: emptyNextPage};
        const blocks = [disabledPrevious, previous, question, second, disabledNext, next];
        if (action === 'duplicate') blocks.unshift(block('next'), block('previous'));
        const entries = blocks.map(node => ({node, name: node.input.value,
            page: node === next ? 8 : 2, title: node === next ? 'Where do you live?' : 'What is your age?'}));
        const targets = [{value: ' question '}, {value: 'second'}];
        const editor = {entries, refresh() {}, cache: new Map(),
            pageLabel: context.window.ZSurveyEditorTools.prototype.pageLabel,
            caption: context.window.ZSurveyEditorTools.prototype.caption,
            deletionReferenceSummary: context.window.ZSurveyEditorTools.prototype.deletionReferenceSummary,
            redirectChoicesHtml: context.window.ZSurveyEditorTools.prototype.redirectChoicesHtml,
            setupDeletionReplacement: () => ({changes: () => []}),
            pageNumber: field => field.page || 1,
            pages: {contains: () => true, querySelectorAll: selector => selector === '.question-list > .block'
                ? blocks : selector === '.jump-condition' ? [] : targets},
            text: {chooseReplacement: 'Choose another', pageNr: 'Page {n}', deleteNextPage: 'Next', deletePreviousPage: 'Previous', deleteKeepTargets: 'Keep',
                deletePageReferences: 'References', renameJumpsTargets: 'Jumps', deletePageReview: 'Review',
                deleteRedirect: 'Redirect', deleteReferencedPageTitle: 'Delete?', deletePage: 'Delete', deleteCancel: 'Cancel'},
            deleteItem(node, afterChange, changes) { deleted = changes; }};
        context.window.ZSurveyEditorTools.prototype.offerDeletePage.call(editor, page);
        assert(prompt.text.includes('type="radio"'));
        if (!['empty', 'duplicate', 'all-disabled'].includes(action)) {
            assert(prompt.text.includes('value="0" checked'));
            assert(prompt.text.includes('Next: Page 8 · next</span>'));
            assert(prompt.text.includes('<span class="survey-redirect-question-text">Where do you live?</span>'));
            assert(prompt.text.includes('Previous: Page 2 · previous</span>'));
            assert(prompt.text.includes('<span class="survey-redirect-question-text">What is your age?</span>'));
            onSelect({target: {value: action === 'previous' ? '2' : action === 'keep' ? '0' : '1'}});
        }
        if (action === 'edited-target') targets[0].value = 'later';
        if (action === 'enabled-between-after-open') skippedNext.disabled = false;
        if (action === 'disabled-after-open') next.disabled = true;
        if (action === 'renamed-destination') next.input.value = 'changed';
        assert.equal(deleted, undefined);
        if (action !== 'cancel') prompt.on_confirm();
        const redirected = ['next', 'previous', 'edited-target'].includes(action);
        assert.deepEqual(targets.map(target => target.value), redirected
            ? [action === 'edited-target' ? 'later' : action, action === 'previous' ? 'previous' : 'next']
            : [' question ', 'second']);
        if (action === 'cancel') assert.equal(deleted, undefined);
        else {
            assert.equal(deleted.length, redirected ? action === 'edited-target' ? 1 : 2 : 0);
            if (deleted.length === 2) assert.deepEqual(Array.from(deleted, change => change.value), [' question ', 'second']);
        }
    }
});

test('deletion reference summaries list distinct source pages in numeric order for each reference type', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const context = {window: {}, jQuery() { return {
        text(value) { this.value = value; return this; },
        html() { return this.value.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;'); }
    }; }};
    vm.createContext(context);
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const editor = {text: {pageNr: 'Page {n}', renameJumpsTargets: 'Incoming jumps', renameJumpsConditions: '<Conditions>'},
        pageNumber: field => field.page};
    const summary = context.window.ZSurveyEditorTools.prototype.deletionReferenceSummary;
    const html = summary.call(editor, [{page: 10}, {page: 2}, {page: 2}], [{page: 5}, {page: 1}]);
    assert(html.includes('Incoming jumps: <strong>3</strong> — Page 2, Page 10'));
    assert(html.includes('&lt;Conditions&gt;: <strong>2</strong> — Page 1, Page 5'));
    assert(!summary.call(editor, [{page: 4}], []).includes('Conditions'));
});

test('question and page deletion leave the item visible while a reference warning is pending or cancelled', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const action of ['question_delete', 'page_delete']) {
        const node = {style: {display: ''}, isConnected: true};
        let requested;
        const context = {
            window: {z_survey_editor_tools: {deleteItem(item) { requested = item; }}},
            document: {getElementById: id => id === 'question' ? node : null},
            $() { throw new Error('Must not fade out before the reference warning is confirmed'); }
        };
        vm.createContext(context);
        vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_question_editor.js'), 'utf8'), context);
        const editor = Object.create(context.ZSurveyEditor.prototype);
        editor[action]('question');
        assert.equal(requested, node);
        // Cancelling leaves the deferred deletion unapplied.
        assert.equal(node.style.display, '');
        assert.equal(node.isConnected, true);
        editor[action]('missing');
    }
});

test('duplicate-name renames default to keeping references and allow independent jump and condition updates', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    for (const later of [false, true]) {
        for (const selection of ['neither', 'jumps', 'conditions', 'both']) {
            let prompt, undo;
            const handlers = {};
            const context = {
                document: {getElementById: id => ({addEventListener(type, callback) { handlers[id] = callback; }})},
                window: {z_dialog_confirm(options) { prompt = options; }, zAdminUndo: {show(value) { undo = value; }}},
                Event: class { constructor(type) { this.type = type; } },
                jQuery() { return {text(value) { this.value = value; return this; }, html() { return this.value; }}; }
            };
            vm.createContext(context);
            vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
            const node = {querySelector: () => input};
            const input = {value: 'new', isConnected: true, closest: () => node, dispatchEvent() {}};
            const other = {querySelector: () => ({value: 'old'})};
            const jump = {page: 10, value: 'old', isConnected: true, dispatchEvent() {}};
            const condition = {page: 2, value: 'old == "old"', isConnected: true, dispatchEvent() {}};
            const editor = {pageNumber: field => field.page || 1, questionNames: new WeakMap([[input, 'old']]), refresh() {},
                pages: {contains: () => true, querySelectorAll: selector => selector === '.question-list > .block'
                    ? later ? [other, node] : [node, other] : selector === '.jump-condition' ? [condition] : [jump]},
                text: {pageNr: 'Page {n}', renameJumpsTitle: 'Update?', renameJumpsText: 'Choose references', renameJumpsTargets: 'Jumps',
                    renameJumpsConditions: 'Conditions', renameDuplicateReferences: 'Duplicate name',
                    renameJumpsUpdate: 'Update', renameJumpsKeep: 'Keep', renameJumpsDone: 'Updated', renameJumpsUndone: 'Restored'}};
            context.window.ZSurveyEditorTools.prototype.offerRenameJumps.call(editor, input);
            assert(prompt.text.includes('Duplicate name'));
            assert(prompt.text.includes('Jumps: <strong>1</strong> — Page 10'));
            assert(prompt.text.includes('Conditions: <strong>1</strong> — Page 2'));
            assert(!prompt.text.includes(' checked'));
            const jumps = ['jumps', 'both'].includes(selection), conditions = ['conditions', 'both'].includes(selection);
            if (jumps) handlers['survey-rename-targets']({target: {checked: true}});
            if (conditions) handlers['survey-rename-conditions']({target: {checked: true}});
            prompt.on_confirm();
            assert.equal(jump.value, jumps ? 'new' : 'old');
            assert.equal(condition.value, conditions ? 'new == "old"' : 'old == "old"');
            if (selection === 'neither') assert.equal(undo, undefined);
            else {
                assert.equal(undo.undo(), true);
                assert.equal(input.value, 'old');
                assert.equal(jump.value, 'old');
                assert.equal(condition.value, 'old == "old"');
            }
        }
    }
});

test('incoming conditions index cached variable references once and deduplicate each source page', () => {
    const {incomingConditions} = require('../priv/lib/js/admin_survey_editor_tools.js');
    const first = {page: 2, variables: ['age', 'country', 'age'], node: 'first'};
    const repeated = {page: 2, variables: ['age'], node: 'second'};
    const other = {page: 10, variables: ['age'], node: 'third'};
    const index = incomingConditions([first, repeated, other, {page: 3}]);
    assert.deepEqual([...index.get('age').keys()], [2, 10]);
    assert.equal(index.get('age').get(2), first);
    assert.equal(index.get('country').size, 1);
    assert.equal(index.has('quoted-answer'), false);
});

test('deletion treats unchecked conditions as possible references, never as proof of no references', () => {
    const {deletionConditions} = require('../priv/lib/js/admin_survey_editor_tools.js');
    const expression = {value: 'country == &#39;za&#39;'};
    const internal = {value: expression.value};
    const blank = {value: '   '};
    const node = {contains: input => input === internal};
    for (const result of [undefined, {status: 'pending'}, {status: 'unavailable'}, {status: 'error'}]) {
        const cache = new Map(result ? [[expression.value, result]] : []);
        assert.deepEqual(deletionConditions([expression, internal, blank], node, ['country'], cache), [expression]);
    }
    for (const result of [{status: 'ok', variables: ['profile']}, {status: 'unconditional', variables: []}]) {
        assert.deepEqual(deletionConditions([expression], node, ['country'], new Map([[expression.value, result]])), []);
    }
    assert.deepEqual(deletionConditions([expression], node, ['country'],
        new Map([[expression.value, {status: 'ok', variables: ['country']}]])), [expression]);
});

test('a quiz question without a correct answer gets a warning', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const context = {window: {}, document: {}};
    vm.runInNewContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const warning = (type, {quiz = true, correct = false, matching = [], disabled = false} = {}) =>
        context.window.ZSurveyEditorTools.prototype.quizWarning.call(
            {text: {quizNoCorrect: 'no correct', quizNoPairs: 'no pairs', quizNoWords: 'no words'}},
            {disabled, node: {
                querySelector: selector => selector === 'input.block-type' ? {value: type}
                    : selector.includes('is_test') ? (quiz ? {} : null)
                    : selector.includes('is_correct') ? (correct ? {} : null) : null,
                querySelectorAll: () => matching.map(value => ({value}))
            }});
    assert.equal(warning('survey_thurstone'), 'no correct');
    assert.equal(warning('survey_thurstone', {correct: true}), '');
    assert.equal(warning('survey_thurstone', {quiz: false}), '');
    assert.equal(warning('survey_thurstone', {disabled: true}), '');
    assert.equal(warning('survey_country'), '');
    assert.equal(warning('survey_short_answer', {matching: ['', ' , ']}), 'no words');
    assert.equal(warning('survey_long_answer', {matching: ['', 'sun']}), '');
    for (const text of ['', 'Banana', 'Banana =', '= yellow', 'Banana =\nyellow']) {
        assert.equal(warning('survey_matching', {matching: [text]}), 'no pairs', JSON.stringify(text));
    }
    assert.equal(warning('survey_matching', {matching: ['', 'Kiwi\nBanana = yellow']}), '');
});

test('the outline keeps the clicked question until the user scrolls away', () => {
    const vm = require('node:vm');
    const fs = require('node:fs');
    const context = {window: {}, Node: {DOCUMENT_POSITION_FOLLOWING: 4}};
    vm.createContext(context);
    vm.runInContext(fs.readFileSync(require.resolve('../priv/lib/js/admin_survey_editor_tools.js'), 'utf8'), context);
    const prototype = context.window.ZSurveyEditorTools.prototype;
    const question = top => ({isConnected: true, getBoundingClientRect: () => ({top, bottom: top + 200})});
    const [first, second] = [question(50), question(260)];
    let selected;
    const editor = {
        viewable: {top: 0, bottom: 600}, entries: [{node: first}, {node: second}], pages: {children: []},
        scrollContainer: {scrollTop: 100}, questionViewportTop: () => 40,
        selectOutline(node) { selected = node; }, revealOutlineQuestion() {}, markCurrent() {},
        scrollPosition: prototype.scrollPosition
    };
    const track = () => { prototype.trackCurrentQuestion.call(editor); return selected; };
    assert.equal(track(), first);
    prototype.pickQuestion.call(editor, second);
    assert.equal(track(), second);
    editor.scrollContainer.scrollTop = 120;
    assert.equal(track(), second);
    editor.scrollContainer.scrollTop = 200;
    assert.equal(track(), first);
    // Scrolling to the picked question itself does not lose it.
    prototype.pickQuestion.call(editor, second);
    editor.stopLanding = () => {};
    editor.scrollContainer.scrollTop = 500;
    assert.equal(track(), second);
    editor.stopLanding = undefined;
    assert.equal(track(), second);
    second.isConnected = false;
    assert.equal(track(), first);
});
